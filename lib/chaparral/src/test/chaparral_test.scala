                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                                   ╭───╮                                          ┃
┃                                                   │   │                                          ┃
┃                                                   │   │                                          ┃
┃   ╭───────╮╭─────────╮╭───╮ ╭───╮╭───╮╌────╮╭────╌┤   │╭───╮╌────╮╭────────╮╭───────╮╭───────╮   ┃
┃   │   ╭───╯│   ╭─╮   ││   │ │   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮   ││   ╭─╮  ││   ╭───╯│   ╭───╯   ┃
┃   │   ╰───╮│   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╰─╯  ││   ╰───╮│   ╰───╮   ┃
┃   ╰───╮   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   │ │   ││   ╭────╯╰───╮   │╰───╮   │   ┃
┃   ╭───╯   ││   ╰─╯   ││   ╰─╯   ││   │ │   ││   ╰─╯   ││   │ │   ││   ╰────╮╭───╯   │╭───╯   │   ┃
┃   ╰───────╯╰─────────╯╰────╌╰───╯╰───╯ ╰───╯╰────╌╰───╯╰───╯ ╰───╯╰────────╯╰───────╯╰───────╯   ┃
┃                                                                                                  ┃
┃    Soundness, version 0.64.0.                                                                    ┃
┃    © Copyright 2021-25 Jon Pretty, Propensive OÜ.                                                ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://soundness.dev/                                                                    ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package chaparral

import java.util.concurrent as juc

import soundness.*

import strategies.throwUnsafely
import charsets.utf8Charset, codepages.utf8Codepage, textSanitizers.skipSanitizer
import errorDiagnostics.stackTracesDiagnostics
import providers.javaBaseProvider
import cloaks.heapCloak
import formatting.compactJsonFormatting
import dysasymptotics.linearSize
import logging.silentLogging
import webserverErrorPages.minimalErrorPage
import threads.virtualThreads
import probates.awaitProbate
import httpBackends.javaNetHttp
import internetAccess.online

// What a test knows to be there.
extension [value](values: List[value])
  def sole: value = values.head.or(throw IllegalStateException("the list was empty"))

extension [value](value: Optional[value])
  def sure: value = value.or(throw IllegalStateException("the value was absent"))

object Tests extends Suite("acme", m"Chaparral tests"):
  // What the client's `http-01` responder serves: a response for each path asked for.
  type Files = juc.ConcurrentHashMap[Text, Text]

  // Runs `scope` with a test authority, a client of it which polls every ten milliseconds, and
  // the files a responder on a port of its own serves to the authority's validation.
  def scene[result](attempts: Int = 40)(scope: (Notary, Acme, Files) => result): result =
    supervise:
      Notary.run: authority =>
        val files: Files = juc.ConcurrentHashMap()

        val responder = SocketServer(0).handle:
          val found = Optional(files.get(request.location))
          found.lay(Http.Response(Http.NotFound)(t"nothing here"))(Http.Response(Http.Ok)(_))

        authority.responder.set(responder.port)

        try scope(authority, Acme(authority.url, Acme.Polling(10L, attempts)), files)
        finally responder.cancel()

  def enrol(acme: Acme): Acme.Account^ =
    acme.register(PrivateKey.generate[Ecdsa[256]](), Acme.Consent)

  // Shows control of an authorization's name over HTTP.
  def prove(account: Acme.Account^, authorization: Acme.Authorization, files: Files)
  :   Acme.Authorization =

    val challenge = authorization.challenge[Acme.Http01]
    files.put(challenge.path, challenge.response)
    account.accept(challenge)
    account.await(authorization)

  // A certificate chain for `names`, each shown over HTTP.
  def obtain(account: Acme.Account^, names: List[Hostname], files: Files): List[Certificate] =
    val order = account.order(names)
    account.authorizations(order).each(prove(account, _, files))
    account.conclude(order, PrivateKey.generate[Ecdsa[256]]())

  val elsinore = List(host"elsinore.example")
  val both = List(host"elsinore.example", host"dunsinane.example")

  def reason(action: => Any): Acme.Error.Reason = capture[Acme.Error](action).reason

  import java.util.concurrent.atomic as juca
  import java.security.cert as jsc
  import javax.net.ssl as jns

  val day: Long = 86400000L
  val upkeep = Acme.Upkeep(check = 5L, retry = 20L, ceiling = 80L)

  // Waits, for as long as five seconds, for something to become so.
  def eventually(condition: => Boolean): Boolean =
    val deadline = java.lang.System.currentTimeMillis + 5000L
    while !condition && java.lang.System.currentTimeMillis < deadline do java.lang.Thread.sleep(5)
    condition

  // Time to let something which should not happen have every chance to.
  def settle(): Unit = java.lang.Thread.sleep(150)

  def serial(certified: Acme.Certified): Optional[Text] =
    certified.identities(host"elsinore.example").let: identity =>
      identity.chain.head.let: certificate =>
        Universal.toString(certificate.getSerialNumber.nn).tt

  def orders(authority: Notary): Int = authority.history.count(_.path == t"/new-order")

  // Runs `scope` with an authority, a clock the test turns, the events `maintain` logs, and
  // a way to start `maintain` over a store, its challenges answered by `acmeChallenge` on a
  // responder the authority knows the port of.
  def kept[result]
    ( scope: (Notary, juca.AtomicLong, juc.ConcurrentLinkedQueue[Acme.Event],
              Acme.Store => Acme.Certified) => result )
  :   result =

    val time: juca.AtomicLong = juca.AtomicLong(1_800_000_000_000L)
    val events: juc.ConcurrentLinkedQueue[Acme.Event] = juc.ConcurrentLinkedQueue()

    given Clock = new Clock():
      def apply(): Instant over Unix = Instant.of[Unix](time.get())

    // [test-harness] a logger which keeps what it is given, for the test to read
    given (Acme.Event is Loggable) = scala.caps.unsafe.unsafeAssumePure:
      new Loggable:
        type Self = Acme.Event
        def log(level: Log.Level, timestamp: Long, event: => Acme.Event): Unit = events.add(event)

    supervise:
      Notary.run: authority =>
        val holder: juca.AtomicReference[Acme.Certified | Null] = juca.AtomicReference(null)
        val elsewhere = Http.Response(Http.NotFound)(t"elsewhere")

        val responder = SocketServer(0).handle:
          val certified: Optional[Acme.Certified] = Optional(holder.get())
          certified.lay(Http.Response(Http.NotFound)(t"not yet"))(acmeChallenge(_)(elsewhere))

        authority.responder.set(responder.port)
        val acme = Acme(authority.url, Acme.Polling(5L, 40))

        def start(store: Acme.Store): Acme.Certified =
          val certified =
            Acme.maintain(acme, store, elsinore, Acme.Consent, Divulgence, upkeep = upkeep)

          holder.set(certified)
          certified

        try
          val result = scope(authority, time, events, start)
          Optional(holder.get()).let(_.cancel())
          result
        finally responder.cancel()

  def issued(events: juc.ConcurrentLinkedQueue[Acme.Event]): Int =
    var count = 0
    events.forEach: event =>
      if event.nn == Acme.Event.Issued(List(t"elsinore.example")) then count += 1

    count

  def has(events: juc.ConcurrentLinkedQueue[Acme.Event])(predicate: Acme.Event => Boolean): Boolean =
    var found = false
    events.forEach { event => if predicate(event.nn) then found = true }
    found


  // The serial number of the certificate a TLS server presents to a client asking for `name`.
  def presented(port: Int, name: Text): Text =
    val seen = juca.AtomicReference[Text](t"")
    type Chain = scala.Array[jsc.X509Certificate | Null] | Null

    val trustManager = new jns.X509TrustManager:
      def getAcceptedIssuers: Chain = scala.Array.empty[jsc.X509Certificate | Null]
      def checkClientTrusted(chain: Chain, kind: String | Null): Unit = ()

      def checkServerTrusted(chain: Chain, kind: String | Null): Unit =
        if chain != null then seen.set(Universal.toString(chain(0).nn.getSerialNumber.nn).tt)

    val context = jns.SSLContext.getInstance("TLS").nn
    context.init(null, scala.Array(trustManager), java.security.SecureRandom())
    val socket = context.getSocketFactory.nn.createSocket("127.0.0.1", port).nn
    val secure = Universal.cast[jns.SSLSocket](socket)

    try
      val parameters = secure.getSSLParameters.nn
      parameters.setServerNames(java.util.List.of(jns.SNIHostName(name.s)))
      secure.setSSLParameters(parameters)
      secure.startHandshake()
      seen.get().nn
    finally secure.close()

  def run(): Unit =
    // The tutorial's DNS sample, whose calls take the `Online` of `internetAccess.online` (#2760).
    suite(m"Capture checking"):
      test(m"An account's methods can be called with the ambient Online"):
        demilitarize:
          def wildcard(account: Acme.Account^): Unit =
            val order = account.order(Nil, wildcards = List(host"verona.example"))

            account.authorizations(order).each: authorization =>
              val challenge = authorization.challenge[Acme.Dns01]
              t"Publish ${challenge.record} as a TXT record at ${challenge.domain}"
        . map(_.message)
      . assert(_ == Nil)

    suite(m"The directory"):
      test(m"The directory names where each operation is asked for"):
        scene(): (authority, acme, files) =>
          val directory = acme.directory
          List(directory.newNonce, directory.newAccount, directory.newOrder)
          . map(_.skip(authority.base.length))
      . assert(_ == List(t"/nonce", t"/new-account", t"/new-order"))

      test(m"The terms of service are the directory's"):
        scene(): (authority, acme, files) =>
          acme.terms.let(_.skip(authority.base.length))
      . assert(_ == t"/terms")

      test(m"An authority without terms of service has none"):
        scene(): (authority, acme, files) =>
          authority.terms.set(false)
          acme.terms
      . assert(_ == Unset)

      test(m"The directory is read once, however much is asked of the authority"):
        scene(): (authority, acme, files) =>
          obtain(enrol(acme), both, files)
          acme.directory
          authority.fetches.get()
      . assert(_ == 1)

      test(m"A directory which is not JSON is malformed"):
        scene(): (authority, acme, files) =>
          authority.garbled.put(t"/directory", t"<html>not a directory</html>")
          reason(acme.directory)
      . assert(_ == Acme.Error.Reason.Malformed(t"the body was not JSON"))

      test(m"A directory which lacks its operations is malformed"):
        scene(): (authority, acme, files) =>
          authority.garbled.put(t"/directory", t"""{"newNonce":"http://localhost/nonce"}""")
          reason(acme.directory)
      . assert(_ == Acme.Error.Reason.Malformed(t"the body was not a directory"))

      test(m"An authority which is not listening cannot be reached"):
        supervise:
          val closed = java.net.ServerSocket(0)
          val port = closed.getLocalPort
          closed.close()
          reason(Acme(t"http://localhost:$port/directory".as[HttpUrl]).directory)
      . assert:
          case Acme.Error.Reason.Connection(_) => true
          case _                               => false

    suite(m"Accounts"):
      test(m"A new account is made, at a URL of the authority's"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          (account.existing, account.url.starts(t"${authority.base}/account/"))
      . assert(_ == (false, true))

      test(m"Registering a key which has an account finds that account"):
        scene(): (authority, acme, files) =>
          val key = PrivateKey.generate[Ecdsa[256]]()
          val first = acme.register(key, Acme.Consent)
          val second = acme.register(key, Acme.Consent)
          (second.existing, first.url == second.url, authority.members.size)
      . assert(_ == (true, true, 1))

      test(m"Different keys are different accounts"):
        scene(): (authority, acme, files) =>
          enrol(acme).url != enrol(acme).url
      . assert(identity)

      test(m"The account of a key is recovered without making one"):
        scene(): (authority, acme, files) =>
          val key = PrivateKey.generate[Ecdsa[256]]()
          val made = acme.register(key, Acme.Consent)
          val found = acme.recover(key)
          (found.existing, found.url == made.url)
      . assert(_ == (true, true))

      test(m"Recovering the account of a key which has none is an error"):
        scene(): (authority, acme, files) =>
          (reason(acme.recover(PrivateKey.generate[Ecdsa[256]]())), authority.members.size)
      . assert(_ == (Acme.Error.Reason.AccountDoesNotExist, 0))

      test(m"Registration agrees to the terms and gives the contacts"):
        scene(): (authority, acme, files) =>
          val key = PrivateKey.generate[Ecdsa[256]]()
          acme.register(key, Acme.Consent, List(t"mailto:burbage@globe.example"))
          val payload = authority.history.last.sure.payload.read[Json]
          (payload(t"termsOfServiceAgreed").as[Boolean], payload(t"contact").as[List[Text]])
      . assert(_ == (true, List(t"mailto:burbage@globe.example")))

      test(m"Registration without contacts sends none"):
        scene(): (authority, acme, files) =>
          enrol(acme)
          authority.history.last.sure.payload
      . assert(_ == t"""{"termsOfServiceAgreed":true}""")

      test(m"An account's thumbprint is its key's, by RFC 7638"):
        scene(): (authority, acme, files) =>
          val key = PrivateKey.generate[Ecdsa[256]]()
          acme.register(key, Acme.Consent).thumbprint == Jwk(key.public).thumbprint[Sha2[256]]
      . assert(identity)

      test(m"An account is used again from its key and its URL"):
        scene(): (authority, acme, files) =>
          val key = PrivateKey.generate[Ecdsa[256]]()
          val url = acme.register(key, Acme.Consent).url
          val again = Acme(authority.url, Acme.Polling(10L, 40)).account(key, url)
          obtain(again, elsinore, files).head.let(_.alternatives)
      . assert(_ == List(t"elsinore.example"))

      test(m"A key which is not the account's is refused by the authority"):
        scene(): (authority, acme, files) =>
          val url = enrol(acme).url
          reason(acme.account(PrivateKey.generate[Ecdsa[256]](), url).order(elsinore))
      . assert:
          case Acme.Error.Reason.Unauthorized(_) => true
          case _                                 => false

      test(m"An account is made with an Ed25519 key"):
        scene(): (authority, acme, files) =>
          val account = acme.register(PrivateKey.generate[Ed25519](), Acme.Consent)
          obtain(account, elsinore, files).head.let(_.alternatives)
      . assert(_ == List(t"elsinore.example"))

      test(m"An account is made with an RSA key"):
        scene(): (authority, acme, files) =>
          val account = acme.register(PrivateKey.generate[Rsa[2048]](), Acme.Consent)
          obtain(account, elsinore, files).head.let(_.alternatives)
      . assert(_ == List(t"elsinore.example"))

      test(m"An authority which requires a bound account refuses one without"):
        scene(): (authority, acme, files) =>
          authority.binding.set(true)
          reason(enrol(acme))
      . assert(_ == Acme.Error.Reason.ExternalAccountRequired)

      test(m"An account bound to an external one is accepted"):
        scene(): (authority, acme, files) =>
          authority.binding.set(true)
          val secret = SymmetricKey.generate[HmacCipher[Sha2[256]]]()
          authority.bindings.put(t"groundling-1", secret)
          val key = PrivateKey.generate[Ecdsa[256]]()
          val binding = acme.bind(key, t"groundling-1", secret)
          acme.register(key, Acme.Consent, binding = binding).existing
      . assert(!_)

      test(m"A binding made with the wrong secret is refused"):
        scene(): (authority, acme, files) =>
          authority.binding.set(true)
          authority.bindings.put(t"groundling-1", SymmetricKey.generate[HmacCipher[Sha2[256]]]())
          val key = PrivateKey.generate[Ecdsa[256]]()
          val binding = acme.bind(key, t"groundling-1", SymmetricKey.generate[HmacCipher[Sha2[256]]]())
          reason(acme.register(key, Acme.Consent, binding = binding))
      . assert(_ == Acme.Error.Reason.ExternalAccountRequired)

    suite(m"Requests"):
      test(m"A new account's request carries its key, and every later one the account's URL"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          obtain(account, elsinore, files)
          val calls = authority.history

          val later = calls.filter(_.path != t"/new-account")

          ( calls.sole.header.key.present,
            calls.sole.header.keyId.present,
            later.all { call => call.header.key.absent && call.header.keyId == account.url },
            List.size(later) > 5 )
      . assert(_ == (true, false, true, true))

      test(m"Every request is signed for the URL it is sent to"):
        scene(): (authority, acme, files) =>
          obtain(enrol(acme), elsinore, files)
          authority.history.all { call => call.header.url == t"${authority.base}${call.path}" }
      . assert(identity)

      test(m"Every request carries a nonce the authority issued, and none is used twice"):
        scene(): (authority, acme, files) =>
          obtain(enrol(acme), both, files)
          val nonces = authority.history.map(_.header.nonce.or(t""))
          (authority.reused.get(), nonces.has(t""), List.size(nonces.distinct) == List.size(nonces))
      . assert(_ == (0, false, true))

      test(m"A nonce is asked for once, and each response's used after"):
        scene(): (authority, acme, files) =>
          obtain(enrol(acme), both, files)
          authority.issued.get()
      . assert(_ == 1)

      test(m"Reading is a POST with an empty payload"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          account.refresh(order)
          authority.history.last.sure.payload
      . assert(_ == t"")

      test(m"A refused nonce is not an error: the request is signed again with a fresh one"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.refusals.set(1)
          val names = account.order(elsinore).names
          (names, authority.history.count(_.path == t"/new-order"))
      . assert(_ == (List(t"elsinore.example"), 2))

      test(m"A nonce refused at registration is retried too"):
        scene(): (authority, acme, files) =>
          authority.refusals.set(2)
          (enrol(acme).existing, authority.members.size)
      . assert(_ == (false, 1))

      test(m"A nonce refused again and again is at last an error"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.refusals.set(100)
          val found = reason(account.order(elsinore))
          (found, authority.history.count(_.path == t"/new-order"))
      . assert:
          case (Acme.Error.Reason.Problem(t"badNonce", _), 4) => true
          case _                                              => false

    suite(m"Orders and authorizations"):
      test(m"An order is for the names asked for, and pending"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(both)
          (order.names, order.status, order.url.starts(t"${authority.base}/order/"))
      . assert(_ == (List(t"elsinore.example", t"dunsinane.example"), Acme.Status.Pending, true))

      test(m"An order has an authorization for each name"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          account.authorizations(account.order(both)).map: authorization =>
            (authorization.name, authorization.status, authorization.wildcard)
      . assert: found =>
          found == List
            ( (t"elsinore.example", Acme.Status.Pending, false),
              (t"dunsinane.example", Acme.Status.Pending, false) )

      test(m"An authorization offers the challenges the authority accepts"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          account.authorizations(account.order(elsinore)).head.let(_.methods)
      . assert(_ == List(t"http-01", t"dns-01"))

      test(m"An order is found again by its URL"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          account.order(order.url).names
      . assert(_ == List(t"elsinore.example"))

      test(m"An order's profile is sent to the authority"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          account.order(elsinore, profile = t"shortlived")
          authority.history.last.sure.payload.read[Json](t"profile").as[Text]
      . assert(_ == t"shortlived")

      test(m"An order names a wildcard beneath a name"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore, wildcards = List(host"verona.example"))
          (order.names, account.authorizations(order).map { authorization => (authorization.name, authorization.wildcard) })
      . assert: found =>
          found == ( List(t"elsinore.example", t"*.verona.example"),
                     List((t"elsinore.example", false), (t"verona.example", true)) )

      test(m"A name the authority will not issue for is rejected"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.forbidden.put(t"elsinore.example", t"the name is on a blocklist")
          reason(account.order(elsinore))
      . assert(_ == Acme.Error.Reason.RejectedIdentifier(t"the name is on a blocklist"))

    suite(m"The http-01 challenge"):
      test(m"The file to serve is at the well-known path, and holds the key authorization"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val challenge = account.authorizations(account.order(elsinore)).sole.challenge[Acme.Http01]

          ( challenge.path == t"/.well-known/acme-challenge/${challenge.token}",
            challenge.response == t"${challenge.token}.${account.thumbprint}",
            challenge.status )
      . assert(_ == (true, true, Acme.Status.Pending))

      test(m"A name shown over HTTP is authorized"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val authorization = account.authorizations(account.order(elsinore)).sole
          prove(account, authorization, files).status
      . assert(_ == Acme.Status.Valid)

      test(m"The authority really fetches the file from the responder"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val authorization = account.authorizations(account.order(elsinore)).sole
          val challenge = authorization.challenge[Acme.Http01]
          account.accept(challenge)
          reason(account.await(authorization))
      . assert:
          case Acme.Error.Reason.Invalid(t"elsinore.example", detail) => detail.contains(t"http-01")
          case _                                                      => false

      test(m"A file which holds something else does not show control"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val authorization = account.authorizations(account.order(elsinore)).sole
          val challenge = authorization.challenge[Acme.Http01]
          files.put(challenge.path, t"${challenge.token}.falstaff")
          account.accept(challenge)
          reason(account.await(authorization))
      . assert:
          case Acme.Error.Reason.Invalid(t"elsinore.example", _) => true
          case _                                                 => false

      test(m"An order whose name was not shown cannot be concluded"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          val challenge = account.authorizations(order).sole.challenge[Acme.Http01]
          account.accept(challenge)
          reason(account.conclude(order, PrivateKey.generate[Ecdsa[256]]()))
      . assert:
          case Acme.Error.Reason.Invalid(_, _) => true
          case _                               => false

      test(m"An authorization is refreshed from the authority"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val authorization = account.authorizations(account.order(elsinore)).sole
          val challenge = authorization.challenge[Acme.Http01]
          files.put(challenge.path, challenge.response)
          account.accept(challenge)
          (authorization.status, account.refresh(authorization).status)
      . assert(_ == (Acme.Status.Pending, Acme.Status.Valid))

    suite(m"The dns-01 challenge"):
      test(m"The record is the digest of the key authorization, at the challenge's name"):
        scene(): (authority, acme, files) =>
          import alphabets.base64Url
          val account = enrol(acme)
          val challenge = account.authorizations(account.order(elsinore)).sole.challenge[Acme.Dns01]
          val authorization = t"${challenge.token}.${account.thumbprint}"
          val expected = authorization.in[Data].digest[Sha2[256]].data.serialize[Base64]
          (challenge.domain, challenge.record == expected, expected.length)
      . assert(_ == (t"_acme-challenge.elsinore.example", true, 43))

      test(m"A name shown by its record is authorized, and its certificate issued"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          val authorization = account.authorizations(order).sole
          val challenge = authorization.challenge[Acme.Dns01]
          authority.records.put(challenge.domain, challenge.record)
          account.accept(challenge)
          account.await(authorization)
          account.conclude(order, PrivateKey.generate[Ecdsa[256]]()).head.let(_.alternatives)
      . assert(_ == List(t"elsinore.example"))

      test(m"A record which holds something else does not show control"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val authorization = account.authorizations(account.order(elsinore)).sole
          val challenge = authorization.challenge[Acme.Dns01]
          authority.records.put(challenge.domain, t"falstaff")
          account.accept(challenge)
          reason(account.await(authorization))
      . assert:
          case Acme.Error.Reason.Invalid(t"elsinore.example", detail) => detail.contains(t"dns-01")
          case _                                                      => false

      test(m"A wildcard is offered only the dns-01 challenge"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val authorization = account.authorizations(account.order(Nil, List(host"verona.example"))).sole
          (authorization.methods, reason(authorization.challenge[Acme.Http01]))
      . assert(_ == (List(t"dns-01"), Acme.Error.Reason.Unsupported(t"http-01")))

      test(m"A wildcard certificate is issued for a name shown by its record"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(Nil, List(host"verona.example"))
          val authorization = account.authorizations(order).sole
          val challenge = authorization.challenge[Acme.Dns01]
          authority.records.put(challenge.domain, challenge.record)
          account.accept(challenge)
          account.await(authorization)
          account.conclude(order, PrivateKey.generate[Ecdsa[256]]()).head.let(_.alternatives)
      . assert(_ == List(t"*.verona.example"))

    suite(m"Issuance"):
      test(m"A certificate is issued over the key given, for the names ordered"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(both)
          account.authorizations(order).each(prove(account, _, files))
          val key = PrivateKey.generate[Ecdsa[256]]()
          val chain = account.conclude(order, key)
          val leaf = chain.sole

          ( List.size(chain), leaf.alternatives, leaf.publicKey.let(Der(_)) == Der(key.public.bytes),
            account.refresh(order).status )
      . assert: found =>
          found == (2, List(t"elsinore.example", t"dunsinane.example"), true, Acme.Status.Valid)

      test(m"The chain issued leads to the authority's root"):
        scene(): (authority, acme, files) =>
          val chain = obtain(enrol(acme), elsinore, files)
          Certificate.validate(chain, List(authority.root))
          chain.last.sure.in[Der] == authority.root.in[Der]
      . assert(identity)

      test(m"The chain issued is presented by a server, and accepted for its name"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          account.authorizations(order).each(prove(account, _, files))
          val key = PrivateKey.generate[Ecdsa[256]]()
          val identity = Tls.Identity.certified(key, account.conclude(order, key))
          (identity.names, identity.covers(t"elsinore.example"), List.size(identity.chain))
      . assert(_ == (List(t"elsinore.example"), true, 2))

      test(m"An RSA key is certified"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          account.authorizations(order).each(prove(account, _, files))
          val key = PrivateKey.generate[Rsa[2048]]()
          account.conclude(order, key).head.let(_.publicKey).let(Der(_)) == Der(key.public.bytes)
      . assert(identity)

      test(m"A name the authority remembers needs nothing shown again"):
        scene(): (authority, acme, files) =>
          authority.remember.set(true)
          val account = enrol(acme)
          obtain(account, elsinore, files)
          val order = account.order(elsinore)
          val statuses = account.authorizations(order).map(_.status)
          val answers = authority.history.count(_.path.starts(t"/challenge/"))
          val names = account.conclude(order, PrivateKey.generate[Ecdsa[256]]()).head.let(_.alternatives)
          (order.status, statuses, names, authority.history.count(_.path.starts(t"/challenge/")) == answers)
      . assert: found =>
          found == (Acme.Status.Ready, List(Acme.Status.Valid), List(t"elsinore.example"), true)

      test(m"A certificate over the account's own key is refused"):
        scene(): (authority, acme, files) =>
          val key = PrivateKey.generate[Ecdsa[256]]()
          val account = acme.register(key, Acme.Consent)
          val order = account.order(elsinore)
          account.authorizations(order).each(prove(account, _, files))
          reason(account.conclude(order, key))
      . assert(_ == Acme.Error.Reason.BadCsr(t"the request is for the account's key"))

      test(m"The signing request sent is for exactly the order's names"):
        scene(): (authority, acme, files) =>
          import alphabets.base64Url
          obtain(enrol(acme), both, files)
          val call = authority.history.seek(_.path.starts(t"/finalize/")).sure
          val csr = call.payload.read[Json](t"csr").as[Text]
          val request = Der(csr.deserialize[Base64]).as[Certificate.Request]
          (request.alternatives, request.proven, csr.contains(t"="))
      . assert(_ == (List(t"elsinore.example", t"dunsinane.example"), true, false))

    suite(m"Waiting for the authority"):
      test(m"An authorization is asked for again until the authority has decided"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.validationPolls.set(3)
          val authorization = account.authorizations(account.order(elsinore)).sole
                    val status = prove(account, authorization, files).status
          (status, authority.history.count(_.path.starts(t"/authz/")) >= 4)
      . assert(_ == (Acme.Status.Valid, true))

      test(m"An order is asked for again until the certificate is issued"):
        scene(): (authority, acme, files) =>
          authority.issuancePolls.set(3)
          val names = obtain(enrol(acme), elsinore, files).head.let(_.alternatives)
          (names, authority.history.count(_.path.starts(t"/order/")) >= 3)
      . assert(_ == (List(t"elsinore.example"), true))

      test(m"The authority's Retry-After is waited out"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.validationPolls.set(1)
          authority.retryAfter.set(1)
          val authorization = account.authorizations(account.order(elsinore)).sole
          val start = java.lang.System.currentTimeMillis
          prove(account, authorization, files)
          java.lang.System.currentTimeMillis - start >= 1000L
      . assert(identity)

      test(m"Without a Retry-After the client's own interval is used"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.validationPolls.set(2)
          val authorization = account.authorizations(account.order(elsinore)).sole
          val start = java.lang.System.currentTimeMillis
          prove(account, authorization, files)
          java.lang.System.currentTimeMillis - start < 1000L
      . assert(identity)

      test(m"An authority which never decides is given up on"):
        scene(3): (authority, acme, files) =>
          val account = enrol(acme)
          authority.validationPolls.set(1000)
          val authorization = account.authorizations(account.order(elsinore)).sole
          reason(prove(account, authorization, files))
      . assert(_ == Acme.Error.Reason.Timeout(t"validating elsinore.example"))

      test(m"An order nobody answers for is given up on"):
        scene(3): (authority, acme, files) =>
          val account = enrol(acme)
          reason(account.conclude(account.order(elsinore), PrivateKey.generate[Ecdsa[256]]()))
      . assert(_ == Acme.Error.Reason.Timeout(t"validating"))

      test(m"An authority which never issues is given up on"):
        scene(3): (authority, acme, files) =>
          authority.issuancePolls.set(1000)
          reason(obtain(enrol(acme), elsinore, files))
      . assert(_ == Acme.Error.Reason.Timeout(t"issuing"))

    suite(m"The authority's refusals"):
      def refused(kind: Text, status: Http.Status, retry: Optional[Long] = Unset): Acme.Error.Reason =
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.fail(t"/new-order", status, kind, retry)
          reason(account.order(elsinore))

      test(m"A rate limit says how long to wait"):
        refused(t"rateLimited", Http.TooManyRequests, 30L)
      . assert(_ == Acme.Error.Reason.RateLimited(30L, t"the test asked for rateLimited"))

      test(m"A rate limit without a Retry-After does not say how long"):
        refused(t"rateLimited", Http.TooManyRequests)
      . assert(_ == Acme.Error.Reason.RateLimited(Unset, t"the test asked for rateLimited"))

      test(m"An unauthorized request is told so"):
        refused(t"unauthorized", Http.Forbidden)
      . assert(_ == Acme.Error.Reason.Unauthorized(t"the test asked for unauthorized"))

      test(m"A rejected identifier is told so"):
        refused(t"rejectedIdentifier", Http.BadRequest)
      . assert(_ == Acme.Error.Reason.RejectedIdentifier(t"the test asked for rejectedIdentifier"))

      test(m"A bad signing request is told so"):
        refused(t"badCSR", Http.BadRequest)
      . assert(_ == Acme.Error.Reason.BadCsr(t"the test asked for badCSR"))

      test(m"An order which is not ready is told so"):
        refused(t"orderNotReady", Http.Forbidden)
      . assert(_ == Acme.Error.Reason.OrderNotReady(t"the test asked for orderNotReady"))

      test(m"A need for the user to act is told so"):
        refused(t"userActionRequired", Http.Forbidden)
      . assert(_ == Acme.Error.Reason.UserActionRequired(t"the test asked for userActionRequired"))

      test(m"A required external account is told so"):
        refused(t"externalAccountRequired", Http.Forbidden)
      . assert(_ == Acme.Error.Reason.ExternalAccountRequired)

      test(m"A missing account is told so"):
        refused(t"accountDoesNotExist", Http.BadRequest)
      . assert(_ == Acme.Error.Reason.AccountDoesNotExist)

      test(m"Any other problem keeps its type and its detail"):
        refused(t"serverInternal", Http.InternalServerError)
      . assert(_ == Acme.Error.Reason.Problem(t"serverInternal", t"the test asked for serverInternal"))

      test(m"A refusal of the finalization is an error of the conclusion"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          account.authorizations(order).each(prove(account, _, files))
          authority.fail(t"/finalize/", Http.Forbidden, t"orderNotReady")
          reason(account.conclude(order, PrivateKey.generate[Ecdsa[256]]()))
      . assert(_ == Acme.Error.Reason.OrderNotReady(t"the test asked for orderNotReady"))

      test(m"A failed request leaves the nonce it was answered with usable"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          authority.fail(t"/new-order", Http.Forbidden, t"unauthorized")
          reason(account.order(elsinore))
          (account.order(elsinore).names, authority.issued.get(), authority.reused.get())
      . assert(_ == (List(t"elsinore.example"), 1, 0))

    suite(m"Malformed answers"):
      test(m"An order which is not JSON is malformed"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          authority.garbled.put(order.url.skip(authority.base.length), t"the rest is silence")
          reason(account.refresh(order))
      . assert(_ == Acme.Error.Reason.Malformed(t"the body was not JSON"))

      test(m"An order which lacks its members is malformed"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          authority.garbled.put(order.url.skip(authority.base.length), t"""{"status":"pending"}""")
          reason(account.refresh(order))
      . assert(_ == Acme.Error.Reason.Malformed(t"the body was not an order"))

      test(m"An order in a state the protocol does not have is malformed"):
        scene(): (authority, acme, files) =>
          val account = enrol(acme)
          val order = account.order(elsinore)
          val path = order.url.skip(authority.base.length)

          val body =
            t"""{"status":"dreaming","identifiers":[],"authorizations":[],"finalize":"x"}"""

          authority.garbled.put(path, body)
          reason(account.refresh(order).status)
      . assert(_ == Acme.Error.Reason.Malformed(t"the status dreaming is unknown"))

      test(m"A certificate chain which holds no certificate is malformed"):
        reason(Acme.chain(t"to be, or not to be"))
      . assert(_ == Acme.Error.Reason.Malformed(t"the certificate chain was empty"))

      test(m"A certificate chain whose block is not a certificate is malformed"):
        reason(Acme.chain(t"-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n"))
      . assert(_ == Acme.Error.Reason.Malformed(t"a certificate was not DER"))

    suite(m"Renewal times"):
      import chronometries.unixChronometry

      def lasting(days: Long): Certificate =
        val key = PrivateKey.generate[Ecdsa[256]]()
        val period = Instant(1_800_000_000_000L) ~ Instant(1_800_000_000_000L + days*86400000L)
        Certificate.selfSigned(Distinguished(commonName = t"elsinore.example"), key, period, BigInt(1))

      test(m"A certificate is due two-thirds of the way through its life"):
        Acme.due(lasting(90)).let(_.long)
      . assert(_ == 1_800_000_000_000L + 60L*86400000L)

      test(m"A short-lived certificate is due two-thirds of the way through its own life"):
        Acme.due(lasting(6)).let(_.long)
      . assert(_ == 1_800_000_000_000L + 4L*86400000L)

      test(m"A value which is not a certificate is never due"):
        Acme.due(Certificate(Asn1.Sequence(Nil)))
      . assert(_ == Unset)

      test(m"An authority which offers no renewal information suggests no window"):
        scene(): (authority, acme, files) =>
          val chain = obtain(enrol(acme), elsinore, files)
          (acme.window(chain.sole), authority.enquiries.size)
      . assert(_ == (Unset, 0))

      test(m"The window an authority suggests is read"):
        scene(): (authority, acme, files) =>
          authority.suggesting.set(true)
          authority.windowStart.set(1_900_000_000_000L)
          authority.windowFinish.set(1_900_000_600_000L)
          val chain = obtain(enrol(acme), elsinore, files)
          acme.window(chain.sole).let { window => (window.start.long, window.finish.long) }
      . assert(_ == (1_900_000_000_000L, 1_900_000_600_000L))

      test(m"A certificate is asked after by its authority's key and its serial number"):
        scene(): (authority, acme, files) =>
          authority.suggesting.set(true)
          val leaf = obtain(enrol(acme), elsinore, files).sole
          acme.window(leaf)

          // The JDK reads the same two things from the certificate, independently: the key
          // identifier is the last twenty octets of the authority key identifier extension
          // (an `OCTET STRING` of a `SEQUENCE` of a `[0]`, each with two octets of header).
          val factory = java.security.cert.CertificateFactory.getInstance("X.509").nn
          val pem = java.io.ByteArrayInputStream(leaf.pem.serialize.s.getBytes("US-ASCII"))
          val parsed = Universal.cast[java.security.cert.X509Certificate]
            ( factory.generateCertificate(pem).nn )
          val extension = parsed.getExtensionValue("2.5.29.35").nn
          val encoder = java.util.Base64.getUrlEncoder.nn.withoutPadding.nn
          val key = encoder.encodeToString(java.util.Arrays.copyOfRange(extension, 6, extension.length)).nn
          val number = encoder.encodeToString(parsed.getSerialNumber.nn.toByteArray).nn
          authority.enquiries.peek() == t"$key.$number"
      . assert(identity)

      test(m"Renewal information which is not a window is malformed"):
        scene(): (authority, acme, files) =>
          authority.suggesting.set(true)
          val leaf = obtain(enrol(acme), elsinore, files).sole
          authority.garbled.put(t"/renewal", t"""{"suggestedWindow":{"start":"soon","end":"later"}}""")
          reason(acme.window(leaf))
      . assert(_ == Acme.Error.Reason.Malformed(t"soon is not a time"))

    suite(m"Certificates kept current"):
      test(m"A certificate which is missing is obtained and published"):
        kept: (authority, time, events, start) =>
          val store = Acme.Store.memory()
          val certified = start(store)
          val arrived = eventually(serial(certified).present)
          val identity = certified.identities(host"elsinore.example")
          (arrived, identity.let(_.names), List.size(identity.let(_.chain).or(Nil)))
      . assert(_ == (true, List(t"elsinore.example"), 2))

      test(m"The certificate obtained and the account made are given to the store"):
        kept: (authority, time, events, start) =>
          val store = Acme.Store.memory()
          val certified = start(store)
          eventually(serial(certified).present)
          val holding = store.holding(List(t"elsinore.example"))
          val enrolment = store.enrolment(authority.url.show)

          ( holding.let(_.chain.head.let(_.alternatives)),
            holding.let(_.key.label),
            enrolment.let(_.url.starts(t"${authority.base}/account/")),
            enrolment.let(_.key.label) )
      . assert: found =>
          found == (List(t"elsinore.example"), Pem.Label.PrivateKey, true, Pem.Label.PrivateKey)

      test(m"The certificate's key is not the account's"):
        kept: (authority, time, events, start) =>
          val store = Acme.Store.memory()
          val running = start(store)
          eventually(serial(running).present)
          val holding = store.holding(List(t"elsinore.example")).sure
          val enrolment = store.enrolment(authority.url.show).sure
          Der(holding.key.data) == Der(enrolment.key.data)
      . assert(!_)

      test(m"The first certificate is logged as issued"):
        kept: (authority, time, events, start) =>
          val running = start(Acme.Store.memory())
          eventually(serial(running).present)
          eventually(issued(events) == 1)
          (issued(events), has(events) { case Acme.Event.Renewed(_) => true; case _ => false })
      . assert(_ == (1, false))

      test(m"A server over the maintained identities presents the certificate by name"):
        kept: (authority, time, events, start) =>
          val certified = start(Acme.Store.memory())

          supervise:
            val server =
              SocketServer(0, tls = certified.tls).handle(Http.Response(Http.Ok)(t"served"))

            try
              eventually(serial(certified).present)
              val shown = presented(server.port, t"elsinore.example")
              (shown != t"", shown == serial(certified).or(t"none"))
            finally server.cancel()
      . assert(_ == (true, true))

      test(m"Before a certificate arrives, a name is not served"):
        kept: (authority, time, events, start) =>
          authority.fail(t"/new-account", Http.Forbidden, t"unauthorized")
          val certified = start(Acme.Store.memory())
          val before = certified.identities.fallback.present || serial(certified).present
          (before, eventually(serial(certified).present))
      . assert(_ == (false, true))

      test(m"What the store holds is published at once, and nothing is asked of the authority"):
        kept: (authority, time, events, start) =>
          val store = Acme.Store.memory()
          val first = start(store)
          eventually(serial(first).present)
          val held = serial(first)
          first.cancel()
          val calls = List.size(authority.history)
          val second = start(store)
          val published = serial(second)
          settle()
          (published == held, published.present, List.size(authority.history) == calls)
      . assert(_ == (true, true, true))

      test(m"A stored account is used again for a certificate which is missing"):
        kept: (authority, time, events, start) =>
          val store = Acme.Store.memory()
          val first = start(store)
          eventually(serial(first).present)
          first.cancel()
          val fresh = Acme.Store.memory()
          unsafely(fresh.enrol(authority.url.show, store.enrolment(authority.url.show).sure))
          val second = start(fresh)
          eventually(serial(second).present)
          (authority.members.size, orders(authority), serial(second) != serial(first))
      . assert(_ == (1, 2, true))

      test(m"A stored certificate whose key cannot be read is obtained again"):
        kept: (authority, time, events, start) =>
          val store = Acme.Store.memory()
          val first = start(store)
          eventually(serial(first).present)
          val held = serial(first)
          first.cancel()
          val holding = store.holding(List(t"elsinore.example")).sure
          val spoiled = Acme.Store.Holding(Pem(Pem.Label.PrivateKey, t"not a key".in[Data]), holding.chain)
          unsafely(store.hold(List(t"elsinore.example"), spoiled))
          val second = start(store)
          val arrived = eventually(serial(second).present)
          (arrived, serial(second) != held)
      . assert(_ == (true, true))

      test(m"A certificate is not renewed before two-thirds of its life"):
        kept: (authority, time, events, start) =>
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val held = serial(certified)
          time.addAndGet(59*day)
          settle()
          (orders(authority), serial(certified) == held)
      . assert(_ == (1, true))

      test(m"A certificate is renewed once two-thirds of its life has passed"):
        kept: (authority, time, events, start) =>
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val held = serial(certified)
          time.addAndGet(61*day)
          val renewed = eventually(serial(certified).present && serial(certified) != held)
          settle()
          (renewed, orders(authority), authority.members.size)
      . assert(_ == (true, 2, 1))

      test(m"A renewal is logged as one, and given to the store"):
        kept: (authority, time, events, start) =>
          val store = Acme.Store.memory()
          val certified = start(store)
          eventually(serial(certified).present)
          val held = serial(certified)
          time.addAndGet(61*day)
          eventually(serial(certified) != held)
          val logged = eventually(has(events) { case Acme.Event.Renewed(_) => true; case _ => false })
          val stored = store.holding(List(t"elsinore.example")).sure.chain.sole
          (logged, issued(events), stored.serial.let(Universal.toString(_).tt) == serial(certified))
      . assert(_ == (true, 2, true))

      test(m"A short-lived certificate is renewed by its own life, not by ninety days"):
        kept: (authority, time, events, start) =>
          authority.lifetime.set(6*day)
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val held = serial(certified)
          time.addAndGet(3*day)
          settle()
          val early = orders(authority)
          time.addAndGet(2*day)
          (early, eventually(serial(certified) != held))
      . assert(_ == (1, true))

      test(m"A certificate is renewed in the window its authority suggests"):
        kept: (authority, time, events, start) =>
          authority.suggesting.set(true)
          authority.windowStart.set(time.get() + 10*day)
          authority.windowFinish.set(time.get() + 11*day)
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val held = serial(certified)
          time.addAndGet(9*day)
          settle()
          val early = orders(authority)
          authority.windowStart.set(time.get() + 100*day)
          authority.windowFinish.set(time.get() + 101*day)
          time.addAndGet(3*day)
          (early, eventually(serial(certified) != held), authority.enquiries.size >= 1)
      . assert(_ == (1, true, true))

      test(m"A failed renewal keeps the certificate there was, and is tried again"):
        kept: (authority, time, events, start) =>
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val held = serial(certified)
          authority.fail(t"/new-order", Http.Forbidden, t"unauthorized")
          authority.fail(t"/new-order", Http.InternalServerError, t"serverInternal")
          time.addAndGet(61*day)
          val failed = eventually(has(events) { case Acme.Event.Failed(_, _) => true; case _ => false })
          val kept = serial(certified) == held
          val renewed = eventually(serial(certified) != held)
          var failures = 0
          events.forEach { case Acme.Event.Failed(_, _) => failures += 1; case _ => () }
          (failed, kept, renewed, failures)
      . assert(_ == (true, true, true, 2))

      test(m"A failure says for which names, and why"):
        kept: (authority, time, events, start) =>
          authority.fail(t"/new-account", Http.Forbidden, t"unauthorized")
          start(Acme.Store.memory())
          eventually(has(events) { case Acme.Event.Failed(_, _) => true; case _ => false })
          var found: Optional[(List[Text], Text)] = Unset

          events.forEach:
            case Acme.Event.Failed(names, error) => found = (names, error.message.show)
            case _                               => ()

          found.let { (names, message) => (names, message.contains(t"the test asked for unauthorized")) }
      . assert(_ == (List(t"elsinore.example"), true))

      test(m"A rate limit is waited out for as long as the authority asks"):
        kept: (authority, time, events, start) =>
          authority.fail(t"/new-order", Http.TooManyRequests, t"rateLimited", 1L)
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val attempts = authority.history.filter(_.path == t"/new-order").map(_.at)
          (List.size(attempts), attempts.last.sure - attempts.sole >= 1000L)
      . assert(_ == (2, true))

      test(m"Once cancelled, nothing more is renewed, and what was published stays"):
        kept: (authority, time, events, start) =>
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val held = serial(certified)
          certified.cancel()
          time.addAndGet(80*day)
          settle()
          (orders(authority), serial(certified) == held)
      . assert(_ == (1, true))

      test(m"A request which is not the authority's goes to the server's own response"):
        kept: (authority, time, events, start) =>
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)

          def get(path: Text): Text =
            val socket = java.net.Socket("localhost", authority.responder.get())

            try
              val request = t"GET $path HTTP/1.1\r\nHost: elsinore.example\r\nConnection: close\r\n\r\n"
              socket.getOutputStream.nn.write(request.s.getBytes("US-ASCII").nn)
              socket.getOutputStream.nn.flush()
              String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
            finally socket.close()

          List(get(t"/"), get(t"/.well-known/acme-challenge/falstaff")).map: response =>
            response.starts(t"HTTP/1.1 404") && response.ends(t"elsewhere")
      . assert(_ == List(true, true))

      test(m"No challenge is left answerable once it has been answered"):
        kept: (authority, time, events, start) =>
          val certified = start(Acme.Store.memory())
          eventually(serial(certified).present)
          val token = authority.proofs.values.nn.iterator.nn.next().nn.token
          certified.response(t"/.well-known/acme-challenge/$token")
      . assert(_ == Unset)

    suite(m"A store of files"):
      import java.nio.file as jnf

      given (Text is Abstractable across Paths to Text) = identity(_)

      // A directory which is deleted, with what is in it, when `scope` is done.
      def within[result](scope: jnf.Path => result): result =
        import galilei.Local.pathOnLocal, systems.javaBaseSystem
        import temporaryDirectories.systemTemporaryDirectory
        import filesystemBackends.javaBaseFilesystem

        temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
          scope(jnf.Path.of(scratch.stem.encode.s).nn)

      def stored[result](scope: (jnf.Path, Acme.Store) => result): result =
        within: scratch =>
          val root = scratch.resolve("store").nn
          scope(root, Acme.Store.directory(Universal.toString(root).tt))

      def sample(): (Acme.Store.Enrolment, Acme.Store.Holding) =
        import chronometries.unixChronometry
        val key = PrivateKey.generate[Ecdsa[256]]()
        val period = Instant(1_800_000_000_000L) ~ Instant(1_900_000_000_000L)
        val subject = Distinguished(commonName = t"elsinore.example")
        val leaf = Certificate.selfSigned(subject, key, period, BigInt(5), alternatives = List(t"elsinore.example"))
        val url = t"https://globe.example/account/1"
        (Acme.Store.Enrolment(url, key.pem(Divulgence)), Acme.Store.Holding(key.pem(Divulgence), List(leaf, leaf)))

      val authority = t"https://globe.example/directory"
      val names = List(t"elsinore.example", t"dunsinane.example")

      test(m"An empty directory holds nothing"):
        stored: (root, store) =>
          (store.enrolment(authority), store.holding(names))
      . assert(_ == (Unset, Unset))

      test(m"An account is read back as it was written"):
        stored: (root, store) =>
          val (enrolment, _) = sample()
          unsafely(store.enrol(authority, enrolment))
          val found = Acme.Store.directory(Universal.toString(root).tt).enrolment(authority).sure
          (found.url, found.key.label, Der(found.key.data) == Der(enrolment.key.data))
      . assert(_ == (t"https://globe.example/account/1", Pem.Label.PrivateKey, true))

      test(m"A certificate and its key are read back as they were written"):
        stored: (root, store) =>
          val (_, holding) = sample()
          unsafely(store.hold(names, holding))
          val found = Acme.Store.directory(Universal.toString(root).tt).holding(names).sure

          ( List.size(found.chain),
            found.chain.sole.in[Der] == holding.chain.sole.in[Der],
            Der(found.key.data) == Der(holding.key.data) )
      . assert(_ == (2, true, true))

      test(m"A certificate is held for exactly the names it is for"):
        stored: (root, store) =>
          unsafely(store.hold(names, sample()(1)))
          (store.holding(List(t"elsinore.example")), store.holding(names.reverse))
      . assert(_ == (Unset, Unset))

      test(m"An account is held for the authority it is with"):
        stored: (root, store) =>
          unsafely(store.enrol(authority, sample()(0)))
          store.enrolment(t"https://rose.example/directory")
      . assert(_ == Unset)

      test(m"What is written again takes the place of what was there"):
        stored: (root, store) =>
          val first = sample()(1)
          val second = sample()(1)
          unsafely(store.hold(names, first))
          unsafely(store.hold(names, second))
          Der(store.holding(names).sure.key.data) == Der(second.key.data)
      . assert(identity)

      test(m"Every file is readable by its owner alone"):
        stored: (root, store) =>
          val (enrolment, holding) = sample()
          unsafely(store.enrol(authority, enrolment))
          unsafely(store.hold(names, holding))
          var modes: List[Text] = Nil
          val entries = jnf.Files.list(root).nn

          try entries.forEach: entry =>
            val permissions = jnf.Files.getPosixFilePermissions(entry).nn
            modes = jnf.attribute.PosixFilePermissions.toString(permissions).nn.tt :: modes
          finally entries.close()

          (List.size(modes), modes.distinct)
      . assert(_ == (4, List(t"rw-------")))

      test(m"No partial file is left behind"):
        stored: (root, store) =>
          unsafely(store.hold(names, sample()(1)))
          var partial = false
          val entries = jnf.Files.list(root).nn
          try
            entries.forEach: entry =>
              if Universal.toString(entry).endsWith(".partial") then partial = true
          finally entries.close()
          partial
      . assert(!_)

      test(m"A file which is not what it should be is as good as missing"):
        stored: (root, store) =>
          unsafely(store.hold(names, sample()(1)))
          val entries = jnf.Files.list(root).nn

          try entries.forEach { entry => jnf.Files.writeString(entry, "the rest is silence") }
          finally entries.close()

          store.holding(names)
      . assert(_ == Unset)

      test(m"A directory which is not there is made"):
        within: root =>
          val nested = root.resolve("deep").nn.resolve("nested").nn
          val store = Acme.Store.directory(Universal.toString(nested).tt)
          unsafely(store.enrol(authority, sample()(0)))
          (store.enrolment(authority).present, jnf.Files.isDirectory(nested))
      . assert(_ == (true, true))

      test(m"A store which cannot be written to is an error"):
        within: root =>
          val file = root.resolve("occupied").nn
          jnf.Files.writeString(file, "a file where a directory should be")
          reason(Acme.Store.directory(Universal.toString(file).tt).enrol(authority, sample()(0)))
      . assert:
          case Acme.Error.Reason.Storage(_) => true
          case _                            => false

      test(m"Certificates kept in files are published again after a restart"):
        within: root =>
          kept: (authority, time, events, start) =>
            val first = start(Acme.Store.directory(Universal.toString(root).tt))
            eventually(serial(first).present)
            val held = serial(first)
            first.cancel()
            val calls = List.size(authority.history)
            val second = start(Acme.Store.directory(Universal.toString(root).tt))
            (serial(second) == held, held.present, List.size(authority.history) == calls)
      . assert(_ == (true, true, true))

    suite(m"Messages"):
      test(m"An error says why the certificate could not be obtained"):
        Acme.Error(Acme.Error.Reason.RateLimited(30L, t"too many certificates")).message.show
      . assert: message =>
          message.contains(t"rate limit") && message.contains(t"30") && message.contains(t"too many")

      test(m"An event says what happened, and to which names"):
        val event: Acme.Event = Acme.Event.Issued(List(t"elsinore.example", t"dunsinane.example"))
        event.communicate.show
      . assert(_ == t"was issued a certificate for elsinore.example, dunsinane.example")
