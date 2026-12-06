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
import java.util.concurrent.atomic as juca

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
import chronometries.unixChronometry

// A small ACME certificate authority (RFC 8555), in process and offline, for the client to be
// tested against: a directory, single-use nonces, accounts, orders, authorizations, `http-01`
// and `dns-01` validation, finalization and download. It checks what a real authority checks
// (the nonce, the URL, the signature, which of `jwk` and `kid` a request carries, the signing
// request's proof and names and key), and its failures are injected by the test.
object Notary:
  // One request as the authority received it.
  case class Call(path: Text, header: Jose.Header, payload: Text, at: Long)

  // A problem to answer the next request to a path with, in place of serving it.
  case class Fault(path: Text, status: Http.Status, kind: Text, detail: Text, retry: Optional[Long])

  // What the authority answers with, before it is a response.
  case class Answer(status: Http.Status, headers: List[Http.Header], body: Text)

  class Member(val id: Int, val jwk: Jwk, val thumbprint: Text, val contacts: List[Text])

  class Proof
    ( val id: Int, val member: Int, val name: Text, val wildcard: Boolean, val token: Text ):
    val state: juca.AtomicReference[Text] = juca.AtomicReference(t"pending")
    val waits: juca.AtomicInteger = juca.AtomicInteger(0)
    val failure: juca.AtomicReference[Text] = juca.AtomicReference(t"")
    def status: Text = state.get().nn
    def polls: Int = waits.get()
    def fault: Optional[Text] = if failure.get().nn == t"" then Unset else failure.get().nn

  class Ask(val id: Int, val member: Int, val names: List[Text], val proofs: List[Int]):
    val state: juca.AtomicReference[Text] = juca.AtomicReference(t"pending")
    val waits: juca.AtomicInteger = juca.AtomicInteger(0)
    val issue: juca.AtomicInteger = juca.AtomicInteger(-1)
    val profile: juca.AtomicReference[Text] = juca.AtomicReference(t"")
    def status: Text = state.get().nn
    def polls: Int = waits.get()
    def certificate: Optional[Int] = if issue.get() < 0 then Unset else issue.get()

  // Runs `scope` against an authority listening on a port of its own.
  def run[result](scope: Notary => result)(using Monitor, Probate, Clock): result =
    val authority = Notary()

    val server = SocketServer(0).handle:
      val answer = authority.route(request.method, request.location, request.body().memoize.utf8)
      Http.Response.Protoresponse(answer.status, answer.headers)(answer.body)

    authority.listening.set(server.port)
    try scope(authority) finally server.cancel()

class Notary()(using Clock):
  import Notary.*
  import Acme.Wire

  private val mutex: Mutex = Mutex()

  // What the tests turn.
  val calls: juc.ConcurrentLinkedQueue[Call] = juc.ConcurrentLinkedQueue()
  val faults: juc.ConcurrentLinkedQueue[Fault] = juc.ConcurrentLinkedQueue()
  val refusals: juca.AtomicInteger = juca.AtomicInteger(0)      // nonces to refuse, valid or not
  val reused: juca.AtomicInteger = juca.AtomicInteger(0)        // nonces seen which were not live
  val issued: juca.AtomicInteger = juca.AtomicInteger(0)        // nonces asked for by `HEAD`
  val fetches: juca.AtomicInteger = juca.AtomicInteger(0)       // times the directory was read
  val validationPolls: juca.AtomicInteger = juca.AtomicInteger(0)
  val issuancePolls: juca.AtomicInteger = juca.AtomicInteger(0)
  val retryAfter: juca.AtomicInteger = juca.AtomicInteger(-1)
  val remember: juca.AtomicBoolean = juca.AtomicBoolean(false)
  val terms: juca.AtomicBoolean = juca.AtomicBoolean(true)
  val lifetime: juca.AtomicLong = juca.AtomicLong(90L*24*3600*1000)
  val responder: juca.AtomicInteger = juca.AtomicInteger(0)
  val records: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()
  val forbidden: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()
  val garbled: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()
  val bindings: juc.ConcurrentHashMap[Text, SymmetricKey[HmacCipher[Sha2[256]]]] = juc.ConcurrentHashMap()
  val binding: juca.AtomicBoolean = juca.AtomicBoolean(false)

  // Renewal information (RFC 9773): whether it is offered, the window suggested, in
  // milliseconds, and what has been asked after.
  val suggesting: juca.AtomicBoolean = juca.AtomicBoolean(false)
  val windowStart: juca.AtomicLong = juca.AtomicLong(0L)
  val windowFinish: juca.AtomicLong = juca.AtomicLong(0L)
  val enquiries: juc.ConcurrentLinkedQueue[Text] = juc.ConcurrentLinkedQueue()

  private val nonces: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()
  private val counter: juca.AtomicInteger = juca.AtomicInteger(0)
  val members: juc.ConcurrentHashMap[Int, Member] = juc.ConcurrentHashMap()
  val proofs: juc.ConcurrentHashMap[Int, Proof] = juc.ConcurrentHashMap()
  val asks: juc.ConcurrentHashMap[Int, Ask] = juc.ConcurrentHashMap()
  val certificates: juc.ConcurrentHashMap[Int, Text] = juc.ConcurrentHashMap()

  val rootName: Distinguished = Distinguished(commonName = t"Globe Test Authority")
  val rootKey = PrivateKey.generate[Ecdsa[256]]()

  val root: Certificate =
    val period = Instant(clock().long - 3600_000L) ~ Instant(clock().long + 3650L*24*3600*1000)
    Certificate.selfSigned(rootName, rootKey, period, BigInt(1), authority = true)

  // Every request so far, the earliest first.
  def history: List[Call] =
    var found: List[Call] = Nil
    val iterator = calls.iterator.nn
    while iterator.hasNext do found = iterator.next().nn :: found
    found.reverse

  // Answers the next request to a path beginning `path` with a problem.
  def fail(path: Text, status: Http.Status, kind: Text, retry: Optional[Long] = Unset): Unit =
    faults.add(Fault(path, status, kind, t"the test asked for $kind", retry))

  val listening: juca.AtomicInteger = juca.AtomicInteger(0)
  def port: Int = listening.get()
  def base: Text = t"http://localhost:$port"
  def url: HttpUrl = t"$base/directory".as[HttpUrl]

  private def clock()(using clock: Clock): Instant over Unix = clock()
  private def next(): Int = counter.incrementAndGet()

  private def nonce(): Text =
    val value = t"nonce-${next()}-${Universal.toString(java.util.UUID.randomUUID()).tt}"
    nonces.put(value, value)
    value

  private def reply
    ( status: Http.Status, body: Text, extra: List[Http.Header] = Nil, kind: Text = t"application/json" )
  :   Answer =

    val headers =
      Http.Header(t"replay-nonce", nonce()) :: Http.Header(t"content-type", kind) :: extra

    Answer(status, headers, body)

  private def problem
    ( status: Http.Status, kind: Text, detail: Text, retry: Optional[Long] = Unset )
  :   Answer =

    val document = Wire.Problem(t"urn:ietf:params:acme:error:$kind", detail).in[Json].show
    val extra = retry.lay(Nil) { seconds => List(Http.Header(t"retry-after", seconds.show)) }
    reply(status, document, extra, t"application/problem+json")

  private def waiting: List[Http.Header] =
    if retryAfter.get() < 0 then Nil else List(Http.Header(t"retry-after", retryAfter.get().show))

  def route(method: Http.Method, path: Text, body: Text): Answer =
    try
      if path == t"/directory" then
        fetches.incrementAndGet()

        val meta =
          Acme.Meta
            ( termsOfService = if terms.get() then t"$base/terms" else Unset,
              externalAccountRequired = if binding.get() then true else Unset )

        val directory =
          Acme.Directory
            ( t"$base/nonce", t"$base/new-account", t"$base/new-order",
              renewalInfo = if suggesting.get() then t"$base/renewal" else Unset, meta = meta )

        Answer
          ( Http.Ok,
            List(Http.Header(t"content-type", t"application/json")),
            garbled.getOrDefault(path, directory.in[Json].show).nn )

      else if path.starts(t"/renewal/") then
        enquiries.add(path.skip(9))
        val start = Universal.toString(java.time.Instant.ofEpochMilli(windowStart.get())).tt
        val finish = Universal.toString(java.time.Instant.ofEpochMilli(windowFinish.get())).tt
        val window = Wire.Renewal(Wire.Span(start, finish)).in[Json].show

        Answer
          ( Http.Ok,
            List(Http.Header(t"content-type", t"application/json")),
            garbled.getOrDefault(t"/renewal", window).nn )

      else if path == t"/nonce" then
        issued.incrementAndGet()
        reply(Http.Ok, t"")
      else if method != Http.Post then problem(Http.MethodNotAllowed, t"malformed", t"not a POST")
      else mutex(post(path, body))
    catch case error: Throwable =>
      problem(Http.InternalServerError, t"serverInternal", Universal.toString(error).tt)

  // The public key a JWK holds verifies the signature, whichever of the three kinds it is.
  private def verified(jws: Jws, jwk: Jwk): Optional[Data] = jwk.keyType match
    case t"EC"  => safely(jws.verify(jwk.publicKey[Ecdsa[256]]))
    case t"OKP" => safely(jws.verify(jwk.publicKey[Ed25519]))
    case t"RSA" => safely(jws.verify(jwk.publicKey[Rsa[2048]]))
    case _      => Unset

  private def decode(text: Text): Data =
    import alphabets.base64Url
    text.deserialize[Base64]

  private def id(path: Text, prefix: Text): Int = path.skip(prefix.length).s.takeWhile(_.isDigit).toInt

  private def post(path: Text, body: Text): Answer =
    val jws = Jws.read(body.read[Json]).head.or(throw IllegalStateException("no JWS"))
    val header = jws.header
    val live = header.nonce.lay(false) { nonce => nonces.remove(nonce) != null }
    val payload = safely(decode(jws.content).utf8).or(t"")
    calls.add(Call(path, header, payload, java.lang.System.currentTimeMillis))
    if !live then reused.incrementAndGet()

    val fault = Optional(faults.peek()).let { fault => if path.starts(fault.path) then fault else Unset }

    if !live || refusals.getAndUpdate { count => if count > 0 then count - 1 else 0 } > 0
    then problem(Http.BadRequest, t"badNonce", t"the nonce was not one of this authority's")
    else if header.url != t"$base$path"
    then problem(Http.BadRequest, t"unauthorized", t"the request was signed for another URL")
    else if fault.present then
      val found = faults.poll().nn
      problem(found.status, found.kind, found.detail, found.retry)
    else if header.key.present == header.keyId.present
    then problem(Http.BadRequest, t"malformed", t"exactly one of jwk and kid is required")
    else if path == t"/new-account" then
      header.key.lay(problem(Http.BadRequest, t"malformed", t"a new account needs its jwk")): jwk =>
        verified(jws, jwk).lay(problem(Http.BadRequest, t"unauthorized", t"bad signature")): data =>
          enrol(jwk, data.utf8)
    else
      val member: Optional[Member] = header.keyId.let: kid =>
        if !kid.starts(t"$base/account/") then Unset
        else Optional(members.get(id(kid, t"$base/account/")))

      member.lay(problem(Http.BadRequest, t"accountDoesNotExist", t"no such account")): member =>
        verified(jws, member.jwk).lay(problem(Http.BadRequest, t"unauthorized", t"bad signature")):
          data => serve(member, path, data.utf8)

  private def enrol(jwk: Jwk, payload: Text): Answer =
    val request = payload.read[Json].as[Wire.Registration]
    val thumbprint = jwk.thumbprint[Sha2[256]]
    var existing: Optional[Member] = Unset

    members.values.nn.forEach: member =>
      if member.nn.thumbprint == thumbprint then existing = member.nn


    existing.lay
      ( if request.onlyReturnExisting.or(false)
        then problem(Http.BadRequest, t"accountDoesNotExist", t"no account has this key")
        else if terms.get() && !request.termsOfServiceAgreed.or(false)
        then problem(Http.Forbidden, t"userActionRequired", t"the terms of service must be agreed to")
        else if binding.get() && !bound(jwk, request.externalAccountBinding)
        then problem(Http.Forbidden, t"externalAccountRequired", t"an external account is required")
        else
          val member = Member(next(), jwk, thumbprint, request.contact.or(Nil))
          members.put(member.id, member)
          val location = Http.Header(t"location", t"$base/account/${member.id}")
          reply(Http.Created, t"""{"status":"valid"}""", List(location)) ):
      member =>
        val location = Http.Header(t"location", t"$base/account/${member.id}")
        reply(Http.Ok, t"""{"status":"valid"}""", List(location))

  // An external account binding is a JWS over the account's JWK, under a MAC by a key this
  // authority issued, naming that key and the URL of `newAccount`, and carrying no nonce.
  private def bound(jwk: Jwk, document: Optional[Json]): Boolean = document.lay(false): document =>
    safely:
      val jws = Jws.read(document).head.or(throw IllegalStateException("no JWS"))
      val header = jws.header
      val key = Optional(bindings.get(header.keyId.or(t""))).or(throw IllegalStateException("no key"))
      val inner = jws.verify(key).utf8.read[Json].as[Jwk]

      header.url == t"$base/new-account" && header.nonce.absent
      && inner.thumbprint[Sha2[256]] == jwk.thumbprint[Sha2[256]]
    . or(false)

  private def order(ask: Ask): Text =
    Wire.Order
      ( status         = ask.status,
        identifiers    = ask.names.map(Wire.Identifier(t"dns", _)),
        authorizations = ask.proofs.map { proof => t"$base/authz/$proof" },
        conclusion     = t"$base/finalize/${ask.id}",
        certificate    = ask.certificate.let { id => t"$base/certificate/$id" } )
    . in[Json].show

  private def authorization(proof: Proof): Text =
    def challenge(kind: Text): Wire.Challenge =
      Wire.Challenge
        ( kind   = kind,
          url    = t"$base/challenge/${proof.id}/$kind",
          status = if proof.status == t"valid" then t"valid" else if proof.fault.present then t"invalid" else t"pending",
          token  = proof.token,
          error  = proof.fault.let(Wire.Problem(t"urn:ietf:params:acme:error:unauthorized", _)) )

    val kinds = if proof.wildcard then List(t"dns-01") else List(t"http-01", t"dns-01")

    Wire.Authorization
      ( identifier = Wire.Identifier(t"dns", proof.name),
        status     = if proof.polls > 0 then t"pending" else proof.status,
        challenges = kinds.map(challenge(_)),
        wildcard   = if proof.wildcard then true else Unset )
    . in[Json].show

  // Asks the client's responder for the token's file, as a real authority would, but at the
  // port the test serves on and with the name in `Host`, no name here resolving anywhere.
  private def fetch(name: Text, token: Text): Text =
    val socket = java.net.Socket("localhost", responder.get())

    try
      val request =
        t"GET /.well-known/acme-challenge/$token HTTP/1.1\r\nHost: $name\r\nConnection: close\r\n\r\n"

      socket.getOutputStream.nn.write(request.s.getBytes("US-ASCII").nn)
      socket.getOutputStream.nn.flush()
      String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
    finally socket.close()

  private def validate(member: Member, proof: Proof, kind: Text): Unit =
    val expected = t"${proof.token}.${member.thumbprint}"

    val shown: Boolean = kind match
      case t"http-01" =>
        val response = safely(fetch(proof.name, proof.token)).or(t"")
        response.starts(t"HTTP/1.1 200") && response.ends(expected)

      case _ =>
        import alphabets.base64Url
        val record = expected.in[Data].digest[Sha2[256]].data.serialize[Base64]
        Optional(records.get(t"_acme-challenge.${proof.name}")) == record

    if shown then proof.state.set(t"valid") else
      proof.state.set(t"invalid")
      proof.failure.set(t"the $kind response for ${proof.name} was not the key authorization")

    proof.waits.set(validationPolls.get())

  private def settle(ask: Ask): Unit =
    val all = ask.proofs.map { id => proofs.get(id).nn }

    if ask.status == t"pending" then
      if all.exists(_.status == t"invalid") then ask.state.set(t"invalid")
      else if all.all { proof => proof.status == t"valid" && proof.polls == 0 }
      then ask.state.set(t"ready")

    if ask.status == t"processing" then
      if ask.polls > 0 then ask.waits.decrementAndGet() else ask.state.set(t"valid")

  private def issue(member: Member, ask: Ask, payload: Text): Answer =
    import alphabets.base64Url
    val request = Der(payload.read[Json].as[Wire.Finalization].csr.deserialize[Base64]).as[Certificate.Request]
    val wanted = request.alternatives.map(_.lower)
    val asked = ask.names.map(_.lower)
    val matching = wanted.all(asked.has(_)) && asked.all(wanted.has(_))
    val key = request.publicKey.or(Data())
    val held: Optional[Data] = member.jwk.keyType match
      case t"EC"  => member.jwk.publicKey[Ecdsa[256]].bytes
      case t"OKP" => member.jwk.publicKey[Ed25519].bytes
      case t"RSA" => member.jwk.publicKey[Rsa[2048]].bytes
      case _      => Unset

    val same = held.let(Der(_)) == Der(key)

    if ask.status != t"ready" then problem(Http.Forbidden, t"orderNotReady", t"the order is ${ask.status}")
    else if !request.proven then problem(Http.BadRequest, t"badCSR", t"the request does not prove its key")
    else if !matching
    then problem(Http.BadRequest, t"badCSR", t"the request is not for the order's names")
    else if same then problem(Http.BadRequest, t"badCSR", t"the request is for the account's key")
    else
      val start = clock().long
      val period = Instant(start - 1000L) ~ Instant(start + lifetime.get())
      val serial = next()

      val leaf =
        Certificate.issued
          ( Distinguished(commonName = ask.names.head.or(t"")), PublicKey[Ecdsa[256]](key), rootName,
            rootKey, period, BigInt(serial + 100), alternatives = ask.names )

      certificates.put(serial, t"${leaf.pem.serialize}\n${root.pem.serialize}\n")
      ask.issue.set(serial)
      ask.state.set(t"processing")
      ask.waits.set(issuancePolls.get())
      settle(ask)
      reply(Http.Ok, order(ask), waiting)

  private def serve(member: Member, path: Text, payload: Text): Answer =
    def missing: Answer = problem(Http.NotFound, t"malformed", t"there is nothing at $path")

    def owned[entity](entity: entity | Null, owner: entity => Int)(action: entity => Answer)
    :   Answer =

      Optional(entity).lay(missing): entity =>
        if owner(entity) != member.id
        then problem(Http.Forbidden, t"unauthorized", t"it belongs to another account")
        else action(entity)

    if garbled.containsKey(path) then reply(Http.Ok, garbled.get(path).nn)
    else if path == t"/new-order" then
      val request = payload.read[Json].as[Wire.Request]
      val names = request.identifiers.map(_.value)

      val refused = names.seek(forbidden.containsKey(_))

      if refused.present
      then problem(Http.BadRequest, t"rejectedIdentifier", forbidden.get(refused.or(t"")).nn)
      else
        val made = names.map: name =>
          val wildcard = name.starts(t"*.")
          val plain = if wildcard then name.skip(2) else name
          var known: Optional[Proof] = Unset

          if remember.get() then proofs.values.nn.forEach: proof0 =>
            val proof = proof0.nn

            if proof.member == member.id && proof.name == plain && proof.wildcard == wildcard
               && proof.status == t"valid"
            then known = proof

          known.or:
            val proof = Proof(next(), member.id, plain, wildcard, t"token-${next()}")
            proofs.put(proof.id, proof)
            proof

        val ask = Ask(next(), member.id, names, made.map(_.id))
        ask.profile.set(request.profile.or(t""))
        asks.put(ask.id, ask)
        settle(ask)
        reply(Http.Created, order(ask), List(Http.Header(t"location", t"$base/order/${ask.id}")))

    else if path.starts(t"/order/") then owned(asks.get(id(path, t"/order/")), _.member): ask =>
      if payload != t"" then problem(Http.BadRequest, t"malformed", t"a read has an empty payload") else
        settle(ask)
        reply(Http.Ok, order(ask), if ask.status == t"valid" then Nil else waiting)

    else if path.starts(t"/authz/") then owned(proofs.get(id(path, t"/authz/")), _.member): proof =>
      if payload != t"" then problem(Http.BadRequest, t"malformed", t"a read has an empty payload") else
        val document = authorization(proof)
        if proof.polls > 0 then proof.waits.decrementAndGet()
        reply(Http.Ok, document, if proof.status == t"pending" || proof.polls > 0 then waiting else Nil)

    else if path.starts(t"/challenge/") then owned(proofs.get(id(path, t"/challenge/")), _.member):
      proof =>
        if payload != t"{}" then problem(Http.BadRequest, t"malformed", t"an answer is an empty object") else
          if proof.status == t"pending" then validate(member, proof, path.cut(t"/").last)
          reply(Http.Ok, t"""{"status":"processing"}""")

    else if path.starts(t"/finalize/") then owned(asks.get(id(path, t"/finalize/")), _.member): ask =>
      settle(ask)
      issue(member, ask, payload)

    else if path.starts(t"/certificate/") then
      Optional(certificates.get(id(path, t"/certificate/"))).lay(missing): chain =>
        reply(Http.Ok, chain, Nil, t"application/pem-certificate-chain")

    else missing
