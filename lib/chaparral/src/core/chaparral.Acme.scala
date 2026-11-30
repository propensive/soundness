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

import adversaria.*
import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import enigmatic.*
import fulminate.*
import gastronomy.*
import gossamer.*
import hieroglyph.*
import jacinta.*
import monotonous.*
import prepositional.*
import rudiments.*
import sigillate.*
import spectacular.*
import telekinesis.*
import turbulence.*
import urticose.*
import vacuous.*
import zephyrine.*

import charsets.utf8Charset
import codepages.utf8Codepage
import formatting.compactJsonFormatting
import sigillate.flattenedJwsPostable
import textSanitizers.skipSanitizer

// The Automatic Certificate Management Environment (ACME, RFC 8555): the protocol by which a
// certificate authority issues a certificate for a name to whoever proves they control it,
// with nobody in between. An `Acme` is one authority, known by the URL of its directory, and
// no authority is special: Let's Encrypt is an `Acme` like any other.
//
// The protocol is a few values, each made from the last:
//
//     val account = Acme(url"https://authority.example/directory").register(key, Acme.Consent)
//     val order = account.order(List(host"elsinore.example"))
//
//     account.authorizations(order).each: authorization =>
//       val challenge = authorization.challenge[Acme.Http01]
//       // serve `challenge.response` at `challenge.path`, then:
//       account.accept(challenge)
//       account.await(authorization)
//
//     val chain: List[Certificate] = account.conclude(order, PrivateKey.generate[Ecdsa[256]]())
//
// Everything an authority is asked is a `POST` of a JWS signed by the account's key, carrying
// a nonce the authority issued and the URL it is sent to; every URL comes from the directory
// or from an earlier response, and none is ever constructed.
object Acme:
  def apply(directory: HttpUrl, polling: Polling = Polling()): Acme = new Acme(directory, polling)

  // The token that agrees to an authority's terms of service: `authority.register(key,
  // Acme.Consent)`. It is passed explicitly, as `Divulgence` is, so that the agreement is
  // visible at the place it is made; the terms themselves are at `authority.terms`.
  object Consent

  // How long to wait between asking an authority whether it has finished (when it does not say
  // itself, with `Retry-After`), in milliseconds, and how many times to ask before giving up.
  case class Polling(interval: Long = 1000L, attempts: Int = 120)

  // What binds a new account to one its holder already has with the authority (RFC 8555
  // §7.3.4): `authority.bind(key, identifier, secret)` makes it, for `register` to send.
  case class Binding private[chaparral] (document: Json)

  object Error:
    given communicable: Reason is Communicable =
      case Reason.RateLimited(seconds, detail) =>
        seconds.lay(m"the authority's rate limit was met: $detail"): seconds =>
          m"the authority's rate limit was met, until $seconds seconds from now: $detail"

      case Reason.Unauthorized(detail)       => m"the authority refused the request: $detail"
      case Reason.RejectedIdentifier(detail) => m"the authority will not issue for a name: $detail"
      case Reason.BadCsr(detail)             => m"the signing request was not accepted: $detail"
      case Reason.OrderNotReady(detail)      => m"the order could not be finalized yet: $detail"
      case Reason.UserActionRequired(detail) => m"the authority needs its user to act: $detail"

      case Reason.ExternalAccountRequired =>
        m"the authority requires a new account to be bound to an existing one"

      case Reason.AccountDoesNotExist        => m"the authority has no account for the key"
      case Reason.Problem(kind, detail)      => m"the authority reported $kind: $detail"
      case Reason.Invalid(name, detail)      => m"control of $name was not shown: $detail"
      case Reason.Unsupported(challenge)     => m"the authority offers no $challenge challenge"
      case Reason.Connection(detail)         => m"the authority could not be reached: $detail"
      case Reason.Malformed(detail)          => m"the authority's response was malformed: $detail"
      case Reason.Timeout(what)              => m"the authority did not finish $what in time"
      case Reason.Key(detail)                => m"the key could not be used: $detail"

    // The authority's own refusals are the types of its problem documents (RFC 8555 §6.7,
    // `urn:ietf:params:acme:error:…`); the rest are failures to reach it or to understand it.
    enum Reason(val number: Int) extends Clarification:
      case RateLimited(seconds: Optional[Long], detail: Text) extends Reason(1)
      case Unauthorized(detail: Text)                         extends Reason(2)
      case RejectedIdentifier(detail: Text)                   extends Reason(3)
      case BadCsr(detail: Text)                               extends Reason(4)
      case OrderNotReady(detail: Text)                        extends Reason(5)
      case UserActionRequired(detail: Text)                   extends Reason(6)
      case ExternalAccountRequired                            extends Reason(7)
      case AccountDoesNotExist                                extends Reason(8)
      case Problem(kind: Text, detail: Text)                  extends Reason(9)
      case Invalid(name: Text, detail: Text)                  extends Reason(10)
      case Unsupported(challenge: Text)                       extends Reason(11)
      case Connection(detail: Text)                           extends Reason(12)
      case Malformed(detail: Text)                            extends Reason(13)
      case Timeout(what: Text)                                extends Reason(14)
      case Key(detail: Text)                                  extends Reason(15)

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(149, 1, reason.number)
    ( m"the certificate could not be obtained because $reason" )

  object Event:
    given communicable: Event is Communicable =
      case Registered(account, existing) =>
        if existing then m"found the account $account" else m"registered the account $account"

      case Failed(names, error) =>
        m"could not obtain a certificate for ${names.join(t", ")}: ${error.message}"

      case Ordered(names)          => m"ordered a certificate for ${names.join(t", ")}"
      case Validated(name)         => m"showed control of $name"
      case Issued(names)           => m"was issued a certificate for ${names.join(t", ")}"
      case Renewed(names)          => m"renewed the certificate for ${names.join(t", ")}"

  enum Event:
    case Registered(account: Text, existing: Boolean) extends Event, Log.Network, Log.Security
    case Ordered(names: List[Text]) extends Event, Log.Network, Log.Security
    case Validated(name: Text) extends Event, Log.Network, Log.Security
    case Issued(names: List[Text]) extends Event, Log.Network, Log.Security
    case Renewed(names: List[Text]) extends Event, Log.Network, Log.Security
    case Failed(names: List[Text], error: fulminate.Error) extends Event, Log.Network, Log.Security

  // What an authority says of itself in its directory (RFC 8555 §7.1.1).
  case class Meta
    ( termsOfService:          Optional[Text]    = Unset,
      website:                 Optional[Text]    = Unset,
      externalAccountRequired: Optional[Boolean] = Unset )

  // An authority's directory: where each of its operations is asked for.
  case class Directory
    ( newNonce:    Text,
      newAccount:  Text,
      newOrder:    Text,
      revokeCert:  Optional[Text] = Unset,
      keyChange:   Optional[Text] = Unset,
      renewalInfo: Optional[Text] = Unset,
      meta:        Optional[Meta] = Unset )

  object Status:
    def apply(name: Text)(using Tactic[Acme.Error], Diagnostics): Status = name match
      case t"pending"     => Pending
      case t"ready"       => Ready
      case t"processing"  => Processing
      case t"valid"       => Valid
      case t"invalid"     => Invalid
      case t"deactivated" => Deactivated
      case t"expired"     => Expired
      case t"revoked"     => Revoked
      case other          => abort(Error(Error.Reason.Malformed(t"the status $other is unknown")))

  // The states of an order, an authorization and a challenge (RFC 8555 §7.1.6).
  enum Status:
    case Pending, Ready, Processing, Valid, Invalid, Deactivated, Expired, Revoked

  // The ways of showing control of a name. `authorization.challenge[Acme.Http01]` chooses one;
  // what must then be published is the challenge's, and how it is published is the caller's.
  object Method:
    given http01: Http01 is Method = () => t"http-01"
    given dns01: Dns01 is Method = () => t"dns-01"
    given tlsAlpn01: TlsAlpn01 is Method = () => t"tls-alpn-01"

  trait Method extends Typeclass:
    def name(): Text

  // A file served over HTTP, on port 80, at a path which holds the token (RFC 8555 §8.3).
  sealed trait Http01

  // A `TXT` record in the name's own zone (RFC 8555 §8.4): the only way for a wildcard.
  sealed trait Dns01

  // A certificate presented to a TLS client which asks for it by ALPN (RFC 8737).
  sealed trait TlsAlpn01

  // The members of the authority's JSON, as it sends them.
  private[chaparral] object Wire:
    case class Problem
      ( @name[Json](t"type") kind: Optional[Text] = Unset,
        detail:                    Optional[Text] = Unset,
        instance:                  Optional[Text] = Unset )

    case class Identifier(@name[Json](t"type") kind: Text, value: Text)

    case class Registration
      ( termsOfServiceAgreed:   Optional[Boolean]    = Unset,
        contact:                Optional[List[Text]] = Unset,
        onlyReturnExisting:     Optional[Boolean]    = Unset,
        externalAccountBinding: Optional[Json]       = Unset )

    case class Request(identifiers: List[Identifier], profile: Optional[Text] = Unset)

    case class Order
      ( status:         Text,
        identifiers:    List[Identifier],
        authorizations: List[Text],
        @name[Json](t"finalize") conclusion: Text,
        certificate:    Optional[Text]    = Unset,
        expires:        Optional[Text]    = Unset,
        error:          Optional[Problem] = Unset )

    case class Challenge
      ( @name[Json](t"type") kind: Text,
        url:                       Text,
        status:                    Text,
        token:                     Optional[Text]    = Unset,
        error:                     Optional[Problem] = Unset )

    case class Authorization
      ( identifier: Identifier,
        status:     Text,
        challenges: List[Challenge],
        wildcard:   Optional[Boolean] = Unset,
        expires:    Optional[Text]    = Unset )

    case class Finalization(csr: Text)

  // An authority's answer: its status, its headers, and its body as text.
  private[chaparral] case class Reply(status: Int, headers: List[Http.Header], body: Text):
    def header(name: Text): Optional[Text] = headers.seek(_.key.lower == name).let(_.value)

    // `Retry-After` as a number of seconds. Its other form, a date, is passed over.
    def retry: Optional[Long] = header(t"retry-after").let: value =>
      safely(value.trim.s.toLong).let: seconds => if seconds < 0L then 0L else seconds

    def json(using Tactic[Acme.Error], Diagnostics): Json =
      mitigate:
        case Parse.Error(_, _, _) => Error(Error.Reason.Malformed(t"the body was not JSON"))

      . protect(body.read[Json])

  // Each of the authority's documents, read from its JSON.
  private def unreadable(what: Text)(using Diagnostics): Acme.Error =
    Error(Error.Reason.Malformed(t"the body was not $what"))

  private[chaparral] def directory(json: Json)(using Tactic[Acme.Error], Diagnostics): Directory =
    mitigate:
      case Json.Error(_) => unreadable(t"a directory")

    . protect(json.as[Directory])

  private[chaparral] def order(json: Json)(using Tactic[Acme.Error], Diagnostics): Wire.Order =
    mitigate:
      case Json.Error(_) => unreadable(t"an order")

    . protect(json.as[Wire.Order])

  private[chaparral] def authorization(json: Json)(using Tactic[Acme.Error], Diagnostics)
  :   Wire.Authorization =

    mitigate:
      case Json.Error(_) => unreadable(t"an authorization")

    . protect(json.as[Wire.Authorization])

  // Base64url without padding, which is how ACME, like JOSE, writes every binary value.
  private[chaparral] def encode(data: Data): Text =
    import alphabets.base64Url
    data.serialize[Base64]

  // The reason an authority's problem document stands for.
  private def reason(problem: Wire.Problem, reply: Reply): Error.Reason =
    val detail = problem.detail.or(t"no detail was given")
    val kind = problem.kind.or(t"")
    val prefix = t"urn:ietf:params:acme:error:"

    if !kind.starts(prefix) then Error.Reason.Problem(kind, detail)
    else kind.skip(prefix.length) match
      case t"rateLimited"             => Error.Reason.RateLimited(reply.retry, detail)
      case t"unauthorized"            => Error.Reason.Unauthorized(detail)
      case t"rejectedIdentifier"      => Error.Reason.RejectedIdentifier(detail)
      case t"badCSR"                  => Error.Reason.BadCsr(detail)
      case t"orderNotReady"           => Error.Reason.OrderNotReady(detail)
      case t"userActionRequired"      => Error.Reason.UserActionRequired(detail)
      case t"externalAccountRequired" => Error.Reason.ExternalAccountRequired
      case t"accountDoesNotExist"     => Error.Reason.AccountDoesNotExist
      case other                      => Error.Reason.Problem(other, detail)

  // An account with an authority (RFC 8555 §7.1.2): the key every later request is signed
  // with, known to the authority by the URL it gave the account. The URL is what to keep, with
  // the key, so that a later run is the same account; `authority.account(key, url)` is it again.
  //
  // An account holds its key, and so is tracked as the key is: it lives no longer than the
  // key's cloak. Orders, authorizations and challenges are plain values, read from the
  // authority at a moment; what is done with them is done by the account.
  abstract class Account private[chaparral]
    ( val authority: Acme, val url: Text, val thumbprint: Text, val existing: Boolean ):

    private[chaparral] def sign(payload: Data, header: Jose.Header): Jws

    private[chaparral] def post(target: Text, payload: Text)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Reply =

      authority.send(target): header => sign(payload.in[Data], header.copy(keyId = url))


    // Asks for a certificate for `names` and for a wildcard beneath each of `wildcards`
    // (RFC 8555 §7.4), under the authority's named `profile` if it has profiles. The order is
    // what the authority then expects to be shown: control of each name.
    def order
      ( names:     List[Hostname],
        wildcards: List[Hostname] = Nil,
        profile:   Optional[Text] = Unset )
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using (Acme.Event is Loggable)^, Tactic[Acme.Error], Diagnostics )
    :   Order =

      val plain = names.map(_.show)
      val starred = wildcards.map: name => t"*.${name.show}"
      val all = List.concat(plain, starred)
      val request = Wire.Request(all.map(Wire.Identifier(t"dns", _)), profile)
      val reply = post(authority.directory.newOrder, request.in[Json].show)

      val location = reply.header(t"location").or:
        abort(Error(Error.Reason.Malformed(t"the new order has no URL")))

      Log.info(Event.Ordered(all))
      Order(location, Acme.order(reply.json))

    // An order made earlier, from its URL; and an order as the authority has it now.
    def order(url: Text)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Order =

      Order(url, Acme.order(post(url, t"").json))

    def refresh(order: Order)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Order =

      this.order(order.url)

    // What must be shown before an order can be concluded: one authorization for each name.
    // One which is already `Valid` (the authority remembers a name shown for an earlier order)
    // needs nothing done.
    def authorizations(order: Order)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   List[Authorization] =

      order.wire.authorizations.map(authorization(_))

    // An authorization from its URL; and an authorization as the authority has it now.
    def authorization(url: Text)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Authorization =

      val reply = post(url, t"")
      Authorization(url, Acme.authorization(reply.json), reply.retry, thumbprint)

    def refresh(authorization: Authorization)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Authorization =

      this.authorization(authorization.url)

    // Tells the authority a challenge is ready to be tried (RFC 8555 §7.5.1): what the
    // challenge says to publish must be in place first.
    def accept[method](challenge: Challenge[method])
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Unit =

      post(challenge.url, t"{}")
      ()

    // Waits for the authority to decide (RFC 8555 §7.5.1), asking again as often as it says
    // to, and gives the authorization once it is `Valid`. One the authority found `Invalid`
    // is an error which carries what the authority found.
    def await(authorization: Authorization)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using (Acme.Event is Loggable)^, Tactic[Acme.Error], Diagnostics )
    :   Authorization =

      val name = authorization.name

      def recur(current: Authorization, remaining: Int): Authorization = current.status match
        case Status.Valid =>
          Log.info(Event.Validated(name))
          current

        case Status.Pending | Status.Processing =>
          if remaining <= 0 then abort(Error(Error.Reason.Timeout(t"validating $name")))
          authority.pause(current.retry)
          recur(refresh(current), remaining - 1)

        case _ =>
          abort(Error(Error.Reason.Invalid(name, current.fault)))

      recur(authorization, authority.polling.attempts)

    // Asks again until the order is in one of the `wanted` states.
    private def settle(order: Order, wanted: List[Status], what: Text)
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Order =

      def recur(current: Order, remaining: Int, wait: Optional[Long]): Order =
        if wanted.has(current.status) then current
        else if current.status == Status.Invalid then
          val detail = current.wire.error.let(_.detail).or(t"the authority gave no reason")
          abort(Error(Error.Reason.Invalid(current.names.join(t", "), detail)))
        else if remaining <= 0 then
          abort(Error(Error.Reason.Timeout(what)))
        else
          authority.pause(wait)
          val reply = post(order.url, t"")
          recur(Order(order.url, Acme.order(reply.json)), remaining - 1, reply.retry)

      recur(order, authority.polling.attempts, Unset)

    // Concludes an order (RFC 8555 §7.4): sends a signing request for `key` over the order's
    // names, waits for the authority to issue, and downloads the chain, the certificate over
    // `key` first. `key` must not be the account's: an authority refuses a certificate over
    // the key which asked for it. Every authorization must have been shown first.
    def conclude[cipher <: Cipher](order: Order, key: PrivateKey[cipher]^)
      ( using cipher & Signing, cipher is SignatureAlgorithm, Signature.Digest )
      ( using erased weakness: Permit[Weakness[cipher]] )
      ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
      ( using (Acme.Event is Loggable)^, Tactic[Acme.Error], Diagnostics )
    :   List[Certificate] =

      val ready = settle(order, List(Status.Ready, Status.Processing, Status.Valid), t"validating")

      val issuing =
        if ready.status != Status.Ready then ready else
          val request =
            mitigate:
              case Certificate.Error(_) => Error(Error.Reason.Key(t"it cannot sign a request"))
              case Asn1.Error(_)        => Error(Error.Reason.Key(t"it is not well-formed"))

            . protect(Certificate.Request(key, order.names))

          val payload = Wire.Finalization(encode(request.in[Der].data)).in[Json].show
          Order(order.url, Acme.order(post(ready.wire.conclusion, payload).json))

      val issued = settle(issuing, List(Status.Valid), t"issuing")

      val location = issued.wire.certificate.or:
        abort(Error(Error.Reason.Malformed(t"the valid order has no certificate")))

      val chain = Acme.chain(post(location, t"").body)
      Log.info(Event.Issued(order.names))
      chain

  object Order:
    private[chaparral] def apply(url: Text, wire: Wire.Order)(using Tactic[Acme.Error], Diagnostics)
    :   Order =

      new Order(url, Status(wire.status), wire)

  // A request for a certificate, and how far it had got when it was read (RFC 8555 §7.1.3):
  // `Pending` until control of every name has been shown, then `Ready` to be concluded,
  // `Processing` while the authority issues, and `Valid` once there is a certificate to
  // download. It is a value: `account.refresh(order)` is the order as it is now.
  final class Order private
    ( val url: Text, val status: Status, private[chaparral] val wire: Wire.Order ):

    def names: List[Text] = wire.identifiers.map(_.value)

  // A chain of certificates from its PEM, the first being the one issued.
  private[chaparral] def chain(text: Text)(using Tactic[Acme.Error], Diagnostics)
  :   List[Certificate] =

    val chain =
      mitigate:
        case Pem.Error(_)  => Error(Error.Reason.Malformed(t"the certificate chain was not PEM"))
        case Asn1.Error(_) => Error(Error.Reason.Malformed(t"a certificate was not DER"))

      . protect:
          text.read[Chain[Pem]].to[List].map: pem => Certificate(Der(pem.data).as[Asn1])

    if chain.nil then abort(Error(Error.Reason.Malformed(t"the certificate chain was empty")))
    chain

  object Authorization:
    private[chaparral] def apply
      ( url: Text, wire: Wire.Authorization, retry: Optional[Long], thumbprint: Text )
      ( using Tactic[Acme.Error], Diagnostics )
    :   Authorization =

      val challenges = wire.challenges.map: challenge =>
        (challenge.kind, challenge.url, challenge.token, Status(challenge.status))

      val fault =
        wire.challenges.map(_.error.let(_.detail)).compact.head.or(t"the authority gave no reason")

      new Authorization
        ( url, wire.identifier.value, wire.wildcard.or(false), Status(wire.status), challenges,
          fault, retry, thumbprint )

  // The authority's requirement that control of one name be shown (RFC 8555 §7.1.4), with the
  // challenges it will accept as showing it, as it was when it was read. Any one challenge is
  // enough. `name` is without the `*.` of a wildcard, which `wildcard` tells of instead.
  final class Authorization private
    ( val url:                       Text,
      val name:                      Text,
      val wildcard:                  Boolean,
      val status:                    Status,
      challenges:                    List[(Text, Text, Optional[Text], Status)],
      private[chaparral] val fault:  Text,
      private[chaparral] val retry:  Optional[Long],
      thumbprint:                    Text ):

    // The kinds of challenge the authority offers, by their names in the protocol.
    def methods: List[Text] = challenges.map(_(0))

    // The challenge of one kind, which the authority may not offer: a wildcard has only `Dns01`.
    def challenge[method: Method](using Tactic[Acme.Error], Diagnostics): Challenge[method] =
      val kind = method.name()

      val (_, url, token0, status) = challenges.seek(_(0) == kind).or:
        abort(Error(Error.Reason.Unsupported(kind)))

      val token = token0.or:
        abort(Error(Error.Reason.Malformed(t"the $kind challenge has no token")))

      Challenge[method](name, url, token, status, t"$token.$thumbprint")

  object Challenge:
    extension (challenge: Challenge[Http01])
      // Where the authority will look, on the name's own port 80, and what it must find there
      // as the whole body of the response.
      def path: Text = t"/.well-known/acme-challenge/${challenge.token}"
      def response: Text = challenge.authorization

    extension (challenge: Challenge[Dns01])
      // The name of the `TXT` record the authority will look up, and the value it must hold:
      // the SHA-256 digest of the key authorization.
      def domain: Text = t"_acme-challenge.${challenge.name}"

      def record(using Hash in Sha2[256]): Text =
        encode(challenge.authorization.in[Data].digest[Sha2[256]].data)

  // One way of showing control of a name, chosen from those an authorization offers. What is
  // to be published comes from the challenge; once it is in place, `account.accept(challenge)`
  // tells the authority to look, and `account.await(authorization)` waits for what it finds.
  // `authorization` is the key authorization (RFC 8555 §8.1): the token, and the thumbprint of
  // the account's key, which shows that whoever answers the challenge holds that key.
  case class Challenge[method]
    ( name: Text, url: Text, token: Text, status: Status, authorization: Text )

final class Acme private (val url: HttpUrl, val polling: Acme.Polling):
  import Acme.{Error, Reply, Wire}

  private val nonces: juc.ConcurrentLinkedQueue[Text] = juc.ConcurrentLinkedQueue()
  private val cached: juca.AtomicReference[Acme.Directory | Null] = juca.AtomicReference(null)

  private def unreachable(target: Text)(using Diagnostics): Acme.Error =
    Error(Error.Reason.Connection(t"the connection to $target failed"))

  // A failure to connect is the authority's being unreachable, whether the client in scope
  // raises it through a tactic of this call's or, having been made under `throwUnsafely`,
  // throws it.
  private def reach(target: Text)(request: Tactic[Connect.Error] ?=> Http.Response)
    ( using Tactic[Acme.Error], Diagnostics )
  :   Http.Response =

    try
      mitigate:
        case Connect.Error(_) => unreachable(target)

      . protect(request)
    catch case error: Connect.Error => abort(unreachable(target))

  private def locate(target: Text)(using Tactic[Acme.Error], Diagnostics): HttpUrl =
    mitigate:
      case Url.Error(_, _, _) => Error(Error.Reason.Malformed(t"$target is not a URL"))

    . protect(target.as[HttpUrl])

  private def harvest(response: Http.Response): Unit =
    response.textHeaders.seek(_.key.lower == t"replay-nonce").let: header =>
      nonces.add(header.value)

  private def read(response: Http.Response)(using Diagnostics): Reply =
    val body = safely(response.body.stream.memoize.read[Text]).or(t"")
    Reply(response.status.code, response.textHeaders, body)

  // The directory, which is asked for once.
  def directory
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Acme.Directory =

    val known: Optional[Acme.Directory] = Optional(cached.get())

    known.or:
      val reply = read(reach(url.show)(url.fetch()))

      if reply.status != 200 then
        val detail = t"the directory answered with the status ${reply.status}"
        abort(Error(Error.Reason.Connection(detail)))

      val directory = Acme.directory(reply.json)
      cached.set(directory)
      directory

  // The URL of the terms of service which `Acme.Consent` agrees to, if the authority has any.
  def terms
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Optional[Text] =

    directory.meta.let(_.termsOfService)

  // A nonce the authority issued and has not yet seen back. Every response carries one for
  // the next request; `newNonce` is asked only when there is none in hand.
  private def nonce()
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Text =

    // Bound before it is consulted: `or` takes its receiver inline, and would poll twice.
    val ready: Optional[Text] = Optional(nonces.poll())

    ready.or:
      val target = directory.newNonce
      harvest(reach(target)(locate(target).fetch(Http.Head)))
      val fresh: Optional[Text] = Optional(nonces.poll())
      fresh.or(abort(Error(Error.Reason.Malformed(t"the authority issued no nonce"))))

  private[chaparral] def pause(seconds: Optional[Long]): Unit =
    val wait = seconds.lay(polling.interval)(_*1000L)
    if wait > 0L then Thread.sleep(wait)

  // Posts what `sign` makes of a protected header carrying a fresh nonce and the target's URL
  // (RFC 8555 §6.2). A nonce the authority does not recognise is no failure: the refusal
  // carries a fresh one, and the request is signed again with it (§6.5).
  private[chaparral] def send(target: Text)(sign: Jose.Header => Jws)
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Reply =

    val location = locate(target)

    def attempt(remaining: Int): Reply =
      val jws = sign(Jose.Header(nonce = nonce(), url = target))

      val response = reach(target)(location.submit(Http.Post)(jws.flatten))
      harvest(response)
      val reply = read(response)

      if reply.status >= 200 && reply.status < 300 then reply else
        val problem: Wire.Problem =
          safely(reply.body.read[Json]).let: json => safely(json.as[Wire.Problem])
          . or(Wire.Problem())

        if problem.kind.or(t"").ends(t":badNonce") && remaining > 0 then attempt(remaining - 1)
        else if problem.kind.absent then
          val detail = t"$target answered with the status ${reply.status}"
          abort(Error(Error.Reason.Connection(detail)))
        else
          abort(Error(Acme.reason(problem, reply)))

    attempt(3)

  private def thumbprint[cipher <: Cipher](key: PrivateKey[cipher]^)
    ( using cipher: cipher, form: cipher is Jwk.Form, hash: Hash in Sha2[256] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Text =

    mitigate:
      case Jose.Error(_) => Error(Error.Reason.Key(t"it has no JWK thumbprint"))

    . protect(Jwk(key.public).thumbprint[Sha2[256]])

  // An account with the authority for `key` (RFC 8555 §7.3): a new one, or the one the key
  // already has, which `existing` tells apart. The key signs everything the account then
  // does, and is the account, so it is the thing to keep. `contacts` are URLs, usually
  // `mailto:`; `binding` is for an authority which requires one.
  def register[cipher <: Cipher]
    ( key:      PrivateKey[cipher]^,
      consent:  Acme.Consent.type,
      contacts: List[Text]              = Nil,
      binding:  Optional[Acme.Binding]  = Unset )
    ( using cipher: cipher, algorithm: cipher is Jose.Algorithm, form: cipher is Jwk.Form )
    ( using hash: Hash in Sha2[256], erased weakness: Permit[Weakness[cipher]] )
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using (Acme.Event is Loggable)^, Tactic[Acme.Error], Diagnostics )
  :   Acme.Account^{key} =

    val target = directory.newAccount

    val registration =
      Acme.Wire.Registration
        ( termsOfServiceAgreed = true,
          contact = if contacts.nil then Unset else contacts,
          externalAccountBinding = binding.let(_.document) )

    enrol(key, target, registration.in[Json].show)

  // What binds the account `key` will have to one its holder already has with the authority:
  // the account's public key, under a MAC by the `secret` the authority issued with
  // `identifier`. ZeroSSL and Google Trust Services require one.
  def bind[cipher <: Cipher]
    ( key: PrivateKey[cipher]^, identifier: Text, secret: SymmetricKey[HmacCipher[Sha2[256]]]^ )
    ( using cipher: cipher, form: cipher is Jwk.Form )
    ( using algorithm: HmacCipher[Sha2[256]] is Jose.Algorithm )
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Acme.Binding =

    val header = Jose.Header(keyId = identifier, url = directory.newAccount)
    Acme.Binding(Jws(Jwk(key.public).in[Json].show.in[Data], secret, header).flattened)

  // The account the authority already has for `key`, and an error if it has none: nothing is
  // created, and no terms are agreed to.
  def recover[cipher <: Cipher](key: PrivateKey[cipher]^)
    ( using cipher: cipher, algorithm: cipher is Jose.Algorithm, form: cipher is Jwk.Form )
    ( using hash: Hash in Sha2[256], erased weakness: Permit[Weakness[cipher]] )
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using (Acme.Event is Loggable)^, Tactic[Acme.Error], Diagnostics )
  :   Acme.Account^{key} =

    val registration = Acme.Wire.Registration(onlyReturnExisting = true)
    enrol(key, directory.newAccount, registration.in[Json].show)

  private def enrol[cipher <: Cipher](key: PrivateKey[cipher]^, target: Text, payload: Text)
    ( using cipher: cipher, algorithm: cipher is Jose.Algorithm, form: cipher is Jwk.Form )
    ( using hash: Hash in Sha2[256], erased weakness: Permit[Weakness[cipher]] )
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using (Acme.Event is Loggable)^, Tactic[Acme.Error], Diagnostics )
  :   Acme.Account^{key} =

    val jwk = Jwk(key.public)
    val reply = send(target): header => Jws(payload.in[Data], key, header.copy(key = jwk))

    val location = reply.header(t"location").or:
      abort(Error(Error.Reason.Malformed(t"the account has no URL")))

    val existing = reply.status == 200
    Log.info(Acme.Event.Registered(location, existing))
    account(key, location, existing)

  // The account at `url`, which an earlier `register` gave, for the key it was registered
  // with. Nothing is asked of the authority: a key which is not the account's is found out by
  // the first request it signs.
  def account[cipher <: Cipher](key: PrivateKey[cipher]^, url: Text)
    ( using cipher: cipher, algorithm: cipher is Jose.Algorithm, form: cipher is Jwk.Form )
    ( using hash: Hash in Sha2[256], erased weakness: Permit[Weakness[cipher]] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Acme.Account^{key} =

    account(key, url, true)

  private def account[cipher <: Cipher](key: PrivateKey[cipher]^, url: Text, existing: Boolean)
    ( using cipher: cipher, algorithm: cipher is Jose.Algorithm, form: cipher is Jwk.Form )
    ( using hash: Hash in Sha2[256], erased weakness: Permit[Weakness[cipher]] )
    ( using Tactic[Acme.Error], Diagnostics )
  :   Acme.Account^{key} =

    // Worked out here, and not in the constructor's arguments, so that the account does not
    // hold the tactic it was made under.
    val print = thumbprint(key)

    new Acme.Account(this, url, print, existing):
      def sign(payload: Data, header: Jose.Header): Jws = Jws(payload, key, header)
