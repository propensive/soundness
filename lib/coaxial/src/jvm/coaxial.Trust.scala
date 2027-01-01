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
package coaxial

import java.security as js
import java.security.cert as jsc
import javax.net.ssl as jns

import anticipation.*
import denominative.nil
import fulminate.*
import gastronomy.*
import gossamer.*
import rudiments.*
import vacuous.*

// Contextual TLS acceptance criteria (#676). A `TlsAcceptance` given
// determines which peer configurations a connection will accept, mirroring
// the progressive-deprecation model of gastronomy's cryptographic permits:
// the strict default needs no permission, while each relaxation is
// constructed only under an erased `Permit` for the corresponding
// `Concession`, so a codebase's tolerated weaknesses are auditable from its
// permit imports alone, at no runtime cost.
//
// Certificate-level criteria (trust anchors, expiry, self-signature,
// hostname verification, revocation) are enforced per-connection through a
// wrapping trust manager and `SSLParameters`. Protocol-level re-enablement
// (TLS 1.0/1.1, small key sizes) is different: JSSE treats per-connection
// algorithm constraints as purely additional to the process-wide
// `jdk.tls.disabledAlgorithms` security property, so those relaxations can
// only be unlocked process-wide, once, before JSSE initializes — see
// `Trust.unlock`.
object Trust:
  // A certificate compares itself, by its encoding.
  private given certificate: (jsc.X509Certificate is Discernible) =
    scala.Universal.cast[jsc.X509Certificate is Discernible](proscenium.Equatable.Universal)

  enum Version derives Discernible:
    case Tls12, Tls13
    case Tls10, Tls11

    def id: Text = this match
      case Tls10 => "TLSv1"
      case Tls11 => "TLSv1.1"
      case Tls12 => "TLSv1.2"
      case Tls13 => "TLSv1.3"

  enum Revocation derives Discernible:
    case Required, SoftFail, Unchecked

  val Strict: Trust = Trust()

  // Process-wide re-enablement of deprecated protocol versions and key sizes.
  // Must run before any JSSE machinery is initialized; later calls have no
  // effect on already-created contexts. Requires the corresponding permits.
  def unlock(versions: List[Version])
    ( using erased tls10: Permit[Concession.Tls10], erased tls11: Permit[Concession.Tls11] )
  :   Unit =

    val current: String =
      js.Security.getProperty("jdk.tls.disabledAlgorithms") match
        case null           => ""
        case value: String  => value

    val retained =
      Primitive.split(current, ",").map { value => Primitive.trim(value.nn) }.filter: entry =>
        !versions.exists(_.id == entry)

    // A manual join: a Java varargs splice of an array value is rejected under separation
    // checking (the formal is a pure array).
    val joined = TextBuilder()

    var index = 0

    while index < retained.length do
      if !joined.nil then joined.append(", ")
      joined.append(retained(index))
      index += 1

    js.Security.setProperty("jdk.tls.disabledAlgorithms", joined())

// Which certificate chains to trust beyond an intact, current chain to a
// platform anchor.
// `pinned` names the one peer certificate accepted, by the SHA-256 digest of its DER encoding
// (`Tls.fingerprint`): the SSH known-hosts model, for a peer whose self-signed certificate was
// exchanged out of band. A pinned chain is accepted on its leaf's digest alone — no anchor,
// validity or hostname check, since the pin identifies the peer more precisely than any of
// them could — and every other chain is rejected.
case class Trust
  ( expired:    Boolean = false,
    selfSigned: Boolean = false,
    hostname:   Boolean = true,
    anchors:    List[jsc.X509Certificate] = Nil,
    pinned:     Optional[Data] = Unset )
derives Discernible

// The runtime acceptance value, resolved contextually wherever a TLS
// connection is made. The companion default is strict; relaxed instances are
// built with the named constructors, each gated on its permit.
object TlsAcceptance:
  given strict: TlsAcceptance = TlsAcceptance()

  // Materialize the JSSE artefacts for this acceptance. Cached by the
  // transport layer, keyed on the acceptance value.
  extension (acceptance: TlsAcceptance)
    def materialize(): (jns.SSLContext, jns.SSLParameters) =
      val context = acceptance.context(null)
      val parameters = context.getDefaultSSLParameters().nn

      if acceptance.versions != Nil then
        parameters.setProtocols(acceptance.versions.stdlib.map(_.id).toArray)

      if acceptance.trust.hostname
      then parameters.setEndpointIdentificationAlgorithm("HTTPS")
      else parameters.setEndpointIdentificationAlgorithm(null)

      (context, parameters)

    // Present this acceptance as a `Tls` configuration — the form the raw-socket
    // transport (`SecureEndpoint`) consumes — optionally offering the given ALPN
    // `protocols`, so one contextual trust policy can govern both the
    // `java.net.http` backend and the native one.
    def tls(protocols: List[Text] = Nil): Tls =
      val (context, _) = acceptance.materialize()

      Tls
        ( context,
          verify = acceptance.trust.hostname,
          protocols = protocols,
          versions = acceptance.versions.map(_.id) )

    // The key material of a PKCS#12 keystore, presented under this acceptance's trust: what
    // each end of a mutually-authenticated connection needs, since `Tls.keyed` alone trusts the
    // platform's anchors and `tls()` alone presents no certificate. `mutual` makes a
    // `SecurePort` bound with the result demand a certificate of every client, which this
    // acceptance then judges — a pinned one accepting exactly the pinned client.
    def keyed
      ( keystore: Data, password: Text, protocols: List[Text] = Nil, mutual: Boolean = false )
    :   Tls =

      val store = Tls.load(keystore, password)

      val factory =
        jns.KeyManagerFactory.getInstance(jns.KeyManagerFactory.getDefaultAlgorithm.nn).nn

      factory.init(store, Primitive.toCharArray(password))

      Tls
        ( acceptance.context(factory.getKeyManagers),
          verify = acceptance.trust.hostname,
          protocols = protocols,
          versions = acceptance.versions.map(_.id),
          mutual = mutual )

    // One identity, presented under this acceptance's trust whatever name is asked for.
    def keyed(identity: Tls.Identity): Tls = keyed(Tls.Identities(identity))

    def keyed(identity: Tls.Identity, protocols: List[Text], mutual: Boolean): Tls =
      keyed(Tls.Identities(identity), protocols, mutual)

    // The identities of a store, presented under this acceptance's trust: each handshake is
    // given the one the store holds, at that moment, for the name its client asked for.
    def keyed(identities: Tls.Identities): Tls = keyed(identities, Nil, false)

    def keyed(identities: Tls.Identities, protocols: List[Text], mutual: Boolean): Tls =
      val keys: scala.Array[jns.KeyManager | Null] = scala.Array(IdentityManager(identities))

      Tls
        ( acceptance.context(keys),
          verify = acceptance.trust.hostname,
          protocols = protocols,
          versions = acceptance.versions.map(_.id),
          mutual = mutual,
          identities = identities )

    // An `SSLContext` presenting `keys` (none, for a peer that does not authenticate itself)
    // under this acceptance's trust. The strict default with no keys is exactly the platform's
    // own context; only a relaxed acceptance pays for a custom trust manager, and key material
    // always needs a context of its own.
    private def context(keys: scala.Array[jns.KeyManager | Null] | Null): jns.SSLContext =
      if keys == null && acceptance == TlsAcceptance() then jns.SSLContext.getDefault.nn else
        val trust: scala.Array[jns.TrustManager | Null] | Null =
          if acceptance == TlsAcceptance() then null else scala.Array(trustManager(acceptance))

        val custom = jns.SSLContext.getInstance("TLS").nn
        custom.init(keys, trust, null)
        custom

  private def platformManager(anchors: List[jsc.X509Certificate])
  :   jns.X509ExtendedTrustManager =

    val keystore: js.KeyStore | Null =
      if anchors.nil then null else
        val store = js.KeyStore.getInstance(js.KeyStore.getDefaultType.nn).nn
        store.load(null, null)

        anchors.indexed.each: (anchor, index) =>
          store.setCertificateEntry(s"anchor-${index.n0}", anchor)

        store

    val factory =
      jns.TrustManagerFactory.getInstance(jns.TrustManagerFactory.getDefaultAlgorithm.nn).nn

    factory.init(keystore)

    factory.getTrustManagers.nn.collectFirst:
      case manager: jns.X509ExtendedTrustManager => manager

    . getOrElse(panic(m"the platform provides no X.509 trust manager"))

  // Wraps the platform trust manager, downgrading precisely the failure
  // causes this acceptance tolerates: an expired chain is retried against
  // validity-blind parameters only when `expired` is set, and an unresolvable
  // anchor is tolerated only when `selfSigned` is set. All other causes
  // (revocation per its own setting, malformed chains, wrong key usage)
  // propagate unchanged.
  private def trustManager(acceptance: TlsAcceptance): jns.X509ExtendedTrustManager =
    val platform = platformManager(acceptance.trust.anchors)

    def tolerable(error: Throwable | Null): Boolean = error match
      case null =>
        false

      case error: jsc.CertificateExpiredException =>
        acceptance.trust.expired

      case error: jsc.CertPathValidatorException =>
        error.getReason match
          case jsc.CertPathValidatorException.BasicReason.EXPIRED =>
            acceptance.trust.expired

          case jsc.CertPathValidatorException.BasicReason.REVOKED =>
            acceptance.revocation != Trust.Revocation.Required

          case jsc.CertPathValidatorException.BasicReason.UNDETERMINED_REVOCATION_STATUS =>
            acceptance.revocation == Trust.Revocation.Unchecked ||
              acceptance.revocation == Trust.Revocation.SoftFail

          case _ =>
            tolerable(error.getCause)

      case error: java.security.InvalidAlgorithmParameterException =>
        // "the trustAnchors parameter must be non-empty" and kin: no path to
        // any anchor — the self-signed case.
        acceptance.trust.selfSigned

      case error =>
        error.getMessage match
          case message: String
            if message.contains("unable to find valid certification path") =>
            acceptance.trust.selfSigned

          case _ =>
            tolerable(error.getCause)

    // Whether `chain`'s leaf is the pinned certificate; `Unset` when nothing is pinned, so the
    // platform's own check decides.
    def pinned(chain: scala.Array[jsc.X509Certificate | Null] | Null): Optional[Boolean] =
      acceptance.trust.pinned.let: fingerprint =>
        chain match
          case null => false

          case chain =>
            chain.headOption.flatMap(Option(_)).exists: leaf =>
              val digest: Data = Tls.fingerprint(Array.unsafeFrozen(leaf.getEncoded.nn))
              Array.same(digest, fingerprint)

    new jns.X509ExtendedTrustManager:
      import unsafeExceptions.canThrowAny

      private def attempt(check: => Unit): Unit =
        try check catch
          case error: jsc.CertificateException =>
            if !tolerable(error) then throw error

      // A pinned acceptance answers from the pin alone, whichever side the peer is on — a
      // listener's pin names the one client it admits; an unpinned one defers to the platform,
      // tolerating what the acceptance tolerates.
      private def peer(chain: scala.Array[jsc.X509Certificate | Null] | Null)(check: => Unit)
      :   Unit =

        pinned(chain) match
          case true  => ()

          case false =>
            throw jsc.CertificateException("the peer's certificate is not the pinned one")

          case _     => attempt(check)

      // A pinned listener names no issuers: under TLS 1.2 they are sent in the certificate
      // request, and a client offers no certificate whose issuer is absent from them — which, for
      // a self-signed client, would be every certificate it has.
      def getAcceptedIssuers(): scala.Array[jsc.X509Certificate | Null] | Null =
        if acceptance.trust.pinned.present then scala.Array.empty[jsc.X509Certificate | Null]
        else platform.getAcceptedIssuers()

      def checkClientTrusted
        ( chain: scala.Array[jsc.X509Certificate | Null] | Null, authType: String | Null )
      :   Unit =

        peer(chain)(platform.checkClientTrusted(chain, authType))

      def checkClientTrusted
        ( chain:    scala.Array[jsc.X509Certificate | Null] | Null,
          authType: String | Null,
          socket:   java.net.Socket | Null )
      :   Unit =

        peer(chain)(platform.checkClientTrusted(chain, authType, socket))

      def checkClientTrusted
        ( chain:    scala.Array[jsc.X509Certificate | Null] | Null,
          authType: String | Null,
          engine:   jns.SSLEngine | Null )
      :   Unit =

        peer(chain)(platform.checkClientTrusted(chain, authType, engine))

      def checkServerTrusted
        ( chain: scala.Array[jsc.X509Certificate | Null] | Null, authType: String | Null )
      :   Unit =

        peer(chain)(platform.checkServerTrusted(chain, authType))

      def checkServerTrusted
        ( chain:    scala.Array[jsc.X509Certificate | Null] | Null,
          authType: String | Null,
          socket:   java.net.Socket | Null )
      :   Unit =

        peer(chain)(platform.checkServerTrusted(chain, authType, socket))

      def checkServerTrusted
        ( chain:    scala.Array[jsc.X509Certificate | Null] | Null,
          authType: String | Null,
          engine:   jns.SSLEngine | Null )
      :   Unit =

        peer(chain)(platform.checkServerTrusted(chain, authType, engine))

case class TlsAcceptance
  ( versions:   List[Trust.Version] = Nil, // Nil selects the platform default set
    trust:      Trust = Trust.Strict,
    revocation: Trust.Revocation = Trust.Revocation.SoftFail )
derives Discernible:

  def permitExpired(using erased permit: Permit[Concession.ExpiredCertificate]): TlsAcceptance =
    copy(trust = trust.copy(expired = true))

  def permitSelfSigned(using erased permit: Permit[Concession.SelfSignedCertificate])
  :   TlsAcceptance =

    copy(trust = trust.copy(selfSigned = true))

  def permitHostnameMismatch(using erased permit: Permit[Concession.UnverifiedHostname])
  :   TlsAcceptance =

    copy(trust = trust.copy(hostname = false))

  def requireRevocationChecks: TlsAcceptance = copy(revocation = Trust.Revocation.Required)

  def permitRevoked(using erased permit: Permit[Concession.UncheckedRevocation]): TlsAcceptance =
    copy(revocation = Trust.Revocation.Unchecked)

  def trusting(anchors: List[jsc.X509Certificate]): TlsAcceptance =
    copy(trust = trust.copy(anchors = anchors))

  // Accept exactly the peer whose certificate has this `Tls.fingerprint`, and no other. Needs
  // no permit: a pin is a stronger identity check than a chain to a public anchor, not a
  // weaker one. Hostname verification is turned off, since the pin already names the peer.
  def pinning(fingerprint: Data): TlsAcceptance =
    copy(trust = trust.copy(pinned = fingerprint, hostname = false))
