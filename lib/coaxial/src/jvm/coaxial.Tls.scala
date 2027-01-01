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

import java.io as ji
import java.security as js
import java.security.cert as jsc
import java.util.concurrent as juc
import java.util.concurrent.atomic as juca
import javax.net.ssl.SSLContext

import anticipation.*
import denominative.*
import gastronomy.*
import gossamer.*
import rudiments.*
import spectacular.*
import symbolism.*
import urticose.*
import vacuous.*

import providers.javaBaseProvider

// Configuration for a TLS client connection (a `SecureEndpoint`). `context` supplies the
// trust and key material — `Unset` means the JVM default `SSLContext` (the system trust
// store), which is what you want for a public `wss`/HTTPS peer. `verify` toggles hostname
// verification (RFC 2818 endpoint identification); it is ON by default and should only be
// turned off for a self-signed peer whose certificate you already trust out of band.
// `protocols` lists the ALPN application protocols to offer, in preference order (e.g.
// `h2`, `http/1.1`); empty means no ALPN is offered, preserving the plain-TLS handshake a
// `wss` peer expects. `versions` restricts the TLS protocol versions (e.g. `TLSv1.3`);
// empty accepts the context's defaults. `mutual` makes a `SecurePort` listening with this
// configuration demand a certificate of every client (and a client's context, see
// `TlsAcceptance#keyed`, must then present one), so that both peers authenticate. The default
// `given` is fully secure and offers no ALPN. A `TlsAcceptance` (the richer, permit-gated
// trust policy) is presented in this form via its `tls(...)` and `keyed(...)` extensions.
// `identities` is the store a context from `keyed(identities)` chooses its certificate from,
// kept beside it so that a listener can refuse a name the store does not serve with the alert
// TLS has for that (`unrecognized_name`), and not with a bare handshake failure.
object Tls:
  given Tls = Tls()

  // The key material of a PKCS#12 keystore, as a `Tls` whose context PRESENTS it: the
  // configuration a `SecurePort` listens with, or a client authenticating itself to a peer.
  // Trust is the platform's default; `TlsAcceptance#keyed` presents the same material under
  // any other acceptance. The store's bytes are passed rather than a path, so the caller
  // decides where secrets live.
  def keyed(keystore: Data, password: Text): Tls = TlsAcceptance().keyed(keystore, password)

  // The DER encoding of the first certificate the keystore holds under a private key: the
  // certificate a `SecurePort` bound with `keyed(keystore, password)` presents, whose
  // `fingerprint` a client pins with `TlsAcceptance.pinning`.
  def certificate(keystore: Data, password: Text): Optional[Data] =
    val store = load(keystore, password)
    val aliases = store.aliases.nn
    var found: Optional[Data] = Unset

    while found.absent && aliases.hasMoreElements do
      val alias = aliases.nextElement.nn

      if store.isKeyEntry(alias) then
        store.getCertificate(alias) match
          case null        => ()
          case certificate => found = Array.unsafeFrozen(certificate.getEncoded.nn)

    found

  // The SHA-256 digest of a certificate's DER encoding: the identity a `TlsAcceptance.pinning`
  // compares, and what `openssl x509 -fingerprint -sha256` prints.
  def fingerprint(certificate: Data): Data = certificate.digest[Sha2[256]].data

  // One identity, presented whatever name a client asks for: a private key and the chain of
  // certificates which certifies it, with no keystore file between.
  def keyed(identity: Identity): Tls = TlsAcceptance().keyed(identity)

  // Many identities, each handshake choosing among them by the name its client asked for, and
  // each replaceable while the listener runs.
  def keyed(identities: Identities): Tls = TlsAcceptance().keyed(identities)

  object Identity:
    private val counter: juca.AtomicLong = juca.AtomicLong(0L)

    // A private key with the chain which certifies it, the certificate over the key itself
    // first and each followed by its issuer's. These are the JDK's own types, which is all a
    // TLS stack needs; `enigmatic` builds one from a `PrivateKey` and its `Certificate`s, as
    // `Tls.Identity.certified(key, chain)`.
    def of(key: js.PrivateKey, chain: List[jsc.X509Certificate]): Identity =
      new Held(key, chain, t"identity-${counter.incrementAndGet()}")

    private final class Held(key: js.PrivateKey, chain: List[jsc.X509Certificate], alias: Text)
    extends Identity(key, chain, alias)

    // The `dNSName` subject alternative names (RFC 5280 §4.2.1.6, a `GeneralName` of type 2)
    // of a certificate, in lower case. The common name is not read: no TLS client has matched
    // a name against it since RFC 6125.
    private def names(certificate: jsc.X509Certificate): List[Text] =
      var names: List[Text] = Nil

      try
        certificate.getSubjectAlternativeNames match
          case null =>
            ()

          case entries =>
            val iterator = entries.iterator.nn

            while iterator.hasNext do
              val entry = iterator.next().nn

              // A DNS name is the kind numbered 2.
              val named = entry.get(0) match
                case kind: Integer => kind.intValue == 2
                case _             => false

              if entry.size == 2 && named then entry.get(1) match
                case name: String => names = Text(name).lower :: names
                case _            => ()
      catch case _: jsc.CertificateParsingException => ()

      names.reverse

  // Abstract, so that the only ways to one are `of` and `certified`.
  sealed abstract class Identity
    ( val key:                  js.PrivateKey,
      val chain:                List[jsc.X509Certificate],
      private[coaxial] val alias: Text ):

    // The names the first certificate of the chain is for.
    val names: List[Text] = chain.head.lay(Nil)(Identity.names(_))

    // Whether the certificate covers a name: it carries the name itself, or a wildcard for it.
    // A wildcard stands for exactly one label, the leftmost (RFC 6125 §6.4.3), so
    // `*.example.com` covers `www.example.com`, but neither `example.com` nor
    // `a.b.example.com`.
    def covers(name: Text): Boolean =
      val sought = name.lower

      val parent: Optional[Text] = Primitive.indexOf(sought, '.') match
        case -1    => Unset
        case index => Primitive.substring(sought, index)

      val wildcard: Optional[Text] = parent.let: parent => t"*$parent"

      names.exists: candidate => candidate == sought || wildcard.let(candidate == _).or(false)

    // Whether a handshake which wants a key of the named type (`EC`, `RSA`, `EdDSA`, as JSSE
    // asks for them, once for each the client can verify) can use this one. An identity with no
    // certificate can be used by none.
    private[coaxial] def suits(keyType: Text): Boolean =
      val algorithm = key.getAlgorithm.nn

      val named = algorithm.lower == keyType.lower
      val edwards = keyType.lower == "eddsa" && algorithm.lower.starts("ed")

      !chain.nil && (named || edwards)

  object Identities:
    // How many replaced identities stay answerable by their alias. A handshake asks for the
    // key and the chain of the identity it chose a moment after choosing it, and must be given
    // that identity even if the store has replaced it in between; a handshake would have to
    // outlast this many replacements to find its choice gone.
    private val Retained: Int = 256

  // The identities a listener serves, each under the names it was given and the names its
  // certificate covers, with an optional `fallback` for a client which asks for a name none of
  // them covers, or for none at all. It may be updated from any thread while handshakes are
  // being made: a change is seen by the next handshake, and neither by a connection which is
  // already established nor by a session which is later resumed, since neither chooses a
  // certificate again.
  final class Identities(fallback0: Optional[Identity] = Unset):
    private val entries: Registry.Shared[Text, Identity] = Registry.Shared()
    private val unnamed: juc.CopyOnWriteArrayList[Identity] = juc.CopyOnWriteArrayList()
    private val aliases: Registry.Shared[Text, Identity] = Registry.Shared()
    private val retired: juc.ConcurrentLinkedDeque[Text] = juc.ConcurrentLinkedDeque()
    private val default: juca.AtomicReference[Identity | Null] = juca.AtomicReference(null)

    fallback0.let(admit(_))
    default.set(fallback0.or(null))

    private def admit(identity: Identity): Unit =
      aliases(_(identity.alias) = identity)

    private def registered(identity: Identity): Boolean =
      entries(_.values).exists(Universal.eq(_, identity)) || unnamed.contains(identity) ||
        fallback.lay(false)(Universal.eq(_, identity))

    // An identity which no name leads to any more stays answerable by its alias for a while.
    private def retire(identity: Optional[Identity]): Unit = identity.let: identity =>
      if !registered(identity) then
        retired.add(identity.alias)

        while retired.size > Identities.Retained do
          Optional(retired.poll()).let: alias =>
            aliases(_.at(alias)).let: identity =>
              if !registered(identity) then aliases(_.remove(alias))

    // Serves `identity` to a client which asks for `host`, in place of any it had before,
    // whatever names its certificate carries.
    def update(host: Hostname, identity: Identity): Unit =
      admit(identity)
      val name = host.show.lower

      val previous = entries: entries =>
        val previous = entries.at(name)
        entries(name) = identity
        previous

      retire(previous)

    // Serves `identity` under no name but those its certificate covers.
    def add(identity: Identity): Unit =
      admit(identity)
      unnamed.addIfAbsent(identity)

    // Stops serving an identity which was added under its certificate's names alone.
    def drop(identity: Identity): Unit =
      unnamed.remove(identity)
      retire(identity)

    // Stops serving an identity under `host`, and gives the one it had.
    def remove(host: Hostname): Optional[Identity] =
      val name = host.show.lower

      val previous: Optional[Identity] = entries(_.pull(name, Unset))

      retire(previous)
      previous

    // The identity registered under exactly this name.
    def apply(host: Hostname): Optional[Identity] =
      val name = host.show.lower
      entries(_.at(name))

    // The identity for a client which asks for a name nothing covers, or for no name.
    def fallback: Optional[Identity] = Optional(default.get())

    def fallback_=(identity: Optional[Identity]): Unit =
      identity.let(admit(_))
      retire(Optional(default.getAndSet(identity.or(null))))

    private[coaxial] def known(alias: Text): Optional[Identity] = aliases(_.at(alias))

    // Every identity a name leads to, in no particular order, each once.
    private def all: List[Identity] =
      var found: List[Identity] = fallback.lay(Nil)(List(_))

      def gather(iterator: java.util.Iterator[Identity]): Unit =
        while iterator.hasNext do
          val identity = iterator.next().nn
          if !found.exists(Universal.eq(_, identity)) then found = identity :: found

      entries(_.values).each: identity =>
        if !found.exists(Universal.eq(_, identity)) then found = identity :: found

      gather(unnamed.iterator.nn)
      found

    // The identities which may be presented for `name`, the best first: the one registered
    // under it, then any whose certificate covers it, then the fallback.
    private def candidates(name: Optional[Text]): List[Identity] =
      val named: List[Identity] = name.lay(Nil): name =>
        val exact: List[Identity] = entries(_.at(name.lower)).lay(Nil)(List(_))

        val covering = all.filter: identity =>
          identity.covers(name) && !exact.exists(Universal.eq(_, identity))

        exact + covering

      named + fallback.lay(Nil)(List(_))

    // Whether a handshake for `name` could be given any identity at all.
    private[coaxial] def serves(name: Text): Boolean = !candidates(name).nil

    // The identity to present for `name`, to a handshake which wants a key of `keyType`.
    private[coaxial] def select(name: Optional[Text], keyType: Text): Optional[Identity] =
      candidates(name).filter(_.suits(keyType)).head

  private[coaxial] def load(keystore: Data, password: Text): js.KeyStore =
    val store = js.KeyStore.getInstance("PKCS12").nn
    val in = ji.ByteArrayInputStream(Array.unsafeJvm(keystore))
    try store.load(in, Primitive.toCharArray(password)) finally in.close()
    store

case class Tls
  ( context:    Optional[SSLContext] = Unset,
    verify:     Boolean = true,
    protocols:  List[Text] = Nil,
    versions:   List[Text] = Nil,
    mutual:     Boolean = false,
    identities: Optional[Tls.Identities] = Unset ):

  // Applies to a listener's parameters everything this configuration asks of a listener but
  // its application protocols, which a server that speaks particular ones sets for itself: the
  // protocol versions; the demand for a client's certificate, whose acceptance is the
  // context's trust manager's decision, so a `Tls` from a pinning `TlsAcceptance#keyed` admits
  // exactly the pinned client; and the refusal, as `unrecognized_name`, of a name no identity
  // serves.
  def constrain(parameters: javax.net.ssl.SSLParameters): Unit =
    // stdlib bridge: the SSL parameter setters take Java arrays of *nullable* `String`, and no
    // `ClassTag` witnesses a union element, so the native `to[Array]` cannot build them.
    if !versions.nil then parameters.setProtocols(versions.stdlib.toArray)
    if mutual then parameters.setNeedClientAuth(true)

    identities.let: identities =>
      parameters.setSNIMatchers(java.util.List.of(IdentityManager.matcher(identities)))
