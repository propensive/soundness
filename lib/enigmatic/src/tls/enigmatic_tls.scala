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
package enigmatic

import java.io as ji
import java.security as js
import java.security.cert as jsc

import anticipation.*
import coaxial.*
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import rudiments.*
import vacuous.*

// A TLS identity from a private key and the certificates which certify it, the certificate
// over the key itself first and each followed by its issuer's: what `Tls.keyed` presents, and
// what a `Tls.Identities` chooses among by the name a client asks for. The key crosses to the
// JDK's TLS stack as PKCS#8, which is why this lives here and not in coaxial: the material is
// lent by the key's cloak for the moment of the conversion, and is not divulged to the caller.
//
// A chain which is empty or holds something the JDK does not read as a certificate is a
// `Certificate.Path.Error`; a key which is not the one the first certificate certifies, or
// which the JDK cannot use, is a `PrivateKey.Error`. Either would otherwise be found only as a
// handshake that fails for no stated reason.
//
// It is `Tls.Identity.certified`, and not `Tls.Identity.apply`, because it is an extension, and
// an extension is exported into `soundness` by its name alone: one called `apply` would stand
// in the place of every other `apply` exported there.
extension (identity: Tls.Identity.type)
  def certified[cipher <: Cipher](key: PrivateKey[cipher]^, chain: List[Certificate])
    ( using cipher: cipher )
    ( using Tactic[Certificate.Path.Error], Tactic[PrivateKey.Error], Diagnostics )
  :   Tls.Identity =

    val factory = jsc.CertificateFactory.getInstance("X.509").nn

    val certificates: List[jsc.X509Certificate] = chain.map: certificate =>
      val bytes = ji.ByteArrayInputStream(Array.unsafeJvm(certificate.in[Der].data))

      try Universal.cast[jsc.X509Certificate](factory.generateCertificate(bytes).nn)
      catch case _: jsc.CertificateException =>
        abort(Certificate.Path.Error(Certificate.Path.Error.Reason.Malformed))

    val leaf = chain.head.or(abort(Certificate.Path.Error(Certificate.Path.Error.Reason.Empty)))

    val algorithm: String =
      certificates.head.lay(abort(Certificate.Path.Error(Certificate.Path.Error.Reason.Empty))):
        certificate => certificate.getPublicKey.nn.getAlgorithm.nn

    if leaf.publicKey.let(Der(_)) != Der(key.public.bytes) then
      val reason = PrivateKey.Error.Reason.Mismatch(t"the certified", t"another")
      abort(PrivateKey.Error(reason))

    // An Ed25519 or ML-DSA key is held with its public half embedded as a fourth element of
    // the `PrivateKeyInfo` (see `JavaBaseCrypto`), which the JDK's key factories refuse: it is
    // reduced to the canonical three before it crosses. `PKCS8EncodedKeySpec` copies what it is
    // given, so the lent array may be zeroed behind it.
    val secret: js.PrivateKey = key.secret.uncloak: bytes =>
      val document: scala.Array[Byte] =
        safely(Der(Array.unsafeFrozen(bytes.clone.nn)).as[Asn1]) match
          case Asn1.Sequence(List(version, identifier, octets: Asn1.OctetString, _)) =>
            val info: Asn1 = Asn1.Sequence(List(version, identifier, octets))
            Array.unsafeJvm(info.in[Der].data)

          case _ =>
            bytes

      val factory = js.KeyFactory.getInstance(algorithm).nn

      try factory.generatePrivate(js.spec.PKCS8EncodedKeySpec(document)).nn
      catch case _: js.GeneralSecurityException =>
        abort(PrivateKey.Error(PrivateKey.Error.Reason.Unsupported(algorithm.tt)))

    Tls.Identity.of(secret, certificates)
