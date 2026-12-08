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

import anticipation.*
import corpuscular.*
import gastronomy.*
import gossamer.*
import prepositional.*
import vacuous.*
import gastronomy.Concession

extension [encodable: Encodable in Data](value: encodable)
  def hmac[algorithm <: Algorithm](key: Data)
    ( using hash:            Hash in algorithm,
            crypto:          Crypto,
            erased weakness: Permit[HashWeakness[algorithm]] )
  :   Hmac in algorithm =

    Hmac(crypto.hmac(hash.hmacName).mac(key, encodable.encode(value)))

// The digest an asymmetric signature is taken over. `Signature.Digest`'s companion supplies
// SHA-256, so importing one of these is only necessary to choose something else.
package signatureDigests:
  given sha256Signature: Signature.Digest = Signature.Digest(t"SHA256")
  given sha384Signature: Signature.Digest = Signature.Digest(t"SHA384")
  given sha512Signature: Signature.Digest = Signature.Digest(t"SHA512")

package blockCipherModes:
  export BlockCipher.Cbc.mode as cbc
  export BlockCipher.Ctr.mode as ctr
  export BlockCipher.Cfb.mode as cfb
  export BlockCipher.Ofb.mode as ofb
  // `Ecb.mode` is not re-exported: it is now a context-function given (it requires
  // an erased `Permit[Concession.Ecb]`), and re-exporting such a given trips a
  // compiler assertion. ECB is summoned from its own companion; use `over BlockCipher.Ecb`.

package blockCipherPaddings:
  export BlockCipher.Pkcs7.padding as pkcs7
  export BlockCipher.Iso10126.padding as iso10126
  // `NoPadding` is not re-exported for import-based inference: its `given` takes a
  // `Tactic[Crypto.Error]`, and re-exporting a context-function given trips a
  // compiler assertion ("bad adapt"). Use `against BlockCipher.NoPadding` explicitly instead.

// The initialization vector is now supplied explicitly at the encryption site —
// `InitializationVector.random` / `.fixed(…)` / `.zero` — so there is no
// `initializationVector` given namespace.

// The JDK crypto provider is derived from the shared `Provider.JavaBase` marker
// in `Crypto`'s companion, so `import providers.javaBaseProvider` (from
// gastronomy) enables both hashing and cryptography. OpenSSL (crypto-only) is
// selected directly via `import providers.opensslProvider` in the openssl module.

// The `Permit`/`Concession` machinery and the `cryptoPermits.permit…Crypto` aggregates
// live in gastronomy (shared with hashing); the cipher concessions they cover are
// mapped from cipher types by `Weakness`/`Authentication` in `enigmatic.Weakness`.

// The cipher-side concession match types. The shared `Concession` markers, `Permit`
// and the `cryptoPermits.permit…Crypto` aggregates live in gastronomy; these map a cipher
// type to its concession.

// A secret value — a `Password`, `PrivateKey` or `SymmetricKey` — typed with the cloak which
// stores it. Naming the cloak in the type of the secret's storage, as well as in the capture
// set of the value, leaves no anonymous root capability in a secret's type, so a `val` which
// holds one needs no ascription, and a heap-cloaked secret is wholly pure.
type Cloaked[secret <: AnyRef, cloak^] = secret { val secret: Secret^{cloak} }^{cloak}

// The algorithm/key-length concession of a cipher type, extracted by matching the
// (possibly `over`/`against`-refined) cipher. Anything not named here — AES,
// RSA-2048, HMAC — is `Acceptable` and needs no permission.
type Weakness[cipher] = cipher match
  case Des          => Concession.Des
  case TripleDes[?] => Concession.TripleDes
  case Rc2[?]       => Concession.Rc2
  case Blowfish[?]  => Concession.Blowfish
  case Rsa[1024]    => Concession.SmallRsa
  case Dsa[?]       => Concession.Dsa
  case _            => Concession.Acceptable

// Every (non-AEAD) block cipher is unauthenticated; asymmetric ciphers are not
// classified this way. When authenticated encryption is added, its ciphers will
// fall through to `Acceptable` here.
type Authentication[cipher] = cipher match
  case BlockCipher => Concession.Unauthenticated
  case _           => Concession.Acceptable

// Matches a JCE exception by class name, walking superclasses, so the platform-neutral core can
// map the failures a JVM provider throws to `Crypto.Error`s without referencing `javax.crypto` or
// `java.security` types — which do not exist on Scala Native, whose providers throw none of them.
private[enigmatic] def securityException(error: Throwable, name: String): Boolean =
  def recur(cls: Class[?] | Null): Boolean =
    cls != null && (cls.nn.getName == name || recur(cls.nn.getSuperclass))

  recur(runtimeClass(error))

// The `Crypto.Error.Reason` a provider's failure stands for: the pure-Scala provider's
// `CryptoFailure` carries its reason; a JVM provider's `javax.crypto`/`java.security` exceptions
// are matched by class name (`AEADBadTagException` is a `BadPaddingException`, so the
// superclass-walking match preserves the order below); anything else is not a provider failure.
private[enigmatic] def failureReason(error: Throwable): Optional[Crypto.Error.Reason] = error match
  case failure: CryptoFailure => failure.reason

  case _ =>
    if securityException(error, "javax.crypto.BadPaddingException")
    then Crypto.Error.Reason.BadPadding
    else if securityException(error, "javax.crypto.IllegalBlockSizeException")
    then Crypto.Error.Reason.IllegalBlockSize
    else if securityException(error, "java.security.InvalidKeyException")
    then Crypto.Error.Reason.InvalidKey
    else if securityException(error, "java.security.GeneralSecurityException")
    then Crypto.Error.Reason.IoFailure
    else Unset
