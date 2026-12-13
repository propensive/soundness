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
import fulminate.*
import vacuous.*

// A pluggable cryptographic provider: it supplies the raw algorithmic
// implementations (the JDK's JCE, BouncyCastle, OpenSSL, …) that the typed
// enigmatic API delegates to. Pick one with an explicit import, e.g.
// `import providers.javaBaseProvider`.
//
// Every provider must implement the mandatory baseline below — the modern,
// universally-supported primitives. Legacy or provider-specific algorithms (DES,
// Blowfish, RC2, DSA, …) are contributed as additional members and reached
// through a structural refinement, so an algorithm a provider does not offer is a
// compile error at the use site rather than a runtime failure.
//
// All inputs and outputs are byte arrays (`Data`) and string descriptors
// (`Text`); no platform crypto types appear in this contract. Key material
// follows JCE-compatible encodings: symmetric keys are raw bytes; asymmetric
// private keys are PKCS#8, public keys X.509 (SubjectPublicKeyInfo); a symmetric
// ciphertext is `iv ++ rawCiphertext` when the mode uses an IV.

object Crypto:
  // A symmetric block cipher. `transformation` is the full JCE-style spec
  // (e.g. `t"AES/CBC/PKCS5Padding"`); `encrypt`/`decrypt` frame the IV as the
  // leading block of the ciphertext when one is supplied.
  trait SymmetricCipher:
    def encrypt(transformation: Text, key: Data, iv: Optional[Data], data: Data): Data
    def decrypt(transformation: Text, key: Data, ivSize: Optional[Int], data: Data): Data
    def blockSize(transformation: Text): Int
    def generateKey(bits: Int): Data
    def stream(transformation: Text, key: Data, iv: Optional[Data]): Cipher.Session

    // The decryption counterpart of `stream`: the caller supplies the IV
    // (already separated from the ciphertext, which frames it as the leading
    // block when the mode uses one).
    def decryptStream(transformation: Text, key: Data, iv: Optional[Data]): Cipher.Session

  trait PublicKeyCipher:
    def encrypt(input: Data, publicKey: Data): Data
    def decrypt(input: Data, privateKey: Data): Data
    def generateKeyPair(bits: Int): Data
    def privateToPublic(privateKey: Data): Data

  trait SignatureScheme:
    def sign(data: Data, privateKey: Data): Data
    def verify(data: Data, signature: Data, publicKey: Data): Boolean
    def generateKeyPair(bits: Int): Data
    def privateToPublic(privateKey: Data): Data

  trait Mac:
    def mac(key: Data, data: Data): Data

  // A Diffie–Hellman-style key agreement. `generateKeyPair` returns a PKCS#8 private key that
  // carries its public half (as `SignatureScheme` does), `privateToPublic` recovers that half as
  // a SubjectPublicKeyInfo, and `agree` is the raw shared secret.
  trait KeyAgreement:
    def generateKeyPair(bits: Int): Data
    def privateToPublic(privateKey: Data): Data
    def agree(privateKey: Data, publicKey: Data): Data

  // A stream cipher as a keystream: `xor` applies the keystream for the key, nonce and starting
  // block counter to the data.
  trait StreamCipher:
    def generateKey(bits: Int): Data
    def xor(key: Data, nonce: Data, counter: Int, data: Data): Data

  // Authenticated encryption with associated data. `seal` returns the ciphertext with the tag
  // appended; `unseal` returns `Unset` when the tag does not verify.
  trait Aead:
    def generateKey(bits: Int): Data
    def seal(key: Data, nonce: Data, associated: Data, plaintext: Data): Data
    def unseal(key: Data, nonce: Data, associated: Data, ciphertext: Data): Optional[Data]

  trait Random:
    def bytes(size: Int): Data

  // Whether two byte strings are equal, in time that depends on their length but not on where
  // they differ: the comparison a MAC, a tag or any other secret-derived value must be checked
  // with, since an early exit tells a forger how much of a guess was right.
  def constantTimeEquals(left: Data, right: Data): Boolean =
    left.length == right.length &&
      Gcm.constantTimeEquals(Array.unsafeJvm(left), 0, Array.unsafeJvm(right), 0, left.length)

  // The JDK provider supplies cryptography whenever it has been selected with
  // `import providers.javaBaseProvider`. The marker lives in gastronomy, so the
  // single provider import enables both hashing (in gastronomy) and cryptography.
  given javaBaseCrypto(using gastronomy.Provider.JavaBase.type): JavaBaseCrypto.type =
    JavaBaseCrypto

  // The pure-Scala provider, selected with `import providers.soundnessProvider` — gastronomy's
  // pure-hashing marker, so the one import gives Scala implementations of both.
  given soundnessCrypto(using gastronomy.SoundnessHashing.type): SoundnessCrypto.type =
    SoundnessCrypto

  // CryptoError → Crypto.Error
  object Error:
    given communicable: Reason is Communicable =
      case Reason.BadPadding       => m"the ciphertext was corrupted or the key was wrong"
      case Reason.IllegalBlockSize => m"the input length was not valid for the cipher"
      case Reason.InvalidKey       => m"the key was not valid for the cipher"
      case Reason.InvalidAlgorithm => m"the algorithm was not available"
      case Reason.IoFailure        => m"data could not be read or written"
      case Reason.BadTag           => m"the authentication tag did not verify"
      case Reason.BadWrap          => m"the wrapped key did not pass its integrity check"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case BadPadding       extends Reason(1)
      case IllegalBlockSize extends Reason(2)
      case InvalidKey       extends Reason(3)
      case InvalidAlgorithm extends Reason(4)
      case IoFailure        extends Reason(5)
      case BadTag           extends Reason(6)
      case BadWrap          extends Reason(7)

  case class Error(reason: Crypto.Error.Reason, detail: Optional[Text] = Unset)
    ( using Diagnostics )
  extends fulminate.Error(105, 2, reason.number)(m"could not decrypt the data because $reason")

trait Crypto:
  def random: Crypto.Random
  def aes: Crypto.SymmetricCipher
  def rsa: Crypto.PublicKeyCipher
  def hmac(algorithm: Text): Crypto.Mac

  // RSASSA-PKCS1-v1_5 over the named digest, e.g. `t"SHA256"`. Signing is baseline rather than
  // structural, unlike `dsa` and `ecdsa`, because `Rsa` itself both encrypts and signs, and its
  // given asks only for a `Crypto`; a provider offering RSA encryption but not RSA signatures is
  // not a combination worth expressing.
  def rsaSignature(digest: Text): Crypto.SignatureScheme
