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
package gastronomy

import scala.caps

import anticipation.*
import corpuscular.*
import denominative.*
import prepositional.*
import turbulence.*
import zephyrine.*

// Capability providers. Pick one (or more) with an explicit import, e.g.
// `import providers.javaBaseProvider` for the JDK (which enables both hashing
// and, in enigmatic, cryptography) and `import providers.soundnessProvider` for
// BLAKE3 hashing. The JDK provider is a marker that the `Hashing` and `Crypto`
// companions derive their implementations from; single-capability providers
// supply their capability object's singleton type directly, so the
// structurally-typed algorithms it offers stay visible to the per-algorithm givens.
package providers:
  given javaBaseProvider: Provider.JavaBase.type = Provider.JavaBase
  given soundnessProvider: SoundnessHashing.type = SoundnessHashing

// Whether BLAKE3 compresses a long input's chunks many at once in vectors (see `Blake3.Tuning`).
// Scalar is the default; the hash is the same either way.
package performanceTuning:
  given simdBlake3Hashing:   Blake3.Tuning = Blake3.Tuning.Simd
  given scalarBlake3Hashing: Blake3.Tuning = Blake3.Tuning.Scalar

// Opt-in permits for sub-optimal cryptography, named after NIST SP 800-131A's
// algorithm statuses. Each is an (erased) intersection of fine-grained `Permit`s,
// covering both hashes (here) and ciphers (added downstream by enigmatic). The
// levels nest by inclusion: `permitDisallowedCrypto` contains every other permit,
// and since `Permit <: Permit.Processing` it also covers "legacy use".
package cryptoPermits:
  // Unauthenticated (non-AEAD) encryption — every block-cipher mode (enigmatic).
  erased given permitUnauthenticatedCrypto: Permit[Concession.Unauthenticated] =
    // [erased-evidence] erased crypto permit given
    caps.unsafe.unsafeErasedValue

  // "Deprecated": usable but transitional — Triple-DES, and SHA-1 (still common in
  // legacy formats such as Git).
  erased given permitDeprecatedCrypto: Permit[Concession.TripleDes] & Permit[Concession.Sha1] =
    // [erased-evidence]
    caps.unsafe.unsafeErasedValue

  // Deprecated TLS protocol versions, key sizes and cipher families. Note that
  // re-enabling these is process-wide (see `telekinesis.Trust.unlock`).
  erased given permitLegacyTls
  :   Permit[Concession.Tls10] & Permit[Concession.Tls11] & Permit[Concession.SmallDh] &
    Permit[Concession.CbcCipher] =

    // [erased-evidence]
    caps.unsafe.unsafeErasedValue

  // Certificate-validation relaxations: expired or self-signed peer
  // certificates, and hostname mismatches.
  erased given permitUntrustedCertificates
  :   Permit[Concession.ExpiredCertificate] & Permit[Concession.SelfSignedCertificate] &
    Permit[Concession.UnverifiedHostname] =

    // [erased-evidence]
    caps.unsafe.unsafeErasedValue

  // Connections to peers whose certificates' revocation status is not checked.
  erased given permitUncheckedRevocation: Permit[Concession.UncheckedRevocation] =
    // [erased-evidence]
    caps.unsafe.unsafeErasedValue

  // Digesting with a checksum: CRC-32, CRC-64 and Adler-32 detect accidental corruption and
  // nothing more, so `digest[Crc32]` states that no adversary is in the threat model. Named for
  // what it concedes rather than for a weakness, since the algorithms are not defective.
  erased given permitNonCryptographicHashes: Permit[Concession.NonCryptographic] =
    // [erased-evidence]
    caps.unsafe.unsafeErasedValue

  // "Legacy use": processing already-protected data only (decrypt/verify).
  erased given permitLegacyCrypto
  :   Permit.Processing[Concession.TripleDes] & Permit.Processing[Concession.Dsa] =

    // [erased-evidence]
    caps.unsafe.unsafeErasedValue

  // "Disallowed": broken or non-approved algorithms, key lengths and modes (incl.
  // MD5 and SHA-1); subsumes every weaker permit above.
  erased given permitDisallowedCrypto
  : Permit[Concession.Des] & Permit[Concession.Rc2] &
    Permit[Concession.Blowfish] &
    Permit[Concession.TripleDes] &
    Permit[Concession.Dsa] &
    Permit[Concession.SmallRsa] &
    Permit[Concession.Ecb] &
    Permit[Concession.Unauthenticated] &
    Permit[Concession.Md5] &
    Permit[Concession.Sha1] =

    // [erased-evidence] erased crypto permit given
    caps.unsafe.unsafeErasedValue

  // Year-based permits: an alternative to the named levels, composed from the same
  // fine-grained `Permit`s. `permitCryptoThrough<year>` permits every algorithm
  // NIST disallowed on or before that year, so a later year is strictly more
  // permissive. (Unauthenticated/ECB are not date-based and are not included.)

  // Through 2014: DES, the never-approved MD5/RC2/Blowfish, and RSA/DSA key
  // lengths below 2048 bits (disallowed at the end of 2013).
  erased given permitCryptoThrough2014
  : Permit[Concession.Des] & Permit[Concession.Md5] & Permit[Concession.Rc2] &
    Permit[Concession.Blowfish] &
    Permit[Concession.SmallRsa] =
    // [erased-evidence] erased crypto permit given
    caps.unsafe.unsafeErasedValue

  // Through 2024: also Triple-DES (encryption disallowed after 2023) and DSA
  // signatures (removed in FIPS 186-5).
  erased given permitCryptoThrough2024
  : Permit[Concession.Des] & Permit[Concession.Md5] & Permit[Concession.Rc2] &
    Permit[Concession.Blowfish] &
    Permit[Concession.SmallRsa] &
    Permit[Concession.TripleDes] &
    Permit[Concession.Dsa] =
    // [erased-evidence] erased crypto permit given
    caps.unsafe.unsafeErasedValue

  // Through 2030: also SHA-1 (NIST's planned phase-out by 2030).
  erased given permitCryptoThrough2030
  : Permit[Concession.Des] & Permit[Concession.Md5] & Permit[Concession.Rc2] &
    Permit[Concession.Blowfish] &
    Permit[Concession.SmallRsa] &
    Permit[Concession.TripleDes] &
    Permit[Concession.Dsa] &
    Permit[Concession.Sha1] =
    // [erased-evidence] erased crypto permit given
    caps.unsafe.unsafeErasedValue

extension [digestible: Digestible](value: digestible)
  def digest[hash <: Algorithm]
    ( using hashed: Hash in hash, erased weakness: Permit[HashWeakness[hash]] )
  :   Digest in hash =

    val digester = Digester(digestible.digest(_, value))
    digester.apply

// What `checksum` digests: the content behind a value rather than the value itself. Any source
// of bytes (`Streamable by Data`) is checksummed by draining it; galilei adds a path, whose
// content is a file's bytes or a directory's files.
object Checksummable:
  given streamable: [source]
  =>  ( streamable: (source is Streamable by Data over Credit)^ )
  =>  ( (source is Checksummable)^{streamable} ) =
    (digestion, source) =>
      streamable.stream(source).drain: region =>
        range =>
          val interval: Interval = range

          region.borrow(range): (storage, offset, length) =>
            digestion.append(Universal.cast[Array[Byte]^{caps.any.rd}](storage), offset, length)

trait Checksummable extends Typeclass:
  def checksum(digestion: Digestion^, value: Self): Unit

extension [source](source: source)
  def checksum[hash <: Algorithm]
    ( using checksummable: (source is Checksummable)^, hashed: Hash in hash,
            erased weakness: Permit[HashWeakness[hash]] )
  :   Digest in hash =

    val accumulator: Digestion^ = hashed.initialize()
    checksummable.checksum(accumulator, source)
    Digest[hash](accumulator.digest())


// The concession of a hash algorithm: MD5 and SHA-1 are cryptographically weak, and the
// checksums are not cryptographic at all; SHA-2 and BLAKE3 are `Acceptable` and need no
// permission. The checksum cases precede the catch-all, as match types are ordered.
type HashWeakness[algorithm] = algorithm match
  case Md5     => Concession.Md5
  case Sha1    => Concession.Sha1
  case Crc32   => Concession.NonCryptographic
  case Crc64   => Concession.NonCryptographic
  case Adler32 => Concession.NonCryptographic
  case Murmur3 => Concession.NonCryptographic
  case _       => Concession.Acceptable
