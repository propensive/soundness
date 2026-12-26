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

import scala.annotation.targetName

import anticipation.*
import gastronomy.Permit
import gastronomy.Signing
import prepositional.*

object SymmetricKey:
  // Making a key for a weak cipher needs the permit that using it needs: a key which may
  // not be used should not be created, stored or sent either.
  def generate[cipher <: Cipher & Symmetric]()
    ( using cipher: cipher, cloak: Cloak^, erased weakness: Permit[Weakness[cipher]] )
  :   Cloaked[SymmetricKey[cipher], {cloak}] =

    // `Cloak.cloak` zeroes the array it is given, so it gets its own exclusive copy of the
    // key: a frozen `Data` cannot be written through. The provider's own copy is left to
    // the collector, as the JDK's internal key objects already are; a `genKey` returning
    // exclusive material, consumed by `cloak`, is the follow-up that removes the copy.
    val key = cipher.genKey()
    val material: Array[Byte]^ = Array.allocate[Byte](key.length)
    material.place(key)
    new SymmetricKey(cloak.cloak(material.raw))

  // Adopt externally-supplied key material — for example a key produced by a key-
  // derivation function — as a symmetric key, in contrast to `generate`'s fresh random
  // key. The bytes must be a valid key length for the cipher; an invalid length surfaces
  // when the key is used (as a `Crypto.Error` on decryption). The input is immutable, so
  // the caller's copy cannot be zeroed: the cloak stores its own copy, and the caller
  // should prefer the `Array[Byte]` overload where the material is mutable. Defining
  // `apply` suppresses the synthetic constructor proxy, so these are the sole
  // `SymmetricKey(bytes)` constructors.
  def apply[cipher <: Cipher](bytes: Data)(using cloak: Cloak^)
  :   Cloaked[SymmetricKey[cipher], {cloak}] =

    new SymmetricKey(cloak.cloak(bytes.stdlib.to(scala.Array)))

  // Adopt externally-supplied key material from a mutable array, which is zeroed as it is
  // cloaked, leaving the cloaked copy as the only key material. (The `@targetName`
  // disambiguates from the `Data` overload, with which it clashes after erasure.)
  @targetName("applyMutable")
  def apply[cipher <: Cipher](bytes: scala.Array[Byte])(using cloak: Cloak^)
  :   Cloaked[SymmetricKey[cipher], {cloak}] =

    new SymmetricKey(cloak.cloak(bytes))

class SymmetricKey[cipher <: Cipher](private[enigmatic] override val secret: Secret^)
extends PrivateKey[cipher](secret):
  def verify[value: Encodable in Data](value: value, signature: Signature[cipher])
    ( using signing: cipher & Signing, erased weakness: Permit.Processing[Weakness[cipher]] )
  :   Boolean =

    // Not `public.verify`: a symmetric key's "public key" is the key itself, and `public` would
    // hand back a view of the uncloaked bytes that the cloak has zeroed by the time it returns.
    secret.uncloak: bytes =>
      val encodable = summon[value is Encodable in Data]
      // [live-view] lent to a call which is trusted not to keep it, and zeroed after (#2901)
      signing.verify(encodable.encode(value), signature.bytes, Array.unsafeFrozen(bytes))

  // The immutable `Data` in the result outlives the cloak's zeroing, which is why obtaining
  // it demands the explicit `Divulgence` token. This replaces the former `Encodable` given,
  // which serialized the key material silently.
  def data(reveal: Divulgence.type): Data = secret.uncloak: bytes => Array.unsafeFrozen(bytes.clone)
