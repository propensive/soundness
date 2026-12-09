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
package monotonous

import anticipation.*
import contingency.*
import prepositional.*
import symbolism.`+`
import zephyrine.*

// Whether hex encoding looks up a long input a vector at a time (see `Hex.Tuning`). Scalar is
// the default; `scalarHexEncoding` restores it within a scope which has imported
// `simdHexEncoding`.
package performanceTuning:
  given simdHexEncoding:   Hex.Tuning = Hex.Tuning.Simd
  given scalarHexEncoding: Hex.Tuning = Hex.Tuning.Scalar

package alphabets:
  given binaryStandard: Alphabet[Binary] = Alphabet("01", false)

  given quaternaryStandard: Alphabet[Quaternary] = Alphabet("0123", false)
  given quaternaryDnaNucleotide: Alphabet[Quaternary] = Alphabet("ATCG", false)

  given octalStandard: Alphabet[Octal] = Alphabet("01234567", false)

  given hexStrictUpperCase: Alphabet[Hex] = Alphabet("0123456789ABCDEF", false)
  given hexStrictLowerCase: Alphabet[Hex] = Alphabet("0123456789abcdef", false)

  given hexUpperCase: Alphabet[Hex] =
    Alphabet("0123456789ABCDEF", false, hexStrictLowerCase.inverse)

  given hexLowerCase: Alphabet[Hex] =
    Alphabet("0123456789abcdef", false, hexStrictUpperCase.inverse)

  given hexBioctal: Alphabet[Hex] = Alphabet("01234567cjzwfsbv", false)

  given base32StrictUpperCase: Alphabet[Base32] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZ234567=", true)

  given base32StrictLowerCase: Alphabet[Base32] =
    Alphabet("abcdefghijklmnopqrstuvwxyz234567=", true)

  given base32UpperCase: Alphabet[Base32] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZ234567=", true, base32StrictLowerCase.inverse)

  given base32LowerCase: Alphabet[Base32] =
    Alphabet("abcdefghijklmnopqrstuvwxyz234567=", true, base32StrictUpperCase.inverse)

  // The tolerance of each extended-hex alphabet is the same alphabet in the other case, which
  // neither given can supply to the other without a cycle.
  private val base32ExtendedHexStrictUpperCase: Alphabet[Base32] =
    Alphabet("0123456789ABCDEFGHIJKLMNOPQRSTUV=", true)

  private val base32ExtendedHexStrictLowerCase: Alphabet[Base32] =
    Alphabet("0123456789abcdefghijklmnopqrstuv=", true)

  given base32ExtendedHexUpperCase: Alphabet[Base32] =
    Alphabet("0123456789ABCDEFGHIJKLMNOPQRSTUV=", true, base32ExtendedHexStrictLowerCase.inverse)

  given base32ExtendedHexLowerCase: Alphabet[Base32] =
    Alphabet("0123456789abcdefghijklmnopqrstuv=", true, base32ExtendedHexStrictUpperCase.inverse)

  given base32ZBase32: Alphabet[Base32] = Alphabet("ybndrfg8ejkmcpqxot1uwisza345h769=", true)

  given base32ZBase32Unpadded: Alphabet[Base32] =
    Alphabet("ybndrfg8ejkmcpqxot1uwisza345h769", false)

  given base32Geohash: Alphabet[Base32] = Alphabet("0123456789bcdefghjkmnpqrstuvwxyz", false)
  given base32WordSafe: Alphabet[Base32] = Alphabet("23456789CFGHJMPQRVWXcfghjmpqrvwx", false)

  private val crockfordAlternatives =
    Alphabet[Base32]("0123456789abcdefghjkmnpqrstvwxyz", false).inverse +
      Map('o' -> 0, 'O' -> 0, 'i' -> 1, 'I' -> 1, 'l' -> 1, 'L' -> 1)

  given base32Crockford: Alphabet[Base32] =
    Alphabet("0123456789ABCDEFGHJKMNPQRSTVWXYZ", false, crockfordAlternatives)

  given base64Standard: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/=", true)

  given base64Unpadded: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/", false)

  given base64Url: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_", false)

  given base64Xml: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+-.", true)

  given base64Imap: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+,", false)

  given base64Yui: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789._", false)

  given base64Radix64: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/=", true)

  given base64Bcrypt: Alphabet[Base64] =
    Alphabet("./ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789", false)

  given base64Sasl: Alphabet[Base64] =
    Alphabet("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+,", false)

  given base64Uuencoding: Alphabet[Base64] =
    Alphabet("`!\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_", false)

extension (value: Text)
  def deserialize[scheme <: Serialization](using deserializable: Deserializable in scheme)
  :   Data raises Serialization.Error =

    deserializable.deserialize(value)


extension [value: Encodable in Data](value: value)
  def serialize[scheme <: Serialization](using encodable: Serializable in scheme): Text =
    encodable.encode(value.bytestream)

// The streaming forms of `serialize`/`deserialize`: base-N codecs applied as
// pull stages, in place of `via(summon[Alphabet[scheme]])`.
extension (consume stream: (Stream[Data] over Credit)^)
  def serialize[scheme <: Serialization](using Alphabet[scheme], Buffering)
  :   (Stream[Text] over Credit)^ =

    stream.via(summon[Alphabet[scheme]])

extension (consume stream: (Stream[Text] over Credit)^)
  def deserialize[scheme <: Serialization]
    ( using Alphabet[scheme], Buffering, Tactic[Serialization.Error] )
  :   (Stream[Data] over Credit)^ =

    stream.via(summon[Alphabet[scheme]])
