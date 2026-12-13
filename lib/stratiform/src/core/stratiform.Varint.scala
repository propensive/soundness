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
package stratiform

import scala.language.unsafeNulls

import anticipation.*
import contingency.*
import fulminate.*

// §4 of the BinTEL spec: variable-length unsigned integer encoding.
// Seven payload bits per byte; bit 7 set marks a continuation byte;
// bytes are emitted least-significant-first. Two properties are
// normative so that validity is a property of the bytes, not of the
// reader: the representable range is `[0, 2^64 − 1]` (an integer wider
// than that is B02), and the encoding is minimal (an overlong encoding
// such as `80 00` for zero is B02), so every integer has exactly one
// encoding — which is what makes §7's byte-determinism and the §3 value
// hash well-defined.

object Varint:

  // Result of decoding one varint from a byte stream: the value, and the
  // index *past* the last consumed byte.
  case class Decoded(value: Long, next: Int)

  // Encode a non-negative integer to its BinTEL §4 byte sequence. Long
  // accommodates every value BinTEL might emit — counts, byte lengths,
  // and keyword indices in a single schema.
  def encode(value: Long): Data =
    if value < 0L then throw IllegalArgumentException(s"varint value must be non-negative: $value")
    val buf = new scala.Array[Byte](10)
    var n = value
    var i = 0

    while n >= 0x80L do
      buf(i) = ((n & 0x7fL) | 0x80L).toByte
      n >>>= 7
      i += 1

    buf(i) = n.toByte
    val out = new scala.Array[Byte](i + 1)
    System.arraycopy(buf, 0, out, 0, i + 1)
    Universal.cast[Array[Byte]^{}](out)

  // Decode a varint from `data` starting at `offset`. Returns the decoded
  // value and the next read position. The failure kinds are the three
  // ways a byte sequence can fail §4 — truncation, width and minimality —
  // all of which the BinTEL layer reports as B02; callers wrap the
  // `Varint.Error` accordingly.
  def decode(data: Data, offset: Int): Decoded raises Varint.Error =
    var shift = 0
    var acc = 0L
    var i = offset

    while true do
      if i >= data.length then abort(Varint.Error(Varint.Error.Reason.Truncated))
      val b = data.readUnchecked(i) & 0xff

      if shift >= 64 || (shift == 63 && (b & 0x7f) > 1)
      then abort(Varint.Error(Varint.Error.Reason.Overflow))

      acc |= (b & 0x7fL) << shift
      i += 1

      if (b & 0x80) == 0 then
        // §4 minimality: a terminating byte after the first that carries
        // no payload bits is an overlong encoding.
        if i > offset + 1 && (b & 0x7f) == 0 then abort(Varint.Error(Varint.Error.Reason.Overlong))

        return Decoded(acc, i)

      shift += 7

    Decoded(0L, offset)

  // VarintError → Varint.Error
  object Error:

    object Reason:
      given communicable: Reason is Communicable =
        case Truncated => m"the varint is truncated — a continuation byte was expected"
        case Overflow  => m"the varint encodes a value that does not fit in 64 bits"
        case Overlong  => m"the varint is not minimal — its last byte carries no payload bits"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case Truncated extends Reason(1)
      case Overflow  extends Reason(2)
      case Overlong  extends Reason(3)

  case class Error(reason: Varint.Error.Reason)(using Diagnostics)
  extends fulminate.Error(118, 4, reason.number)(m"the varint is invalid because $reason")
