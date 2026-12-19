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
package corpuscular

import scala.caps

// The loops of the checksums, for the Scala.js and Scala Native crosses: a byte at a time, and
// for CRC-32 eight bytes through eight slicing tables. The JVM twin in `src/core-jvm` reads
// words, and does arithmetic on `Long`s which Scala.js would be slower for.
private[corpuscular] object Kernel:
  // CRC-32 of `length` bytes from `index`, continuing from the checksum `value`.
  def crc32
    ( buffer: scala.Array[Byte]^{caps.any.rd},
      index0: Int,
      length0: Int,
      value:  Int )
  :   Int =

    val table = Crc32.table
    var index = index0
    var length = length0
    var c = ~value

    // Eight bytes at a time: the first four folded into the register, then all eight
    // resolved through their own slices in one step. Every lookup is a slice's base, `k*256`
    // for `k` below eight, plus a value masked to a byte: below the table's 2048 entries.
    while length >= 8 do
      val low =
        c ^ ((buffer(index) & 0xff) | ((buffer(index + 1) & 0xff) << 8) |
          ((buffer(index + 2) & 0xff) << 16) | ((buffer(index + 3) & 0xff) << 24))

      c =
        table.readUnchecked(7*256 + (low & 0xff)) ^
          table.readUnchecked(6*256 + ((low >>> 8) & 0xff)) ^
          table.readUnchecked(5*256 + ((low >>> 16) & 0xff)) ^
          table.readUnchecked(4*256 + (low >>> 24)) ^
          table.readUnchecked(3*256 + (buffer(index + 4) & 0xff)) ^
          table.readUnchecked(2*256 + (buffer(index + 5) & 0xff)) ^
          table.readUnchecked(256 + (buffer(index + 6) & 0xff)) ^
          table.readUnchecked(buffer(index + 7) & 0xff)

      index += 8
      length -= 8

    while length > 0 do
      length -= 1
      c = table.readUnchecked((c ^ buffer(index)) & 0xff) ^ (c >>> 8)
      index += 1

    ~c

  // CRC-64 of `length` bytes from `index`, continuing from the register `value`, which is
  // not complemented here.
  def crc64(buffer: scala.Array[Byte]^{caps.any.rd}, index0: Int, length0: Int, value: Long)
  :   Long =

    val table = Crc64.table
    var index = index0
    var length = length0
    var c = value

    // Eight bytes at a time: fold the next little-endian word into the register, then
    // resolve every byte of it through its own slice in one step.
    while length >= 8 do
      val low =
        (buffer(index) & 0xff) | ((buffer(index + 1) & 0xff) << 8) |
          ((buffer(index + 2) & 0xff) << 16) | ((buffer(index + 3) & 0xff) << 24)

      val high =
        (buffer(index + 4) & 0xff) | ((buffer(index + 5) & 0xff) << 8) |
          ((buffer(index + 6) & 0xff) << 16) | ((buffer(index + 7) & 0xff) << 24)

      c ^= (low.toLong & 0xffffffffL) | (high.toLong << 32)

      c =
        table.readUnchecked(7*256 + (c & 0xff).toInt) ^
          table.readUnchecked(6*256 + ((c >>> 8) & 0xff).toInt) ^
          table.readUnchecked(5*256 + ((c >>> 16) & 0xff).toInt) ^
          table.readUnchecked(4*256 + ((c >>> 24) & 0xff).toInt) ^
          table.readUnchecked(3*256 + ((c >>> 32) & 0xff).toInt) ^
          table.readUnchecked(2*256 + ((c >>> 40) & 0xff).toInt) ^
          table.readUnchecked(256 + ((c >>> 48) & 0xff).toInt) ^
          table.readUnchecked((c >>> 56).toInt)

      index += 8
      length -= 8

    while length > 0 do
      length -= 1
      c = table.readUnchecked(((c ^ buffer(index)) & 0xff).toInt) ^ (c >>> 8)
      index += 1

    c

  // Adler-32 of `length` bytes from `index`, continuing from `sums`: the sum of the bytes in
  // the low half, and the sum of those sums in the high.
  def adler32(buffer: scala.Array[Byte]^{caps.any.rd}, index0: Int, length0: Int, sums: Long)
  :   Long =

    var index = index0
    var length = length0
    var s1 = sums & 0xffffffffL
    var s2 = sums >>> 32

    // The sums are reduced once per `Run` bytes rather than twice per byte: `Run` is zlib's
    // NMAX, the most bytes after which `s2` cannot overflow 32 bits from below `Base`.
    while length > 0 do
      val end = index + (if length < Adler32.Run then length else Adler32.Run)
      length -= end - index

      while index < end do
        s1 += buffer(index) & 0xff
        s2 += s1
        index += 1

      s1 %= Adler32.Base
      s2 %= Adler32.Base

    (s2 << 32) | s1
