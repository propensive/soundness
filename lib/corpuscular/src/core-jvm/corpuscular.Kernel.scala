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

// The loops of the checksums, for the JVM, which reads eight bytes as one word through a
// byte-array view `VarHandle` and has registers and load ports to spare. The twin in
// `src/core-portable` serves the Scala.js and Scala Native crosses with the plain loops: they
// have no `java.lang.invoke`, and on Scala.js a `Long` is a pair of numbers, which the
// arithmetic here would be slower for.
//
// The slicing tables and the handle are static fields of the class, which is what `@static`
// is for and why the object has a class beside it: the JIT takes a `static final` array for a
// constant, and a field of an object for a variable, and the CRC loop is more than twice as
// fast when its thirty-two lookups a step are into a table it knows.
private[corpuscular] object Kernel:
  @scala.annotation.static
  private val Handle: java.lang.invoke.VarHandle =
    // `Class.forName("[J")` rather than `classOf[Array[Long]]`: under capture checking the
    // latter's type does not adapt to the JDK signature's wildcard.
    java.lang.invoke.MethodHandles
    . byteArrayViewVarHandle(Class.forName("[J").nn, java.nio.ByteOrder.LITTLE_ENDIAN)
    . nn

  // `Crc32.table`'s slices, and those beyond them made the same way: slice `k` is slice
  // `k - 1` carried one byte on.
  @scala.annotation.static
  private val Slicing: Array[Int]^{} =
    val result = Array.allocate[Int](Depth*256)
    var n = 0

    while n < 8*256 do
      result(n) = Crc32.table.readUnchecked(n)
      n += 1

    while n < Depth*256 do
      val previous = result(n - 256)
      result(n) = (previous >>> 8) ^ result(previous & 0xff)
      n += 1

    Array.freeze(result)

  // `Crc64.table`'s slices, extended as `Slicing` is.
  @scala.annotation.static
  private val Slicing64: Array[Long]^{} =
    val result = Array.allocate[Long](Depth*256)
    var n = 0

    while n < 8*256 do
      result(n) = Crc64.table.readUnchecked(n)
      n += 1

    while n < Depth*256 do
      val previous = result(n - 256)
      result(n) = (previous >>> 8) ^ result((previous & 0xff).toInt)
      n += 1

    Array.freeze(result)

  // How many the loop here has: the eight a word is resolved through, and, last, the eight
  // that carry a word `Braids` words further.
  private inline val Depth = 32
  private inline val Braids = 4
  private inline val Low = 0xffffffffL

  // Eight bytes as a little-endian word. The cast erases the parameter's read capability: the
  // signature-polymorphic `get` accepts only a capture-free array, and it does nothing but read.
  private def word(bytes: scala.Array[Byte]^{caps.any.rd}, index: Int): Long =
    Handle.get(Universal.cast[scala.Array[Byte]^{}](bytes), index)

  // A word carried past the eight bytes it was read from and `first/256` bytes more: its
  // lowest byte, the earliest in the input, through the furthest slice. Every lookup is a
  // slice's base, below `Depth*256`, plus a value masked to a byte.
  private inline def carry(first: Int, word: Long): Int =
    Slicing.readUnchecked(first + 7*256 + (word & 0xff).toInt) ^
      Slicing.readUnchecked(first + 6*256 + ((word >>> 8) & 0xff).toInt) ^
      Slicing.readUnchecked(first + 5*256 + ((word >>> 16) & 0xff).toInt) ^
      Slicing.readUnchecked(first + 4*256 + ((word >>> 24) & 0xff).toInt) ^
      Slicing.readUnchecked(first + 3*256 + ((word >>> 32) & 0xff).toInt) ^
      Slicing.readUnchecked(first + 2*256 + ((word >>> 40) & 0xff).toInt) ^
      Slicing.readUnchecked(first + 256 + ((word >>> 48) & 0xff).toInt) ^
      Slicing.readUnchecked(first + (word >>> 56).toInt)

  // CRC-32 of `length` bytes from `index`, continuing from the checksum `value`.
  //
  // A register which depends on the last word read is a chain one word long, and the
  // processor waits on it. Here four registers each take every fourth word, and each is
  // carried four words on by slices made for that distance, so four chains run side by side
  // (the braiding of zlib's `crc32_braid`). They are brought together over the last four
  // words, each register joining as the single chain reaches its word.
  def crc32
    ( buffer: scala.Array[Byte]^{caps.any.rd},
      index0: Int,
      length0: Int,
      value:  Int )
  :   Int =

    var index = index0
    var length = length0
    var c = ~value

    if length >= 16*Braids then
      var c0 = c
      var c1 = 0
      var c2 = 0
      var c3 = 0

      // Each step reads 32 bytes from `index`, and leaves 32 or more for the joining below.
      while length >= 16*Braids do
        val w0 = word(buffer, index) ^ (c0 & Low)
        val w1 = word(buffer, index + 8) ^ (c1 & Low)
        val w2 = word(buffer, index + 16) ^ (c2 & Low)
        val w3 = word(buffer, index + 24) ^ (c3 & Low)
        c0 = carry(8*(Braids - 1)*256, w0)
        c1 = carry(8*(Braids - 1)*256, w1)
        c2 = carry(8*(Braids - 1)*256, w2)
        c3 = carry(8*(Braids - 1)*256, w3)
        index += 8*Braids
        length -= 8*Braids

      c = carry(0, word(buffer, index) ^ (c0 & Low))
      c = carry(0, word(buffer, index + 8) ^ ((c ^ c1) & Low))
      c = carry(0, word(buffer, index + 16) ^ ((c ^ c2) & Low))
      c = carry(0, word(buffer, index + 24) ^ ((c ^ c3) & Low))
      index += 8*Braids
      length -= 8*Braids

    // Eight bytes remain at each step, read from `index`.
    while length >= 8 do
      c = carry(0, word(buffer, index) ^ (c & Low))
      index += 8
      length -= 8

    while length > 0 do
      length -= 1
      c = Slicing.readUnchecked((c ^ buffer(index)) & 0xff) ^ (c >>> 8)
      index += 1

    ~c

  // As `carry`, for CRC-64, whose register is a whole word.
  private inline def carry64(first: Int, word: Long): Long =
    Slicing64.readUnchecked(first + 7*256 + (word & 0xff).toInt) ^
      Slicing64.readUnchecked(first + 6*256 + ((word >>> 8) & 0xff).toInt) ^
      Slicing64.readUnchecked(first + 5*256 + ((word >>> 16) & 0xff).toInt) ^
      Slicing64.readUnchecked(first + 4*256 + ((word >>> 24) & 0xff).toInt) ^
      Slicing64.readUnchecked(first + 3*256 + ((word >>> 32) & 0xff).toInt) ^
      Slicing64.readUnchecked(first + 2*256 + ((word >>> 40) & 0xff).toInt) ^
      Slicing64.readUnchecked(first + 256 + ((word >>> 48) & 0xff).toInt) ^
      Slicing64.readUnchecked(first + (word >>> 56).toInt)

  // CRC-64 of `length` bytes from `index`, continuing from the register `value`, which is
  // not complemented here. Braided as `crc32` is: a register covers the whole of the word it
  // is folded into, so nothing is masked.
  def crc64(buffer: scala.Array[Byte]^{caps.any.rd}, index0: Int, length0: Int, value: Long)
  :   Long =

    var index = index0
    var length = length0
    var c = value

    if length >= 16*Braids then
      var c0 = c
      var c1 = 0L
      var c2 = 0L
      var c3 = 0L

      // Each step reads 32 bytes from `index`, and leaves 32 or more for the joining below.
      while length >= 16*Braids do
        val w0 = word(buffer, index) ^ c0
        val w1 = word(buffer, index + 8) ^ c1
        val w2 = word(buffer, index + 16) ^ c2
        val w3 = word(buffer, index + 24) ^ c3
        c0 = carry64(8*(Braids - 1)*256, w0)
        c1 = carry64(8*(Braids - 1)*256, w1)
        c2 = carry64(8*(Braids - 1)*256, w2)
        c3 = carry64(8*(Braids - 1)*256, w3)
        index += 8*Braids
        length -= 8*Braids

      c = carry64(0, word(buffer, index) ^ c0)
      c = carry64(0, word(buffer, index + 8) ^ c ^ c1)
      c = carry64(0, word(buffer, index + 16) ^ c ^ c2)
      c = carry64(0, word(buffer, index + 24) ^ c ^ c3)
      index += 8*Braids
      length -= 8*Braids

    // Eight bytes remain at each step, read from `index`.
    while length >= 8 do
      c = carry64(0, word(buffer, index) ^ c)
      index += 8
      length -= 8

    while length > 0 do
      length -= 1
      c = Slicing64.readUnchecked(((c ^ buffer(index)) & 0xff).toInt) ^ (c >>> 8)
      index += 1

    c

  private inline val Lanes = 0x00ff00ff00ff00ffL
  private inline val Ones  = 0x0001000100010001L
  private inline val Even  = 0x0008000600040002L
  private inline val Odd   = 0x0007000500030001L

  // Adler-32 of `length` bytes from `index`, continuing from `sums`: the sum of the bytes in
  // the low half, and the sum of those sums in the high.
  //
  // Sixteen bytes a step, as two words. A word's alternate bytes are spread into four
  // sixteen-bit lanes, and one multiplication adds them in its top lane: by `Ones` for their
  // sum, and by the weights 8 down to 1 for what they add to the sum of sums, each byte
  // counted once for itself and once for every byte after it in the word. No lane overflows:
  // the largest is 255 × 36.
  def adler32(buffer: scala.Array[Byte]^{caps.any.rd}, index0: Int, length0: Int, sums: Long)
  :   Long =

    var index = index0
    var length = length0
    var s1 = sums & Low
    var s2 = sums >>> 32

    // The sums are reduced once per `Run` bytes rather than twice per byte: `Run` is zlib's
    // NMAX, the most bytes after which `s2` cannot overflow 32 bits from below `Base`.
    while length > 0 do
      val end = index + (if length < Adler32.Run then length else Adler32.Run)
      length -= end - index

      // Sixteen bytes remain before `end` at each step.
      while index + 16 <= end do
        val w = word(buffer, index)
        val x = word(buffer, index + 8)
        val e = w & Lanes
        val o = (w >>> 8) & Lanes
        val f = x & Lanes
        val p = (x >>> 8) & Lanes
        val first = ((e + o)*Ones) >>> 48
        val second = ((f + p)*Ones) >>> 48
        s2 += 16*s1 + 8*first + ((e*Even + o*Odd) >>> 48) + ((f*Even + p*Odd) >>> 48)
        s1 += first + second
        index += 16

      while index < end do
        s1 += buffer(index) & 0xff
        s2 += s1
        index += 1

      s1 %= Adler32.Base
      s2 %= Adler32.Base

    (s2 << 32) | s1

private[corpuscular] final class Kernel
