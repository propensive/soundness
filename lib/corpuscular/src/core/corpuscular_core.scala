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

import scala.annotation.tailrec
import scala.caps

import anticipation.*

// The standard CRC-32 (polynomial 0xedb88320, reflected), shared by gzip, PNG, ZIP and XZ.
// Three copies of this table and loop existed — in pneumatic, hallucination and zeppelin — and
// this is the one they all delegate to.
// The standard CRC-32 (polynomial 0xedb88320, reflected), shared by gzip, PNG, ZIP and XZ.
// Three copies of this table and loop existed — in pneumatic, hallucination and zeppelin — and
// this is the one they all delegate to.
//
// Each checksum is a `sealed trait ... extends Algorithm`: a marker naming the algorithm in a
// type position, so a value can be digested with `.digest[Crc32]` exactly as with
// `.digest[Md5]`. The running state lives in the companion's `Accumulator`, which implements
// `Digestion` directly — its windowed `append` is the native loop, so a streaming consumer
// feeds a reusable window with no copy. `value` reads the checksum as the integer the
// compressed-container formats write into their trailers; `digest` reads it as the big-endian
// bytes the digest framework expects.
// The big-endian bytes of a checksum's value, written into fresh scratch and frozen without a
// copy: the one allocation a checksum's `digest` makes.
private[corpuscular] object Checksum:
  @tailrec
  private def write(target: scala.Array[Byte]^, value: Long, count: Int, index: Int): Unit =
    if index < count then
      target(index) = (value >>> (8*(count - 1 - index))).toByte
      write(target, value, count, index + 1)

  def bytes(value: Long, count: Int): Data =
    val result = Array.allocate[Byte](count)
    write(result.raw, value, count, 0)
    // Fresh and never escaping before this point, so no writer can alias it.
    Array.freeze(result)

object Crc32:
  // Eight slicing tables, flattened as `table(k*256 + n)`, as `Crc64`'s are: `table(n)` is the
  // classic bytewise table, and slice `k` folds a byte that is `k` positions further into the
  // word, so eight bytes resolve in one step of eight independent lookups.
  val table: Array[Int]^{} =
    val result = Array.allocate[Int](8*256)
    var n = 0

    while n < 256 do
      var c = n
      var k = 8

      while k > 0 do
        k -= 1
        c = if (c & 1) != 0 then 0xedb88320 ^ (c >>> 1) else c >>> 1

      result(n) = c
      n += 1

    var k = 1

    while k < 8 do
      n = 0

      while n < 256 do
        val previous = result((k - 1)*256 + n)
        result(k*256 + n) = (previous >>> 8) ^ result(previous & 0xff)
        n += 1

      k += 1

    Array.freeze(result)

  // One-shot over a sequence of segments, as PNG chunks and ZIP entries need.
  def checksum(segments: Data*): Int =
    val crc = Accumulator()
    List.iterator(segments).foreach(crc.append(_))
    crc.value.toInt

  def apply(): Accumulator^ = Accumulator()

  // The running form, for streaming compressors. Mutable state, so each use makes a fresh one.
  final class Accumulator extends Digestion:
    private var v: Int = 0

    // `Digestion`'s two `append`s delegate to the native `update` loop below, which takes the
    // JVM array directly: `Array.unsafeJvm` is a view, not a copy, so the windowed path stays
    // allocation-free — the property a streaming consumer feeding a reusable window needs.
    update def append(bytes: Data): Unit = update(Array.unsafeJvm(bytes), 0, bytes.length)

    override update def append(array: Array[Byte]^{caps.any.rd}, start: Int, count: Int): Unit =
      update(Array.unsafeJvm(array), start, count)

    // The form pneumatic's `FlateChecksum` drives, kept as the primitive.
    update def update(buffer: scala.Array[Byte]^{caps.any.rd}, index0: Int, length0: Int): Unit =
      v = Kernel.crc32(buffer, index0, length0, v)

    update def reset(): Unit = v = 0
    def value: Long = v.toLong & 0xffffffffL

    // Written into fresh scratch and frozen, so the digest allocates nothing but its result.
    update def digest(): Data = Checksum.bytes(v.toLong, 4)

sealed trait Crc32 extends Algorithm:
  type Bits = 32

object Crc64:
  // Eight slicing tables, flattened as `table(k*256 + n)`: `table(n)` is the classic bytewise
  // table, and slice `k` folds a byte that is `k` positions further into the word. The
  // bytewise loop is a serial dependency chain of one table lookup per byte and runs at a few
  // hundred MB/s; slicing-by-eight (Intel's method, which XZ Utils and xz-java both use)
  // consumes eight bytes per step with eight independent lookups, three to four times faster.
  val table: Array[Long]^{} =
    val poly = 0xc96c5795d7870f42L
    val result = Array.allocate[Long](8*256)
    var n = 0

    while n < 256 do
      var c = n.toLong
      var k = 8

      while k > 0 do
        k -= 1
        c = if (c & 1L) != 0 then (c >>> 1) ^ poly else c >>> 1

      result(n) = c
      n += 1

    var k = 1

    while k < 8 do
      n = 0

      while n < 256 do
        val previous = result((k - 1)*256 + n)
        result(k*256 + n) = (previous >>> 8) ^ result((previous & 0xff).toInt)
        n += 1

      k += 1

    Array.freeze(result)

  def apply(): Accumulator^ = Accumulator()

  final class Accumulator extends Digestion:
    private var v: Long = -1L

    // `Digestion`'s two `append`s delegate to the native `update` loop below, which takes the
    // JVM array directly: `Array.unsafeJvm` is a view, not a copy, so the windowed path stays
    // allocation-free — the property a streaming consumer feeding a reusable window needs.
    update def append(bytes: Data): Unit = update(Array.unsafeJvm(bytes), 0, bytes.length)

    override update def append(array: Array[Byte]^{caps.any.rd}, start: Int, count: Int): Unit =
      update(Array.unsafeJvm(array), start, count)

    // The form pneumatic's `FlateChecksum` drives, kept as the primitive.
    update def update(buffer: scala.Array[Byte]^{caps.any.rd}, index0: Int, length0: Int): Unit =
      v = Kernel.crc64(buffer, index0, length0, v)

    update def reset(): Unit = v = -1L
    def value: Long = ~v

    update def digest(): Data = Checksum.bytes(~v, 8)

// CRC-64, in the ECMA-182 form XZ uses (polynomial 0xc96c5795d7870f42, reflected). The JDK has
// no CRC-64, so only the Soundness provider offers it.
sealed trait Crc64 extends Algorithm:
  type Bits = 64

object Adler32:
  private[corpuscular] final val Base = 65521 // largest prime smaller than 65536
  private[corpuscular] final val Run = 5552

  def apply(): Accumulator^ = Accumulator()

  final class Accumulator extends Digestion:
    private var s1: Long = 1L
    private var s2: Long = 0L

    // `Digestion`'s two `append`s delegate to the native `update` loop below, which takes the
    // JVM array directly: `Array.unsafeJvm` is a view, not a copy, so the windowed path stays
    // allocation-free — the property a streaming consumer feeding a reusable window needs.
    update def append(bytes: Data): Unit = update(Array.unsafeJvm(bytes), 0, bytes.length)

    override update def append(array: Array[Byte]^{caps.any.rd}, start: Int, count: Int): Unit =
      update(Array.unsafeJvm(array), start, count)

    // The form pneumatic's `FlateChecksum` drives, kept as the primitive.
    update def update(buffer: scala.Array[Byte]^{caps.any.rd}, index0: Int, length0: Int): Unit =
      val sums = Kernel.adler32(buffer, index0, length0, (s2 << 32) | s1)
      s1 = sums & 0xffffffffL
      s2 = sums >>> 32

    update def reset(): Unit =
      s1 = 1L
      s2 = 0L

    def value: Long = (s2 << 16) | s1

    update def digest(): Data = Checksum.bytes(((s2 << 16) | s1).toLong, 4)

// Adler-32, the zlib wrapper's checksum.
sealed trait Adler32 extends Algorithm:
  type Bits = 32
