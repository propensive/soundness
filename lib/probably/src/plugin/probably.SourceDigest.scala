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
package probably

import java.nio.charset.StandardCharsets

// The digest of a source's text which heads its index of tests: BLAKE3, of the text as UTF-8,
// as 64 lower-case hex digits, which is how the tools that read the index name a text.
//
// BLAKE3 is written out here, in its plain form of one block at a time, because the plugin is
// built before every library it is compiled into, Gastronomy among them, and the JDK has no
// BLAKE3 of its own. A source is small, and is digested once for each time it is compiled.
object SourceDigest:
  private val initial: Array[Int] =
    Array
      ( 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab,
        0x5be0cd19 )

  private val permutation: Array[Int] = Array(2, 6, 3, 10, 7, 0, 4, 13, 1, 11, 12, 5, 9, 14, 15, 8)

  private inline val chunkStart = 1
  private inline val chunkEnd   = 2
  private inline val parent     = 4
  private inline val root       = 8
  private inline val chunkSize  = 1024
  private inline val blockSize  = 64

  def apply(text: String): String = hex(digest(text.getBytes(StandardCharsets.UTF_8).nn))

  // The 32 bytes of the digest of some bytes.
  def digest(bytes: Array[Byte]): Array[Byte] =
    val words: Array[Int] = subtree(bytes, 0, bytes.length, 0L, true)
    val result = new Array[Byte](32)
    var index = 0

    while index < 8 do
      val word = words(index)
      result(index*4) = word.toByte
      result(index*4 + 1) = (word >>> 8).toByte
      result(index*4 + 2) = (word >>> 16).toByte
      result(index*4 + 3) = (word >>> 24).toByte
      index += 1

    result

  private def hex(bytes: Array[Byte]): String =
    val builder = new StringBuilder
    bytes.foreach { byte => builder.append(String.format("%02x", Byte.box(byte))) }
    scala.Universal.toString(builder)

  // The chaining value of a run of bytes which begins at a chunk's boundary, of which the
  // first chunk is numbered `counter`: that of the chunk, if it is one or less, and otherwise
  // that of its two halves, of which the left has as many chunks as the greatest power of two
  // which leaves the right with a byte.
  private def subtree(bytes: Array[Byte], offset: Int, length: Int, counter: Long, last: Boolean)
  :   Array[Int] =

    if length <= chunkSize then chunk(bytes, offset, length, counter, last) else
      val chunks: Int = Integer.highestOneBit((length - 1)/chunkSize)
      val left: Int = chunks*chunkSize
      val block = new Array[Int](16)
      System.arraycopy(subtree(bytes, offset, left, counter, false), 0, block, 0, 8)

      System.arraycopy
        ( subtree(bytes, offset + left, length - left, counter + chunks, false), 0, block, 8, 8 )

      compress(initial, block, 0L, blockSize, if last then parent | root else parent)

  private def chunk(bytes: Array[Byte], offset: Int, length: Int, counter: Long, last: Boolean)
  :   Array[Int] =

    val blocks: Int = if length == 0 then 1 else (length + blockSize - 1)/blockSize
    var value: Array[Int] = initial
    var index = 0

    while index < blocks do
      val start = index*blockSize
      val size = Math.min(blockSize, length - start)
      val block = new Array[Int](16)
      var position = 0

      while position < size do
        block(position >> 2) |= (bytes(offset + start + position) & 0xff) << ((position & 3)*8)
        position += 1

      var flags = 0
      if index == 0 then flags |= chunkStart
      if index == blocks - 1 then flags |= (if last then chunkEnd | root else chunkEnd)
      value = compress(value, block, counter, size, flags)
      index += 1

    value

  // The compression function, as far as the eight words of a chaining value.
  private def compress
    ( value: Array[Int], block: Array[Int], counter: Long, size: Int, flags: Int )
  :   Array[Int] =

    val state = new Array[Int](16)
    System.arraycopy(value, 0, state, 0, 8)
    System.arraycopy(initial, 0, state, 8, 4)
    state(12) = counter.toInt
    state(13) = (counter >>> 32).toInt
    state(14) = size
    state(15) = flags

    var message: Array[Int] = block
    var round = 0

    def mix(a: Int, b: Int, c: Int, d: Int, x: Int, y: Int): Unit =
      state(a) = state(a) + state(b) + x
      state(d) = Integer.rotateRight(state(d) ^ state(a), 16)
      state(c) = state(c) + state(d)
      state(b) = Integer.rotateRight(state(b) ^ state(c), 12)
      state(a) = state(a) + state(b) + y
      state(d) = Integer.rotateRight(state(d) ^ state(a), 8)
      state(c) = state(c) + state(d)
      state(b) = Integer.rotateRight(state(b) ^ state(c), 7)

    while round < 7 do
      mix(0, 4, 8, 12, message(0), message(1))
      mix(1, 5, 9, 13, message(2), message(3))
      mix(2, 6, 10, 14, message(4), message(5))
      mix(3, 7, 11, 15, message(6), message(7))
      mix(0, 5, 10, 15, message(8), message(9))
      mix(1, 6, 11, 12, message(10), message(11))
      mix(2, 7, 8, 13, message(12), message(13))
      mix(3, 4, 9, 14, message(14), message(15))

      val permuted = new Array[Int](16)
      var index = 0

      while index < 16 do
        permuted(index) = message(permutation(index))
        index += 1

      message = permuted
      round += 1

    val result = new Array[Int](8)
    var index = 0

    while index < 8 do
      result(index) = state(index) ^ state(index + 8)
      index += 1

    result
