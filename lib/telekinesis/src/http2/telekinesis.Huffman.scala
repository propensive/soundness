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
package telekinesis

import anticipation.*
import contingency.*

import Http2.Error.Reason

// The canonical HPACK Huffman code (RFC 7541, Appendix B): for each of the 256
// byte values plus the EOS symbol (index 256), the right-aligned code and its bit
// length. Codes are most-significant-bit first.
object Huffman:
  private val codes: Array[Int]^{} = Array[Int](
    0x1ff8, 0x7fffd8, 0xfffffe2, 0xfffffe3, 0xfffffe4, 0xfffffe5, 0xfffffe6, 0xfffffe7,
    0xfffffe8, 0xffffea, 0x3ffffffc, 0xfffffe9, 0xfffffea, 0x3ffffffd, 0xfffffeb, 0xfffffec,
    0xfffffed, 0xfffffee, 0xfffffef, 0xffffff0, 0xffffff1, 0xffffff2, 0x3ffffffe, 0xffffff3,
    0xffffff4, 0xffffff5, 0xffffff6, 0xffffff7, 0xffffff8, 0xffffff9, 0xffffffa, 0xffffffb,
    0x14, 0x3f8, 0x3f9, 0xffa, 0x1ff9, 0x15, 0xf8, 0x7fa,
    0x3fa, 0x3fb, 0xf9, 0x7fb, 0xfa, 0x16, 0x17, 0x18,
    0x0, 0x1, 0x2, 0x19, 0x1a, 0x1b, 0x1c, 0x1d,
    0x1e, 0x1f, 0x5c, 0xfb, 0x7ffc, 0x20, 0xffb, 0x3fc,
    0x1ffa, 0x21, 0x5d, 0x5e, 0x5f, 0x60, 0x61, 0x62,
    0x63, 0x64, 0x65, 0x66, 0x67, 0x68, 0x69, 0x6a,
    0x6b, 0x6c, 0x6d, 0x6e, 0x6f, 0x70, 0x71, 0x72,
    0xfc, 0x73, 0xfd, 0x1ffb, 0x7fff0, 0x1ffc, 0x3ffc, 0x22,
    0x7ffd, 0x3, 0x23, 0x4, 0x24, 0x5, 0x25, 0x26,
    0x27, 0x6, 0x74, 0x75, 0x28, 0x29, 0x2a, 0x7,
    0x2b, 0x76, 0x2c, 0x8, 0x9, 0x2d, 0x77, 0x78,
    0x79, 0x7a, 0x7b, 0x7ffe, 0x7fc, 0x3ffd, 0x1ffd, 0xffffffc,
    0xfffe6, 0x3fffd2, 0xfffe7, 0xfffe8, 0x3fffd3, 0x3fffd4, 0x3fffd5, 0x7fffd9,
    0x3fffd6, 0x7fffda, 0x7fffdb, 0x7fffdc, 0x7fffdd, 0x7fffde, 0xffffeb, 0x7fffdf,
    0xffffec, 0xffffed, 0x3fffd7, 0x7fffe0, 0xffffee, 0x7fffe1, 0x7fffe2, 0x7fffe3,
    0x7fffe4, 0x1fffdc, 0x3fffd8, 0x7fffe5, 0x3fffd9, 0x7fffe6, 0x7fffe7, 0xffffef,
    0x3fffda, 0x1fffdd, 0xfffe9, 0x3fffdb, 0x3fffdc, 0x7fffe8, 0x7fffe9, 0x1fffde,
    0x7fffea, 0x3fffdd, 0x3fffde, 0xfffff0, 0x1fffdf, 0x3fffdf, 0x7fffeb, 0x7fffec,
    0x1fffe0, 0x1fffe1, 0x3fffe0, 0x1fffe2, 0x7fffed, 0x3fffe1, 0x7fffee, 0x7fffef,
    0xfffea, 0x3fffe2, 0x3fffe3, 0x3fffe4, 0x7ffff0, 0x3fffe5, 0x3fffe6, 0x7ffff1,
    0x3ffffe0, 0x3ffffe1, 0xfffeb, 0x7fff1, 0x3fffe7, 0x7ffff2, 0x3fffe8, 0x1ffffec,
    0x3ffffe2, 0x3ffffe3, 0x3ffffe4, 0x7ffffde, 0x7ffffdf, 0x3ffffe5, 0xfffff1, 0x1ffffed,
    0x7fff2, 0x1fffe3, 0x3ffffe6, 0x7ffffe0, 0x7ffffe1, 0x3ffffe7, 0x7ffffe2, 0xfffff2,
    0x1fffe4, 0x1fffe5, 0x3ffffe8, 0x3ffffe9, 0xffffffd, 0x7ffffe3, 0x7ffffe4, 0x7ffffe5,
    0xfffec, 0xfffff3, 0xfffed, 0x1fffe6, 0x3fffe9, 0x1fffe7, 0x1fffe8, 0x7ffff3,
    0x3fffea, 0x3fffeb, 0x1ffffee, 0x1ffffef, 0xfffff4, 0xfffff5, 0x3ffffea, 0x7ffff4,
    0x3ffffeb, 0x7ffffe6, 0x3ffffec, 0x3ffffed, 0x7ffffe7, 0x7ffffe8, 0x7ffffe9, 0x7ffffea,
    0x7ffffeb, 0xffffffe, 0x7ffffec, 0x7ffffed, 0x7ffffee, 0x7ffffef, 0x7fffff0, 0x3ffffee,
    0x3fffffff )

  private val lengths: Array[Int]^{} = Array[Int](
    13, 23, 28, 28, 28, 28, 28, 28,
    28, 24, 30, 28, 28, 30, 28, 28,
    28, 28, 28, 28, 28, 28, 30, 28,
    28, 28, 28, 28, 28, 28, 28, 28,
    6, 10, 10, 12, 13, 6, 8, 11,
    10, 10, 8, 11, 8, 6, 6, 6,
    5, 5, 5, 6, 6, 6, 6, 6,
    6, 6, 7, 8, 15, 6, 12, 10,
    13, 6, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7,
    8, 7, 8, 13, 19, 13, 14, 6,
    15, 5, 6, 5, 6, 5, 6, 6,
    6, 5, 7, 7, 6, 6, 6, 5,
    6, 7, 6, 5, 5, 6, 7, 7,
    7, 7, 7, 15, 11, 14, 13, 28,
    20, 22, 20, 20, 22, 22, 22, 23,
    22, 23, 23, 23, 23, 23, 24, 23,
    24, 24, 22, 23, 24, 23, 23, 23,
    23, 21, 22, 23, 22, 23, 23, 24,
    22, 21, 20, 22, 22, 23, 23, 21,
    23, 22, 22, 24, 21, 22, 23, 23,
    21, 21, 22, 21, 23, 22, 23, 23,
    20, 22, 22, 22, 23, 22, 22, 23,
    26, 26, 20, 19, 22, 23, 22, 25,
    26, 26, 26, 27, 27, 26, 24, 25,
    19, 21, 26, 27, 27, 26, 27, 24,
    21, 21, 26, 26, 28, 27, 27, 27,
    20, 24, 20, 21, 22, 21, 21, 23,
    22, 22, 25, 25, 24, 24, 26, 23,
    26, 27, 26, 26, 27, 27, 27, 27,
    27, 28, 27, 27, 27, 27, 27, 26,
    30 )

  // Encodes bytes with the HPACK Huffman code, padding the final byte with 1-bits
  // (the most-significant bits of the EOS symbol), per RFC 7541 §5.2.
  def encode(data: Data): Data =
    val buf: ByteBuf^ = ByteBuf()
    var bitBuffer = 0L
    var bitCount = 0
    var i = 0

    while i < data.length do
      val symbol = data.readUnchecked(i) & 0xff
      val code = codes.readUnchecked(symbol)
      val length = lengths.readUnchecked(symbol)
      bitBuffer = (bitBuffer << length) | (code.toLong & ((1L << length) - 1))
      bitCount += length

      while bitCount >= 8 do
        bitCount -= 8
        buf.add(((bitBuffer >>> bitCount) & 0xff).toByte)

      i += 1

    if bitCount > 0 then
      val pad = 8 - bitCount
      buf.add((((bitBuffer << pad) | ((1L << pad) - 1)) & 0xff).toByte)

    buf.data

  // The decoder is a state machine over half-bytes. A state is an internal node of the code
  // tree, the root being state 0; `transitions` holds, for each state and each of the sixteen
  // values of a half-byte, the state it leads to (the low nine bits), and above them `Emits`
  // with the symbol decoded on the way (no code is shorter than five bits, so a half-byte
  // completes one symbol at most), `Fails` if the half-byte runs into the end-of-string
  // symbol, and `Accepts` if the string may end in that state: at the root, or fewer than
  // eight one-bits past it, which is the padding RFC 7541 §5.2 allows.
  private inline val Emits = 0x200
  private inline val Fails = 0x400
  private inline val Accepts = 0x800

  private val transitions: Array[Int]^{} =
    // Children of each internal node: an internal node's index, or `-1 - symbol` for a leaf.
    val zero = new scala.Array[Int](257)
    val one = new scala.Array[Int](257)
    val padding = new scala.Array[Boolean](257)
    var nodes = 1
    var symbol = 0

    while symbol <= 256 do
      val code = codes.readUnchecked(symbol)
      val length = lengths.readUnchecked(symbol)
      var node = 0
      var bit = length - 1

      while bit >= 0 do
        val branch = if ((code >>> bit) & 1) == 0 then zero else one

        if bit == 0 then branch(node) = -1 - symbol else
          if branch(node) == 0 then
            branch(node) = nodes
            nodes += 1

          node = branch(node)

        bit -= 1

      symbol += 1

    // The states a string may end in: the root, and the seven below it along the one-bits.
    var node = 0
    var depth = 0

    while depth < 8 do
      padding(node) = true
      node = one(node)
      depth += 1

    val table = new scala.Array[Int](nodes*16)
    var state = 0

    while state < nodes do
      var half = 0

      while half < 16 do
        var node = state
        var entry = 0
        var bit = 3

        while bit >= 0 do
          val next = if ((half >>> bit) & 1) == 0 then zero(node) else one(node)

          if next < 0 then
            if next == -257 then entry |= Fails else entry |= Emits | ((-1 - next) << 12)
            node = 0
          else node = next

          bit -= 1

        table(state*16 + half) = entry | node | (if padding(node) then Accepts else 0)
        half += 1

      state += 1

    Array.unsafeFrozen(table)

  // Decodes the `length` bytes of `source` from `offset` into `target`, which must have room
  // for `length*8/5 + 1` bytes: the shortest code is five bits. The result is the count of
  // bytes decoded, or -1 if the input is not a valid Huffman string.
  private[telekinesis] def decode
    ( source: scala.Array[Byte], offset: Int, length: Int, target: scala.Array[Byte]^ )
  :   Int =

    var state = 0
    var accepts = true
    var failed = false
    var count = 0
    var index = offset
    val end = offset + length

    while index < end do
      val byte = source(index) & 0xff
      var entry = transitions.readUnchecked(state*16 + (byte >>> 4))

      if (entry & Emits) != 0 then
        target(count) = (entry >>> 12).toByte
        count += 1

      failed |= (entry & Fails) != 0
      entry = transitions.readUnchecked((entry & 0x1ff)*16 + (byte & 0xf))

      if (entry & Emits) != 0 then
        target(count) = (entry >>> 12).toByte
        count += 1

      failed |= (entry & Fails) != 0
      accepts = (entry & Accepts) != 0
      state = entry & 0x1ff
      index += 1

    if failed || !accepts then -1 else count

  // Decodes an HPACK Huffman string; the trailing padding (all one-bits, fewer than eight) is
  // accepted and discarded. The tactic is a plain using-parameter, de-sugared from `raises`.
  def decode(data: Data)(using Tactic[Http2.Error]): Data =
    val target = new scala.Array[Byte](data.length*8/5 + 1)
    val count = decode(Array.unsafeJvm(data), 0, data.length, target)
    if count < 0 then abort(Http2.Error(Reason.BadHuffman))
    Array.unsafeFrozen(java.util.Arrays.copyOf(target, count).nn)
