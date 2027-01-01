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
package anticipation

import scala.annotation.tailrec

// The encodings every program has a use for, in arithmetic alone: UTF-8, ASCII and ISO-8859-1.
// The JDK's own are as good on the JVM, and faster; but any use of a `java.nio.charset.Charset`
// links them all, with their buffers, into a Scala.js or Scala Native program (#2815).
//
// Each of these goes as far as it can through a range of one array, into a range of another, and
// says how far that was. What is malformed, and how much of it, is what the JDK says is, so that
// a text is the same on every platform: `Strings` has the whole-value forms, by platform.
@unexported
object Transcoding:
  // All of the input is read, but for a character which `last` allows to be incomplete; or the
  // output is full; and otherwise the status is the length of the malformed or unmappable input
  // which is next to be read.
  inline val Underflow = 0
  inline val Overflow  = -1

  // The positions reached in each array, and why it stopped there.
  final class Step(val read: Int, val written: Int, val status: Int)

  private inline def continuation(byte: Byte): Boolean = (byte & 0xc0) == 0x80
  private inline def high(char: Char): Boolean = (char & 0xfc00) == 0xd800
  private inline def low(char: Char): Boolean = (char & 0xfc00) == 0xdc00

  // The length of the malformed sequence at `src`, or 0 if none of its bytes yet seen is wrong.
  private def malformed(bytes: scala.Array[Byte], src: Int, end: Int, lead: Int, width: Int): Int =
    if width == 0 then 1
    else if end - src < 2 then 0
    else
      val next = bytes(src + 1) & 0xff

      val second =
        if lead == 0xe0 then next >= 0xa0 && next <= 0xbf
        else if lead == 0xf0 then next >= 0x90 && next <= 0xbf
        else if lead == 0xf4 then next >= 0x80 && next <= 0x8f
        else continuation(bytes(src + 1))

      if !second then 1
      else if width == 2 || end - src < 3 then 0
      else if !continuation(bytes(src + 2)) then 2
      else if width == 3 then if lead == 0xed && next >= 0xa0 then 3 else 0
      else if end - src < 4 || continuation(bytes(src + 3)) then 0
      else 3

  def decodeUtf8
    ( bytes: scala.Array[Byte],
      start: Int,
      end:   Int,
      chars: scala.Array[Char]^,
      first: Int,
      limit: Int,
      last:  Boolean )
  :   Step =

    @tailrec
    def recur(src: Int, dst: Int): Step =
      if src >= end then Step(src, dst, Underflow)
      else if dst >= limit then Step(src, dst, Overflow)
      else if bytes(src) >= 0 then
        chars(dst) = bytes(src).toChar
        recur(src + 1, dst + 1)
      else
        val lead = bytes(src) & 0xff

        val width =
          if lead < 0xc2 || lead > 0xf4 then 0
          else if lead < 0xe0 then 2
          else if lead < 0xf0 then 3
          else 4

        val length = malformed(bytes, src, end, lead, width)

        if length > 0 then Step(src, dst, length)
        else if end - src < width then Step(src, dst, if last then end - src else Underflow)
        else if width == 2 then
          chars(dst) = (((lead & 0x1f) << 6) | (bytes(src + 1) & 0x3f)).toChar
          recur(src + 2, dst + 1)
        else if width == 3 then
          chars(dst) =
            (((lead & 0xf) << 12) | ((bytes(src + 1) & 0x3f) << 6) | (bytes(src + 2) & 0x3f)).toChar

          recur(src + 3, dst + 1)
        else if dst + 2 > limit then Step(src, dst, Overflow)
        else
          val point =
            (((lead & 0x7) << 18) | ((bytes(src + 1) & 0x3f) << 12) |
              ((bytes(src + 2) & 0x3f) << 6) | (bytes(src + 3) & 0x3f)) - 0x10000

          chars(dst) = (0xd800 | (point >> 10)).toChar
          chars(dst + 1) = (0xdc00 | (point & 0x3ff)).toChar
          recur(src + 4, dst + 2)

    recur(start, first)

  def encodeUtf8
    ( chars: scala.Array[Char],
      start: Int,
      end:   Int,
      bytes: scala.Array[Byte]^,
      first: Int,
      limit: Int,
      last:  Boolean )
  :   Step =

    @tailrec
    def recur(src: Int, dst: Int): Step =
      if src >= end then Step(src, dst, Underflow)
      else
        val char = chars(src)

        if char < 0x80 then
          if dst >= limit then Step(src, dst, Overflow) else
            bytes(dst) = char.toByte
            recur(src + 1, dst + 1)
        else if char < 0x800 then
          if dst + 2 > limit then Step(src, dst, Overflow) else
            bytes(dst) = (0xc0 | (char >> 6)).toByte
            bytes(dst + 1) = (0x80 | (char & 0x3f)).toByte
            recur(src + 1, dst + 2)
        else if high(char) then
          if src + 1 == end then Step(src, dst, if last then 1 else Underflow)
          else if !low(chars(src + 1)) then Step(src, dst, 1)
          else if dst + 4 > limit then Step(src, dst, Overflow)
          else
            val point = (((char & 0x3ff) << 10) | (chars(src + 1) & 0x3ff)) + 0x10000
            bytes(dst) = (0xf0 | (point >> 18)).toByte
            bytes(dst + 1) = (0x80 | ((point >> 12) & 0x3f)).toByte
            bytes(dst + 2) = (0x80 | ((point >> 6) & 0x3f)).toByte
            bytes(dst + 3) = (0x80 | (point & 0x3f)).toByte
            recur(src + 2, dst + 4)
        else if low(char) then Step(src, dst, 1)
        else if dst + 3 > limit then Step(src, dst, Overflow)
        else
          bytes(dst) = (0xe0 | (char >> 12)).toByte
          bytes(dst + 1) = (0x80 | ((char >> 6) & 0x3f)).toByte
          bytes(dst + 2) = (0x80 | (char & 0x3f)).toByte
          recur(src + 1, dst + 3)

    recur(start, first)

  // The encodings of a byte to a character, whose number it is: ASCII, where `greatest` is 0x7f,
  // and ISO-8859-1, where it is 0xff.
  def decodeByte
    ( bytes:    scala.Array[Byte],
      start:    Int,
      end:      Int,
      chars:    scala.Array[Char]^,
      first:    Int,
      limit:    Int,
      greatest: Int )
  :   Step =

    @tailrec
    def recur(src: Int, dst: Int): Step =
      if src >= end then Step(src, dst, Underflow)
      else if dst >= limit then Step(src, dst, Overflow)
      else if (bytes(src) & 0xff) > greatest then Step(src, dst, 1)
      else
        chars(dst) = (bytes(src) & 0xff).toChar
        recur(src + 1, dst + 1)

    recur(start, first)

  def encodeByte
    ( chars:    scala.Array[Char],
      start:    Int,
      end:      Int,
      bytes:    scala.Array[Byte]^,
      first:    Int,
      limit:    Int,
      last:     Boolean,
      greatest: Int )
  :   Step =

    @tailrec
    def recur(src: Int, dst: Int): Step =
      if src >= end then Step(src, dst, Underflow)
      else if dst >= limit then Step(src, dst, Overflow)
      else if chars(src) <= greatest then
        bytes(dst) = chars(src).toByte
        recur(src + 1, dst + 1)
      else if !high(chars(src)) then Step(src, dst, 1)
      else if src + 1 == end then Step(src, dst, if last then 1 else Underflow)
      else Step(src, dst, if low(chars(src + 1)) then 2 else 1)

    recur(start, first)

  // Whole values, where what is malformed becomes U+FFFD in a text, and `?` in bytes. No byte
  // makes more than one character, and no character more than three bytes.

  def utf8(bytes: scala.Array[Byte], offset: Int, length: Int): String =
    val chars = new scala.Array[Char](length)

    @tailrec
    def recur(src: Int, dst: Int): String =
      val step = decodeUtf8(bytes, src, offset + length, chars, dst, length, true)

      if step.status == Underflow then new String(chars, 0, step.written) else
        chars(step.written) = '\ufffd'
        recur(step.read + step.status, step.written + 1)

    recur(offset, 0)

  def byte(bytes: scala.Array[Byte], offset: Int, length: Int, greatest: Int): String =
    val chars = new scala.Array[Char](length)

    @tailrec
    def recur(src: Int, dst: Int): String =
      val step = decodeByte(bytes, src, offset + length, chars, dst, length, greatest)

      if step.status == Underflow then new String(chars, 0, step.written) else
        chars(step.written) = '\ufffd'
        recur(step.read + 1, step.written + 1)

    recur(offset, 0)

  def utf8Bytes(string: String): Array[Byte]^{} =
    val chars = Primitive.toCharArray(string)
    val bytes = new scala.Array[Byte](chars.length*3)

    @tailrec
    def recur(src: Int, dst: Int): Array[Byte]^{} =
      val step = encodeUtf8(chars, src, chars.length, bytes, dst, bytes.length, true)

      if step.status == Underflow
      then Array.unsafeFrozen(java.util.Arrays.copyOf(bytes, step.written).nn)
      else
        bytes(step.written) = '?'
        recur(step.read + step.status, step.written + 1)

    recur(0, 0)

  def byteBytes(string: String, greatest: Int): Array[Byte]^{} =
    val chars = Primitive.toCharArray(string)
    val bytes = new scala.Array[Byte](chars.length)

    @tailrec
    def recur(src: Int, dst: Int): Array[Byte]^{} =
      val step = encodeByte(chars, src, chars.length, bytes, dst, bytes.length, true, greatest)

      if step.status == Underflow
      then Array.unsafeFrozen(java.util.Arrays.copyOf(bytes, step.written).nn)
      else
        bytes(step.written) = '?'
        recur(step.read + step.status, step.written + 1)

    recur(0, 0)
