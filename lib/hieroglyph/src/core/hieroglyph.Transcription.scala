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
package hieroglyph

import java.nio as jn, jn.charset as jnc

import anticipation.*

// The two directions of an encoding, each a range at a time, from an array into another. What
// an `Encoding` gives is the JDK's, for a character set found by its name, and arithmetic for
// the three encodings which `Encoding` has as objects, on a platform where the JDK's would be
// linked into the program with every other (#2815).
//
// A `status` of `Transcoding.Underflow` or `Overflow` says that the input was all read, or the
// output is full. Any other is the length of the malformed or unmappable input next to be read,
// which the caller steps past, having written what it chooses in its place.
@unexported
object Transcription:
  trait Decoder:
    def decode
      ( bytes: scala.Array[Byte],
        start: Int,
        end:   Int,
        chars: scala.Array[Char]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step

  trait Encoder:
    // The most bytes one `Char` makes, and those which stand for what cannot be encoded.
    def worst: Int
    def replacement: Data

    def encode
      ( chars: scala.Array[Char],
        start: Int,
        end:   Int,
        bytes: scala.Array[Byte]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step

  private val question: Data = Data.fill(1)(_ => '?'.toByte)

  object Utf8 extends Decoder, Encoder:
    def worst: Int = 3
    def replacement: Data = question

    def decode
      ( bytes: scala.Array[Byte],
        start: Int,
        end:   Int,
        chars: scala.Array[Char]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step =

      Transcoding.decodeUtf8(bytes, start, end, chars, first, limit, last)

    def encode
      ( chars: scala.Array[Char],
        start: Int,
        end:   Int,
        bytes: scala.Array[Byte]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step =

      Transcoding.encodeUtf8(chars, start, end, bytes, first, limit, last)

  // ASCII, where `greatest` is 0x7f, and ISO-8859-1, where it is 0xff.
  class Single(greatest: Int) extends Decoder, Encoder:
    def worst: Int = 1
    def replacement: Data = question

    def decode
      ( bytes: scala.Array[Byte],
        start: Int,
        end:   Int,
        chars: scala.Array[Char]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step =

      Transcoding.decodeByte(bytes, start, end, chars, first, limit, greatest)

    def encode
      ( chars: scala.Array[Char],
        start: Int,
        end:   Int,
        bytes: scala.Array[Byte]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step =

      Transcoding.encodeByte(chars, start, end, bytes, first, limit, last, greatest)

  private def status(result: jnc.CoderResult): Int =
    if result.isUnderflow then Transcoding.Underflow
    else if result.isOverflow then Transcoding.Overflow
    else result.length

  // A JDK decoder, whose final call is followed by the flush that a stateful one needs.
  class JdkDecoder(charset: jnc.Charset) extends Decoder:
    private val decoder: jnc.CharsetDecoder = charset.newDecoder().nn

    def decode
      ( bytes: scala.Array[Byte],
        start: Int,
        end:   Int,
        chars: scala.Array[Char]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step =

      val in = jn.ByteBuffer.wrap(bytes, start, end - start).nn
      val out = jn.CharBuffer.wrap(chars, first, limit - first).nn
      val decoded = decoder.decode(in, out, last).nn
      val result = if last && decoded.isUnderflow then decoder.flush(out).nn else decoded
      // A decoder which keeps the bytes it has read of a character, as Android's do, may count
      // among the malformed ones some which came in an earlier buffer, and so more than are
      // left in this one.
      Transcoding.Step(in.position, out.position, status(result).min((end - in.position).max(1)))

  class JdkEncoder(charset: jnc.Charset) extends Encoder:
    private val encoder: jnc.CharsetEncoder = charset.newEncoder().nn

    def worst: Int = encoder.maxBytesPerChar.toDouble.ceil.toInt.max(1)
    def replacement: Data = Array.unsafeFrozen(encoder.replacement.nn)

    def encode
      ( chars: scala.Array[Char],
        start: Int,
        end:   Int,
        bytes: scala.Array[Byte]^,
        first: Int,
        limit: Int,
        last:  Boolean )
    :   Transcoding.Step =

      val in = jn.CharBuffer.wrap(chars, start, end - start).nn
      val out = jn.ByteBuffer.wrap(bytes, first, limit - first).nn
      val encoded = encoder.encode(in, out, last).nn
      val result = if last && encoded.isUnderflow then encoder.flush(out).nn else encoded
      Transcoding.Step(in.position, out.position, status(result))
