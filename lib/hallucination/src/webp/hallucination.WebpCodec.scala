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
package hallucination

import java.io as ji

import anticipation.*
import contingency.*
import zephyrine.*
import Raster.Error.Reason

// A pure-Scala WebP codec, ported from image-rs/image-webp (MIT/Apache-2.0). This phase decodes
// simple (non-extended) lossless VP8L images; lossy VP8 and extended VP8X images raise
// `UnsupportedVariant` until later phases. Unlike the other formats, WebP has no `javax.imageio`
// support, so this codec is selected on every platform, including the JVM.
private[hallucination] object WebpCodec:
  // The RIFF container signature: "RIFF", a size, then "WEBP".
  def isWebp(data: Data): Boolean =
    data.length >= 12 && fourcc(data, 0) == "RIFF" && fourcc(data, 8) == "WEBP"

  def encode(raster: Raster): Data = WebpEncoder.encode(raster)

  // Lossy VP8 encoding at the given quality (0–100). Wraps the VP8 bitstream in a simple container.
  def encodeLossy(raster: Raster, quality: Int): Data =
    val frame = Vp8Encoder.encode(raster, quality)
    val out = ji.ByteArrayOutputStream()

    def fourcc(text: String): Unit = text.stdlib.foreach: char => out.write(char.toInt)

    def u32(value: Int): Unit =
      out.write(value & 0xff); out.write((value >>> 8) & 0xff)
      out.write((value >>> 16) & 0xff); out.write((value >>> 24) & 0xff)

    val padded = frame.length + (frame.length & 1)
    fourcc("RIFF")
    u32(padded + 12)
    fourcc("WEBP")
    fourcc("VP8 ")
    u32(frame.length)
    out.write(Array.unsafeJvm(frame))
    if (frame.length & 1) == 1 then out.write(0)
    Array.unsafeFrozen(out.toByteArray.nn)

  def decode(data: Data): Raster raises Raster.Error =
    try
      if data.length < 12 || fourcc(data, 0) != "RIFF" || fourcc(data, 8) != "WEBP"
      then abort(Raster.Error(Webp(), Reason.BadSignature))

      // The first chunk after the "WEBP" fourcc determines the image kind.
      val chunk = fourcc(data, 12)
      val chunkStart = 20

      chunk match
        case "VP8L" =>
          val chunkSize = data.i32(16)
          val reader = WebpBitReader(data, chunkStart, chunkStart + chunkSize)
          val (width, height, rgba) = WebpLossless.decode(reader)
          raster(width, height, rgba)

        case "VP8 " =>
          val chunkSize = data.i32(16)
          lossy(Vp8Decoder.decode(data, chunkStart, chunkStart + chunkSize))

        case "VP8X" =>
          val chunkSize = data.i32(16)
          val riffEnd = (8 + data.i32(4)).min(data.length)
          WebpExtended.decode(data, chunkStart, chunkStart + chunkSize, riffEnd)

        case _ =>
          abort(Raster.Error(Webp(), Reason.BadSignature))

    // Two cases, and not one of a union of the two: Scala.js catches such a union as whatever
    // its members share, which is every `RuntimeException`, and an `abort` within is one
    // (propensive/proscala#158).
    catch
      case _: IndexOutOfBoundsException  => abort(Raster.Error(Webp(), Reason.Truncated))
      case _: NegativeArraySizeException => abort(Raster.Error(Webp(), Reason.Truncated))

  // Builds an opaque RGB raster from a decoded VP8 lossy frame.
  private def lossy(frame: Vp8Frame): Raster =
    val rgb = Vp8Yuv.toRgb(frame)
    Raster.build(frame.width, frame.height, Descriptor.rgb)(rgb(_).toLong & 0xffffff)

  // Builds an RGBA raster from the decoded, un-transformed byte buffer (in RGBA order).
  private def raster(width: Int, height: Int, rgba: scala.Array[Byte]): Raster =
    Raster.build(width, height, Descriptor.rgba): index =>
      (rgba(index*4) & 0xffL) << 24 | (rgba(index*4 + 1) & 0xffL) << 16 |
        (rgba(index*4 + 2) & 0xffL) << 8 | (rgba(index*4 + 3) & 0xffL)

  // The four bytes of a chunk's name as four characters, each the character of its byte. No
  // charset reads them: a name is ASCII, and a byte which is not is no part of any name, where
  // a decoder would have to say what it made of one.
  private def fourcc(data: Data, offset: Int): String =
    String
      ( scala.Array
          ( (data.readUnchecked(offset) & 0xff).toChar,
            (data.readUnchecked(offset + 1) & 0xff).toChar,
            (data.readUnchecked(offset + 2) & 0xff).toChar,
            (data.readUnchecked(offset + 3) & 0xff).toChar ) )
