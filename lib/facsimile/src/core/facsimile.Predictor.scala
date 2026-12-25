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
package facsimile

import anticipation.*
import contingency.*
import gossamer.*

// The PNG (10–15) and TIFF (2) predictors of ISO 32000-2 §7.4.4.4, which decorrelate rows
// before Flate or LZW compression. Cross-reference streams are routinely predictor-encoded,
// so this sits on the critical path of opening a file.
private[facsimile] object Predictor:
  def apply(data: Data, predictor: Int, colors: Int, bits: Int, columns: Int)
  ( using Tactic[Pdf.Error] )
  :   Data =

    if predictor <= 1 then data
    else if predictor == 2 then tiff(data, colors, bits, columns)
    else if predictor >= 10 && predictor <= 15 then png(data, colors, bits, columns)
    else abort(Pdf.Error(Pdf.Error.Reason.CorruptStream(t"Predictor")))

  private def tiff(data: Data, colors: Int, bits: Int, columns: Int)(using Tactic[Pdf.Error])
  :   Data =

    if bits != 8 then abort(Pdf.Error(Pdf.Error.Reason.CorruptStream(t"Predictor"))) else
      val rowLength = colors*columns
      // The row decorrelation is undone in place, so the working copy is built exclusively
      // and frozen once at the end rather than thawed out of `data`.
      val out = Array.allocate[Byte](data.length)
      out.place(data)
      var row = 0

      while row*rowLength < data.length do
        var i = row*rowLength + colors
        val end = ((row + 1)*rowLength).min(data.length)

        while i < end do
          out(i) = (out.readUnchecked(i) + out.readUnchecked(i - colors)).toByte
          i += 1

        row += 1

      Array.freeze(out)

  private def png(data: Data, colors: Int, bits: Int, columns: Int)(using Tactic[Pdf.Error]): Data =
    val bytesPerPixel = ((colors*bits + 7)/8).max(1)
    val rowLength = (columns*colors*bits + 7)/8
    val out = DataBuilder()
    // The row being decoded and the one before it are the two halves of one array, and what is
    // exchanged after each row is where each begins.
    val rows = new scala.Array[Byte](rowLength*2)
    var previous = 0
    var current = rowLength
    var in = 0

    while in < data.length do
      val filter = data.readUnchecked(in) & 0xff
      in += 1
      val available = rowLength.min(data.length - in)
      var i = 0

      while i < available do
        rows(current + i) = data.readUnchecked(in + i)
        i += 1

      // A truncated final row is completed with zeros, as a new row would have been.
      java.util.Arrays.fill(rows, current + available, current + rowLength, 0.toByte)

      in += available

      inline def left(i: Int): Int =
        if i >= bytesPerPixel then rows(current + i - bytesPerPixel) & 0xff else 0

      inline def up(i: Int): Int = rows(previous + i) & 0xff

      inline def upLeft(i: Int): Int =
        if i >= bytesPerPixel then rows(previous + i - bytesPerPixel) & 0xff else 0

      filter match
        case 0 =>
          ()

        case 1 =>
          i = 0

          while i < rowLength do
            rows(current + i) = (rows(current + i) + left(i)).toByte
            i += 1

        case 2 =>
          i = 0

          while i < rowLength do
            rows(current + i) = (rows(current + i) + up(i)).toByte
            i += 1

        case 3 =>
          i = 0

          while i < rowLength do
            rows(current + i) = (rows(current + i) + (left(i) + up(i))/2).toByte
            i += 1

        case 4 =>
          i = 0

          while i < rowLength do
            val prediction =
              val a = left(i)
              val b = up(i)
              val c = upLeft(i)
              val p = a + b - c
              val pa = (p - a).abs
              val pb = (p - b).abs
              val pc = (p - c).abs
              if pa <= pb && pa <= pc then a else if pb <= pc then b else c

            rows(current + i) = (rows(current + i) + prediction).toByte
            i += 1

        case _ =>
          abort(Pdf.Error(Pdf.Error.Reason.CorruptStream(t"Predictor")))

      // A truncated final row yields only the bytes that were present.
      i = 0

      while i < available do
        out += rows(current + i)
        i += 1

      val swap = previous
      previous = current
      current = swap

    out.result()
