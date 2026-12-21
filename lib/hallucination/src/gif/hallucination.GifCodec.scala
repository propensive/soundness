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

import scala.collection.mutable as scm

import anticipation.*
import contingency.*
import denominative.*
import rudiments.*
import rudiments.Scribe.apply
import vacuous.*
import zephyrine.*
import Raster.Error.Reason

// A pure-Scala GIF codec. Decoding reads GIF87a and GIF89a, with global and local colour
// tables, interlacing and transparency, compositing the first frame onto the logical screen
// (later animation frames are ignored). Encoding writes a single GIF89a frame, quantizing to at
// most 256 colours by median cut when necessary, with one palette slot reserved for
// transparency when the raster's layout has alpha.
private[hallucination] object GifCodec:
  def decode(data: Data): Raster raises Raster.Error =
    try
      if data.length < 13 || data.u8(0) != 'G' || data.u8(1) != 'I' || data.u8(2) != 'F'
      then abort(Raster.Error(Gif(), Reason.BadSignature))

      val width = data.u16(6)
      val height = data.u16(8)
      val packed = data.u8(10)

      var position = 13

      val global: Array[Int]^{} =
        if (packed&0x80) != 0 then
          val size = 2 << (packed&7)
          val table = readTable(data, position, size)
          position += size*3
          table
        else
          Array()

      var transparentIndex = -1
      val screen = new scala.Array[Long](width*height)

      def skipBlocks(): Unit =
        while data.u8(position) != 0 do position += data.u8(position) + 1
        position += 1

      var finished = false

      while !finished do
        data.u8(position) match
          case 0x21 =>
            val label = data.u8(position + 1)
            position += 2

            if label == 0xf9 then
              val size = data.u8(position)
              if (data.u8(position + 1)&1) == 1 then transparentIndex = data.u8(position + 4)
              position += size + 1

            skipBlocks()

          case 0x2c =>
            val left = data.u16(position + 1)
            val top = data.u16(position + 3)
            val frameWidth = data.u16(position + 5)
            val frameHeight = data.u16(position + 7)
            val framePacked = data.u8(position + 9)
            position += 10

            val palette: Array[Int]^{} =
              if (framePacked&0x80) != 0 then
                val size = 2 << (framePacked&7)
                val table = readTable(data, position, size)
                position += size*3
                table
              else
                global

            val interlaced = (framePacked&0x40) != 0
            val minimum = data.u8(position)
            position += 1

            val compressed = scm.ArrayBuilder.ofByte()

            while data.u8(position) != 0 do
              val size = data.u8(position)
              var index = 0

              while index < size do
                compressed += data.readUnchecked(position + 1 + index).toByte
                index += 1

              position += size + 1

            position += 1

            val pixels = frameWidth*frameHeight

            val indices =
              GifLzw.decode(minimum, Array.unsafeFrozen(compressed.result()), pixels)

            // Interlaced frames deliver their rows in four passes: the row permutation is a
            // pure sequence of appends.
            val rowMap: Array[Int]^{} = Array.scribe[Int](frameHeight): scribe =>
              _ =>
                if interlaced then
                  for (start, step) <- List((0, 8), (4, 8), (2, 4), (1, 2)) do
                    var y = start

                    while y < frameHeight do
                      scribe.append(y)
                      y += step

                else
                  var y = 0

                  while y < frameHeight do
                    scribe.append(y)
                    y += 1

            // Composite the frame onto the screen: both sides are lattices, so the frame's
            // overhang beyond the screen — previously two manual guards — is `point`'s
            // bounds check. The palette read is checked too: a malformed GIF may index
            // beyond a small palette (as few as two entries), which previously crashed;
            // an out-of-range entry now composites as opaque black.
            val screenScribe = Scribe(screen)
            val frame = Scribe(Universal.cast[scala.Array[Byte]^](indices))

            screenScribe.lattice(width): target =>
              frame.lattice(frameWidth): source =>
                rowMap.iterate: rowOrdinal =>
                  val row = rowOrdinal.n0
                  val y = top + rowMap.at(rowOrdinal)

                  source.row(row).let: sourceRow =>
                    var x = 0

                    frame.iterate(sourceRow): sourceIndex =>
                      val entry = frame(sourceIndex)&0xff

                      if entry != transparentIndex then
                        target.point(left + x, y).let: targetIndex =>
                          screenScribe(targetIndex) =
                            palette.at(Ordinal.zerary(entry)).or(0).toLong << 8 | 0xff

                      x += 1

            finished = true

          case 0x3b =>
            finished = true

          case _ =>
            abort(Raster.Error(Gif(), Reason.UnsupportedVariant))

      Raster.build(width, height, Descriptor.rgba)(screen(_))

    catch case _: IndexOutOfBoundsException => abort(Raster.Error(Gif(), Reason.Truncated))

  private def readTable(data: Data, position: Int, size: Int): Array[Int]^{} =
    Array.tabulate(size): index =>
      data.u8(position + index*3) << 16 |
        data.u8(position + index*3 + 1) << 8 |
        data.u8(position + index*3 + 2)

  def encode(raster: Raster): Data =
    val width = raster.width
    val height = raster.height
    val counts = Registry[Int, Int]()
    val opacity = new scala.Array[Boolean](width*height)
    val colors = new scala.Array[Int](width*height)
    var transparent = false

    for index <- 0 until width*height do
      val word = raster.word(index)
      val visible = raster.descriptor.alpha(word) >= 0.5
      opacity(index) = visible

      if visible then
        val color = raster.descriptor.chroma(word).underlying
        colors(index) = color
        counts.put(color, counts.lookup(color, 0) + 1)
      else
        transparent = true

    val limit = if transparent then 255 else 256
    val assignment = Registry[Int, Int]()
    val palette = Quantization(counts, assignment, limit)
    val transparentIndex = palette.length

    val indices = new scala.Array[Byte](width*height)

    for index <- 0 until width*height do
      indices(index) =
        if opacity(index) then assignment.lookup(colors(index), 0).toByte else transparentIndex.toByte

    val entries = palette.length + (if transparent then 1 else 0)

    var bits = 1
    while (1 << bits) < entries do bits += 1

    val minimum = bits.max(2)
    val output = scm.ArrayBuilder.ofByte()

    def write8(value: Int): Unit = output += value.toByte

    def write16(value: Int): Unit =
      write8(value&0xff)
      write8(value >> 8)

    "GIF89a".tt.s.foreach: char => write8(char.toInt)

    write16(width)
    write16(height)
    write8(0x80 | 0x70 | (bits - 1))
    write8(0)
    write8(0)

    for index <- 0 until (1 << bits) do
      val color = if index < palette.length then palette.readUnchecked(index) else 0
      write8(color >> 16)
      write8((color >> 8)&0xff)
      write8(color&0xff)

    if transparent then
      write8(0x21)
      write8(0xf9)
      write8(4)
      write8(1)
      write16(0)
      write8(transparentIndex)
      write8(0)

    write8(0x2c)
    write16(0)
    write16(0)
    write16(width)
    write16(height)
    write8(0)
    write8(minimum)

    val compressed = GifLzw.encode(minimum, indices)
    var offset = 0

    while offset < compressed.length do
      val size = (compressed.length - offset).min(255)
      write8(size)
      var index = 0

      while index < size do
        output += compressed.readUnchecked(offset + index)
        index += 1

      offset += size

    write8(0)
    write8(0x3b)
    Array.unsafeFrozen(output.result())
