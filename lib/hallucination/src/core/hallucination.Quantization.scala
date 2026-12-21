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

import rudiments.foreach

// Median-cut colour quantization for GIF encoding: recursively splits the box with the largest
// channel range at its weighted median until the palette fits, then represents each box by its
// weighted average colour.
private[hallucination] object Quantization:
  // Reduces the counted colours to at most `limit`, returning the palette, and records in
  // `assignment` the palette index of every original colour.
  def apply(counts: Registry[Int, Int]^, assignment: Registry[Int, Int]^, limit: Int)
  :   Array[Int]^{} =

    val colors: Array[Int]^{} = Array.gather[Int]: builder =>
      counts.each: (color, _) => builder.add(color)

    if counts.size <= limit then
      for index <- 0 until colors.length do assignment.put(colors.readUnchecked(index), index)

      colors
    else
      // Frozen-array elements: box contents are only read, and the frozen element type avoids
      // the fresh read capability a mutable-array element type carries.
      val boxes: Sequence[Array[Int]^{}]^ = Sequence()
      boxes.add(colors)

      def channel(color: Int, shift: Int): Int = (color >> shift)&0xff

      def range(colors: scala.Array[Int]): (Int, Int) =
        var best = 0
        var bestShift = 16

        for shift <- List(16, 8, 0) do
          var minimum = 255
          var maximum = 0

          colors.foreach: color =>
            val value = channel(color, shift)
            if value < minimum then minimum = value
            if value > maximum then maximum = value

          if maximum - minimum > best then
            best = maximum - minimum
            bestShift = shift

        (best, bestShift)

      while boxes.size < limit do
        // Split the box with the widest channel range; stop when every box is a single colour.
        var candidate = -1
        var widest = 0
        var shift = 16

        for index <- 0 until boxes.size do
          val (spread, spreadShift) = range(Universal.cast[scala.Array[Int]](boxes.read(index)))

          if spread > widest then
            widest = spread
            shift = spreadShift
            candidate = index

        if candidate == -1 then boxes.add(Array[Int]())
        else
          val shift0 = shift
          val sorted = Universal.cast[scala.Array[Int]](boxes.read(candidate)).sortBy(channel(_, shift0))

          var total = 0L

          sorted.foreach: color => total += counts.lookup(color, 0)

          var cumulative = 0L
          var split = 0

          while cumulative < total/2 && split < sorted.length - 1 do
            cumulative += counts.lookup(sorted(split), 0)
            split += 1

          // Pure-typed copies (see `pureCopyRange`); `take`/`drop` results carry a fresh
          // read capability the buffer's element type rejects.
          boxes(candidate) = Universal.cast[Array[Int]^{}](pureCopyRange(sorted, 0, split.max(1)))
          boxes.add(Universal.cast[Array[Int]^{}](pureCopyRange(sorted, split.max(1), sorted.length)))

      val palette = Array.tabulate(boxes.size): index =>
        val colors = Universal.cast[scala.Array[Int]](boxes.read(index))

        if colors.isEmpty then 0 else
          var red = 0L
          var green = 0L
          var blue = 0L
          var weight = 0L

          colors.foreach: color =>
            val count = counts.lookup(color, 0)
            red += channel(color, 16).toLong*count
            green += channel(color, 8).toLong*count
            blue += channel(color, 0).toLong*count
            weight += count
            assignment.put(color, index)

          ((red/weight) << 16 | (green/weight) << 8 | blue/weight).toInt

      palette
