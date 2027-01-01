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
package gossamer

import java.lang as jl

import scala.collection.immutable.IndexedSeq
import scala.reflect.*

import anticipation.*
import denominative.*
import hieroglyph.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object Writing:
  class Builder(size: Optional[Int] = Unset) extends Draft[Writing]:
    private val builder: jl.StringBuilder = size.lay(jl.StringBuilder())(jl.StringBuilder(_))

    protected update def put(writing: Writing): Unit = builder.append(writing.text)
    protected update def putChar(char: Char): Unit = builder.append(char)
    protected update def wipe(): Unit = builder.setLength(0)
    protected def result(): Writing = Writing(String(builder))
    def length: Int = builder.length

  def apply(text: Text): Writing = new Writing(text, GraphemeBreak.boundaries(text))

  val empty: Writing = new Writing(Text(""), Array(0))

  given showable: Writing is Showable = _.text

  // A `Writing` is a `Text` together with the grapheme boundaries computed for it, and its
  // `Showable` shows only the text, which is indistinguishable from a `Text`. Inspection
  // separates the clusters with `·`, since the segmentation is both the state which
  // distinguishes one `Writing` from another and the reason for looking at one.
  given inspectable: [writing <: Writing] => writing is Inspectable = writing =>
    val string = writing.text
    val builder: TextBuilder^ = TextBuilder()
    builder.append("w\"")

    writing.boundaries.adjacent: (start, limit) =>
      if start > 0 then builder.append('·')
      builder.append(string, start, limit)

    builder.append('"')
    builder()

  given concatenable: Writing is Concatenable:
    type Result = Writing
    type Operand = Writing
    def concat(left: Writing, right: Writing): Writing = textual.concat(left, right)

  // The display width of a Writing is the sum of its grapheme widths. This is more accurate
  // than `Text is Measurable` (which sums per-codepoint widths), since complex graphemes
  // — RI flag pairs, ZWJ-joined emoji, Hangul jamo syllables — occupy a single "wide" cell
  // rather than the over-counted sum of their constituent codepoints.
  given measurable: (graphemeM: Grapheme is Measurable) => Writing is Measurable = writing =>
    val s = writing.text
    val boundaries = writing.boundaries
    var total = 0

    boundaries.adjacent: (start, limit) =>
      total += graphemeM.width(Grapheme(Primitive.substring(s, start, limit)))

    total

  given affixable: (Writing is Affixable { type Operand = Text }) = affixableTextual

  given textual: Writing is Textual:
    type Result = Grapheme
    type Show[value] = value is Showable

    val classTag: ClassTag[Writing] = summon[ClassTag[Writing]]

    def show[value](value: value)(using show: Show[value]): Writing = Writing(show.text(value))
    def apply(text: Text): Writing = Writing(text)
    def single(operand: Grapheme): Writing = Writing(operand.text)
    def fromChar(char: Char): Grapheme = Grapheme(char.tt)
    def length(writing: Writing): Int = writing.boundaries.length - 1
    def size(writing: Writing): Int = writing.boundaries.length - 1
    def text(writing: Writing): Text = writing.text

    def map(writing: Writing)(lambda: Grapheme => Grapheme): Writing =
      val builder = TextBuilder()

      writing.boundaries.adjacent: (start, limit) =>
        val piece = Primitive.substring(writing.text, start, limit)
        builder.append(lambda(Grapheme(piece)).text)

      Writing(builder())

    def empty: Writing = Writing.empty
    def concat(left: Writing, right: Writing): Writing = Writing(Text(left.text+right.text))

    def access(writing: Writing, index: Ordinal): Grapheme =
      Grapheme:
        Primitive.substring
          ( writing.text,
            writing.boundaries.readUnchecked(index.n0),
            writing.boundaries.readUnchecked(index.n0 + 1) )

        . nn

    def indexOf(writing: Writing, sub: Text, start: Ordinal): Optional[Ordinal] =
      val charStart =
        writing.boundaries.at(Ordinal.zerary(start.n0.min(writing.boundaries.length - 1)))
        . or(0)

      val foundChar = Primitive.indexOf(writing.text, sub, charStart)

      if foundChar < 0 then Unset else writing.boundaries.where(_ == foundChar)

    def builder(size: Optional[Int]): Draft[Writing]^ = Builder(size)

    def segment(writing: Writing, interval: Interval): Writing =
      val limit = length(writing)
      val s = interval.start.n0.max(0).min(limit)
      val e = interval.limit.n0.max(s).min(limit)

      val slice =
        Primitive.substring
          ( writing.text, writing.boundaries.readUnchecked(s), writing.boundaries.readUnchecked(e) )
        . nn

      Writing(slice)

  extension (writing: Writing)
    def graphemes: IndexedSeq[Grapheme] =
      val n = writing.boundaries.length - 1

      IndexedSeq.tabulate(n): i =>
        Grapheme:
          Primitive.substring
            ( writing.text,
              writing.boundaries.readUnchecked(i),
              writing.boundaries.readUnchecked(i + 1) )

          . nn

    def graphemeCount: Int = writing.boundaries.length - 1

case class Writing(text: Text, boundaries: Array[Int]^{})
