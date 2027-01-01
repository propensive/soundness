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
package caesura

import scala.annotation.tailrec

import anticipation.*
import contingency.*
import denominative.*
import proscenium.*
import rudiments.*
import vacuous.*

// A sheet whose text is all in memory, read as parts, each by a task of its own
// (`Dsv.Parallelism`). Rows are independent of one another, so a part is no more than the rows
// which begin in it; what is not known, from the middle of the text, is whether a line break
// ends a row or lies inside a quoted cell. So each place the text is cut is a guess: a scan
// from about where the cut should be reads the text both ways, as outside quotes and as inside
// them, and takes the first start of a row that the reading which survives gives.
//
// A guess need not be right. Every part reads on, past where the next was to begin, until a
// row of its own ends exactly where some later part begins, and says which; the parts are then
// followed from the first, each to the one it names, and the rows of those are the sheet. A
// part which began inside a quoted cell is passed over by the one before it, which read on
// through it, and its rows are never used. The first part begins where a row truly begins, so
// every part which is followed does: the rows are those one parser would have read, however
// badly the cuts were guessed.
private[caesura] object Division:
  // What is known at a place in the text, under one reading of it.
  private inline val Dead    = 0 // the reading does not hold
  private inline val Unknown = 1 // outside quotes, perhaps partway through a cell
  private inline val Opening = 2 // outside quotes, at the start of a cell
  private inline val Within  = 3 // outside quotes, after the start of a cell
  private inline val Quoted  = 4 // inside quotes
  private inline val Closing = 5 // inside quotes, after a quote: the cell's last, or half of a pair
  private inline val Ending  = 6 // `Opening`, at the start of a row

  inline def break(char: Char): Boolean = char == '\n' || char == '\r'

  // The state after `char`. The parser allows more after the quote which closes a cell than
  // a delimiter or a line break; a reading which finds anything else there is taken not to
  // hold, since it is far more likely to have begun on the wrong side of a quote.
  private def step(state: Int, char: Char, delimiter: Char, quote: Char): Int = state match
    case Quoted =>
      if char == quote then Closing else Quoted

    case Closing =>
      if char == quote then Quoted
      else if char == delimiter then Opening
      else if break(char) then Ending
      else Dead

    case Within =>
      if char == delimiter then Opening
      else if char == quote then Dead
      else if break(char) then Ending
      else Within

    case _ =>
      if char == delimiter then Opening
      else if char == quote then Quoted
      else if break(char) then Ending
      else Within

  // Where the row begins which begins at or after `from`, having passed any empty lines.
  private def margin(text: Text, from: Int): Int =
    text.survey: surveyor =>
      surveyor.take(from)
      surveyor.pace(break(_))
      surveyor.passed

  // The start of a row at or after `from`, as well as it can be told from no more than
  // `budget` characters, or -1. The text is read as if `from` were outside quotes, and as if
  // it were inside them; a reading is given up when it meets what a sheet does not have, and
  // each remembers the first row it saw begin. Where one reading is left, or the two agree,
  // that is the answer. Where both are left and do not agree, the row of the reading from
  // outside quotes is: text with no quote in it is read by both without complaint, and is
  // hardly ever one long quoted cell.
  def cut(text: Text, from: Int, budget: Int, format: Dsv.Format): Int =
    val length = Primitive.length(text)
    val end = if budget >= length - from then length else from + budget
    val delimiter = format.delimiter
    val quote = format.quote
    var outside = Unknown
    var inside = Quoted
    var first = -1
    var second = -1
    var result = -2

    text.survey: surveyor =>
      surveyor.take(from)

      surveyor.pace: char =>
        val index = surveyor.passed

        index < end && {
          if outside != Dead then
            outside = step(outside, char, delimiter, quote)

            if outside == Ending then
              if first < 0 then first = index + 1
              outside = Opening

          if inside != Dead then
            inside = step(inside, char, delimiter, quote)

            if inside == Ending then
              if second < 0 then second = index + 1
              inside = Opening

          if outside == Dead && inside == Dead then result = -1
          else if inside == Dead then { if first >= 0 then result = first }
          else if outside == Dead then { if second >= 0 then result = second }
          else if first >= 0 && first == second then result = first

          result == -2
        }

    if result == -2 then
      result =
        if outside != Dead && first >= 0 then first else if inside != Dead then second else -1

    if result < 0 then -1 else
      val start = margin(text, result)
      if start < length then start else -1

  // The least a part's scan may read, and the most: a sixteenth of a part, between the two.
  private inline val LeastBudget = 64
  private inline val MostBudget  = 65536

  // Where to cut the rows of `text`, which begin at `origin`, into at most `parts` parts of
  // about the same length: the starts of every part but the first, in order.
  def cuts(text: Text, origin: Int, parts: Int, format: Dsv.Format): Scroll[Int] =
    val extent = Primitive.length(text) - origin
    val budget = ((extent/parts) >> 4).max(LeastBudget).min(MostBudget)
    val found: Scroll[Int] = Scroll()
    var last = origin

    (1.z till parts.z).each: part =>
      val from = origin + (extent.toLong*part.n0/parts).toInt

      if from > last then
        val start = cut(text, from, budget, format)

        if start > last then
          found.append(start)
          last = start

    found

  // As `cuts`, from boundaries which are given, each read for as long as it takes.
  def cuts(text: Text, origin: Int, boundaries: Scroll[Int], format: Dsv.Format): Scroll[Int] =
    val length = Primitive.length(text)
    val found: Scroll[Int] = Scroll()
    var last = origin

    (0.z till boundaries.length.z).each: index =>
      val from = boundaries(index.n0)

      if from > last && from < length then
        val start = cut(text, from, length, format)

        if start > last then
          found.append(start)
          last = start

    found

  // Where the rows begin, after the headings of a format which has them, and the headings.
  final class Prelude(val origin: Int, val columns: Optional[Sheet.Headings])

  // The rows one part read, and the part which begins where it stopped: the number of parts,
  // if it read to the end of the text, or -1 if it could not be read.
  final class Part(val rows: Scroll[Dsv], val next: Int)

  val Broken: Part = Part(Scroll(0), -1)

  // The rows of the parts which were followed, and how many parts those were.
  final class Joined(val rows: Array[Dsv]^{}, val links: Int)

  // `Unset` if the headings cannot be read, which reading the sheet whole will say.
  def prelude(text: Text, format: Dsv.Format): Optional[Prelude] =
    given Dsv.Format = format

    safely:
      val parser: Sheet.Parser^ = Sheet.Parser(Sheet.exhausted)
      parser.resume(text, 0, Unset)
      val origin = parser.heading()
      Prelude(origin, parser.columns)

  // The first of the cuts from `bound` on which is not before `position`.
  @tailrec
  private def reach(cuts: Scroll[Int], bound: Int, position: Int): Int =
    if bound < cuts.length && cuts(bound) < position then reach(cuts, bound + 1, position)
    else bound

  // The `index`th part: the rows from its start to the first which ends where a later part
  // begins, or to the end of the text. `Broken` if a row in it is not one a sheet may have.
  def part
    ( text:    Text,
      origin:  Int,
      cuts:    Scroll[Int],
      index:   Int,
      columns: Optional[Sheet.Headings],
      format:  Dsv.Format )
  :   Part =

    given Dsv.Format = format
    val start = if index == 0 then origin else cuts(index - 1)

    val read: Optional[Part] =
      safely:
        val parser: Sheet.Parser^ = Sheet.Parser(Sheet.exhausted)
        parser.resume(text, start, columns)
        val rows: Scroll[Dsv] = Scroll()
        var bound = index
        var next = -1

        // [while] ends when a row ends where a part begins, or with the text
        while next < 0 do
          if parser.advance() then
            rows.append(parser.materialize())
            val position = parser.margin()
            bound = reach(cuts, bound, position)
            if bound < cuts.length && cuts(bound) == position then next = bound + 1
          else
            next = cuts.length + 1

        Part(rows, next)

    read.or(Broken)

  // The rows of the parts, followed from the first; `Unset` if one of those is broken.
  def join(parts: Scroll[Part]): Optional[Joined] =
    val chain: Scroll[Part] = Scroll()

    @tailrec
    def follow(index: Int, total: Int): Int =
      if index >= parts.length then total else
        val part = parts(index)

        if part.next < 0 then -1 else
          chain.append(part)
          follow(part.next, total + part.rows.length)

    val total = follow(0, 0)

    if total < 0 then Unset else
      val rows = Array.allocate[Dsv](total)
      var offset = 0

      (0.z till chain.length.z).each: index =>
        val part = chain(index.n0)
        part.rows.copy(rows.raw, offset)
        offset += part.rows.length

      Joined(Array.freeze(rows), chain.length)

  // The sheet read as the parts its cuts make of it, one after another: what
  // `Dsv.Parallelism` does with a task for each part.
  def read(text: Text, cuts: Scroll[Int], format: Dsv.Format): Optional[Joined] =
    prelude(text, format).let: prelude =>
      val parts: Scroll[Part] = Scroll(cuts.length + 1)

      (0.z thru cuts.length.z).each: index =>
        parts.append(part(text, prelude.origin, cuts, index.n0, prelude.columns, format))

      join(parts)
