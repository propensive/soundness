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
package profanity

import anticipation.*
import clavichord.Keypress
import contingency.*
import denominative.*
import gossamer.*
import hieroglyph.*, textMetrics.wideCharacterWidthMetric
import rudiments.*
import spectacular.*
import vacuous.*
import murmuration.to

object LineEditor:
  // Whether the editor is a single line (Enter submits) or accepts multiple lines.
  // In `Multiline` mode the arrow keys move the cursor between lines, and `submit`
  // decides — from the current content — whether Enter submits or inserts a newline
  // (Shift+Enter always submits).
  enum Mode:
    case SingleLine
    case Multiline(submit: Text => Boolean)

  // (row, column) of character offset `position` in `text` laid out `cols` wide,
  // exactly as a cell grid does: it walks grapheme clusters (so a wide CJK glyph or an
  // emoji is one cell of display-width 2, a combining mark 0), advancing by display
  // width and wrapping a grapheme that would exceed `cols`, with an embedded newline
  // moving to the start of the next row. Reduces to `position/cols`, `position%cols`
  // for plain single-width text with no newlines.
  def cursorPosition(text: Text, position: Int, cols: Int): (Int, Int) =
    val metric:     Grapheme is Measurable = summon[Grapheme is Measurable]
    val string:     String                 = text
    val limit:      Int                    = position.min(string.length)
    val boundaries: Array[Int]^{}            = Writing(text).boundaries
    var row:        Int                    = 0
    var column:     Int                    = 0
    var index:      Int                    = 0

    while index < boundaries.length - 1 && boundaries.readUnchecked(index) < limit do
      val start = boundaries.readUnchecked(index)
      val end   = boundaries.readUnchecked(index + 1)

      if end - start == 1 && Primitive.charAt(string, start) == '\n' then
        row += 1
        column = 0
      else
        val cellWidth = metric.width(Grapheme(Primitive.substring(string, start, end)))

        if cols > 0 && column + cellWidth > cols then
          row += 1
          column = 0

        column += cellWidth

      index += 1

    // An exact-fill row leaves the caret at column `cols`; wrap it to the next row's
    // start, matching the grid (where the next cell would wrap).
    if cols > 0 && column >= cols then
      row += column/cols
      column = column%cols

    (row, column)

case class LineEditor
  ( value:     Text            = "",
    position0: Optional[Int]   = Unset,
    mode:      LineEditor.Mode = LineEditor.Mode.SingleLine )
extends Question[Text]:

  val position = position0.or(value.length)

  import Keypress.*

  // Whether (per `mode`) the given event submits the answer rather than editing it.
  def submitsOn(event: Terminal.Event): Boolean = mode match
    case LineEditor.Mode.SingleLine =>
      event match
        case Enter => true
        case _     => false

    case LineEditor.Mode.Multiline(submit) =>
      event match
        case Enter        => submit(value)
        case Shift(Enter) => true
        case _            => false

  private def multiline: Boolean = mode match
    case LineEditor.Mode.Multiline(_) => true
    case _                            => false

  // The logical lines, their start offsets, and the index of the cursor's line. Both are
  // `Sequence`s rather than `List`s because every use of them is a positional read.
  private def layout: (Sequence[Text], Sequence[Int], Int) =
    val lines:   Sequence[Text] = value.cut("\n").to[Sequence]
    val offsets: Sequence[Int]  = lines.trace(0)(_ + _.length + 1)
    val starts:  Sequence[Int]  = offsets.occupied.lay(offsets)(_.lead)

    // `starts` ascends strictly, so the index of the last start at or before `position` is
    // the number of starts at or before it, less one.
    (lines, starts, (starts.count(_ <= position) - 1).max(0))

  private def moveVertically(rows: Int): LineEditor =
    val (lines, starts, current) = layout
    val column = position - starts.at(current.z).or(0)
    val target = (current + rows).max(0).min(lines.size - 1)
    copy(position0 = starts.at(target.z).or(0) + column.min(lines.at(target.z).or("").length))

  def apply(keypress: Terminal.Event): LineEditor =
    try
      keypress match
        case CharKey(ch) => copy(t"${value.keep(position)}$ch${value.skip(position)}", position + 1)
        case Enter       => copy(t"${value.keep(position)}\n${value.skip(position)}", position + 1)
        case Ctrl('U')   => copy(value.skip(position), 0)
        case Delete      => copy(t"${value.keep(position)}${value.skip(position + 1)}")

        case Up if multiline   => moveVertically(-1)
        case Down if multiline => moveVertically(1)

        case Home if multiline =>
          val (_, starts, current) = layout
          copy(position0 = starts.at(current.z).or(0))

        case End if multiline =>
          val (lines, starts, current) = layout
          copy(position0 = starts.at(current.z).or(0) + lines.at(current.z).or("").length)

        case Home  => copy(position0 = 0)
        case End   => copy(position0 = value.length)
        case Left  => copy(position0 = (position - 1) `max` 0)
        case Right => copy(position0 = (position + 1) `min` value.length)

        case Ctrl('W') =>
          val prefix = value.keep(0 max (position - 1)).skip(_ != ' ', Rtl)
          copy(t"$prefix${value.skip(position)}", prefix.length)

        case Backspace =>
          copy(t"${value.keep(position - 1)}${value.skip(position)}", (position - 1) max 0)

        case Ctrl(Left) =>
          val position2 =
            ((position - 2 `max` 0) to 0 by -1).seek: index => value(index.z) == ' '

          copy(position0 = position2.lay(0)(_ + 1))

        case Ctrl(Right) =>
          val range = ((position + 1) `min` (value.length - 1)) to (value.length - 1)
          val position2 = range.seek { index => value(index.z) == ' ' }.lay(value.length)(_ + 1)
          copy(position0 = position2 `min` value.length)

        case _ =>
          this

    catch case e: Range.Error => this


  def ask
    ( using interactivity: Interactivity[Terminal.Event]^,
            interaction:   Interaction[Text, LineEditor] )
    [ result ]
    ( lambda: Interactivity[Terminal.Event]^ ?=> Text => result )
    ( using Tactic[Question.Error] )
  :   result =

    val events = interactivity.eventIterator()

    interaction(events, this)(_(_)).lay(abort(Question.Error())):
      result => lambda(using Interactivity(events))(result)
