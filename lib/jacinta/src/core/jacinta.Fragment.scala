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
package jacinta

import scala.annotation.switch
import scala.language.experimental.pureFunctions

import anticipation.*
import denominative.*
import proscenium.*
import rudiments.*

// What one part of a document parses to, when the document is cut into parts which are parsed
// at the same time (`Json.Parallelism`). A part starts and ends between two items of some
// container, at a comma, so it is not a JSON value: it may close containers it never opened,
// and leave open ones it never closes. It is read as
//
//     tail* valley head*
//
// where each `tail` is the rest of a container opened in an earlier part, up to the bracket
// which closes it, the `valley` is what the part holds of the container it sinks to and does
// not close, and each `head` is the start of a container the part opens and leaves open,
// outermost first. Every one of these is a `Piece`; the parts are made whole again by
// `Parser.join`, which closes each open piece with the tail that follows it.
private[jacinta] object Fragment:
  // What a container gives in place of a value when the part ends inside it.
  final class Suspension
  val Suspended: Suspension = new Suspension

  // The document the parts were joined into, apart from the absence of one.
  final class Whole(val root: Any)

  // The kinds of container a piece may be part of: one not yet known, for a piece which has no
  // items and no bracket to say; an array; an object; and the document, whose one item is its
  // root.
  inline val Unknown  = 0
  inline val Sequence = 1
  inline val Record   = 2
  inline val Document = 3
  inline val Broken   = 4

  // A piece which is not a head keeps its items as they were read, a number of an array as the
  // packed digits `parseValue` gives for one: what an array holds a number as depends on what
  // came before it, which only the join knows.
  inline val Unpacked = -1

  // Some of a container's items. A head is the parser's state as the part ended, its `mode`
  // one of the modes of `Parser.parseArray` and its items in whichever of `ints`, `longs` and
  // `values` that mode fills; any other piece has the mode `Unpacked` and its items in
  // `values`, as an object's are, key then value. `key` is the key whose value is the next
  // head, when the part ended between the two. `closer` is the bracket which ends a tail, and
  // zero for a piece left open; `numbers` is whether an unpacked piece of an array has a
  // number among its items.
  final class Piece
    ( val kind:    Int,
      val mode:    Int,
      val ints:    Scroll[Int] | Null,
      val longs:   Scroll[Long] | Null,
      val values:  Scroll[Any] | Null,
      val key:     String | Null,
      val closer:  Int,
      val numbers: Boolean )

  // What a part which could not be read is given as: the whole document is then read at once.
  val Failed: Fragment =
    val valley = new Piece(Broken, Unpacked, null, null, Scroll(), null, 0, false)
    new Fragment(Scroll(), valley, Scroll())

  // The states of a reading of the bytes after a cut: dead, when a byte has refuted it;
  // outside a string, where nothing is yet known of what came before (`Fresh`), where a value
  // is awaited (`Await`), in a number or a keyword (`Token`), or after a value (`After`); and
  // in a string, the last byte a backslash (`Escape`) or not (`Quoted`).
  private inline val Dead   = 0
  private inline val Fresh  = 1
  private inline val Await  = 2
  private inline val Token  = 3
  private inline val After  = 4
  private inline val Quoted = 5
  private inline val Escape = 6

  // The classes of byte the readings tell apart. A letter or a digit which a number or a
  // keyword may hold is a `Word`, or a `Mark` if it may also follow a backslash; any other
  // byte is `Other`, or `Solidus` if it may follow a backslash.
  private inline val Blank   = 0
  private inline val Break   = 1
  private inline val Quote   = 2
  private inline val Slash   = 3
  private inline val Comma   = 4
  private inline val Colon   = 5
  private inline val Close   = 6
  private inline val Open    = 7
  private inline val Word    = 8
  private inline val Mark    = 9
  private inline val Other   = 10
  private inline val Solidus = 11
  private inline val Control = 12

  private def category(byte: Byte): Int = (byte: @switch) match
    case 32                          => Blank
    case 9 | 10 | 13                 => Break
    case 34                          => Quote
    case 92                          => Slash
    case 44                          => Comma
    case 58                          => Colon
    case 93 | 125                    => Close
    case 91 | 123                    => Open
    case 43 | 45 | 46                => Word
    case 48 | 49 | 50 | 51 | 52      => Word
    case 53 | 54 | 55 | 56 | 57      => Word
    case 69 | 97 | 101 | 108 | 115   => Word
    case 102 | 110 | 114 | 116 | 117 => Mark
    case 47 | 98                     => Solidus
    case other                       => if other >= 0 && other < 32 then Control else Other

  // The state a reading in `state` is in after a byte of the class `kind`. Outside a string
  // it allows more than JSON does, and never less, so the true reading of a valid document is
  // never refuted: it asks only that every byte be one JSON has outside a string, that a
  // value not follow a value, and that a comma or a colon not follow one.
  private def step(state: Int, kind: Int): Int = (state: @switch) match
    case Fresh => (kind: @switch) match
      case Blank | Break         => Fresh
      case Quote                 => Quoted
      case Comma | Colon | Open  => Await
      case Close                 => After
      case Word | Mark           => Token
      case _                     => Dead

    case Await => (kind: @switch) match
      case Blank | Break => Await
      case Quote         => Quoted
      case Open          => Await
      case Close         => After
      case Word | Mark   => Token
      case _             => Dead

    case Token => (kind: @switch) match
      case Blank | Break => After
      case Comma         => Await
      case Close         => After
      case Word | Mark   => Token
      case _             => Dead

    case After => (kind: @switch) match
      case Blank | Break => After
      case Comma | Colon => Await
      case Close         => After
      case _             => Dead

    case Quoted => (kind: @switch) match
      case Quote           => After
      case Slash           => Escape
      case Break | Control => Dead
      case _               => Quoted

    case Escape => (kind: @switch) match
      case Quote | Slash | Mark | Solidus => Quoted
      case _                              => Dead

    case _ => Dead

  // Where the first part after `from` may start: the first comma at or after it which is
  // certainly outside a string, or -1 if `budget` bytes do not make one certain.
  //
  // Whether `from` is inside a string is not known, so the bytes are read three ways at once:
  // as starting outside a string, inside one, and inside one after a backslash. Each reading
  // keeps the first comma it met outside a string. A reading dies at a byte it has no place
  // for (a line break inside a string, a letter outside one), and a reading still inside a
  // string at the end of the document dies there. The cut is certain once every reading left
  // alive has the same comma, which, most often, is once one reading is left.
  def cut(source: Data, from: Int, budget: Int): Int =
    val length = source.length
    val end = if budget >= length - from then length else from + budget
    var outside = Fresh
    var inside = Quoted
    var escaped = Escape
    var first = -1
    var second = -1
    var third = -1
    var result = -2

    inline def settle(): Unit =
      if outside == Dead && inside == Dead && escaped == Dead then result = -1 else
        var comma = -2
        var agreed = true

        if outside != Dead then comma = first

        if inside != Dead then
          if comma == -2 then comma = second else if comma != second then agreed = false

        if escaped != Dead then
          if comma == -2 then comma = third else if comma != third then agreed = false

        if agreed && comma >= 0 then result = comma

    source.survey: surveyor =>
      surveyor.take(from)

      surveyor.pace: byte =>
        val index = surveyor.passed

        index < end && {
          val kind = category(byte)
          val comma = kind == Comma

          if outside != Dead then
            val next = step(outside, kind)
            if comma && outside < Quoted && next != Dead && first < 0 then first = index
            outside = next

          if inside != Dead then
            val next = step(inside, kind)
            if comma && inside < Quoted && next != Dead && second < 0 then second = index
            inside = next

          if escaped != Dead then
            val next = step(escaped, kind)
            if comma && escaped < Quoted && next != Dead && third < 0 then third = index
            escaped = next

          settle()
          result == -2
        }

    if result == -2 && end == length then
      if outside == Quoted || outside == Escape then outside = Dead
      if inside == Quoted || inside == Escape then inside = Dead
      if escaped == Quoted || escaped == Escape then escaped = Dead
      settle()

    if result < 0 then -1 else result

  // The least a part's scan may read, and the most: a sixteenth of a part, between the two.
  private inline val LeastBudget = 64
  private inline val MostBudget  = 65536

  // Where to cut `source` into at most `parts` parts of about the same length: the starts of
  // every part but the first, in order. A boundary which cannot be made certain is left out,
  // and the parts either side of it are one.
  def cuts(source: Data, parts: Int): Scroll[Int] =
    val length = source.length
    val stride = length/parts
    val found: Scroll[Int] = Scroll()
    var last = 0

    (1.z till parts.z).each: part =>
      val from = (length.toLong*part.n0/parts).toInt

      if from > last then
        val comma = cut(source, from, (stride >> 4).max(LeastBudget).min(MostBudget))

        if comma > last then
          found.append(comma)
          last = comma

    found

  // As `cuts`, from boundaries which are given, each read for as long as it takes.
  def cuts(source: Data, boundaries: Scroll[Int]): Scroll[Int] =
    val found: Scroll[Int] = Scroll()
    var last = 0

    (0.z till boundaries.length.z).each: index =>
      val from = boundaries(index.n0)

      if from > last && from < source.length then
        val comma = cut(source, from, source.length)

        if comma > last then
          found.append(comma)
          last = comma

    found

private[jacinta] final class Fragment
  ( val tails:  Scroll[Fragment.Piece],
    val valley: Fragment.Piece,
    val heads:  Scroll[Fragment.Piece] )
