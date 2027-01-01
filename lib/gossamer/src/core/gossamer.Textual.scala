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

import anticipation.*
import denominative.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*

object Textual:
  def apply[textual: Textual as instance](text: Text): textual = instance.apply(text)

  given concatenable: [textual: Textual] => textual is Concatenable:
    type Result = textual
    type Operand = textual
    def concat(left: textual, right: textual): textual = textual.concat(left, right)

  given text: Text is Textual:
    type Result = Char
    type Show[value] = value is spectacular.Showable

    val classTag: ClassTag[Text] = summon[ClassTag[Text]]

    def show[value](value: value)(using show: Show[value]): Text = show.text(value)
    def single(operand: Char): Text = operand.tt
    def fromChar(char: Char): Char = char
    def text(text: Text): Text = text
    def length(text: Text): Int = Primitive.length(text)
    def apply(text: Text): Text = text
    def map(text: Text)(lambda: Char => Char): Text = Text(text.stdlib.map(lambda))

    def segment(text: Text, interval: Interval): Text =
      val limit = length(text)
      val start = interval.start.n0.max(0).min(limit)
      val end = interval.limit.n0.max(start).min(limit)

      Primitive.substring(text, start, end)

    def empty: Text = Text("")
    def concat(left: Text, right: Text): Text = Text(left+right)
    def access(text: Text, index: Ordinal): Char = Primitive.charAt(text, index.n0)

    def indexOf(text: Text, sub: Text, start: Ordinal): Optional[Ordinal] =
      Primitive.indexOf(text, sub, start.n0).puncture(-1).let(_.z)

    override def lastIndexOf(text: Text, sub: Text): Optional[Ordinal] =
      Primitive.lastIndexOf(text, sub).puncture(-1).let(_.z)

    def builder(size: Optional[Int]): Draft[Text]^ =
      size.lay(TextBuilder())(TextBuilder(_))

    // The derived operations, each handed to the JDK routine that does the same work on a
    // `String` in one pass over its bytes.
    override def blank(text: Text, index: Ordinal): Boolean =
      java.lang.Character.isWhitespace(access(text, index))

    override def trim(text: Text, bidi: Optional[Bidi]): Text = bidi match
      case Ltr => Primitive.stripLeading(text)
      case Rtl => Primitive.stripTrailing(text)
      case _   => Primitive.strip(text)

    override def pad(text: Text, count: Int, char: Char, bidi: Bidi): Text =
      val filling = Primitive.repeat(String.valueOf(char).nn, count)

      bidi match
        case Ltr => text+filling
        case Rtl => filling+text

    // A few characters are erased one at a time, since searching a string for one character is
    // far faster than testing each of its characters against a set; many are erased in a
    // single pass, which looks each character up in a string of those to drop.
    override def erase(text: Text, elements: Set[Char]): Text =
      if elements.size <= 4
      then elements.fuse(text)(Primitive.replace(state, next.tt, ""))
      else
        val dropped = java.lang.StringBuilder()
        elements.each(dropped.append(_))
        val unwanted = String(dropped)
        val string = text
        val kept = java.lang.StringBuilder(string.length)

        @tailrec
        def recur(index: Int): Unit = if index < string.length then
          val char = access(text, index.z)
          if Primitive.indexOf(unwanted, char) < 0 then kept.append(char)
          recur(index + 1)

        recur(0)
        String(kept)

    override def join(parts: Iterator[Text]^): Text = join(parts, "")

    override def join(parts: Iterator[Text]^, separator: Text): Text =
      val joiner = java.util.StringJoiner(separator)

      // A loop of its own, and not `each`: the virtual machine specializes this call to the
      // one kind of iterator that reaches it, where `each`, which every traversal in a
      // program shares, is specialized to none.
      @tailrec
      def recur(): Unit =
        val next = parts.next()

        if next != Iterator.Exhausted then
          // The element, separated from the sentinel the union carries
          joiner.add(Universal.cast[Text](next))
          recur()

      recur()
      String.valueOf(joiner).nn

    def size(text: Self): Int = text.length

trait Textual extends Typeclass.Pure, Countable, Segmentable, Zeroic, Applicable:
  type Segment = Self
  type Operand = Ordinal
  type Result
  type Show[value]

  def show[value](value: value)(using show: Show[value]): Self
  def apply(text: Text): Self
  def single(operand: Result): Self
  def fromChar(char: Char): Result
  def classTag: ClassTag[Self]
  def length(text: Self): Int
  def text(text: Self): Text
  def map(text: Self)(lambda: Result => Result): Self
  def empty: Self
  def concat(left: Self, right: Self): Self
  def access(text: Self, index: Ordinal): Result
  def contains(text: Self, index: Ordinal): Boolean = index.n0 >= 0 && index.n0 < length(text)
  def indexOf(text: Self, sub: Text, start: Ordinal = Prim): Optional[Ordinal]

  def lastIndexOf(text: Self, sub: Text): Optional[Ordinal] =
    if Primitive.isEmpty(sub) then Unset else
      def recur(start: Ordinal, last: Optional[Ordinal]): Optional[Ordinal] =
        indexOf(text, sub, start).lay(last): found => recur(found + 1, found)

      recur(Prim, Unset)

  def builder(size: Optional[Int] = Unset): Draft[Self]^
  def segment(text: Self, interval: Interval): Self

  // The operations below are derived: each has an implementation in terms of the primitives
  // above, which any textual type gets for nothing, and which a type that can do the work
  // faster on its own representation overrides, as `Text` does with the JDK's routines.

  // Whether the element at `index` is whitespace
  def blank(text: Self, index: Ordinal): Boolean =
    Primitive.isBlank(this.text(single(access(text, index))))

  // The text without the whitespace at its start (`Ltr`), at its end (`Rtl`), or at both ends
  // when no direction is given.
  def trim(text: Self, bidi: Optional[Bidi]): Self =
    val size = length(text)

    @tailrec
    def leading(index: Int): Int =
      if index < size && blank(text, index.z) then leading(index + 1) else index

    @tailrec
    def trailing(index: Int, floor: Int): Int =
      if index > floor && blank(text, (index - 1).z) then trailing(index - 1, floor) else index

    val start = bidi match
      case Rtl => 0
      case _   => leading(0)

    val end = bidi match
      case Ltr => size
      case _   => trailing(size, start)

    if start == 0 && end == size then text else segment(text, start.z till end.z)

  // The text with `count` copies of `char` after it (`Ltr`) or before it (`Rtl`)
  def pad(text: Self, count: Int, char: Char, bidi: Bidi): Self =
    val result = builder(length(text) + count)

    bidi match
      case Ltr =>
        result.append(text)
        repeat(count)(result.append(char))

      case Rtl =>
        repeat(count)(result.append(char))
        result.append(text)
        ()

    result()

  // The text without any of `elements`. What is kept is copied a run at a time, through
  // `segment`, so that a styled text keeps its styling.
  def erase(text: Self, elements: Set[Result]): Self =
    val size = length(text)
    val result = builder()

    @tailrec
    def recur(start: Int, index: Int): Self =
      if index >= size then
        if start == 0 then text else
          if start < size then result.append(segment(text, start.z till size.z))
          result()
      else if elements.has(access(text, index.z)) then
        if start < index then result.append(segment(text, start.z till index.z))
        recur(index + 1, index + 1)
      else
        recur(start, index + 1)

    recur(0, 0)

  // The parts one after another, and the parts with `separator` between each adjacent pair.
  // The parts are taken as an iterator so that joining passes over them once.
  def join(parts: Iterator[Self]^): Self =
    val result = builder()
    parts.each(result.append(_))
    result()

  def join(parts: Iterator[Self]^, separator: Self): Self =
    val result = builder()

    parts.next() match
      case Iterator.Exhausted     => ()
      case first: Self @unchecked => result.append(first); ()

    parts.each: part =>
      result.append(separator)
      result.append(part)

    result()

  inline def zero: Self = empty
