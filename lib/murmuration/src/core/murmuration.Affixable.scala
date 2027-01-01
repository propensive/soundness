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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package murmuration

import prepositional.*

// Whether a value begins, or ends, with another: one `starts` and one `ends` for bytes, for
// lists and sequences, and for text. The affix's type is the instance's `Operand`, which need
// not be the value's own: every textual type takes a `Text`. Gossamer contributes instances
// for the textual types, not extensions of its own, as it does for `Reversible`; that is what
// lets one name serve a `Data` and a `Text` wherever both packages are imported.
object Affixable:
  // Whether a string begins or ends with another, by its own test.
  given string: [string <: String] => (string is Affixable by String) =
    new Affixable:
      type Self = string
      type Operand = String
      def starts(self: string, prefix: String): Boolean = Primitive.startsWith(self, prefix)
      def ends(self: string, suffix: String): Boolean = Primitive.endsWith(self, suffix)

  // The frozen array of bytes, `Data`: compared in place over the range, with nothing copied
  // or boxed.
  given data: ((Array[Byte]^{}) is Affixable by (Array[Byte]^{})) =
    new Affixable:
      type Self = Array[Byte]^{}
      type Operand = Array[Byte]^{}

      def starts(data: Array[Byte]^{}, prefix: Array[Byte]^{}): Boolean =
        Array.starts(data, prefix)

      def ends(data: Array[Byte]^{}, suffix: Array[Byte]^{}): Boolean =
        Array.ends(data, suffix)

  // A list is walked from its head for a prefix. For a suffix neither is measured: one walk
  // of the list is sent ahead by as many elements as the suffix has, and a second then follows
  // it to the end, so that the second stops where the suffix would begin.
  given list: [element, container <: List[element]] => (discernible: element is Discernible)
  =>  ( container is Affixable by List[element] ) =
    new Affixable:
      type Self = container
      type Operand = List[element]

      def starts(list: container, prefix: List[element]): Boolean =
        matches(List.iterator(list), List.iterator(prefix))

      def ends(list: container, suffix: List[element]): Boolean =
        val ahead = List.iterator(list)

        advanced(ahead, List.iterator(suffix)) &&
          matches(lagging(ahead, List.iterator(list)), List.iterator(suffix))

  given sequence: [element, container <: Sequence[element]]
  =>  ( discernible: element is Discernible )
  =>  ( container is Affixable by Sequence[element] ) =
    new Affixable:
      type Self = container
      type Operand = Sequence[element]

      def starts(sequence: container, prefix: Sequence[element]): Boolean =
        matches(Sequence.iterator(sequence), Sequence.iterator(prefix))

      def ends(sequence: container, suffix: Sequence[element]): Boolean =
        val offset = Sequence.size(sequence) - Sequence.size(suffix)

        offset >= 0 && matches(Sequence.iterator(sequence).drop(offset), Sequence.iterator(suffix))

  // Whether `elements` could be moved on by one element for each of `affix`, and was.
  private def advanced[element]
    ( elements: scala.collection.Iterator[element]^, affix: scala.collection.Iterator[element]^ )
  :   Boolean =

    if !affix.hasNext then true else if !elements.hasNext then false else
      elements.next()
      affix.next()
      advanced(elements, affix)

  // The walk `behind`, moved on by as many elements as `ahead` had left.
  private def lagging[element]
    ( ahead: scala.collection.Iterator[element]^, behind: scala.collection.Iterator[element]^ )
  :   scala.collection.Iterator[element]^{behind} =

    if !ahead.hasNext then behind else
      ahead.next()
      behind.next()
      lagging(ahead, behind)

  // Whether every element of `affix` is the next of `elements`, which may go on beyond it.
  private def matches[element: Discernible as discernible]
    ( elements: scala.collection.Iterator[element]^, affix: scala.collection.Iterator[element]^ )
  :   Boolean =

    !affix.hasNext ||
      elements.hasNext && discernible.equal(elements.next(), affix.next()) &&
      matches(elements, affix)

extension [self](value: self)(using affixable: self is Affixable)
  def starts(prefix: affixable.Operand): Boolean = affixable.starts(value, prefix)
  def ends(suffix: affixable.Operand): Boolean = affixable.ends(value, suffix)

trait Affixable extends Typeclass.Pure, Operable:
  def starts(self: Self, prefix: Operand): Boolean
  def ends(self: Self, suffix: Operand): Boolean
