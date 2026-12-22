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
package rudiments

import prepositional.*

// The prepending counterpart of `Appendable`: `element +: collection`. Prepending is O(1) for
// `List` and `Chain`, so only the frozen array's full rebuild is complexity-gated.
object Prependable:
  // What `+:` is in a pattern. It is a name-based extractor, as `::` is.
  object Extractor:
    final class View[element](sequence: Sequence[element]):
      def isEmpty: Boolean = Sequence.nil(sequence)
      def get: this.type = this
      def _1: element = Sequence.head(sequence)
      def _2: Sequence[element] = Sequence.tail(sequence)

    def unapply[element](sequence: Sequence[element]): View[element] = View(sequence)

  given list: [element, list <: List[element]] => list is Prependable by element =
    (list, element) => Universal.cast[list](List.prepend(list, element))

  given sequence: [element, sequence <: Sequence[element]] => sequence is Prependable by element =
    (sequence, element) => Universal.cast[sequence](Sequence.prepend(sequence, element))

  given chain: [element] => Chain[element] is Prependable by element =
    (chain, element) => Chain.prepend(chain, element)

  given frozenArray: [element: scala.reflect.ClassTag] => (complexity: Dysasymptotic.LinearEdit)
  =>  (Array[element]^{}) is Prependable by element =
    (array, element) =>
      val result: Array[element]^ = Array.allocate[element](array.length + 1)
      result(0) = element
      result.place(array, 1)
      Array.freeze(result)

trait Prependable extends Typeclass.Pure, Operable:
  def prepend(self: Self, element: Operand): Self

// A right-associative extension binds its receiver to the *left* operand (`element +:
// collection`), so the receiver here is the element — the same shape the compat shim had.
extension [operand](element: operand)
  infix def +: [self](value: self)(using prependable: self is Prependable by operand): self =
    prependable.prepend(value, element)

// `+:` in a pattern: `case first +: rest =>` matches a `Sequence` with an element, as its
// first and all but its first. It is a method beside the operator, since two methods may
// share a name where an object and a method may not, and a pattern asks only that what it
// names has an `unapply`.
def +: : Prependable.Extractor.type = Prependable.Extractor
