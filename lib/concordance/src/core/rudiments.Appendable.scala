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

// Single-element growth for the opaque collections: `:+` incorporates one element (at the end,
// for ordered shapes), the counterpart of `Prependable`'s `+:`. Collection-with-collection
// concatenation is symbolism's `Concatenable` (`+`). Instances whose append rebuilds the whole
// collection are gated on the acknowledgement of that linear cost, like `Countable`.
object Appendable:
  // What `:+` is in a pattern. It is a name-based extractor, as `::` is.
  object Extractor:
    final class View[element](sequence: Sequence[element]):
      def isEmpty: Boolean = Sequence.nil(sequence)
      def get: this.type = this
      def _1: Sequence[element] = Sequence.lead(sequence)
      def _2: element = Sequence.last(sequence)

    def unapply[element](sequence: Sequence[element]): View[element] = View(sequence)

  // Appending to a `List` copies all of it: O(n), so the instance demands the marker.
  given list: [element, list <: List[element]] => (complexity: Dysasymptotic.LinearEdit)
  =>  list is Appendable by element =
    (list, element) => Universal.cast[list](List.append(list, element))

  given sequence: [element, sequence <: Sequence[element]] => sequence is Appendable by element =
    (sequence, element) => Universal.cast[sequence](Sequence.append(sequence, element))

  // Lazily: nothing is forced by the append itself.
  given chain: [element] => Chain[element] is Appendable by element =
    (chain, element) => Chain.append(chain, element)

  // A `Set` has no ends, so `:+` is plain membership addition (the stdlib's `set + element`).
  // The table behind a frozen set is copied whole to add one element to it: O(n), so the
  // instance demands the marker.
  given set: [element, set <: Set[element]] => (complexity: Dysasymptotic.LinearEdit)
  =>  set is Appendable by element =

    (set, element) => Universal.cast[set](Set.insert(set, element))

  // The frozen array is rebuilt in full: O(n), so the instance demands the marker.
  given frozenArray: [element: scala.reflect.ClassTag] => (complexity: Dysasymptotic.LinearEdit)
  =>  (Array[element]^{}) is Appendable by element =
    (array, element) =>
      val result: Array[element]^ = Array.allocate[element](array.length + 1)
      result.place(array)
      result(array.length) = element
      Array.freeze(result)

trait Appendable extends Typeclass.Pure, Operable:
  def append(self: Self, element: Operand): Self

extension [self, operand](value: self)(using appendable: self is Appendable by operand)
  infix def :+ (element: operand): self = appendable.append(value, element)

// `:+` in a pattern: `case most :+ last =>` matches a `Sequence` with an element, as all
// but its last and its last. It is a method beside the operator, since two methods may share
// a name where an object and a method may not, and a pattern asks only that what it names
// has an `unapply`.
def :+ : Appendable.Extractor.type = Appendable.Extractor
