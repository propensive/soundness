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
  given list: [element, list <: List[element]] => list is Prependable by element =
    (list, element) => Universal.cast[list](List.prepend(list, element))

  given series: [element, sequence <: Series[element]] => sequence is Prependable by element =
    (sequence, element) => Universal.cast[sequence](Series.prepend(sequence, element))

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

// The deconstructor of a `Series` at its start: `case first +: rest =>`, which matches a
// series with an element, as its first and all but its first. The operator of the same name
// is an extension method of the prelude, as `:+` explains.
object `+:`:
  final class View[element](series: Series[element]):
    def isEmpty: Boolean = Series.nil(series)
    def get: this.type = this
    def _1: element = Series.head(series)
    def _2: Series[element] = Series.tail(series)

  def unapply[element](series: Series[element]): View[element] = View(series)
