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
package vacuous

import scala.caps

// The value which stands for no value, and the type of a value which may be it. They are a
// component of their own, beneath the rest of Vacuous, which reports its errors through
// Fulminate: so that a library which Fulminate itself depends on, as Gigantism is, can say that
// a value may be absent.
//
// `Unset` is the member of an object, and its equality givens are beside it there. As a
// definition at the top level of the package, they were not found for a union which is written
// out, `Unset | Int`, as they are for one written `Optional[Int]`.
object Absence:
  // `<: caps.Pure` (not `<: Null`) makes `Unset` a pure type — so `Optional[v] = Unset | v` is
  // pure whenever `v` is — WITHOUT exposing `Unset <: Null`, which would make `.nn` strip `Unset`
  // and perturb how `Unset | v` normalises in given/`summonFrom` resolution. The underlying is
  // `Null` (intersected with the erased `caps.Pure` marker so it conforms to the bound).
  opaque type Unset <: Matchable & caps.Pure = Null & caps.Pure
  val Unset: Unset = Universal.cast[Unset](null)

  // `Unset` has the one value: an `Optional` is compared by its other type's instance, with
  // `Unset` equal to itself alone.
  given sole: (Unset is Discernible.Sole) = Discernible.Sole(Unset)

  given unsetEquality: [value] => CanEqual[value, Unset] = CanEqual.derived
  given equalityUnset: [value] => CanEqual[Unset, value] = CanEqual.derived

export Absence.Unset

// `@unchecked`: under `-Zdistinct-unions`, an abstract `value` is accepted wherever `Optional`
// is applied, though it could be instantiated to a type which has `Unset` among its values. A
// type which is known to (`Optional[Optional[value]]`) is reported all the same.
@unchecked type Optional[value] = Unset | value
