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
package proscenium

object Comparison:
  // Written by hand, since a derivation here would be a macro expanded in its own module: a
  // case is told by its ordinal, which no two share.
  given discernible: (Comparison is Discernible) = new Discernible.Exact[Comparison]:
    def word(value: Comparison): Long = value.ordinal.toLong

  // Interop in the other direction: the sign of a `compareTo`/`Comparator` result. Magnitudes
  // are collapsed to the three cases, so every `Comparison` is canonical.
  def apply(sign: Int): Comparison =
    if sign < 0 then Less else if sign > 0 then More else Same

// The result of a total three-way comparison, and the currency of `symbolism.Comparable`. An
// enumeration rather than an opaque `Int`: the three cases are singletons, so it allocates no
// more than a sign would, while remaining pattern-matchable and keeping its query operations as
// *members* — an extension method named `also` or `more` would contend with the universal ones
// exported into the umbrella by rudiments and turbulence.
enum Comparison:
  case Less, Same, More

  def less: Boolean = this == Less
  def same: Boolean = this == Same
  def more: Boolean = this == More

  // The comparison of the same two values in the opposite order.
  def flip: Comparison = this match
    case Less => More
    case Same => Same
    case More => Less

  // The sign convention of `java.util.Comparator` and `scala.math.Ordering`, for the seams
  // where a JDK or stdlib API must be handed a comparison.
  def sign: Int = this match
    case Less => -1
    case Same => 0
    case More => 1

  // Lexicographic composition: this comparison, unless it is `Same`, in which case `that`. The
  // second comparison is by-name, so a chain of `also`s stops at the first decisive result.
  infix def also(that: => Comparison): Comparison = if this == Same then that else this
