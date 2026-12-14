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
package charisma

import anticipation.*
import gossamer.*
import gossamer.collationComparable
import gossamer.collations.codepointCollation
import hieroglyph.*
import hypotenuse.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import rudiments.sortingAlgorithms.timsort
import murmuration.to

object Molecule:
  def apply(): Molecule = Molecule(Map(), 0)

  given showable: Molecule is Showable = molecule =>
    val orderedElements = molecule.elements.at(PeriodicTable.C).absolve match
      case Unset =>
        molecule.elements.to[List].order(_(0).symbol)

      case carbonCount: Int =>
        val carbon = PeriodicTable.C -> carbonCount

        // Ascribed: the branded literal constructor narrows the `else` branch to
        // `... & Populated`, and the branch lub would otherwise be a union.
        val hydrogen: List[(Chemical.Element, Int)] =
          molecule.elements.at(PeriodicTable.H).lay(Nil): hydrogenCount =>
            List(PeriodicTable.H -> hydrogenCount)

        val rest =
          // two elements are left out of one molecule's few
          import proscenium.dysasymptotics.linearEdit

          molecule.elements.omit(PeriodicTable.C).omit(PeriodicTable.H)
          . to[List].order(_(0).symbol)

        carbon :: hydrogen + rest

    val suffix =
      val polarity =
        if molecule.charge == 0 then t"" else if molecule.charge < 0 then t"⁻" else t"⁺"

      val magnitude = if molecule.charge.abs < 2 then t"" else
        t"${molecule.charge.abs.show.chars.map(_.superscript).sift[Char].map(_.show).join}"

      t"$magnitude$polarity${molecule.state.let(_.show).or(t"")}"

    orderedElements.map: (element, count) =>
      val number =
        if count == 1 then t"" else count.show.chars.map(_.subscript).sift[Char].map(_.show).join

      t"${element.symbol}$number"

    . join +
      suffix

  // The chemical formula which `Showable` builds — element symbols with subscript counts, then the
  // charge and physical state — is a complete rendering of a molecule's state, needs no contextual
  // givens, and is how a reader recognises the value, so inspection delegates to it.
  given inspectable: [molecule <: Molecule] => molecule is Inspectable = showable.text(_)

  def apply(element: Chemical.Element): Molecule = element.molecule

case class Molecule
  ( elements: Map[Chemical.Element, Int], charge: Int, state: Optional[PhysicalState] = Unset )
extends Molecular derives Discernible:
  def molecule: Molecule = this
