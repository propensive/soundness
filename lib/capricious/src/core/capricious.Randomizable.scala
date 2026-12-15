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
package capricious

import scala.caps
import scala.language.experimental.genericNumberLiterals

import contingency.*
import fulminate.*
import prepositional.*
import murmuration.to
import wisteria.*

object Randomizable extends Derivation[[derivation] =>> derivation is Randomizable]:
  given long: Long is Randomizable = _.long()
  given byte: Byte is Randomizable = long.map(_.toByte)
  given short: Short is Randomizable = long.map(_.toShort)
  given int: Int is Randomizable = long.map(_.toInt)
  given char: Char is Randomizable = long.map(_.toChar)
  given seed: Seed is Randomizable = long.map(Seed(_))
  given boolean: Boolean is Randomizable = long.map(_ < 0L)

  given list: [element] => (randomizable: => element is Randomizable) => (size: Random.Size)
  =>  List[element] is Randomizable =

    // Laundered pure: the by-name element instance shares this instance's given-resolution
    // lifetime (the codec-thunk seal pattern; see rep/DECISIONS.md).
    // [by-name-capture] by-name element instance sealed into given
    caps.unsafe.unsafeAssumePure:
      random =>
        given random0: (Random^{random}) = random
        List.fill(size.generate(random))(randomizable.randomize(random))

  given set: [element: Discernible] => (randomizable: => element is Randomizable)
  =>  ( size: Random.Size )
  =>  Set[element] is Randomizable =

    // Laundered pure: the by-name element instance shares this instance's given-resolution
    // lifetime (the codec-thunk seal pattern; see rep/DECISIONS.md).
    // [by-name-capture] by-name element instance sealed into given
    caps.unsafe.unsafeAssumePure:
      random =>
        given random0: (Random^{random}) = random
        List.fill(size.generate(random))(randomizable.randomize(random)).to[Set]

  given frozenArray: [element] => (randomizable: => element is Randomizable)
  =>  ( tag: ClassTag[element] )
  =>  ( size: Random.Size )
  =>  (Array[element]^{}) is Randomizable =

    // Laundered pure, as for `list` above.
    // [by-name-capture] by-name element instance sealed into given
    caps.unsafe.unsafeAssumePure:
      random =>
        given random0: (Random^{random}) = random
        Array.fill(size.generate(random))(randomizable.randomize(random))

  given double: Distribution => Double is Randomizable = summon[Distribution].transform(_)

  inline def conjunction[derivation <: Product: ProductReflection]: derivation is Randomizable =
    random => build[derivation]: [field] => _.randomize(random)

  // The label is one of the sum's own, so `delegate` cannot raise `Variant.Error`: that error is
  // an impossible state here, so it is handled where it arises, as a panic, rather than demanded
  // of the caller. The tactic is a local one, since a derivation cannot see the scoped tactic of
  // `safely`.
  inline def disjunction[derivation: SumReflection]: derivation is Randomizable = random =>
    val labels = variantLabels.stdlib
    val label = labels(java.lang.Math.floorMod(random.long(), labels.length.toLong).toInt)
    given tactic: Tactic[Variant.Error] = Tactic.Throw()

    try delegate(label)([variant <: derivation] => _.randomize(random))
    catch case error: Variant.Error =>
      panic(m"the label $label, taken from the sum's own variants, names none of them")

trait Randomizable extends Typeclass:
  def apply()(using random: Random): Self = randomize(random)
  def randomize(random: Random): Self

  def map[self2](lambda: Self => self2): (self2 is Randomizable)^{this, lambda} =
    random => lambda(randomize(random))
