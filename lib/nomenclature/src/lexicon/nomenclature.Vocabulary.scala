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
package nomenclature

import anticipation.*
import murmuration.{map, filter}
import contingency.*
import rudiments.{at, indexed}
import murmuration.to
import vacuous.or
import gossamer.*
import hieroglyph.*
import prepositional.*
import turbulence.*
import zephyrine.*

import charsets.utf8Charset
import textSanitizers.skipSanitizer
import denominative.*
import denominative.dysasymptotics.linearSize

object Vocabulary:
  def apply[source: Streamable by Data over Credit, transport](adjectives: source, animals: source)
  :   Vocabulary over transport =

    Universal.cast[Vocabulary over transport](new Vocabulary(load(adjectives), load(animals)))

  private def load[source: Streamable by Data over Credit](resource: source): List[Text] =
    resource.read[Text].cut(t"\n").map(_.trim).filter(_ != t"")

class Vocabulary private (adjectives: List[Text], animals: List[Text]):
  type Transport

  private val adjectiveArray: Array[Text]^{} = adjectives.to[Array]
  private val animalArray:    Array[Text]^{} = animals.to[Array]
  private val animalCount:    Int          = animals.size

  private val adjectiveIndex: Map[Text, Int] =
    adjectives.indexed.map { (word, ordinal) => (word, ordinal.n0) }.to[Map]

  private val animalIndex: Map[Text, Int] =
    animals.indexed.map { (word, ordinal) => (word, ordinal.n0) }.to[Map]

  def size: Int = adjectiveArray.length*animalCount

  def name(ordinal: Int)(using Tactic[Moniker.Error]): Text =
    if ordinal < 0 || ordinal >= size
    then abort(Moniker.Error(Moniker.Error.Reason.OutOfRange(ordinal)))
    else
      val adjective = adjectiveArray.readUnchecked(ordinal/animalCount)
      val animal = animalArray.readUnchecked(ordinal%animalCount)
      t"$adjective-$animal"

  def number(moniker: Text)(using Tactic[Moniker.Error]): Int =
    moniker.cut(t"-") match
      case List(adjective, animal) =>
        val first = adjectiveIndex.at(adjective).or:
          abort(Moniker.Error(Moniker.Error.Reason.UnknownWord(adjective)))

        val second = animalIndex.at(animal).or:
          abort(Moniker.Error(Moniker.Error.Reason.UnknownWord(animal)))

        first*animalCount + second

      case _ =>
        abort(Moniker.Error(Moniker.Error.Reason.Malformed(moniker)))
