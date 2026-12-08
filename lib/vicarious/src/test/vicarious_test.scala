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
package vicarious

import soundness.*

import scala.language.dynamics

object Tests extends Suite("proxy", m"Vicarious Tests"):
  trait Codec:
    type Self
    type Form

  type Json

  case class Person(name: String, age: Int)
  case class Duel(challenger: Person, opponent: Person)

  def run(): Unit =
    val nameCodec: String is Codec in Json =
      new Codec:
        type Self = String
        type Form = Json

    val ageCodec: Int is Codec in Json =
      new Codec:
        type Self = Int
        type Form = Json

    val duelSpecific: Duel is Specific over (Codec in Json) =
      specifically:
        case root.opponent.name()  => nameCodec
        case root.challenger.age() => ageCodec

    suite(m"Specific builder tests"):
      test(m"Specific records the overridden paths"):
        duelSpecific.instances.keys
      . assert(_ == Set("opponent.name", "challenger.age"))

      test(m"Specific stores the instance for a path"):
        Universal.eq(Universal.cast[AnyRef](duelSpecific.instances("opponent.name")), nameCodec)
      . assert(identity(_))

      test(m"An invalid field path does not compile"):
        demilitarize:
          val bad: Duel is Specific over (Codec in Json) =
            specifically:
              case root.opponent.invalid() => nameCodec
      . assert(!_.nil)

      test(m"An instance of the wrong type does not compile"):
        demilitarize:
          val bad: Duel is Specific over (Codec in Json) =
            specifically:
              case root.opponent.name() => ageCodec
      . assert(!_.nil)

    suite(m"Catalog tests"):
      val duel = Duel(Person("Tybalt", 24), Person("Mercutio", 26))

      test(m"A catalog has a value for the root and for every field"):
        catalog(duel)([field] => (field: field) => Universal.toString(field)).size
      . assert(_ == 7)

      test(m"A catalog's values are in depth-first order"):
        catalog(duel)([field] => (field: field) => Universal.toString(field)).values.readUnchecked(5)
      . assert(_ == "Mercutio")
