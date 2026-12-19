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
package jacinta

import soundness.*

// A document which is embedded is a resource of the tests' compilation alone (`req/test`): it
// is not on the classpath these tests run with, so what they find was put there as they were
// compiled.
object EmbeddingTests extends Suite("json-embedding", m"Jacinta embedding tests"):
  case class Role(name: Text, lines: Int, royal: Boolean) derives Discernible

  case class Play
    ( genre:     Text,
      acts:      Int,
      roles:     List[Role],
      performed: Double,
      source:    Optional[Text] )
  derives Discernible

  case class Sonnet(number: Long, first: String) derives Discernible

  val plays: Map[Text, Play] = cp"/jacinta/plays.json".embed[Map[Text, Play] in Json]
  val sonnets: List[Sonnet] = cp"/jacinta/sonnets.json".embed[List[Sonnet] in Json]

  def run(): Unit =
    test(m"an object is a map of its members"):
      plays.keys.to[Set]

    . assert(_ == Set(t"Hamlet", t"Twelfth Night", t"The Tempest"))

    test(m"a case class is made from the members which are its fields"):
      plays.at(t"Twelfth Night").let(_ == Play(t"comedy", 5, List(Role(t"Viola", 335, false)), 1602.0, Unset))

    . assert(_ == true)

    test(m"a member which is in the document is the value of an optional field"):
      plays.at(t"Hamlet").let(_.source)

    . assert(_ == t"Saxo Grammaticus")

    test(m"a list which the document does not have is empty"):
      plays.at(t"The Tempest").let(_.roles.nil)

    . assert(_ == true)

    test(m"an array is a list, in order, whatever its length"):
      sonnets.map(_.number)

    . assert(_ == List.range(1, 155).map(_.toLong))

    test(m"a string is itself"):
      sonnets.seek(_.number == 18L).let(_.first)

    . assert(_ == "Shall I compare thee to a summer's day?")

    test(m"the document is not on the classpath the tests run with"):
      Optional(runtimeClass(this).getResourceAsStream("/jacinta/plays.json")).absent

    . assert(_ == true)
