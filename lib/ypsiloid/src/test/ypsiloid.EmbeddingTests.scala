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
package ypsiloid

import soundness.*

// A document which is embedded is a resource of the tests' compilation alone (`req/test`): it
// is not on the classpath these tests run with, so what they find was put there as they were
// compiled.
object EmbeddingTests extends Suite("yaml-embedding", m"Ypsiloid embedding tests"):
  case class Role(name: Text, lines: Int, royal: Boolean) derives Discernible

  case class Play
    ( genre:          Text,
      acts:           Int,
      roles:          List[Role],
      firstPerformed: Double,
      source:         Optional[Text] )
  derives Discernible

  val plays: List[(Text, Play)] = cp"/ypsiloid/plays.yaml".embed[List[(Text, Play)] in Yaml]
  val index: Map[Text, Play] = cp"/ypsiloid/plays.yaml".embed[Map[Text, Play] in Yaml]

  def run(): Unit =
    test(m"a mapping is the list of its entries, in order"):
      plays.map(_(0))

    . assert(_ == List(t"Hamlet", t"Othello", t"Tempest"))

    test(m"a case class is made from the entries which are its fields"):
      index.at(t"Othello")

    . assert(_ == Play(t"tragedy", 5, List(Role(t"Iago", 1088, false)), 1604.0, Unset))

    test(m"a sequence is a list, whether it is written in flow or in block"):
      index.at(t"Hamlet").let(_.roles.map(_.name))

    . assert(_ == List(t"Hamlet", t"Ophelia"))

    test(m"an entry which is in the document is the value of an optional field"):
      index.at(t"Hamlet").let(_.source)

    . assert(_ == t"Saxo Grammaticus")

    test(m"a list which the document does not have is empty"):
      index.at(t"Tempest").let(_.roles.nil)

    . assert(_ == true)

    test(m"the document is not on the classpath the tests run with"):
      Optional(runtimeClass(this).getResourceAsStream("/ypsiloid/plays.yaml")).absent

    . assert(_ == true)
