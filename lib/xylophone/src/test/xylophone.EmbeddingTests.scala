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
package xylophone

import soundness.*

// A document which is embedded is a resource of the tests' compilation alone (`req/test`): it
// is not on the classpath these tests run with, so what they find was put there as they were
// compiled.
object EmbeddingTests extends Suite("xml-embedding", m"Xylophone embedding tests"):
  case class Role(name: Text, lines: Int, royal: Boolean) derives Discernible

  case class Play
    ( title:          Text,
      acts:           Int,
      genre:          Text,
      role:           List[Role],
      firstPerformed: Double,
      source:         Optional[Text] )
  derives Discernible

  // The root's own name is not asked for: a list is every child element of it. A play's title
  // and acts are attributes, and its other fields are child elements.
  val plays: List[Play] = cp"/xylophone/plays.xml".embed[List[Play] in Xml]

  def run(): Unit =
    test(m"every play is embedded, in order"):
      plays.map(_.title)

    . assert(_ == List(t"Hamlet", t"Othello", t"Tempest"))

    test(m"a case class is made from the parts which are its fields"):
      plays.seek(_.title == t"Othello")

    . assert(_ == Play(t"Othello", 5, t"tragedy", List(Role(t"Iago", 1088, false)), 1604.0, Unset))

    test(m"a field which is a list is every part of its name"):
      plays.seek(_.title == t"Hamlet").let(_.role.map(_.name))

    . assert(_ == List(t"Hamlet", t"Ophelia"))

    test(m"a part which is in the document is the value of an optional field"):
      plays.seek(_.title == t"Hamlet").let(_.source)

    . assert(_ == t"Saxo Grammaticus")

    test(m"a list which the document does not have is empty"):
      plays.seek(_.title == t"Tempest").let(_.role.nil)

    . assert(_ == true)

    test(m"the document is not on the classpath the tests run with"):
      Optional(runtimeClass(this).getResourceAsStream("/xylophone/plays.xml")).absent

    . assert(_ == true)
