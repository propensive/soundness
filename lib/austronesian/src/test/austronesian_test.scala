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
package austronesian

import soundness.*


case class Person(name: Text, age: Int) derives Discernible
case class Troupe(players: List[Person], size: Int) derives Discernible

// Recursion through a collection (#1431).
case class Tree(value: Text, children: List[Tree]) derives Discernible

// A field which may be absent.
case class Sonnet(number: Int, dedication: Optional[Text]) derives Discernible

// Bytes, which cross as a `byte[]`.
case class Scroll(title: Text, content: Data) derives Discernible

enum Color derives Discernible:
  case Red, Green, Blue

object Tests extends Suite("pojo", m"Austronesian tests"):
  // An array of a text and a number is given its element type here, `Object`: left to be
  // inferred it is what `String` and `Integer` share, and on the JDK that is an interface
  // (`java.lang.constant.Constable`) which Android's `String` does not have.
  def run(): Unit =
    test(m"Serialize a case class")(Person("Hamlet", 30).pojo)
    . assert(_ === Pojo(scala.Array[Object]("Hamlet", java.lang.Integer.valueOf(30).nn)))

    test(m"Serialize a list of longs")((List(1L, 99L, 203L): List[Long]).pojo)
    . assert(_ === Pojo(scala.Array[Object](java.lang.Long.valueOf(1L).nn, java.lang.Long.valueOf(99L).nn, java.lang.Long.valueOf(203L).nn)))

    test(m"Serialize a list of case classes")
      ((List(Person("Juliet", 13), Person("Lear", 80)): List[Person]).pojo)
    . assert(_ === Pojo(scala.Array[Object](scala.Array[Object]("Juliet", java.lang.Integer.valueOf(13).nn), scala.Array[Object]("Lear", java.lang.Integer.valueOf(80).nn))))

    test(m"Serialize a nested case class structure"):
      Troupe(List(Person("Bottom", 40), Person("Flute", 20)), 2).pojo
    . assert(_ === Pojo(scala.Array[Object](scala.Array[Object](scala.Array[Any]("Bottom", 40), scala.Array[Any]("Flute", 20)), java.lang.Integer.valueOf(2).nn)))

    val troupe = Troupe(List(Person("Bottom", 40), Person("Flute", 20)), 2)

    test(m"Roundtrip a nested case class"):
      unsafely(troupe.pojo.as[Troupe])
    . assert(_ == troupe)

    test(m"Encode an enum"):
      val color: Color = Color.Green
      color.pojo
    . assert(_ === Pojo(scala.Array("Green", scala.Array[Any]())))

    test(m"Roundtrip an enum"):
      val color: Color = Color.Green
      unsafely(color.pojo.as[Color])
    . assert(_ == Color.Green)

    test(m"Encode a present optional field as an array of one"):
      Sonnet(18, t"Mr. W. H.").pojo
    . assert(_ === Pojo(scala.Array[Object](java.lang.Integer.valueOf(18).nn, scala.Array[Object]("Mr. W. H."))))

    test(m"Encode an absent optional field as an empty array"):
      Sonnet(18, Unset).pojo
    . assert(_ === Pojo(scala.Array[Object](java.lang.Integer.valueOf(18).nn, scala.Array[Object]())))

    test(m"Roundtrip a present optional field"):
      unsafely(Sonnet(18, t"Mr. W. H.").pojo.as[Sonnet])
    . assert(_ == Sonnet(18, t"Mr. W. H."))

    test(m"Roundtrip an absent optional field"):
      unsafely(Sonnet(130, Unset).pojo.as[Sonnet])
    . assert(_ == Sonnet(130, Unset))

    test(m"An optional of two values is rejected"):
      val pojo = Pojo(scala.Array[Object](java.lang.Integer.valueOf(18).nn, scala.Array[Object]("Mr.", "W. H.")))
      safely(pojo.as[Sonnet])
    . assert(_ == Unset)

    test(m"Bytes are encoded as a byte array"):
      Universal.cast[Object](Data(1, 2, 3).pojo).isInstanceOf[scala.Array[Byte]]
    . assert(_ == true)

    test(m"Roundtrip a case class holding bytes"):
      unsafely(Scroll(t"Prospero's book", Data(1, 2, 3)).pojo.as[Scroll])
    . assert(_ == Scroll(t"Prospero's book", Data(1, 2, 3)))

    test(m"A text is not decoded as bytes"):
      safely(t"Prospero's book".pojo.as[Data])
    . assert(_ == Unset)

    val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))

    test(m"Roundtrip a type recursive through a List"):
      unsafely(tree.pojo.as[Tree])
    . assert(_ == tree)
