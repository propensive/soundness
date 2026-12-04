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
package gigantism

import soundness.*

case class Colour(name: Text)

case class Shape(name: Text)

case class Missing(name: Text)

class Lonely

object Colours:
  given red: Colour = Colour(t"red")
  given green: Colour = Colour(t"green")
  given blue: Colour = Colour(t"blue")

object Shapes:
  given square: Shape = Shape(t"square")

object Tests extends Suite("macros", m"Gigantism Tests"):
  def run(): Unit =
    suite(m"Summoning every instance"):
      test(m"No instances are found when none are in scope"):
        List.from(every[Missing].values)
      . assert(_ == Nil)

      test(m"A single instance in scope is found"):
        import Shapes.square
        List.from(every[Shape].values)
      . assert(_ == List(Shape(t"square")))

      test(m"Every mutually-ambiguous instance in scope is found"):
        import Colours.{red, green, blue}
        Set.from(every[Colour].values.map(_.name))
      . assert(_ == Set(t"red", t"green", t"blue"))

      test(m"Only the imported instances are found"):
        import Colours.{red, blue}
        Set.from(every[Colour].values.map(_.name))
      . assert(_ == Set(t"red", t"blue"))

      test(m"Instances are not found outside their import scope"):
        every[Colour].values
      . assert(_ == Nil)

      test(m"A locally-defined instance is found"):
        given local: Shape = Shape(t"triangle")
        List.from(every[Shape].values)
      . assert(_ == List(Shape(t"triangle")))

      test(m"Local and imported instances are both found"):
        import Shapes.square
        given local: Shape = Shape(t"triangle")
        Set.from(every[Shape].values.map(_.name))
      . assert(_ == Set(t"square", t"triangle"))

      test(m"The default given collects every instance"):
        import Colours.{red, green}
        Set.from(summon[Every[Colour]].values.map(_.name))
      . assert(_ == Set(t"red", t"green"))

    suite(m"Terms known by a bound"):
      test(m"A narrower term is passed where a bound is expected"):
        described(7)
      . assert(_ == "7")

      test(m"Terms of different types are collected as terms of a bound"):
        gathered(1, "two")
      . assert(_ == List[Any](1, "two"))

      test(m"A term known by a bound is returned as a term of the bound"):
        answer
      . assert(_ == 42)

      test(m"A fallback of a wider type needs no conversion"):
        fallback(3)
      . assert(_ == 3)

    suite(m"Terms"):
      val text: Text = t"hello"

      test(m"An application of a selection is seen by its shape"):
        val count: Int = 3
        shape(count + 1)
      . assert(_ == t"apply count + 1")

      test(m"A literal is seen by its shape"):
        shape(42)
      . assert(_ == t"literal 42")

      test(m"A local identifier is seen by its shape"):
        val count: Int = 3
        shape(count)
      . assert(_ == t"ident count")

      test(m"A quote pattern matches a term and rebuilds it"):
        swap(text.length - 10)
      . assert(_ == -5)

      test(m"Operands swapped by a quote keep their meaning"):
        swap(text.length + 10)
      . assert(_ == 15)

    suite(m"Types"):
      test(m"An applied type is seen by its shape"):
        typeShape[List[Int]]
      . assert(_ == t"applied List 1")

      test(m"A type constructor is a type of a higher kind"):
        typeShape[Option]
      . assert(_ == t"ref Option")

      test(m"A type known only as a value can be quoted"):
        none[Text]
      . assert(_ == None)

    suite(m"Symbols"):
      test(m"A class is known by its kind, owner and companion"):
        kind[Colour]
      . assert(_ == t"class Colour in gigantism, companion Colour, as gigantism.Colour")

      test(m"A class without a companion says so"):
        kind[Lonely]
      . assert(_ == t"class Lonely in gigantism, no companion, as gigantism.Lonely")

      test(m"An opaque type is an alias, not a class"):
        kind[Text]
      . assert(_ == t"alias Text")

      test(m"A method call refers to a method"):
        termKind(Colour(t"red"))
      . assert(_ == t"method apply")

      test(m"An object refers to a module"):
        termKind(Colours)
      . assert(_ == t"module Colours")

      test(m"A local value refers to a field"):
        val count: Int = 3
        termKind(count)
      . assert(_ == t"field count, as count")

      test(m"A literal refers to no definition"):
        termKind(42)
      . assert(_ == t"none")
