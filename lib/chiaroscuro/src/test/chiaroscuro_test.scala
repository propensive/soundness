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
package chiaroscuro

import soundness.*

import textMetrics.uniformMetric
import chiaroscuro.teletypeables.juxtapositionTeletype

case class Person(name: Text, age: Int) derives Discernible
case class Play(title: Text, hero: Person, cast: List[Person]) derives Discernible

case class IdName(id: Text, name: Text)

// A plain class, so no reflection can decompose it structurally, whose `Showable` and
// `Inspectable` deliberately disagree — which of the two a decomposition uses is then visible.
class Divergent(val n: Int)

object Divergent:
  given showable: Divergent is Showable = divergent => t"shown-${divergent.n}"
  given inspectable: [divergent <: Divergent] => divergent is Inspectable = divergent =>
    t"inspected-${divergent.n}"

import Decomposition.*

object Tests extends Suite("contrast", m"Chiaroscuro tests"):
  def run(): Unit =
    suite(m"Decomposition tests"):
      test(m"Decompose an unknown type"):
        24.decompose

      . assert(_ == Decomposition.Primitive("Int", "24", 24))

      // Decomposition renders its leaves through `Inspectable`, not `Showable`: a test failure
      // is read by a programmer, so it should show what `.inspect` shows. Before this, the two
      // could disagree — the same value decomposed one way and inspected another.
      test(m"A leaf is decomposed through Inspectable, not Showable"):
        Divergent(7).decompose

      . assert:
          case Decomposition.Primitive(_, text, _) => text == "inspected-7"
          case _                     => false

      test(m"Decompose a known type"):
        "hello".decompose

      . assert(_ == Decomposition.Primitive("Text", "hello", "hello"))


      test(m"Decompose a person"):
        Person("Hamlet", 30).decompose

      . assert: value =>
          value == Product
            ( "Person",
              Map("name" -> Decomposition.Primitive("Text", "Hamlet", "Hamlet"),
                  "age"  -> Decomposition.Primitive("Int", "30", 30)),
              Person("Hamlet", 30))

      test(m"Decompose a play"):
        Play("Hamlet", Person("Hamlet", 30), Nil).decompose

      . assert:
          _ == Product
                ("Play",
                 Map("title" -> Decomposition.Primitive("Text", "Hamlet", "Hamlet"),
                     "hero"  -> Product
                                  ("Person",
                                   Map("name" -> Decomposition.Primitive("Text", "Hamlet", "Hamlet"),
                                       "age"  -> Decomposition.Primitive("Int", "30", 30)),
                                   Person("Hamlet", 30)),
                     "cast"  -> Decomposition.Sequence("List", Nil, Nil)),
                 Play("Hamlet", Person("Hamlet", 30), Nil))

      test(m"Decompose a sequence"):
        val list: List[Char] = List('a', 'b')
        list.decompose

      . assert:
          _ == Decomposition.Sequence("List", List(Decomposition.Primitive("Char", "'a'", 'a'),
                                      Decomposition.Primitive("Char", "'b'", 'b')), List('a', 'b'))

      test(m"Decompose an optional value"):
        val x: Optional[Int] = 12
        x.decompose

      . assert(_ == Sum("Optional", Decomposition.Primitive("Int", "12", 12), 12))

      test(m"Decompose an unset optional"):
        val x: Optional[Int] = Unset
        x.decompose

      . assert(_ == Sum("Optional", Decomposition.Primitive("Unset", "∅", Unset), Unset))

      test(m"Decompose a non-showable value"):
        3.1415926.decompose

      . assert(_ == Decomposition.Primitive("Double", "3.1415926", 3.1415926))

      // Decomposition renders through `Inspectable`, not `Showable`, so a `Decimalizer` in
      // scope no longer rounds it: a test failure should report the value it compared, not a
      // display form of it.
      test(m"A Decimalizer does not round a decomposed value"):
        given Decimalizer(3)
        3.1415926.decompose

      . assert(_ == Decomposition.Primitive("Double", "3.1415926", 3.1415926))

      test(m"Decompose an Any-typed value"):
        val x: Any = "hello"
        x.decompose

      . assert(_ == Decomposition.Primitive("Any", "hello", "hello"))

      test(m"Decompose list of Any-typed value"):
        val x: List[Any] = List("hello")
        x.decompose

      . assert(_ == Decomposition.Sequence("List", List(Decomposition.Primitive("Any", "hello", "hello")), List("hello")))

      test(m"Decompose list of list of text"):
        val x: List[List[Text]] = List(List("hello"))
        x.decompose

      . assert(_ == Decomposition.Sequence("List", List(Decomposition.Sequence("List", List(Decomposition.Primitive("Text", "hello", "hello")), List("hello"))), List(List("hello"))))


      aspirationally:
        test(m"Structural comparison"):
          val cast = List(Person("Cassio", 19), Person("Æmilia", 32))
          Play("Othello", Person("Othello", 49), cast)

        . assert: play =>
            val cast = List(Person("Emilia", 32), Person("Cassio", 19))
            play == Play("Othello", Person("Othello", 43), cast)

        test(m"Text comparison"):
          "The quick brown fox jumps over the lazy dog"
        . assert(_ == "The quick brown foxes jumped over the dog")

    suite(m"Juxtaposition rendering tests"):
      // `Text is Measurable` is derived generically from `Char is Measurable`, as escritoire does.
      given charMeasurable: Char is Measurable = _.show.metrics

      given palette: JuxtapositionPalette = new JuxtapositionPalette:
        def background: Color in Srgb  = WebColors.Black
        def foreground: Color in Srgb  = WebColors.White
        def unaccented: Color in Srgb  = WebColors.DimGray
        def informative: Color in Srgb = WebColors.Silver
        def subdued: Color in Srgb     = WebColors.DimGray
        def positive: Color in Srgb    = WebColors.LimeGreen
        def negative: Color in Srgb    = WebColors.Red

      // `juxtapositionTeletype` is no longer in `Juxtaposition`'s implicit scope, and escapade
      // renders any `Showable` value unstyled, so a call site which fails to import it degrades
      // silently rather than failing to compile. These assertions pin the real renderer's output.
      // `juxtapositionTeletype` is no longer in `Juxtaposition`'s implicit scope, and escapade
      // renders any `Showable` value unstyled, so a call site which fails to import it degrades
      // silently — printing `Collation(Text,List(…))` — rather than failing to compile.
      test(m"A differing pair renders as a difference table, not as the enum's text"):
        "alpha".contrast("alpha".sub("a", "b")).teletype.plain.trim
      . assert(_ == """────┬─────┬────
   ⁰│alpha│⁵   
   ₀│blphb│₅   
────┴─────┴────""")

      test(m"An equal pair renders as the expected value"):
        24.contrast(24).teletype.plain
      . assert(_ == "The value 24 was expected")
