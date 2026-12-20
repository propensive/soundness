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
package adversaria

import soundness.*

final case class ident() extends StaticAnnotation derives Discernible
final case class unique() extends StaticAnnotation derives Discernible
final case class number(number: Int) extends StaticAnnotation derives Discernible
final case class ref(x: Int) extends StaticAnnotation derives Discernible

object marker:
  // By its identifier: the type argument is a phantom, and needs no instance of its own.
  given discernible: [topic] => marker[topic] is Discernible = Discernible.by[marker[topic]](_.id)

// A type-parameterized annotation, used to check that adversaria can read and
// filter annotations by their type argument (e.g. `@marker[Person]`).
final case class marker[topic](id: Int) extends StaticAnnotation

case class Marked
  ( @marker[Person](1) @marker[Play](2) one: Int,
    @marker[Play](3)                    two: Int )

// A bare `@marker(…)` (no explicit type argument) infers `marker[Any]`, so it is
// read by a `marker[Any]` query alongside an explicit `@marker[Any]`, but not by
// a `marker[Person]` query.
case class Tagged
  ( @marker(1)         bare:     Int,
    @marker[Any](2)    anyArg:   Int,
    @marker[Person](3) specific: Int )

case class Person(name: Text, @ident email: Text) derives Discernible

@number(10)
case class Play(title: Text)

case class Part(player: Person, @ident @unique lines: Long) derives Discernible

case class Letters(@ref(1) alpha: Int, @ref(2) @ref(3) beta: Int, gamma: Int, @ref(4) delta: Int)
derives Discernible

object Example1:
  val lines: Int = 42
  val title: String = "TWELFTH NIGHT"
  val night: 12 = 12

sealed trait Colored

@number(3)
case class Hsv(hue: Double, saturation: Double, @ident value: Double) extends Colored

@unique()
case class Rgb(red: Int, green: Int, blue: Int) extends Colored
