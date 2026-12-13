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
package geodesy

import anticipation.*
import hypotenuse.*
import prepositional.*
import spectacular.*
import symbolism.*

object angleInternal:
  opaque type Angle = Double

  object Angle:
    private val c = 2*π

    def apply(value: Double): Angle = value
    def degrees(value: Double): Angle = value*π/180
    def turns(value: Double): Angle = value*c

    given discernible: Angle is Discernible = summon[Double is Discernible]

    given addable: Angle is Addable by Angle to Angle = Addable: (left, right) => (left + right)%c

    given subtractable: Angle is Subtractable by Angle to Angle =
      Subtractable: (left, right) => (c + left - right)%c

    given multiplicable: Angle is Multiplicable by Double to Angle =
      Multiplicable: (left, right) => (left*right)%c

    given divisible: Angle is Divisible by Double to Angle =
      Divisible: (left, right) => (left/right)%c

    given multiplicable2: Double is Multiplicable by Angle to Angle =
      Multiplicable: (left, right) => (left*right)%c

    // An angle is as often a whole number of a unit as a fraction of one (`30*ArcMinute`), so
    // the integral types scale it too, in both positions.
    given multiplicableInt: Angle is Multiplicable by Int to Angle =
      Multiplicable: (left, right) => (left*right)%c

    given divisibleInt: Angle is Divisible by Int to Angle =
      Divisible: (left, right) => (left/right)%c

    given intMultiplicable: Int is Multiplicable by Angle to Angle =
      Multiplicable: (left, right) => (left*right)%c

    given multiplicableLong: Angle is Multiplicable by Long to Angle =
      Multiplicable: (left, right) => (left*right)%c

    given divisibleLong: Angle is Divisible by Long to Angle =
      Divisible: (left, right) => (left/right)%c

    given longMultiplicable: Long is Multiplicable by Angle to Angle =
      Multiplicable: (left, right) => (left*right)%c

    // Degrees at full precision, unlike `angleShowable`, which fixes one decimal place because
    // it is for display: an inspection which rounded would hide the state it exists to show.
    given inspectable: [angle <: Angle] => angle is Inspectable = angle =>
      (Text((angle: Angle).degrees).s+"°").tt

  extension (angle: Angle)
    def degrees: Double = angle*180/π

    def radians: Double = angle
    def turns: Double = angle/(2*π)
    def principal: Angle = angle%%(2*π)
    def canonical: Angle = (angle + π).principal - π
