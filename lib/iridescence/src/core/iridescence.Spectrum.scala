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
package iridescence

import denominative.*
import vacuous.*
import fulminate.{m, panic}
import prepositional.*
import rudiments.*
import murmuration.to

object Spectrum:
  def apply[color <: Color: Perceptual in Srgb](colors0: List[Color in color])
  :   Spectrum in color =

    // The palette is matched in sRGB, so two of its colors are the same when they are there.
    given palette: ((Color in color) is Discernible) =
      Discernible.by[Color in color](_.to[Srgb])

    var colors = colors0.to[Set]

    def assign(target: Srgb): Color in color =
      if colors.nil then colors = colors0.to[Set]

      val nearest = colors.minimize: candidate =>
        val srgb = candidate.to[Srgb]
        val dr = srgb.red - target.red
        val dg = srgb.green - target.green
        val db = srgb.blue - target.blue
        dr*dr + dg*dg + db*db

      // The spectrum was refilled above if it had run dry, so it is empty only if the palette is.
      val chosen = nearest.or(panic(m"the spectrum's palette is empty"))

      colors = colors.except(Set(chosen))
      chosen

    new Spectrum:
      type Form = color
      val black:   Color in color = assign(Srgb(0, 0, 0))
      val white:   Color in color = assign(Srgb(1, 1, 1))
      val red:     Color in color = assign(Srgb(1, 0, 0))
      val green:   Color in color = assign(Srgb(0, 1, 0))
      val blue:    Color in color = assign(Srgb(0, 0, 1))
      val yellow:  Color in color = assign(Srgb(1, 1, 0))
      val cyan:    Color in color = assign(Srgb(0, 1, 1))
      val magenta: Color in color = assign(Srgb(1, 0, 1))

trait Spectrum:
  type Form <: Color
  val red: Color in Form
  val yellow: Color in Form
  val green: Color in Form
  val blue: Color in Form
  val cyan: Color in Form
  val magenta: Color in Form
  val black: Color in Form
  val white: Color in Form
