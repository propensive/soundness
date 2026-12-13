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

import scala.math

import prepositional.*

object Cielab:
  given xyz: (colorimetry: Colorimetry) => Cielab is Perceptual in Xyz =
    color =>
      def clamp(v: Double): Double = if v*v*v > 0.008856 then v*v*v else (v - 16.0/116)/7.787

      val y = clamp((color.lightness + 16)/116)*colorimetry.y2
      val x = clamp(color.greenRed/500 + (color.lightness + 16)/116)*colorimetry.x2
      val z = clamp((color.lightness + 16)/116 - color.blueYellow/200)*colorimetry.z2

      Xyz(x, y, z)

  given srgb: Colorimetry => Cielab is Perceptual in Srgb = _.to[Xyz].to[Srgb]

// L*, a* and b*, in that order: `greenRed` is a*, negative toward green and positive toward
// red, and `blueYellow` is b*, negative toward blue and positive toward yellow.
case class Cielab(lightness: Double, greenRed: Double, blueYellow: Double) extends Color
derives Discernible:
  type Form = Cielab

  def delta(that: Cielab): Double =
    val dl = lightness - that.lightness
    val da = greenRed - that.greenRed
    val db = blueYellow - that.blueYellow
    math.sqrt(dl*dl + da*da + db*db)

  def mix(that: Cielab, ratio: Double = 0.5): Cielab =
    Cielab
      ( lightness*(1 - ratio) + that.lightness*ratio,
        greenRed*(1 - ratio) + that.greenRed*ratio,
        blueYellow*(1 - ratio) + that.blueYellow*ratio )
