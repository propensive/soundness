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

import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import murmuration.*
import prepositional.*
import vacuous.*

object internal:
  private def named(tpe: Type)(using Quotes): Text =
    val plain = tpe.widen.dealias
    plain.symbol.lay(plain.show)(_.name)

  // Why a `color` is not converted to a `form`. It always aborts: `Perceptual.unconverted` is
  // never the conversion which is found, only the account of there being none.
  def unconverted[color <: Color: Lucid, form <: Color: Lucid]: Macro[color is Perceptual in form] =
    val source = Type[color].widen.dealias
    val target = Type[form].widen.dealias

    // `Cielab` and `Xyz` are measured against a white point, so every conversion to or from
    // either takes a `Colorimetry`.
    val measured = List[Type](Type[Cielab], Type[Xyz]).exists: space =>
      source <:< space || target <:< space

    if measured && Term.summon[Colorimetry].absent then
      halt:
        m"""
          a ${named(source)} is converted to a ${named(target)} by way of a white point, and none
          is in scope: import a Colorimetry from colorimetry, such as
          colorimetry.daylightColorimetry
        """
    else
      halt(m"there is no conversion from a ${named(source)} to a ${named(target)}")

  // Why no blend mode applies to a `color`. It always aborts.
  def unmixed[color <: Color: Lucid]: Macro[color is Mixing] =
    val space = named(Type[color])

    if Term.summon[color is Tonal].absent then
      halt:
        m"""
          the only blend mode for a $space is mixing.proportionalMixing: every other mode combines
          coordinates which run from 0 to 1, and those of a $space do not
        """
    else
      halt:
        m"""
          no blend mode is in scope for a $space: import one from mixing, such as
          mixing.proportionalMixing or mixing.multiplyMixing
        """

  def rgbMacro(context: Term of StringContext, insertions: Term of Variadic[Any]): Macro[Chroma] =
    val parts: Seq[String] =
      context.value.or:
        halt(m"the StringContext extension method parameter does not appear to be inline")

      . parts

    if parts.length != 1 then halt(m"an rgb literal cannot have substitutions")
    val raw: String = parts.head

    val hex: String =
      if Primitive.length(raw) == 7 && Primitive.startsWith(raw, "#")
      then Primitive.substring(raw, 1)
      else raw

    def isHex(ch: Char): Boolean =
      ch.isDigit || ((ch | 32) >= 'a' && (ch | 32) <= 'f')

    if Primitive.length(hex) != 6 || !hex.stdlib.forall(isHex) then halt:
      m"""
        the color must be in the form ${"rgb\"#rrggbb\""} or ${"rgb\"rrggbb\""} where
        rr, gg and bb are 2-digit hex values
      """

    val red = Integer.parseInt(Primitive.substring(hex, 0, 2), 16)
    val green = Integer.parseInt(Primitive.substring(hex, 2, 4), 16)
    val blue = Integer.parseInt(Primitive.substring(hex, 4, 6), 16)

    '{Chroma(${Term(red)}, ${Term(green)}, ${Term(blue)})}
