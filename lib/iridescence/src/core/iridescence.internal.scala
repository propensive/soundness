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

import scala.collection.immutable.List
import scala.collection.immutable.Seq
import scala.quoted.{Type, *}

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*

object internal:
  private def named(using Quotes)(repr: quotes.reflect.TypeRepr): Text =
    repr.widen.dealias.typeSymbol.name.tt

  // Why a `color` is not converted to a `form`. It always aborts: `Perceptual.unconverted` is
  // never the conversion which is found, only the account of there being none.
  def unconverted[color <: Color: Type, form <: Color: Type]: Macro[color is Perceptual in form] =
    import quotes.reflect.*

    val source = TypeRepr.of[color].widen.dealias
    val target = TypeRepr.of[form].widen.dealias

    // `Cielab` and `Xyz` are measured against a white point, so every conversion to or from
    // either takes a `Colorimetry`.
    val measured = List(TypeRepr.of[Cielab], TypeRepr.of[Xyz]).exists: space =>
      source <:< space || target <:< space

    if measured && Expr.summon[Colorimetry].isEmpty then
      halt:
        m"""
          a ${named(source)} is converted to a ${named(target)} by way of a white point, and none
          is in scope: import a Colorimetry from colorimetry, such as
          colorimetry.daylightColorimetry
        """
    else
      halt(m"there is no conversion from a ${named(source)} to a ${named(target)}")


  // Why no blend mode applies to a `color`. It always aborts.
  def unmixed[color <: Color: Type]: Macro[color is Mixing] =
    import quotes.reflect.*

    val space = named(TypeRepr.of[color])

    if Expr.summon[color is Tonal].isEmpty then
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

  def rgbMacro(context: Expr[StringContext], insertions: Expr[Seq[Any]])(using Quotes)
  :   Expr[Chroma] =

    val parts: List[String] =
      context.value.getOrElse:
        halt(m"the StringContext extension method parameter does not appear to be inline")

      . parts.toList

    if parts.length != 1 then halt(m"an rgb literal cannot have substitutions")

    val raw: String = parts.head

    val hex: String =
      if raw.length == 7 && raw.startsWith("#") then raw.substring(1).nn else raw

    def isHex(ch: Char): Boolean =
      ch.isDigit || ((ch | 32) >= 'a' && (ch | 32) <= 'f')

    if hex.length != 6 || !hex.forall(isHex) then halt:
      m"""
        the color must be in the form ${"rgb\"#rrggbb\"".tt} or ${"rgb\"rrggbb\"".tt} where
        rr, gg and bb are 2-digit hex values
      """

    val red = Integer.parseInt(hex.substring(0, 2), 16)
    val green = Integer.parseInt(hex.substring(2, 4), 16)
    val blue = Integer.parseInt(hex.substring(4, 6), 16)

    '{Chroma(${Expr(red)}, ${Expr(green)}, ${Expr(blue)})}
