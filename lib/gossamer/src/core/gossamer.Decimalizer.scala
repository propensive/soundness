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
package gossamer

import anticipation.*
import hypotenuse.*
import rudiments.*
import vacuous.*

case class Decimalizer
  ( significantFigures: Optional[Int]  = Unset,
    decimalPlaces:      Optional[Int]  = Unset,
    decimalPoint:       Char           = '.',
    minusSign:          Char           = '-',
    plusSign:           Optional[Char] = Unset,
    exponent:           Text           = "×10".tt,
    exponentThreshold:  Optional[Int]  = 3,
    superscript:        Boolean        = true,
    exponentMultiple:   Int            = 1,
    infinity:           Text           = "\u221e".tt,
    nan:                Text           = "\u2209\u211d".tt )
extends DecimalConverter:
  def exponentScale(index: Int, a: Int): Int =
    if index == 0 then a else exponentScale(index/10, a + 1)

  def decimalize(double: Double): Text =
    if double.isFinite then
      val negative: Boolean = double < 0.0
      val abs: Double = double.abs

      val baseScale: Int = if double.coincides(0) then 0 else log10(abs).floor.double.toInt

      // Whether rounding `norm` to `digits` digits carries past its leading digit: every digit
      // kept is a nine and the first digit dropped rounds up, as in 9.96 to one decimal place.
      @tailrec
      def carries(focus: Double, index: Int, digits: Int): Boolean =
        val digit = focus.toLong
        val next = (focus - digit)*10

        if digit != 9 then false
        else if digits <= index then next >= 5
        else carries(next, index + 1, digits)

      // A carry past the leading digit makes the rounded value the next power of ten, which has
      // one more integer digit and possibly an exponent, so it is rendered afresh at that scale.
      def render(baseScale: Int, norm: Double): Text =
        val exponentiate = exponentThreshold.lay(false)(baseScale.abs >= _)

        val exponentValue =
          if exponentiate then (baseScale/exponentMultiple)*exponentMultiple else 0

        val scale = baseScale - exponentValue

        val digits: Int = significantFigures.or(decimalPlaces.let(1 + scale + _)).or(3)

        if carries(norm, 1, digits) then render(baseScale + 1, 1.0) else
          // The sign character and its presence are one value: the flag previously implied
          // plusSign's presence from sixty lines away, which the write below had to assert.
          val signChar: Optional[Char] =
            if double.coincides(0.0) then Unset else if negative then minusSign else plusSign

          val sign = signChar.present

          @tailrec
          def write
            ( chars: scala.Array[Char]^, bcd: Long, index: Int, carry: Boolean, point: Int )
          :   Unit =

            if index >= 0 then
              var digit = bcd & 15
              var carry2 = carry

              if index == point then chars(index) = decimalPoint else
                if carry then digit += 1

                if digit == 10 then chars(index) = '0' else
                  carry2 = false
                  chars(index) = (digit + '0').toChar

              write(chars, if index != point then (bcd >> 4) else bcd, index - 1, carry2, point)

          @tailrec
          def recur(focus: Double, bcd: Long, index: Int): scala.Array[Char]^ =
            val digit = focus.toLong
            val next: Double = (focus - digit)*10
            val bcd2 = (bcd << 4) + focus.toLong

            if digits <= index then
              val shift = (scale - digits + 1).max(0)
              val point = scale.max(0) + 1
              val length = shift + index - scale.min(0)

              val suffix: Int =
                if !exponentiate then 0 else
                  exponent.length + (if exponentValue < 0 then 1 else 0) +
                    exponentScale(exponentValue, 0)

              val fullLength = (if sign then 1 else 0) + (if point < length then 1 else 0) + length
              val array = new scala.Array[Char](fullLength + suffix)

              if exponentiate then
                var index = 0

                while index < exponent.length do
                  array(index + fullLength) = exponent.s.charAt(index)
                  index += 1

                if exponentValue < 0
                then array(index + fullLength) = if superscript then '¯' else '-'

                index = fullLength + suffix - 1
                var exp = exponentValue.abs

                while exp > 0 do
                  val digit = exp%10

                  array(index) = if !superscript then ('0' + digit).toChar else digit match
                    case 1     => '\u00b9'
                    case 2 | 3 => ('\u00b0' + digit).toChar
                    case digit => ('⁰' + digit).toChar

                  exp /= 10
                  index -= 1

              write
                ( array,
                  bcd2 << shift*4,
                  fullLength - 1,
                  next >= 5,
                  if sign then point + 1 else point )

              array

            else
              recur(next, bcd2, index + 1)

          val chars: scala.Array[Char]^ = recur(norm, 0L, 1)
          signChar.let(chars(0) = _)

          Text(new String(chars))

      render(baseScale, abs*(10 ** -baseScale))
    else if double.isNaN then
      nan
    else if double.isNegInfinity then
      t"$minusSign$infinity"
    else
      infinity
