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
package distillate

import anticipation.*
import denominative.*
import prepositional.*
import rudiments.*
import vacuous.*

// Numbers read from text without exceptions. Each parser takes the value to yield when the text
// is not a number of its type, by name, so `Numerals.int(text)(Unset)` is an `Optional[Int]`,
// `Numerals.int(text)(abort(…))` raises, and an `Int` fallback leaves the result unboxed. The
// fallback replaces the `catch case _: NumberFormatException` that `Integer.parseInt` and its
// siblings demand, and the exceptions they construct, which are slow to throw.
//
// The integer parsers accept an optional sign then at least one digit in `radix`, and only
// ASCII digits and letters: `Integer.parseInt` reads every script's digits, which no format
// read through these intends. The floating-point parsers accept what `Double.parseDouble`
// accepts, surrounding whitespace included, and they then call it, since correctly-rounded
// decimal conversion is not worth reimplementing.
object Numerals:
  inline def long[result >: Long](text: Text, radix: Int = 10)(inline otherwise: => result)
  :   result =

    val total = negated(text, radix, Long.MinValue, Long.MaxValue)
    if total > 0 then otherwise else if negative(text) then total else -total

  inline def int[result >: Int](text: Text, radix: Int = 10)(inline otherwise: => result)
  :   result =

    val total = negated(text, radix, Int.MinValue, Int.MaxValue)
    if total > 0 then otherwise else if negative(text) then total.toInt else (-total).toInt

  inline def short[result >: Short](text: Text, radix: Int = 10)(inline otherwise: => result)
  :   result =

    val total = negated(text, radix, Short.MinValue, Short.MaxValue)
    if total > 0 then otherwise else if negative(text) then total.toShort else (-total).toShort

  inline def byte[result >: Byte](text: Text, radix: Int = 10)(inline otherwise: => result)
  :   result =

    val total = negated(text, radix, Byte.MinValue, Byte.MaxValue)
    if total > 0 then otherwise else if negative(text) then total.toByte else (-total).toByte

  inline def double[result >: Double](text: Text)(inline otherwise: => result): result =
    if floating(text) then java.lang.Double.parseDouble(text) else otherwise

  inline def float[result >: Float](text: Text)(inline otherwise: => result): result =
    if floating(text) then java.lang.Float.parseFloat(text) else otherwise

  private[distillate] def negative(text: Text): Boolean = Primitive.startsWith(text, "-")

  // The value of `char` as a digit in `radix`, or -1 if it is not one.
  private def digit(char: Char, radix: Int): Int =
    val value =
      if char >= '0' && char <= '9' then char - '0'
      else if char >= 'a' && char <= 'z' then char - 'a' + 10
      else if char >= 'A' && char <= 'Z' then char - 'A' + 10
      else 36

    if value < radix then value else -1

  // The magnitude of the integer `text` denotes, negated, or 1 if it is not an integer in
  // `radix` between `minimum` and `maximum`. The total is accumulated negatively, as
  // `Long.parseLong` does, so that `Long.MinValue`, whose magnitude no `Long` holds, is
  // reachable; a positive result can therefore only mean failure.
  private[distillate] def negated(text: Text, radix: Int, minimum: Long, maximum: Long): Long =
    val signed = Primitive.startsWith(text, "-") || Primitive.startsWith(text, "+")
    val limit = if negative(text) then minimum else -maximum
    val threshold = limit/radix
    var total = 0L

    val stop = text.spot: index =>
      !(signed && index.n0 == 0) && {
        val value = digit(text(index), radix)

        value < 0 || total < threshold || {
          total *= radix
          total < limit + value || { total -= value; false }
        }
      }

    val digits = if signed then Primitive.length(text) - 1 else Primitive.length(text)
    if stop.present || digits == 0 || radix < 2 || radix > 36 then 1L else total

  // Whether `Double.parseDouble` accepts `text`: surrounding whitespace, a sign, then `NaN`,
  // `Infinity`, a hexadecimal significand with a binary exponent, or a decimal significand with
  // an optional exponent, either of the last two with an optional `f`, `F`, `d` or `D`.
  private[distillate] def floating(text: Text): Boolean = grammatical(Primitive.trim(text))

  private val decimals: String = "0123456789"
  private val hexadecimals: String = "0123456789abcdefABCDEF"

  private def grammatical(trimmed: Text): Boolean =
    val string = trimmed
    val size = Primitive.length(string)

    // Extends `after` by the next character if it is one of `chars`, or by the longest run of
    // them if `many`.
    def scan(after: Interval in trimmed.type, chars: String, many: Boolean = false)
    :   Interval in trimmed.type =

      val start = (after: Interval).limit.n0

      trimmed.prefix(after): index =>
        (many || index.n0 == start) && Primitive.indexOf(chars, trimmed(index)) >= 0

    def at(interval: Interval in trimmed.type): Int = (interval: Interval).limit.n0
    def suffixed(interval: Interval in trimmed.type): Boolean = at(scan(interval, "fFdD")) == size

    // An exponent after `marker`, if `marker` was read: a sign, digits, and an optional suffix.
    def exponent(before: Interval in trimmed.type, marker: Interval in trimmed.type): Boolean =
      if at(marker) == at(before) then false else
        val sign = scan(marker, "+-")
        val digits = scan(sign, decimals, many = true)
        at(digits) > at(sign) && suffixed(digits)

    val sign = scan(trimmed.prefix(_ => false), "+-")
    val start = at(sign)

    if Primitive.startsWith(string, "NaN", start) then start + 3 == size
    else if Primitive.startsWith(string, "Infinity", start) then start + 8 == size
    else if Primitive.startsWith(string, "0x", start) ||
      Primitive.startsWith(string, "0X", start)
    then
      val prefix = scan(scan(sign, "0"), "xX")
      val whole = scan(prefix, hexadecimals, many = true)
      val point = scan(whole, ".")
      val fraction = scan(point, hexadecimals, many = true)
      val digits = at(fraction) - at(point) + at(whole) - at(prefix)

      digits > 0 && exponent(fraction, scan(fraction, "pP"))

    else
      val whole = scan(sign, decimals, many = true)
      val point = scan(whole, ".")
      val fraction = scan(point, decimals, many = true)
      val digits = at(fraction) - at(point) + at(whole) - start
      val marker = scan(fraction, "eE")

      digits > 0 && (if at(marker) == at(fraction) then suffixed(fraction)
                     else exponent(fraction, marker))
