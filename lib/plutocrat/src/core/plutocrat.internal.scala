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
package plutocrat

import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import gossamer.*
import hieroglyph.*, textMetrics.uniformMetric
import hypotenuse.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import murmuration.to

object internal:
  opaque type Money = Long
  opaque type Isin = Long

  extension (value: Long) protected def to[currency <: Label]: Money in currency =
    Universal.cast[Money in currency](value)

  object Isin:
    protected[plutocrat] def encoded(bits: Long): Isin = bits

    given discernible: Isin is Discernible =
      Universal.cast[Isin is Discernible](summon[Long is Discernible])

    def apply(isin: Text): Isin raises Isin.Error =
      if isin.length != 12 then abort(Isin.Error(Isin.Error.WrongLength(isin.length))) else
        var result: Long = 0L
        val cc0 = isin.s.charAt(0)

        if 'A' <= cc0 <= 'Z' then result |= ((cc0.toLong - 'A') & 0b11111) << 59
        else raise(Isin.Error(Isin.Error.BadCountryCode(isin.keep(2))))

        val cc1 = isin.s.charAt(1)

        if 'A' <= cc1 <= 'Z' then result |= ((cc1.toLong - 'A') & 0b11111) << 54
        else raise(Isin.Error(Isin.Error.BadCountryCode(isin.keep(2))))

        for index <- 2 until 11 do
          val char = isin.s.charAt(index)

          if '0' <= char <= '9' || 'A' <= char <= 'Z'
          then result |= ((char.toLong - '0') & 0b111111) << (60 - index*6)
          else raise(Isin.Error(Isin.Error.InvalidCharacter(index, char)))

        if result.isin != isin then abort(Isin.Error(Isin.Error.LuhnCheck))
        result

    // The twelve-character ISIN is packed into a `Long`, so a rendering which showed the number
    // would say nothing about the value; it is unpacked and rendered in the form of the
    // `isin"…"` interpolator which produces it. The `Isin` is widened before its accessor is
    // called: the extension unseals the underlying `Long`, and is unavailable through a subtype.
    given inspectable: [isin <: Isin] => isin is Inspectable = isin =>
      ("isin\""+(isin: Isin).isin.s+"\"").tt

    // IsinError → Isin.Error
    object Error:
      enum Reason(val number: Int) extends Clarification:
        case InvalidCharacter(index: Int, char: Char) extends Reason(1)
        case BadCountryCode(code: Text)               extends Reason(2)
        case WrongLength(length: Int)                 extends Reason(3)
        case LuhnCheck                                extends Reason(4)

      export Reason.*

      given communicable: Reason is Communicable =
        case BadCountryCode(code) => m"its country code $code was not valid"

        case WrongLength(length) =>
          m"it had length $length, but it should be 12 characters long"

        case LuhnCheck =>
          m"its last digit failed the Luhn check"

        case InvalidCharacter(index, char) =>
          m"the character $char at position $index is not a digit or uppercase letter"

    case class Error(reason: Isin.Error.Reason)(using Diagnostics)
    extends fulminate.Error(50, 1, reason.number)(m"the ISIN number is not valid because $reason")

  extension (isin: Isin)
    private[internal] def payload: Text =

      val chars: scala.Array[Char]^ = new scala.Array(9)

      var numeric = 0L
      var index = 2

      while index < 11 do
        val char = (isin >>> (60 - index*6)) & 0b111111
        numeric = numeric*10 + char
        chars(index - 2) = (char + '0').toChar
        index += 1

      String(chars).tt

    def countryCode: Text =
      t"${((isin >>> 59) + 'A').toChar}${(((isin >>> 54) & 0b11111) + 'A').toChar}"

    def nsin: Text =
      val data = t"$countryCode$payload".s.flatMap:
        case char if char.isDigit => char.tt.s
        case letter               => (letter - 55).tt.s

      t"$payload${Luhn.digit(data)}"

    def isin: Text = t"$countryCode$nsin"

  def interpolator(context: Term of StringContext): Macro[Isin] =
    val text: String = context.value.or(halt(m"the ISIN number is not a literal")).parts.head

    given Diagnostics = Diagnostics.omit

    // A character which cannot be part of an ISIN is marked where it is, and the message does
    // not repeat its position; any other fault is of the whole number.
    val isin: Isin =
      recover:
        case error: Isin.Error => error.reason match
          case Isin.Error.InvalidCharacter(index, char) =>
            halt
              ( m"""
                  ${error.bolt.label} the ISIN number is not valid because the character $char is
                  not a digit or uppercase letter
                """,
                contextual.Interpolation.sourcePosition
                  ( List(text), contextual.Interpolation.literalOrigins(context, 1), 0, index ) )

          case _ =>
            halt(error.labelled)

      . protect(Isin(text.tt))

    // A call to a method outside `internal`, not a cast: a tree typed in here has the type
    // `internal.this.Isin`, which capture checking reads as `Long` at the call site.
    '{plutocrat.encodedIsin(${Term[Long, Long](isin)})}

  object Money:
    inline given underlying: [currency <: Label] => Underlying[Money in currency, Long] = !!

    given discernible: [money <: Money] => money is Discernible =
      Universal.cast[money is Discernible](summon[Long is Discernible])


    protected[plutocrat] def apply[currency <: Label](currency: Text, value: Long)
    :   Money in currency =

      val c1 = ((currency.s.charAt(0) - 'A') & 0b11111L) << 59
      val c2 = ((currency.s.charAt(1) - 'A') & 0b11111L) << 54
      val c3 = ((currency.s.charAt(2) - 'A') & 0b11111L) << 49

      Universal.cast[Money in currency](value & ((1L << 49) - 1L) | c1 | c2 | c3)


    protected[plutocrat] def apply[currency <: Label](currency: Text, value: Double)
    :   Money in currency =

      apply[currency](currency, Math.round(value))


    def apply[currency <: Label: ValueOf](value: Long): Money in currency =
      apply(valueOf[currency], value).to[currency]

    given showable: [currency: Currency] => (currencyStyle: Currency.Style)
    =>  Money in currency is Showable =

      // A negative amount is shown as its magnitude, with the sign before it, so that neither
      // the units nor the subunits carry a sign of their own.
      money =>
        val magnitude = money.value.abs
        val units = (magnitude/currency.modulus).show
        val subunit = (magnitude%currency.modulus).show.pad(2, Rtl, '0')
        val shown = currencyStyle.format(currency.code, currency.symbol, units, subunit)

        if money.value < 0 then t"-$shown" else shown

    // Unlike `showable`, this needs neither a `Currency` nor a `Currency.Style`: the currency
    // code is packed into the value, and the amount is shown exactly, in minor units, since the
    // modulus which places the decimal point is known only to the `Currency`. The `¤` marks the
    // value as money and the `ₘ` marks the amount as minor units — without it, three euros and
    // one cent would read as three hundred and one euros, which is the one misreading a
    // rendering of money must not permit. The `Money` is widened before its accessors are
    // called: they are extensions on an opaque type, whose expansion is unavailable through a
    // subtype.
    given inspectable: [money <: Money] => money is Inspectable = money =>
      ("¤"+(money: Money).currency.s+((money: Money).value).tt.s+"ₘ").tt

    given addable: [currency <: Label]
    =>  (Money in currency) is Addable by (Money in currency) to (Money in currency) =

      Addable: (left, right) => Money(left.currency, left.value + right.value).to[currency]

    given subtractable: [currency <: Label]
    =>  (Money in currency) is Subtractable by (Money in currency) to (Money in currency) =

      Subtractable: (left, right) => Money(left.currency, left.value - right.value).to[currency]

    given multiplicable: [currency <: Label]
    =>  (Money in currency) is Multiplicable by Double to (Money in currency) =

      Multiplicable: (left, right) => Money(left.currency, left.value*right).to[currency]

    given divisible: [currency <: Label, money <: (Money in currency)]
    =>  money is Divisible:

      type Self = money
      type Operand = Double
      type Result = Money in currency

      def divide(left: money, right: Double): Money in currency =
        Money(left.currency, left.value/right).to[currency]

    given divisible2: [currency <: Label, left <: Money in currency, right <: Money in currency]
    =>  left is Divisible:

      type Self = left
      type Operand = right
      type Result = Double

      def divide(left: left, right: right): Double = left.value.toDouble/right.value.toDouble

    given divisible3: [currency <: Label, money <: Money in currency] => money is Divisible:
      type Self = money
      type Operand = Int
      type Result = Money in currency

      def divide(left: money, right: Int): Money in currency =
        Money(left.currency, left.value/right).to[currency]

    inline given orderable: [currency <: Label] => (Money in currency) is Orderable:
      inline def compare
        ( inline left:        Money in currency,
          inline right:       Money in currency,
          inline strict:      Boolean,
          inline greaterThan: Boolean )
      :   Boolean =

        if left.value == right.value then !strict else (left.value < right.value) ^ greaterThan

    given zeroic: [currency <: Label: Currency] => (Money in currency) is Zeroic:
      def zero: Money in currency = Money(currency.code, 0L).to[currency]

    given negatable: [currency <: Label] => (Money in currency) is Negatable:
      type Result = Money in currency

      def negate(money: Money in currency): Money in currency =
        Money(money.currency, -money.value).to[currency]

  extension (money: Money)
    def currency: Text =

      val c1: Char = (((money >> 59) & 0b00011111) + 'A').toChar
      val c2: Char = (((money >> 54) & 0b00011111) + 'A').toChar
      val c3: Char = (((money >> 49) & 0b00011111) + 'A').toChar

      new String(scala.Array(c1, c2, c3)).tt

    def value: Long = (money << 15) >> 15

  extension [currency <: Label: ValueOf](left: Money in currency)
    def tax(rate: Double): Price in currency =

      Price(left, Money(left.currency, left.value*rate).to[currency])

    // Within this scope `Money` is visibly a `Long`, so `/` and `-` here would be the `Long`
    // operators, dividing the packed currency code along with the amount; the arithmetic is on
    // `value`, and the currency is packed back in.
    @tailrec
    def share(right: Int, result: List[Money in currency] = Nil): List[Money in currency] =
      if right == 1 then left :: result else
        val share: Money in currency = Money(left.currency, left.value/right).to[currency]

        val remainder: Money in currency =
          Money(left.currency, left.value - share.value).to[currency]

        remainder.share(right - 1, share :: result)
