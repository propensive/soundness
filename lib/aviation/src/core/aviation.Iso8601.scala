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
package aviation

import abacist.*
import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gossamer.*
import prepositional.*
import quantitative.*
import rudiments.*
import symbolism.*
import vacuous.*

object Iso8601 extends Date.Format(t"ISO 8601"):
  given Issue is Communicable =
    case Issue.Expect(char)   => m"$char was expected"
    case Issue.Digit          => m"a digit was expected"
    case Issue.DigitOrDash    => m"a digit or ${'-'} was expected"
    case Issue.DigitOrDashOrW => m"a digit, ${'-'} or ${'W'} was expected"
    case Issue.DigitOrColon   => m"a digit or ${':'} was expected"
    case Issue.Timezone       => m"a timezone or ${'Z'} was expected"

  enum Issue:
    case Expect(char: Char)
    case Digit
    case DigitOrDash
    case DigitOrDashOrW
    case DigitOrColon
    case Timezone

  import Issue.*

  def parse(text: Text): Instant over Unix raises Moment.Error =
    import calendars.gregorianCalendar

    given Timezone = tz"UTC"

    var index: Ordinal = Prim

    def fail(issue: Iso8601.Issue): Unit =
      raise(Moment.Error(_.Format(text, Iso8601, index)(issue)))

    def focus: Char = text(index).or('\u0000')
    def next(): Char = (index += 1) yet focus
    def digit: Boolean = focus >= '0' && focus <= '9'

    def number(digits: Int, value: Int = focus - '0'): Int = if digits == 1 then value else
      next()

      if !digit then fail(Digit) yet 0 else number(digits - 1, value*10 + (focus - '0'))

    def fraction(value: Double = 0.0, part: Double = 0.1): Double =
      next()

      if !digit then if part.coincides(0.1) then fail(Digit) yet value else value
      else fraction(value + (focus - '0')*part, part/10.0)

    if !digit then fail(Digit)
    val year: Year = Year(number(4))

    def yearWeekDay(week: Int, day: Int): Date =
      val days: Int = (week - 1)*7 + day - 1
      val jan4 = Date(year, Jan, Day(4))

      import hebdomads.europeanHebdomad

      val firstMonday = jan4 - (Quanta(jan4.weekday.number.n0): Quanta[Days[1]])
      firstMonday + (Quanta(days): Quanta[Days[1]])

    // The date is a `venture`: its errors accrue, but its in-expression fallbacks (`today()`,
    // `2000-Jan-1`) are confined to the failed venture and can never masquerade as a parsed
    // date. The time-and-zone tail below is guarded on it: ISO 8601 fields are variable-width,
    // so after a date error the cursor is desynchronized and parsing on would only manufacture
    // cascade errors from misaligned characters.
    val parsedDate: Venture[Date] = venture(next() match
      case '-' =>
        next()

        if focus == 'W' then
          next()
          val week = number(2)
          if next() != '-' then fail(Expect('-'))
          next()
          yearWeekDay(week, number(1))

        else if !digit
        then
          fail(Digit) yet today()
        else
          val month: Month = Month(number(2))

          next() match
            case '\u0000' =>
              Date(year, month, Day(1))

            case '-' =>
              next()
              if !digit then fail(Digit) yet today() else Date(year, month, Day(number(2)))

            case _ =>
              fail(DigitOrDash) yet today()

      case 'W' =>
        next()
        val digits = number(3)
        yearWeekDay(digits/10, digits%10)

      case d if digit =>
        val month: Month = Month(number(2))

        next() match
          case d if digit => Date(year, month, Day(number(2)))
          case _          => fail(Digit) yet 2000-Jan-1

      case _ =>
        fail(Digit) yet 2000-Jan-1)

    guard:
      val date: Date = parsedDate()

      // A `:60` second is a leap second; on the (leap-free) Unix line it collapses onto the
      // next second (`23:59:60` ≡ the following `00:00:00`), so store `:59` and add one second.
      def clockInstant(hour: Int, minute: Int, second: Int): Instant over Unix =
        if second == 60 then
          Clockface(Base24(hour), Base60(minute), Base60(59)).on(date).instant +
            Quantity[Seconds[1]](1.0)
        else
          Clockface(Base24(hour), Base60(minute), Base60(second)).on(date).instant

      val instant: Instant over Unix = next() match
        case '\u0000' => Clockface(Base24(0), Base60(0), Base60(0)).on(date).instant

        case 'T' =>
          val hour = next() yet number(2)

          next() match
            case ':' =>
              val minute = next() yet number(2)

              next() match
                case '.' | ',' =>
                  Clockface(Base24(hour), Base60(minute), Base60(0)).on(date).instant +
                    Quantity[Minutes[1]](fraction())

                case ':' =>
                  val second = next() yet number(2)

                  next() match
                    case '.' | ',' =>
                      Clockface(Base24(hour), Base60(minute), Base60(second)).on(date).instant +
                        fraction()*Second

                    case _ =>
                      clockInstant(hour, minute, second)

                case d if digit =>
                  val second = number(2)
                  next()
                  clockInstant(hour, minute, second)

                case _ =>
                  Clockface(Base24(hour), Base60(minute), Base60(0)).on(date).instant

            case d if digit =>
              val minute = number(2)

              next() match
                case '.' | ',' =>
                  Clockface(Base24(hour), Base60(minute), Base60(0)).on(date).instant +
                    Quantity[Minutes[1]](fraction())

                case d if digit =>
                  val second = number(2)

                  next() match
                    case '.' | ',' =>
                      Clockface(Base24(hour), Base60(minute), Base60(second)).on(date).instant +
                        fraction()*Second

                    case _ =>
                      clockInstant(hour, minute, second)

                case _ =>
                  Clockface(Base24(hour), Base60(minute), Base60(0)).on(date).instant

            case '.' | ',' =>
              Clockface(Base24(hour), Base60(0), Base60(0)).on(date).instant +
                Quantity[Hours[1]](fraction())

            case _ =>
              Clockface(Base24(hour), Base60(0), Base60(0)).on(date).instant

        case _ =>
          0.00.am.on(date).instant

      focus match
        case 'Z' | '\u0000' => instant

        case '+' | '-' =>
          val negate = focus == '-'
          val hour = next() yet number(2)

          if next() == ':' then next()
          val minute = number(2)
          val offset = Quantity[Hours[1]](hour) + Quantity[Minutes[1]](minute)
          if negate then instant + offset else instant - offset

        case _ =>
          abort(Moment.Error(_.Format(text, Iso8601, index)(Timezone)))
