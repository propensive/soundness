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

import soundness.*


import soundness.sortingAlgorithms.timsort
import languages.{de, en, es, fr}
import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import abstractables.epochMillisecondsAbstractable
import chronometries.unixChronometry
import proscenium.dysasymptotics.linearSize
import Rrule.Frequency

object Tests extends Suite("time", m"Aviation Tests"):
  def run(): Unit =
    suite(m"Parsing tests"):
      test(m"Parse a canonical date"):
        t"2011-12-13".as[Date]
      .check(_ == 2011-Dec-13)

      test(m"Parse a date with a single-digit month"):
        t"2011-09-13".as[Date]
      . assert(_ == 2011-Sep-13)

      test(m"Parse a date in the distant past"):
        t"59-09-13".as[Date]
      . assert(_ == 59-Sep-13)

      test(m"Month cannot be higher than 12"):
        capture(t"59-13-13".as[Date])
      . assert(_ == Moment.Error(_.Unknown(t"13", t"month")))

      test(m"Month cannot be less than 1"):
        capture(t"59-0-13".as[Date])
      . assert(_ == Moment.Error(_.Unknown(t"0", t"month")))

      test(m"Day cannot be over 31"):
        capture(t"59-11-32".as[Date])
      . assert(_ == Moment.Error(_.Invalid(59, 11, 32, calendars.gregorianCalendar)))

      test(m"Day must exist in month"):
        capture(t"59-11-31".as[Date])
      . assert(_ == Moment.Error(_.Invalid(59, 11, 31, calendars.gregorianCalendar)))


    suite(m"Leap Seconds tests"):
      test(m"There are 10 leap seconds for any year before 1972"):
        LeapSeconds.during(Year(1900), false)
      . assert(_ == 10)

      test(m"There are 10 leap seconds in the first half of 1972"):
        LeapSeconds.during(Year(1972), false)
      . assert(_ == 10)

      test(m"There are 11 leap seconds in the second half of 1972"):
        LeapSeconds.during(Year(1972), true)
      . assert(_ == 11)

      test(m"There are 12 leap seconds in the first half of 1973"):
        LeapSeconds.during(Year(1973), false)
      . assert(_ == 12)

      test(m"There are 12 leap seconds in the second half of 1973"):
        LeapSeconds.during(Year(1973), true)
      . assert(_ == 12)

      test(m"There are 13 leap seconds in the first half of 1974"):
        LeapSeconds.during(Year(1974), false)
      . assert(_ == 13)

      test(m"There are 13 leap seconds in the second half of 1974"):
        LeapSeconds.during(Year(1974), true)
      . assert(_ == 13)

      test(m"There are 19 leap seconds in the first half of 1980"):
        LeapSeconds.during(Year(1980), false)
      . assert(_ == 19)

      test(m"There are 19 leap seconds in the first half of 1981"):
        LeapSeconds.during(Year(1981), false)
      . assert(_ == 19)

      test(m"There are 20 leap seconds in the second half of 1981"):
        LeapSeconds.during(Year(1981), true)
      . assert(_ == 20)

      test(m"There are 20 leap seconds in the first half of 1982"):
        LeapSeconds.during(Year(1982), false)
      . assert(_ == 20)

      test(m"There are 21 leap seconds in the second half of 1982"):
        LeapSeconds.during(Year(1982), true)
      . assert(_ == 21)

      test(m"There are 24 leap seconds in the second half of 1988"):
        LeapSeconds.during(Year(1988), true)
      . assert(_ == 24)

      test(m"There are 32 leap seconds in the first half of 2000"):
        LeapSeconds.during(Year(2000), false)
      . assert(_ == 32)

      test(m"There are 37 leap seconds in the first half of 2017"):
        LeapSeconds.during(Year(2017), false)
      . assert(_ == 37)

      test(m"There are 37 leap seconds in the first half of 2100"):
        LeapSeconds.during(Year(2100), false)
      . assert(_ == 37)

      test(m"The TAI offset before 1972 is a constant +10 seconds"):
        LeapSeconds.tai(0L) - 0L
      . assert(_ == 10000L)

      test(m"No further leap seconds are counted after 2035"):
        val a = LeapSeconds.tai(2_500_000_000_000L) - 2_500_000_000_000L
        val b = LeapSeconds.tai(2_600_000_000_000L) - 2_600_000_000_000L
        a == b
      . assert(_ == true)

      test(m"TAI conversion round-trips a far-future instant"):
        LeapSeconds.untai(LeapSeconds.tai(2_500_000_000_000L))
      . assert(_ == 2_500_000_000_000L)

    suite(m"Gregorian Calendar Tests"):
      test(m"2000 is a leap year"):
        calendars.gregorianCalendar.leapYear(Year(2000))
      . assert(_ == true)

      test(m"1800, 1900, 2100, 2200 are not leap years"):
        List(Year(1800), Year(1900), Year(2100), Year(2200)).map(calendars.gregorianCalendar.leapYear)
      . assert(_.all(!_))

      test(m"Years not divisble by 4 are never leap years"):
        List(Year(1985), Year(200), Year(202), Year(1843)).map(calendars.gregorianCalendar.leapYear)
      . assert(_.all(!_))

      test(m"A valid literal date compiles"):
        demilitarize((2012-Mar-8).jdn)
      . assert(_.nil)

      test(m"An impossible day-of-month literal fails to compile"):
        demilitarize((2012-Feb-30).jdn)
      . assert(!_.nil)

      test(m"A 31st of a thirty-day-month literal fails to compile"):
        demilitarize((2012-Apr-31).jdn)
      . assert(!_.nil)

      test(m"A non-leap-year 29 February literal fails to compile"):
        demilitarize((2011-Feb-29).jdn)
      . assert(!_.nil)

      test(m"A leap-year 29 February literal compiles"):
        demilitarize((2012-Feb-29).jdn)
      . assert(_.nil)

      test(m"A zero day-of-month literal fails to compile"):
        demilitarize((2012-Mar-0).jdn)
      . assert(!_.nil)

      test(m"A literal date equals its `ts` string counterpart"):
        (2012-Mar-8)
      . assert(_ == ts"2012-03-08")

      test(m"1900-Feb-29 fails to compile under the default Gregorian calendar"):
        demilitarize((1900-Feb-29).jdn)
      . assert(!_.nil)

      test(m"1900-Feb-29 compiles under a contextual Julian calendar"):
        demilitarize:
          import calendars.julianCalendar
          (1900-Feb-29).jdn
        . filter(_.error)
      . assert(_.nil)

      test(m"A contextual Julian calendar yields the Julian Julian-day for the literal"):
        given julian: RomanCalendar = calendars.julianCalendar
        (1900-Feb-29).jdn
      . assert(_ == unsafely(calendars.julianCalendar.jdn(Year(1900), Feb, Day(29))).jdn)

      test(m"Check recent Julian Day"):
        (2022-Dec-16).jdn
      . assert(_ == 2459930)

      test(m"Check Julian Day in 1950"):
        (1950-Mar-10).jdn
      . assert(_ == 2433351)

      test(m"Check Julian Day in 1650"):
        (1650-Mar-10).jdn
      . assert(_ == 2323779)

      test(m"Check Julian Day in Year 1582"):
        (1582-Oct-15).jdn
      . assert(_ == 2299161)

      test(m"Check Julian Day in Year 1600"):
        (1600-Jan-1).jdn
      . assert(_ == 2305448)

      test(m"Check Julian Day in Year 1"):
        (1-Jan-1).jdn
      . assert(_ == 1721426)

      test(m"Get zeroth day of year"):
        (2010-Jan-1).jdn -> (calendars.gregorianCalendar.zerothDayOfYear(Year(2010)).jdn + 1)
      . assert(_ == _)

      test(m"Get days in non-leap-year"):
        calendars.gregorianCalendar.daysInYear(Year(1995))
      . assert(_ == 365)

      test(m"Get days in leap-year"):
        calendars.gregorianCalendar.daysInYear(Year(1996))
      . assert(_ == 366)

      test(m"Get Year from Date"):
        given calendar: Calendar = calendars.gregorianCalendar
        val date = 2016-Jul-11
        calendar.annual(date)()
      . assert(_ == 2016)

      test(m"Check Gregorian date"):
        given calendar: Calendar = calendars.gregorianCalendar
        2016-Apr-11
      . assert(_ == 2016-Apr-11)

      test(m"Subtract dates"):
        2018-Nov-19 - (2017-Sep-1)
      . assert(_ == (Quanta(444): Quanta[Days[1]]))

      test(m"Subtract days from a date"):
        2018-Nov-19 - (Quanta(2): Quanta[Days[1]])
      . assert(_ == 2018-Nov-17)

      test(m"Add days to a date"):
        2018-Nov-19 + (Quanta(2): Quanta[Days[1]])
      . assert(_ == 2018-Nov-21)

      test(m"Add days to a date, order reversed"):
        (Quanta(2): Quanta[Days[1]]) + (2018-Nov-19)
      . assert(_ == 2018-Nov-21)

      test(m"Get Gregorian date"):
        given calendar: Calendar = calendars.gregorianCalendar
        val date = 2016-Jul-11
        (date.year, Universal.toString(date.month), date.day)
      . assert(_ == (Year(2016), Universal.toString(Jul), Day(11)))

      test(m"Specify times"):
        2.01.am
      . assert(_ == Clockface(2, 1, 0))

      test(m"Specify times 2"):
        2.59.am
      . assert(_ == Clockface(2, 59, 0))

      test(m"Specify times 3"):
        11.40.am
      . assert(_ == Clockface(11, 40, 0))

      test(m"Specify times 4"):
        7.25.pm
      . assert(_ == Clockface(19, 25, 0))

      test(m"Time with too many minutes is invalid"):
        demilitarize(7.88.am)
      . assert(!_.nil)

      test(m"Time with too few minute digits is invalid"):
        demilitarize(7.8.am)
      . assert(!_.nil)

      test(m"Time with too many minute digits is invalid"):
        demilitarize(7.585.am)
      . assert(!_.nil)

      test(m"Specify afternoon time with hour `12`"):
        12.25.pm
      . assert(_ == Clockface(12, 25, 0))

      test(m"Specify morning time with hour `12`"):
        12.25.am
      . assert(_ == Clockface(0, 25, 0))

      import calendars.gregorianCalendar

      test(m"Specify datetime"):
        5.25.pm on 2018-Aug-11
      . assert(_ == Timestamp(Date(Year(2018), Aug, Day(11)), Clockface(17, 25, 0)))

      // test(m"Read TZDB file"):
      //   Tzdb.parseFile(t"europe")
      // .assert(_ == List())

    suite(m"Regime / calendar cutover tests"):
      test(m"Papal cutover accepts the last Julian date"):
        given papal: Regime = calendars.papalCutover
        (1582-Oct-4).jdn
      . assert(_ == 2299161)

      test(m"Papal cutover accepts the first Gregorian date"):
        given papal: Regime = calendars.papalCutover
        (1582-Oct-15).jdn
      . assert(_ == 2299161)

      test(m"The last Julian day and first Gregorian day are the same day"):
        given papal: Regime = calendars.papalCutover
        (1582-Oct-15).jdn == (1582-Oct-4).jdn
      . assert(_ == true)

      test(m"Papal cutover rejects a gap date at compile time"):
        demilitarize:
          import calendars.papalCutover
          (1582-Oct-10).jdn
      . assert(!_.nil)

      test(m"A non-literal day does not compile under the Papal cutover"):
        demilitarize:
          import calendars.papalCutover
          val day = 10
          (1582-Oct-day).jdn
        . map(_.message)
      . assert(_.exists(_.tt.contains(t"is not a literal")))

      test(m"A gap date computed at runtime is rejected by the regime's `jdn`"):
        capture(calendars.papalCutover.jdn(Year(1582), Oct, Day(10)))
      . assert(_ == Moment.Error(_.Invalid(1582, 10, 10, calendars.papalCutover)))

      test(m"A pre-cutover date uses the Julian calendar under the Papal regime"):
        given papal: Regime = calendars.papalCutover
        (1500-Mar-10).jdn
      . assert(_ == unsafely(calendars.julianCalendar.jdn(Year(1500), Mar, Day(10))).jdn)

      test(m"A post-cutover date uses the Gregorian calendar under the Papal regime"):
        given papal: Regime = calendars.papalCutover
        (1700-Mar-10).jdn
      . assert(_ == unsafely(calendars.gregorianCalendar.jdn(Year(1700), Mar, Day(10))).jdn)

      test(m"British cutover rejects a date in its gap at compile time"):
        demilitarize:
          import calendars.britishCutover
          (1752-Sep-5).jdn
      . assert(!_.nil)

      test(m"British cutover accepts the day after its gap"):
        given british: Regime = calendars.britishCutover
        (1752-Sep-14).jdn
      . assert(_ == 2361222)

    suite(m"Decoding instants"):
      suite(m"ISO 8601"):
        import instantDecodables.iso8601InstantDecodable
        test(m"with Z suffix (UTC)"):
          t"1994-11-06T08:49:37Z".as[Instant over Unix]
        . assert(_ == Instant(784111777000L))

        test(m"with positive timezone offset"):
          t"1994-11-06T09:49:37+01:00".as[Instant over Unix]
        . assert(_ == Instant(784111777000L))

        test(m"with negative timezone offset"):
          t"1994-11-06T03:49:37-05:00".as[Instant over Unix]
        . assert(_ == Instant(784111777000L))

        test(m"with fractional seconds (.123)"):
          t"2020-02-29T12:34:56.123Z".as[Instant over Unix]
        . assert(_ == Instant(1582979696123L))

        test(m"with nanosecond precision (.123456789)"):
          t"2020-02-29T12:34:56.123456789Z".as[Instant over Unix]
        . assert(_ == Instant(1582979696123L))

        test(m"date-only format (midnight UTC)"):
          t"2020-12-31".as[Instant over Unix]
        . assert(_ == Instant(1609372800000L))

        test(m"ISO 8601 leap second accepted as next second"):
          t"2016-12-31T23:59:60Z".as[Instant over Unix]
        . assert(_ == Instant(1483228800000L))

        test(m"Month-only format"):
          t"2012-11".as[Instant over Unix]
        . assert(_ == Instant(1351728000000L))

        test(m"ISO 8601 with timezone offset and fractional seconds"):
          t"2023-03-25T10:15:30.456+02:00".as[Instant over Unix]
        . assert(_ == Instant(1679732130456L))

        test(m"Calendar date, full time, Z"):
          t"2023-05-28T14:30:59Z".as[Instant over Unix]
        . assert(_ == Instant(1685284259000L))

        test(m"Calendar date, basic format, full time, Z"):
          t"20230528T143059Z".as[Instant over Unix]
        . assert(_ == Instant(1685284259000L))

        test(m"Calendar date, full time, offset +00:00"):
          t"2023-05-28T14:30:59+00:00".as[Instant over Unix]
        . assert(_ == Instant(1685284259000L))

        test(m"Calendar date, full time, offset +02:00"):
          t"2023-05-28T14:30:59+02:00".as[Instant over Unix]
        . assert(_ == Instant(1685277059000L))

        test(m"Calendar date, full time, offset -05:00"):
          t"2023-05-28T14:30:59-05:00".as[Instant over Unix]
        . assert(_ == Instant(1685302259000L))

        test(m"Calendar date, fractional seconds, Z"):
          t"2023-05-28T14:30:59.123Z".as[Instant over Unix]
        . assert(_ == Instant(1685284259123L))

        test(m"Calendar date, comma as decimal separator, Z"):
          t"2023-05-28T14:30:59,123Z".as[Instant over Unix]
        . assert(_ == Instant(1685284259123L))

        test(m"Calendar date, hours and minutes, Z"):
          t"2023-05-28T14:30Z".as[Instant over Unix]
        . assert(_ == Instant(1685284200000L))

        test(m"Calendar date, hour only, Z"):
          t"2023-05-28T14Z".as[Instant over Unix]
        . assert(_ == Instant(1685282400000L))

        test(m"Week date, Sunday of week 21, full time, Z"):
          t"2023-W21-7T14:30:59Z".as[Instant over Unix]
        . assert(_ == Instant(1685284259000L))

        test(m"Week date, Monday of week 21, full time, Z"):
          t"2023-W21-1T14:30:59Z".as[Instant over Unix]
        . assert(_ == Instant(1684765859000L))

        test(m"Week date, basic format, Sunday of week 21, full time, Z"):
          t"2023W217T143059Z".as[Instant over Unix]
        . assert(_ == Instant(1685284259000L))

        test(m"Start of UNIX epoch"):
          t"1970-01-01T00:00:00Z".as[Instant over Unix]
        . assert(_ == Instant(0L))

        test(m"Leap day 2020"):
          t"2020-02-29T12:00:00Z".as[Instant over Unix]
        . assert(_ == Instant(1582977600000L))

        test(m"End of 1999"):
          t"1999-12-31T23:59:59Z".as[Instant over Unix]
        . assert(_ == Instant(946684799000L))

        test(m"Start of 2000"):
          t"2000-01-01T00:00:00Z".as[Instant over Unix]
        . assert(_ == Instant(946684800000L))

        test(m"Far future 2199"):
          t"2199-12-31T23:59:59Z".as[Instant over Unix]
        . assert(_ == Instant(7258118399000L))

        test(m"Far past 1800"):
          t"1800-01-01T00:00:00Z".as[Instant over Unix]
        . assert(_ == Instant(-5364662400000L))

        test(m"Middle of the day"):
          t"2023-06-15T12:00:00Z".as[Instant over Unix]
        . assert(_ == Instant(1686830400000L))

        test(m"New Year 2023"):
          t"2023-01-01T00:00:00Z".as[Instant over Unix]
        . assert(_ == Instant(1672531200000L))

        test(m"DST change irrelevant (UTC)"):
          t"2021-03-28T01:30:00Z".as[Instant over Unix]
        . assert(_ == Instant(1616895000000L))

        test(m"Millisecond rounding test"):
          t"2022-11-15T23:59:59Z".as[Instant over Unix]
        . assert(_ == Instant(1668556799000L))

      suite(m"RFC 1123"):
        import instantDecodables.rfc1123InstantDecodable
        test(m"basic with GMT timezone"):
          t"Sun, 06 Nov 1994 08:49:37 GMT".as[Instant over Unix]
        . assert(_ == Instant(784111777000L))

        test(m"with unusual day of week (consistency check)"):
          t"Tue, 01 Jan 2019 00:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1546300800000L))

        test(m"Standard RFC1123 date with full weekday and month names"):
          t"Sun, 06 Nov 1994 08:49:37 GMT".as[Instant over Unix]
        . assert(_ == Instant(784111777000L))

        test(m"Leap day in a leap year"):
          t"Mon, 29 Feb 2016 12:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1456747200000L))

        test(m"Epoch start date"):
          t"Thu, 01 Jan 1970 00:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(0L))

        test(m"Last second before Y2K"):
          t"Fri, 31 Dec 1999 23:59:59 GMT".as[Instant over Unix]
        . assert(_ == Instant(946684799000L))

        test(m"First second of Y2K"):
          t"Sat, 01 Jan 2000 00:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(946684800000L))

        test(m"Date with single-digit day"):
          capture(t"Wed, 3 Jul 2002 17:45:00 GMT".as[Instant over Unix])
        . assert(_ == Moment.Error(_.Format(t"Wed, 3 Jul 2002 17:45:00 GMT", Rfc1123, Prim + 6)(Rfc1123.Issue.Digit)))

        test(m"Date with single-digit hour, minute, and second"):
          t"Tue, 02 Mar 2021 07:08:09 GMT".as[Instant over Unix]
        . assert(_ == Instant(1614668889000L))

        test(m"Date with correct day of week (Monday)"):
          t"Mon, 15 Aug 2022 18:30:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1660588200000L))

        test(m"Incorrect weekday (should be Sunday, not Monday)"):
          t"Mon, 31 Dec 2006 23:59:59 GMT".as[Instant over Unix]
        . assert(_ == Instant(1167609599000L))

        test(m"Date around DST end (should be in UTC, so no DST effect)"):
          t"Sun, 01 Nov 2020 01:30:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1604194200000L))

        test(m"Far future date (2100)"):
          t"Fri, 01 Jan 2100 00:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(4102444800000L))

        test(m"Far past date (1900)"):
          t"Mon, 01 Jan 1900 00:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(-2208988800000L))

        test(m"Time with 2-digit hour 23"):
          t"Wed, 08 Sep 2021 23:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1631142000000L))

        test(m"Midday exactly (12:00:00)"):
          t"Sat, 25 Dec 2021 12:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1640433600000L))

        test(m"New Year's Eve (2022)"):
          t"Sat, 31 Dec 2022 23:59:59 GMT".as[Instant over Unix]
        . assert(_ == Instant(1672531199000L))

        test(m"Short month name test (Jan)"):
          t"Sun, 01 Jan 2023 00:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1672531200000L))

        test(m"Minimum valid time (00:00:00)"):
          t"Sun, 10 Oct 2021 00:00:00 GMT".as[Instant over Unix]
        . assert(_ == Instant(1633824000000L))

      suite(m"Working days tests"):
        suite(m"Counting days")
          test(m"Count the Saturdays in March"):
            Weekday.count(2025-Mar-1, 2025-Apr-1, Sat)
          . assert(_ == 5)

          test(m"Count the Sundays in March"):
            Weekday.count(2025-Mar-1, 2025-Apr-1, Sun)
          . assert(_ == 5)

          test(m"Count the Mondays in March"):
            Weekday.count(2025-Mar-1, 2025-Apr-1, Mon)
          . assert(_ == 5)

          test(m"Count the Tuesdays in March"):
            Weekday.count(2025-Mar-1, 2025-Apr-1, Tue)
          . assert(_ == 4)

          test(m"Count the Wednesdays in March"):
            Weekday.count(2025-Mar-1, 2025-Apr-1, Wed)
          . assert(_ == 4)

          test(m"Count the Thursdays in March"):
            Weekday.count(2025-Mar-1, 2025-Apr-1, Thu)
          . assert(_ == 4)

          test(m"Count the Fridays in March"):
            Weekday.count(2025-Mar-1, 2025-Apr-1, Fri)
          . assert(_ == 4)

          test(m"Count the Saturdays in April"):
            Weekday.count(2025-Apr-1, 2025-May-1, Sat)
          . assert(_ == 4)

          test(m"Count the Sundays in April"):
            Weekday.count(2025-Apr-1, 2025-May-1, Sun)
          . assert(_ == 4 )

          test(m"Count the Mondays in April"):
            Weekday.count(2025-Apr-1, 2025-May-1, Mon)
          . assert(_ == 4)

          test(m"Count the Tuesdays in April"):
            Weekday.count(2025-Apr-1, 2025-May-1, Tue)
          . assert(_ == 5)

          test(m"Count the Wednesdays in April"):
            Weekday.count(2025-Apr-1, 2025-May-1, Wed)
          . assert(_ == 5)

          test(m"Count the Thursdays in April"):
            Weekday.count(2025-Apr-1, 2025-May-1, Thu)
          . assert(_ == 4)

          test(m"Count the Fridays in April"):
            Weekday.count(2025-Apr-1, 2025-May-1, Fri)
          . assert(_ == 4)

          test(m"Count the Saturdays in May"):
            Weekday.count(2025-May-1, 2025-Jun-1, Sat)
          . assert(_ == 5)

          test(m"Count the Sundays in May"):
            Weekday.count(2025-May-1, 2025-Jun-1, Sun)
          . assert(_ == 4)

          test(m"Count the Mondays in May"):
            Weekday.count(2025-May-1, 2025-Jun-1, Mon)
          . assert(_ == 4)

          test(m"Count the Tuesdays in May"):
            Weekday.count(2025-May-1, 2025-Jun-1, Tue)
          . assert(_ == 4)

          test(m"Count the Wednesdays in May"):
            Weekday.count(2025-May-1, 2025-Jun-1, Wed)
          . assert(_ == 4)

          test(m"Count the Thursdays in May"):
            Weekday.count(2025-May-1, 2025-Jun-1, Thu)
          . assert(_ == 5)

          test(m"Count the Fridays in May"):
            Weekday.count(2025-May-1, 2025-Jun-1, Fri)
          . assert(_ == 5)

        suite(m"UK holidays example"):
          given Holidays = Holidays(List
            ( Holiday(2025-Jan-1, t"New Year's Day"),
              Holiday(2025-Apr-21, t"Good Friday"),
              Holiday(2025-May-5, t"Early May Bank Holiday"),
              Holiday(2025-May-26, t"Spring Bank Holiday"),
              Holiday(2025-Aug-25, t"Summer Bank Holiday"),
              Holiday(2025-Dec-25, t"Christmas Day"),
              Holiday(2025-Dec-26, t"Boxing Day")) )

          test(m"Check the next working day after Monday is Tuesday"):
            import hebdomads.europeanHebdomad
            2025-Aug-18 + WorkingDays(1)
          . assert(_ == 2025-Aug-19)

          test(m"Check two working days after a Monday is Wednesday"):
            import hebdomads.europeanHebdomad
            2025-Aug-18 + WorkingDays(2)
          . assert(_ == 2025-Aug-20)

          test(m"Check four working days after a Monday is Friday"):
            import hebdomads.europeanHebdomad
            2025-Aug-18 + WorkingDays(4)
          . assert(_ == 2025-Aug-22)

          test(m"Check five working days after a Monday is Monday"):
            import hebdomads.europeanHebdomad
            2025-Aug-11 + WorkingDays(5)
          . assert(_ == 2025-Aug-18)

          test(m"One working day before Tuesday is Monday"):
            import hebdomads.europeanHebdomad
            2025-Aug-19 - WorkingDays(1)
          . assert(_ == 2025-Aug-18)

          test(m"One working day before Monday is the previous Friday"):
            import hebdomads.europeanHebdomad
            2025-Aug-18 - WorkingDays(1)
          . assert(_ == 2025-Aug-15)

          test(m"One working day before a post-holiday Tuesday skips the holiday and weekend"):
            import hebdomads.europeanHebdomad
            2025-Aug-26 - WorkingDays(1)
          . assert(_ == 2025-Aug-22)

          test(m"Adding then subtracting the same working days round-trips"):
            import hebdomads.europeanHebdomad
            (2025-Aug-18 + WorkingDays(4)) - WorkingDays(4)
          . assert(_ == 2025-Aug-18)

          test(m"Check one working days after a Friday is Monday"):
            import hebdomads.europeanHebdomad
            2025-Apr-11 + WorkingDays(1)
          . assert(_ == 2025-Apr-14)

          test(m"Check the working day after Christmas Eve"):
            import hebdomads.europeanHebdomad
            2025-Dec-24 + WorkingDays(1)
          . assert(_ == 2025-Dec-29)

          test(m"Check the working day after Maundy Thursday is Easter Monday"):
            import hebdomads.europeanHebdomad
            2025-Apr-18 + WorkingDays(1)
          . assert(_ == 2025-Apr-22)

          test(m"Working day after Good Friday is Easter Tuesday"):
            import hebdomads.europeanHebdomad
            2025-Apr-19 + WorkingDays(1)
          . assert(_ == 2025-Apr-23)

          test(m"Check there are 253 working days in a year"):
            import hebdomads.europeanHebdomad
            2025-Jan-3 + WorkingDays(253)
          . assert(_ == 2026-Jan-1)

    suite(m"Hebdomad implementations"):
      suite(m"European hebdomad"):
        import hebdomads.europeanHebdomad

        test(m"starts on Monday"):
          summon[Hebdomad].start
        . assert(_ == Mon)

        test(m"Saturday is a weekend day"):
          Sat.weekend
        . assert(_ == true)

        test(m"Sunday is a weekend day"):
          Sun.weekend
        . assert(_ == true)

        test(m"Friday is not a weekend day"):
          Fri.weekend
        . assert(_ == false)

        test(m"Monday is the first weekday (ordinal 0)"):
          Mon.number.n0
        . assert(_ == 0)

        test(m"Sunday is the seventh weekday (ordinal 6)"):
          Sun.number.n0
        . assert(_ == 6)

      suite(m"North American hebdomad"):
        import hebdomads.northAmericanHebdomad

        test(m"starts on Sunday"):
          summon[Hebdomad].start
        . assert(_ == Sun)

        test(m"Saturday is a weekend day"):
          Sat.weekend
        . assert(_ == true)

        test(m"Sunday is the first weekday (ordinal 0)"):
          Sun.number.n0
        . assert(_ == 0)

        test(m"Monday is the second weekday (ordinal 1)"):
          Mon.number.n0
        . assert(_ == 1)

      suite(m"Jewish hebdomad"):
        import hebdomads.jewishHebdomad

        test(m"starts on Sunday"):
          summon[Hebdomad].start
        . assert(_ == Sun)

        test(m"Friday is a weekend day"):
          Fri.weekend
        . assert(_ == true)

        test(m"Saturday is a weekend day"):
          Sat.weekend
        . assert(_ == true)

        test(m"Sunday is not a weekend day"):
          Sun.weekend
        . assert(_ == false)

    suite(m"Year operations"):
      test(m"Year addition"):
        Year(2024) + 5
      . assert(_ == Year(2029))

      test(m"Year subtraction"):
        Year(2024) - 100
      . assert(_ == Year(1924))

      test(m"Year ordering: less than"):
        Year(1999) < Year(2000)
      . assert(_ == true)

      test(m"Year ordering: greater than"):
        Year(2024) > Year(2023)
      . assert(_ == true)

      test(m"Year ordering: equal"):
        Year(2024) == Year(2024)
      . assert(_ == true)

      test(m"Year decode from text"):
        t"2024".as[Year]
      . assert(_ == Year(2024))

    suite(m"Month operations"):
      test(m"Month from text: Jan"):
        Month(t"Jan")
      . assert(_ == Jan)

      test(m"Month from text: Dec"):
        Month(t"Dec")
      . assert(_ == Dec)

      test(m"Month from invalid text"):
        capture(Month(t"Ides"))
      . assert(_ == Moment.Error(_.Unknown(t"Ides", t"month")))

      test(m"Month from invalid number 0"):
        capture(Month(0))
      . assert(_ == Moment.Error(_.Unknown(t"0", t"month")))

      test(m"Month from invalid number 13"):
        capture(Month(13))
      . assert(_ == Moment.Error(_.Unknown(t"13", t"month")))

      test(m"Month.unapply on text matches"):
        t"jan" match
          case Month(m) => m
          case _        => Jan
      . assert(_ == Jan)

      test(m"Month.unapply on int matches"):
        7 match
          case Month(m) => m
          case _        => Jan
      . assert(_ == Jul)

      test(m"Month.unapply rejects invalid int"):
        13 match
          case Month(m) => true
          case _        => false
      . assert(_ == false)

      test(m"Jan.numerical"):
        Jan.numerical
      . assert(_ == 1)

      test(m"Dec.numerical"):
        Dec.numerical
      . assert(_ == 12)

      test(m"Mar.offset(false) == 59"):
        Mar.offset(false)
      . assert(_ == 59)

      test(m"Mar.offset(true) == 60"):
        Mar.offset(true)
      . assert(_ == 60)

      test(m"Jan.offset(true) == 0"):
        Jan.offset(true)
      . assert(_ == 0)

      test(m"Feb.offset(true) == 31"):
        Feb.offset(true)
      . assert(_ == 31)

      test(m"Month.all has 12 entries"):
        Month.all.length
      . assert(_ == 12)

    suite(m"AM/PM literal corners"):
      test(m"12.00.am is midnight"):
        12.00.am
      . assert(_ == Clockface(0, 0, 0))

      test(m"12.00.pm is noon"):
        12.00.pm
      . assert(_ == Clockface(12, 0, 0))

      test(m"0.00.am is midnight"):
        0.00.am
      . assert(_ == Clockface(0, 0, 0))

      test(m"13.00.am is a compile error"):
        demilitarize(13.00.am)
      . assert(!_.nil)

      test(m"hour above 12 is a compile error"):
        demilitarize(15.30.pm)
      . assert(!_.nil)

    suite(m"Anniversary"):
      import calendars.gregorianCalendar

      test(m"Mar - 14 constructs an Anniversary"):
        val ann: Anniversary = Mar - 14
        (ann.month, ann.day())
      . assert(_ == (Mar, 14))

      test(m"Anniversary applied to a year produces a Date"):
        given Anniversary.NonexistentLeapDay = nonexistentLeapDays.roundDownLeapDay
        (Mar - 14)(Year(2024))
      . assert(_ == 2024-Mar-14)

      test(m"Feb 29 in non-leap year roundDown gives Feb 28"):
        given Anniversary.NonexistentLeapDay = nonexistentLeapDays.roundDownLeapDay
        (Feb - 29)(Year(2023))
      . assert(_ == 2023-Feb-28)

      test(m"Feb 29 in non-leap year roundUp gives Mar 1"):
        given Anniversary.NonexistentLeapDay = nonexistentLeapDays.roundUpLeapDay
        (Feb - 29)(Year(2023))
      . assert(_ == 2023-Mar-1)

      test(m"Feb 29 in non-leap year raiseErrors raises Moment.Error"):
        given Anniversary.NonexistentLeapDay = nonexistentLeapDays.raiseErrorsLeapDay
        capture((Feb - 29)(Year(2023)))
      . matches:
          case Moment.Error(_) =>

      test(m"Feb 29 in a leap year is unaffected by rounding strategy"):
        given Anniversary.NonexistentLeapDay = nonexistentLeapDays.roundDownLeapDay
        (Feb - 29)(Year(2024))
      . assert(_ == 2024-Feb-29)

      test(m"date.anniversary extracts month and day"):
        val ann = (2025-Mar-14).anniversary
        (ann.month, ann.day())
      . assert(_ == (Mar, 14))

      test(m"Anniversary Showable, big-endian dot separator"):
        import dateEndianness.bigEndian, dateSeparators.dotDateSeparator
        import monthFormats.englishShortMonths
        (Mar - 14).show
      . assert(_ == t"Mar.14")

      test(m"Anniversary Showable, little-endian dot separator"):
        import dateEndianness.littleEndian, dateSeparators.dotDateSeparator
        import monthFormats.englishShortMonths
        (Mar - 14).show
      . assert(_ == t"14.Mar")

    suite(m"Monthstamp"):
      import calendars.gregorianCalendar

      test(m"2024 - Jan constructs a Monthstamp"):
        val ms: Monthstamp = 2024 - Jan
        (ms.year(), ms.month)
      . assert(_ == (2024, Jan))

      test(m"Monthstamp - day produces a Date"):
        (2024 - Jan) - 15
      . assert(_ == 2024-Jan-15)

      test(m"Monthstamp - day for end of month"):
        (2024 - Feb) - 29
      . assert(_ == 2024-Feb-29)

      test(m"date.monthstamp extracts year and month"):
        val ms = (2025-Mar-14).monthstamp
        (ms.year(), ms.month)
      . assert(_ == (2025, Mar))

      test(m"Monthstamp Showable, big-endian dot separator"):
        import dateEndianness.bigEndian, dateSeparators.dotDateSeparator, yearFormats.fullYears
        import monthFormats.englishShortMonths
        (2024 - Mar).show
      . assert(_ == t"Mar.2024")

      test(m"Monthstamp Showable, little-endian"):
        import dateEndianness.littleEndian, dateSeparators.dotDateSeparator, yearFormats.fullYears
        import monthFormats.englishShortMonths
        (2024 - Mar).show
      . assert(_ == t"2024.Mar")

      test(m"Adding months to a Monthstamp stays a Monthstamp"):
        val ms: Monthstamp = (2024 - Jan) + 2*Month
        (ms.year(), ms.month)
      . assert(_ == (2024, Mar))

      test(m"Adding months rolls over the year"):
        val ms = (2024 - Nov) + 3*Month
        (ms.year(), ms.month)
      . assert(_ == (2025, Feb))

      test(m"Subtracting months rolls back across the year"):
        val ms = (2024 - Mar) - 5*Month
        (ms.year(), ms.month)
      . assert(_ == (2023, Oct))

      test(m"Adding a year to a Monthstamp"):
        val ms = (2024 - Jun) + 1*Year
        (ms.year(), ms.month)
      . assert(_ == (2025, Jun))

      test(m"Month arithmetic round-trips"):
        ((2024 - Jan) + 7*Month) - 7*Month
      . assert(_ == 2024 - Jan)

    suite(m"Ordinal dates"):
      import calendars.gregorianCalendar
      import calendars.ordinalCalendar

      test(m"Day 1 is the 1st of January"):
        OrdinalCalendar(Year(2024), 1)
      . assert(_ == 2024-Jan-1)

      test(m"Day 247 of leap-year 2024 is the 3rd of September"):
        OrdinalCalendar(Year(2024), 247)
      . assert(_ == 2024-Sep-3)

      test(m"Day 60 of common-year 2023 is the 1st of March"):
        OrdinalCalendar(Year(2023), 60)
      . assert(_ == 2023-Mar-1)

      test(m"The day-of-year reads back from a date"):
        (2024-Sep-3).day(using ordinalCalendar)()
      . assert(_ == 247)

      test(m"The year reads back from a date"):
        (2024-Sep-3).year(using ordinalCalendar)()
      . assert(_ == 2024)

      test(m"Day 366 in a common year is rejected"):
        capture(OrdinalCalendar(Year(2023), 366))
      . matches:
          case _: Moment.Error =>

    suite(m"Holidays methods"):
      val holidays = Holidays(List
        ( Holiday(2025-Jan-1, t"New Year's Day"),
          Holiday(2025-Apr-21, t"Good Friday"),
          Holiday(2025-Dec-25, t"Christmas Day"),
          Holiday(2025-Dec-26, t"Boxing Day") ))

      test(m"holiday returns the matching Holiday"):
        holidays.holiday(2025-Dec-25).let(_.name).or(t"")
      . assert(_ == t"Christmas Day")

      test(m"holiday on a non-holiday returns Unset"):
        holidays.holiday(2025-Mar-15).absent
      . assert(_ == true)

      test(m"workDay is false on a holiday"):
        holidays.workDay(2025-Jan-1)
      . assert(_ == false)

      test(m"workDay is true on a normal day"):
        holidays.workDay(2025-Mar-15)
      . assert(_ == true)

      test(m"between returns holidays in [start, end)"):
        holidays.between(2025-Apr-1, 2025-Dec-25).map(_.date)
      . assert(_ == List(2025-Apr-21))

      test(m"between excludes the end date"):
        holidays.between(2025-Dec-25, 2025-Dec-26).map(_.date)
      . assert(_ == List(2025-Dec-25))

      test(m"between with empty range"):
        holidays.between(2025-Mar-1, 2025-Apr-1)
      . assert(_ == List())

      test(m"between returns sorted results"):
        holidays.between(2025-Jan-1, 2025-Dec-31).map(_.date)
      . assert(_ == List(2025-Jan-1, 2025-Apr-21, 2025-Dec-25, 2025-Dec-26))

    suite(m"Date Showable formats"):
      val date = 2025-Apr-7

      test(m"european format"):
        import dateFormats.europeanDateFormat
        date.show
      . assert(_ == t"07.04.2025")

      test(m"american format"):
        import dateFormats.americanDateFormat
        date.show
      . assert(_ == t"04/07/2025")

      test(m"unitedKingdom format"):
        import dateFormats.unitedKingdomDateFormat
        date.show
      . assert(_ == t"07/04/2025")

      test(m"southEastAsia format"):
        import dateFormats.southEastAsiaDateFormat
        date.show
      . assert(_ == t"07-04-2025")

      test(m"iso8601 format"):
        import dateFormats.iso8601DateFormat
        date.show
      . assert(_ == t"2025-04-07")

      test(m"two-digit year variant"):
        import dateEndianness.bigEndian
        import dateNumerics.fixedWidthDateNumerics
        import dateSeparators.hyphenDateSeparator
        import yearFormats.twoDigitsYears
        date.show
      . assert(_ == t"25-04-07")

      test(m"variable width single-digit month"):
        import dateEndianness.bigEndian
        import dateNumerics.variableWidthDateNumerics
        import dateSeparators.hyphenDateSeparator
        import yearFormats.fullYears
        date.show
      . assert(_ == t"2025-4-7")

    suite(m"Clockface Showable formats"):
      val time = Clockface(14, 30, 59)
      val noon = Clockface(12, 0, 0)
      val midnight = Clockface(0, 0, 0)

      test(m"military format"):
        import timeFormats.militaryTimeFormat
        time.show
      . assert(_ == t"1430")

      test(m"ISO 8601 format to the millisecond"):
        import timeFormats.iso8601MillisecondsTimeFormat
        Clockface(14, 30, 59, 250_000_000).show
      . assert(_ == t"14:30:59.250")

      test(m"ISO 8601 format to the millisecond pads the fraction"):
        import timeFormats.iso8601MillisecondsTimeFormat
        Clockface(9, 5, 7, 4_000_000).show
      . assert(_ == t"09:05:07.004")

      test(m"ISO 8601 format to the millisecond of a whole second"):
        import timeFormats.iso8601MillisecondsTimeFormat
        time.show
      . assert(_ == t"14:30:59.000")

      test(m"Milliseconds are not shown by a format without seconds"):
        import hourFormats.twentyFourHourClock, timeNumerics.fixedWidthTimeNumerics
        import timeSeparators.colonTimeSeparator, timeSpecificities.millisecondsSpecificity
        Clockface(14, 30, 59, 250_000_000).show
      . assert(_ == t"14:30")

      test(m"civilian format at 14:30"):
        import timeFormats.civilianTimeFormat
        time.show
      . assert(_ == t"02:30 PM")

      test(m"civilian format at noon"):
        import timeFormats.civilianTimeFormat
        noon.show
      . assert(_ == t"12:00 PM")

      test(m"civilian format at midnight"):
        import timeFormats.civilianTimeFormat
        midnight.show
      . assert(_ == t"12:00 AM")

      test(m"associatedPress format"):
        import timeFormats.associatedPressTimeFormat
        time.show
      . assert(_ == t"2:30 p.m.")

      test(m"french format"):
        import timeFormats.frenchTimeFormat
        time.show
      . assert(_ == t"14h30")

      test(m"iso8601 time format"):
        import timeFormats.iso8601TimeFormat
        time.show
      . assert(_ == t"14:30:59")

      test(m"ledger format"):
        import timeFormats.ledgerTimeFormat
        time.show
      . assert(_ == t"14.30")

      test(m"railway format"):
        import timeFormats.railwayTimeFormat
        time.show
      . assert(_ == t"14:30")

    suite(m"Weekday name formatters"):

      test(m"english full names: Mon"):
        weekdays.englishWeekdays.name(Mon)
      . assert(_ == t"Monday")

      test(m"english full names: Sun"):
        weekdays.englishWeekdays.name(Sun)
      . assert(_ == t"Sunday")

      test(m"englishShort: Mon"):
        weekdays.englishShortWeekdays.name(Mon)
      . assert(_ == t"Mon")

      test(m"englishShort: Sun"):
        weekdays.englishShortWeekdays.name(Sun)
      . assert(_ == t"Sun")

      test(m"oneLetterAmbiguous: Mon"):
        weekdays.oneLetterAmbiguousWeekdays.name(Mon)
      . assert(_ == t"M")

      test(m"oneLetterAmbiguous: Tue"):
        weekdays.oneLetterAmbiguousWeekdays.name(Tue)
      . assert(_ == t"T")

      test(m"shortestUnambiguous: Tue"):
        weekdays.shortestUnambiguousWeekdays.name(Tue)
      . assert(_ == t"Tu")

      test(m"shortestUnambiguous: Thu"):
        weekdays.shortestUnambiguousWeekdays.name(Thu)
      . assert(_ == t"Th")

      test(m"twoLetter: Mon"):
        weekdays.twoLetterWeekdays.name(Mon)
      . assert(_ == t"Mo")

      test(m"twoLetter: Sat"):
        weekdays.twoLetterWeekdays.name(Sat)
      . assert(_ == t"Sa")

    suite(m"Month name formatters"):

      test(m"english full names: Jan"):
        monthFormats.englishMonths.name(Jan)
      . assert(_ == t"January")

      test(m"english full names: Sep"):
        monthFormats.englishMonths.name(Sep)
      . assert(_ == t"September")

      test(m"englishShort: Jan"):
        monthFormats.englishShortMonths.name(Jan)
      . assert(_ == t"Jan")

      test(m"englishShort: Sep"):
        monthFormats.englishShortMonths.name(Sep)
      . assert(_ == t"Sep")

      test(m"oneLetterAmbiguous: Jan"):
        monthFormats.oneLetterAmbiguousMonths.name(Jan)
      . assert(_ == t"J")

      test(m"oneLetterAmbiguous: Mar"):
        monthFormats.oneLetterAmbiguousMonths.name(Mar)
      . assert(_ == t"M")

      test(m"numeric: Jan"):
        monthFormats.numericMonths.name(Jan)
      . assert(_ == t"1")

      test(m"numeric: Dec"):
        monthFormats.numericMonths.name(Dec)
      . assert(_ == t"12")

      test(m"twoDigit: Jan"):
        monthFormats.twoDigitMonths.name(Jan)
      . assert(_ == t"01")

      test(m"twoDigit: Dec"):
        monthFormats.twoDigitMonths.name(Dec)
      . assert(_ == t"12")

    suite(m"Meridiem formatters"):

      test(m"upper Am"):
        timeMeridiems.upperMeridiem.text(Meridiem.Am)
      . assert(_ == t"AM")

      test(m"upper Pm"):
        timeMeridiems.upperMeridiem.text(Meridiem.Pm)
      . assert(_ == t"PM")

      test(m"lower Am"):
        timeMeridiems.lowerMeridiem.text(Meridiem.Am)
      . assert(_ == t"am")

      test(m"lower Pm"):
        timeMeridiems.lowerMeridiem.text(Meridiem.Pm)
      . assert(_ == t"pm")

      test(m"upperPunctuated Am"):
        timeMeridiems.upperPunctuatedMeridiem.text(Meridiem.Am)
      . assert(_ == t"A.M.")

      test(m"lowerPunctuated Pm"):
        timeMeridiems.lowerPunctuatedMeridiem.text(Meridiem.Pm)
      . assert(_ == t"p.m.")

    suite(m"Date arithmetic edge cases"):
      import calendars.gregorianCalendar

      test(m"Subtract a date from itself yields zero"):
        2024-Jul-15 - (2024-Jul-15)
      . assert(_ == (Quanta(0): Quanta[Days[1]]))

      test(m"Cross-year date difference"):
        2025-Jan-1 - (2024-Jan-1)
      . assert(_ == (Quanta(366): Quanta[Days[1]]))

      test(m"Date less-than"):
        (2024-Jan-1) < (2024-Jan-2)
      . assert(_ == true)

      test(m"Date greater-than"):
        (2024-Jan-2) > (2024-Jan-1)
      . assert(_ == true)

      test(m"Date less-than-or-equal (equal)"):
        (2024-Jan-1) <= (2024-Jan-1)
      . assert(_ == true)

      test(m"Date greater-than-or-equal (equal)"):
        (2024-Jan-1) >= (2024-Jan-1)
      . assert(_ == true)

      test(m"Date.addDays positive"):
        (2024-Jan-1).addDays(31)
      . assert(_ == 2024-Feb-1)

      test(m"Date.addDays negative"):
        (2024-Feb-1).addDays(-31)
      . assert(_ == 2024-Jan-1)

      test(m"yearDay for Jan 1"):
        (2024-Jan-1).yearDay
      . assert(_ == 1)

      test(m"yearDay for Dec 31 in leap year"):
        (2024-Dec-31).yearDay
      . assert(_ == 366)

      test(m"yearDay for Mar 1 in leap year"):
        (2024-Mar-1).yearDay
      . assert(_ == 61)

      test(m"yearDay for Mar 1 in non-leap year"):
        (2023-Mar-1).yearDay
      . assert(_ == 60)

      test(m"weekday of 2024-Jan-1 is Monday"):
        (2024-Jan-1).weekday
      . assert(_ == Mon)

      test(m"weekday of 2025-Mar-15 is Saturday"):
        (2025-Mar-15).weekday
      . assert(_ == Sat)

      test(m"date is on weekend"):
        import hebdomads.europeanHebdomad
        (2025-Mar-15).weekend
      . assert(_ == true)

      test(m"date is not on weekend"):
        import hebdomads.europeanHebdomad
        (2025-Mar-17).weekend
      . assert(_ == false)

    suite(m"WorkingDays edge cases"):
      given Holidays = Holidays(List
        ( Holiday(2025-Jan-1, t"New Year's Day"),
          Holiday(2025-Dec-25, t"Christmas Day"),
          Holiday(2025-Dec-26, t"Boxing Day") ))

      test(m"WorkingDays(0) on a Saturday bumps to Monday"):
        import hebdomads.europeanHebdomad
        2025-Mar-15 + WorkingDays(0)
      . assert(_ == 2025-Mar-17)

      test(m"WorkingDays(0) on a Sunday bumps to Monday"):
        import hebdomads.europeanHebdomad
        2025-Mar-16 + WorkingDays(0)
      . assert(_ == 2025-Mar-17)

      test(m"WorkingDays(0) on a holiday bumps to next working day"):
        import hebdomads.europeanHebdomad
        2025-Jan-1 + WorkingDays(0)
      . assert(_ == 2025-Jan-2)

      test(m"WorkingDays(0) on a normal weekday is the same day"):
        import hebdomads.europeanHebdomad
        2025-Mar-17 + WorkingDays(0)
      . assert(_ == 2025-Mar-17)

      test(m"WorkingDays across consecutive holidays"):
        import hebdomads.europeanHebdomad
        2025-Dec-24 + WorkingDays(2)
      . assert(_ == 2025-Dec-30)

    suite(m"ISO 8601 parse error cases"):
      import instantDecodables.iso8601InstantDecodable

      test(m"Non-digit at year start raises"):
        capture(t"abcd-01-01".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

      test(m"Truncated year raises"):
        capture(t"20".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

      test(m"Trailing junk after seconds raises"):
        capture(t"2024-01-01T12:00:00garbage".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

      test(m"Bad week-date letter raises"):
        capture(t"2024-X21-1".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

    suite(m"RFC 1123 parse error cases"):
      import instantDecodables.rfc1123InstantDecodable

      test(m"Lowercase day name raises"):
        capture(t"sun, 06 Nov 1994 08:49:37 GMT".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

      test(m"Wrong month abbreviation raises"):
        capture(t"Sun, 06 Jux 1994 08:49:37 GMT".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

      test(m"Missing trailing GMT raises"):
        capture(t"Sun, 06 Nov 1994 08:49:37".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

      test(m"Truncated input raises"):
        capture(t"Sun, ".as[Instant over Unix])
      . matches:
          case _: Moment.Error =>

    suite(m"Instant arithmetic"):
      test(m"Instant + Hour quantity"):
        Instant(0L) + 1*Hour
      . assert(_ == Instant(3600000L))

      test(m"Instant + Minute quantity"):
        Instant(0L) + 30*Minute
      . assert(_ == Instant(1800000L))

      test(m"Instant + Second quantity"):
        Instant(0L) + 5*Second
      . assert(_ == Instant(5000L))

      test(m"Instant - Instant gives Duration in seconds"):
        val d: Quantity[Seconds[1]] = Instant(3600000L) - Instant(0L)
        d.value
      . assert(_.coincides(3600.0))

      test(m"Instant - Quantity gives Instant"):
        Instant(3600000L) - 1*Hour
      . assert(_ == Instant(0L))

      test(m"Instant ordering: less than"):
        Instant(0L) < Instant(1L)
      . assert(_ == true)

      test(m"Instant ordering: greater than or equal"):
        Instant(1L) >= Instant(1L)
      . assert(_ == true)

      test(m"Instant.Min less than Instant.Max"):
        Instant.Min < Instant.Max
      . assert(_ == true)

      test(m"Instant.long round-trip"):
        Instant(12345L).long
      . assert(_ == 12345L)

    suite(m"Compact duration decoding"):
      import durationDecodables.compactDurationDecodable

      test(m"A bare number is seconds"):
        t"90".as[Duration].value
      . assert(_.coincides(90.0))

      test(m"A unit scales the number"):
        List(t"10m", t"2h", t"1d", t"250ms", t"1.5m").map(_.as[Duration].value)
      . assert(_ == List(600.0, 7200.0, 86400.0, 0.25, 90.0))

      test(m"Surrounding space is ignored"):
        t" 30 s ".as[Duration].value
      . assert(_.coincides(30.0))

      test(m"Zero is a zero duration"):
        t"0".as[Duration].value
      . assert(_.coincides(0.0))

      test(m"A negative duration is an error"):
        capture(t"-5s".as[Duration])
      . assert(_ == Duration.Error(t"-5s"))

      test(m"Nonsense is an error"):
        capture(t"soon".as[Duration])
      . assert(_ == Duration.Error(t"soon"))

      test(m"Empty text is an error"):
        capture(t"".as[Duration])
      . assert(_ == Duration.Error(t""))

    suite(m"Compact duration formatting"):
      import durationFormats.compactDurationFormat

      test(m"The coarsest unit comes first, then every unit down to seconds"):
        List(5000L, 125000L, 3605000L, 90005000L, 420L).map(Duration(_).show)
      . assert(_ == List(t"5s", t"2m 5s", t"1h 0m 5s", t"1d 1h 0m 5s", t"420ms"))

      test(m"A negative duration carries its sign"):
        Duration(-125000L).show
      . assert(_ == t"-2m 5s")

    suite(m"Duration construction"):
      test(m"Duration(1000L) is one second"):
        Duration(1000L).value
      . assert(_.coincides(1.0))

      test(m"Duration(0L) is zero"):
        Duration(0L).value
      . assert(_.coincides(0.0))

      test(m"Duration round-trip via 60_000 ms is 60 s"):
        Duration(60_000L).value
      . assert(_.coincides(60.0))

    suite(m"Regular radices and timespans as quantity operands"):
      test(m"A quantity divided by a radix of its dimension is a number"):
        val ratio: Double = Second/Minute
        ratio
      . assert(_.coincides(1.0/60))

      test(m"A length divided by a radix is a speed"):
        val speed: Quantity[Metres[1] & Seconds[-1]] = (120*Metre)/Minute
        speed
      . assert(_ == 2*Metre/Second)

      test(m"A quantity multiplied by a radix"):
        val square: Quantity[Seconds[2]] = (2*Second)*Minute
        square
      . assert(_ == 120*Second*Second)

      test(m"A radix divided by a quantity"):
        val ratio: Double = Minute/Second
        ratio
      . assert(_.coincides(60.0))

      test(m"A radix multiplied by a quantity"):
        val distance: Quantity[Metres[1]] = Hour*(Metre/Second)
        distance
      . assert(_ == 3600*Metre)

      test(m"A radix divided by a radix"):
        val ratio: Double = Hour/Minute
        ratio
      . assert(_.coincides(60.0))

      test(m"A week divided by a day"):
        val ratio: Double = Week/Day
        ratio
      . assert(_.coincides(7.0))

      test(m"A quantity divided by a timespan of its dimension"):
        val ratio: Double = Second/(3*Minute)
        ratio
      . assert(_.coincides(1.0/180))

      test(m"A length divided by a compound timespan is a speed"):
        val speed: Quantity[Metres[1] & Seconds[-1]] = (9000*Metre)/(2*Hour + 30*Minute)
        speed
      . assert(_ == Metre/Second)

      test(m"A timespan divided by a quantity"):
        val ratio: Double = (3*Minute)/Second
        ratio
      . assert(_.coincides(180.0))

      test(m"A timespan divided by a timespan"):
        val ratio: Double = (2*Hour)/(30*Minute)
        ratio
      . assert(_.coincides(4.0))

      test(m"A timespan divided by a radix"):
        val ratio: Double = (90*Minute)/Hour
        ratio
      . assert(_.coincides(1.5))

      test(m"A radix divided by a timespan"):
        val ratio: Double = Hour/(30*Minute)
        ratio
      . assert(_.coincides(2.0))

      test(m"A timespan multiplied by a quantity"):
        val distance: Quantity[Metres[1]] = (2*Minute)*(Metre/Second)
        distance
      . assert(_ == 120*Metre)

      test(m"An integer multiplied by a radix is still a timespan"):
        val span: Timespan of Minute.type = 3*Minute
        span
      . assert(_ == Timespan(minutes = 3))

      test(m"A timespan multiplied by an integer is still a timespan"):
        val span: Timespan of Minute.type = (3*Minute)*2
        span
      . assert(_ == Timespan(minutes = 6))

      test(m"A number divided by a radix is a frequency"):
        val frequency: Quantity[Seconds[-1]] = 3/Minute
        frequency
      . assert(_ == 0.05/Second)

      test(m"A fractional number multiplied by a radix is a quantity"):
        val duration: Quantity[Seconds[1]] = 1.5*Minute
        duration
      . assert(_ == 90*Second)

      test(m"A radix cannot be multiplied by a number"):
        demilitarize(Hour*3)
      . assert(!_.nil)

      test(m"A timespan cannot be multiplied by a fractional number"):
        demilitarize((3*Minute)*2.5)
      . assert(!_.nil)

      test(m"A quantity cannot be divided by an irregular radix"):
        demilitarize(Second/Month)
      . assert(!_.nil)

      test(m"A quantity cannot be divided by an irregular timespan"):
        demilitarize(Second/(3*Month))
      . assert(!_.nil)

    suite(m"Timespan and calendar arithmetic"):
      import calendars.gregorianCalendar

      test(m"n*Radix builds a single-radix timespan"):
        (3*Month).months
      . assert(_ == 3)

      test(m"Combining timespans unions their radix counts"):
        val span = 2*Year + 3*Month + 14*Day
        (span.years, span.months, span.days)
      . assert(_ == (2, 3, 14))

      test(m"Subtracting timespans"):
        ((5*Month) - (2*Month)).months
      . assert(_ == 3)

      test(m"Multiplying a timespan by an integer"):
        (3*Month*4).months
      . assert(_ == 12)

      test(m"Adding whole days to a date needs no policy"):
        2024-Jan-1 + 3*Day
      . assert(_ == 2024-Jan-4)

      test(m"Adding weeks to a date"):
        2024-Jan-1 + 2*Week
      . assert(_ == 2024-Jan-15)

      test(m"Adding months to a date"):
        import monthEnds.clampMonthEnd
        2024-Jan-15 + 2*Month
      . assert(_ == 2024-Mar-15)

      test(m"Jan 31 + 1 month clamps to Feb 29 in a leap year"):
        import monthEnds.clampMonthEnd
        2024-Jan-31 + 1*Month
      . assert(_ == 2024-Feb-29)

      test(m"Jan 31 + 1 month overflows to Mar 2"):
        import monthEnds.overflowMonthEnd
        2024-Jan-31 + 1*Month
      . assert(_ == 2024-Mar-2)

      test(m"Feb 29 + 1 year clamps to Feb 28 in a non-leap year"):
        import monthEnds.clampMonthEnd
        2024-Feb-29 + 1*Year
      . assert(_ == 2025-Feb-28)

      test(m"Adding a negative year"):
        import monthEnds.clampMonthEnd
        2024-Mar-15 + (-1)*Year
      . assert(_ == 2023-Mar-15)

      test(m"A regular timespan adds to an instant as physical seconds"):
        Instant(0L) + (1*Hour + 30*Minute)
      . assert(_ == Instant(5400000L))

      test(m"Adding a month to a timestamp keeps the time of day"):
        import monthEnds.clampMonthEnd
        Timestamp(2024-Jan-31, Clockface(10, 15, 0)) + 1*Month
      . assert(_ == Timestamp(2024-Feb-29, Clockface(10, 15, 0)))

      test(m"Adding an hour across midnight carries into the next day"):
        Timestamp(2024-Jan-1, Clockface(23, 30, 0)) + 1*Hour
      . assert(_ == Timestamp(2024-Jan-2, Clockface(0, 30, 0)))

      test(m"Adding days and hours to a timestamp"):
        Timestamp(2024-Jan-1, Clockface(10, 0, 0)) + (2*Day + 3*Hour)
      . assert(_ == Timestamp(2024-Jan-3, Clockface(13, 0, 0)))

      test(m"Adding a day to a zoned moment ignores DST (keeps wall-clock time)"):
        val moment = Timestamp(2024-Mar-9, Clockface(12, 0, 0)).in(tz"America/New_York")
        (moment + 1*Day).time
      . assert(_ == Clockface(12, 0, 0))

      test(m"Adding 24 hours to a zoned moment honours DST (gains an hour)"):
        val moment = Timestamp(2024-Mar-9, Clockface(12, 0, 0)).in(tz"America/New_York")
        (moment + 24*Hour).time
      . assert(_ == Clockface(13, 0, 0))

    suite(m"Coptic calendar"):
      import calendars.copticCalendar

      test(m"2000-01-01 Gregorian is 22 Koiak 1716 in the Coptic calendar"):
        val date = { import calendars.gregorianCalendar; 2000-Jan-1 }
        (copticCalendar.annual(date)(), copticCalendar.mensual(date), copticCalendar.diurnal(date)())
      . assert(_ == (1716, CopticMonth.Koiak, 22))

      test(m"A Coptic date round-trips through its Julian day number"):
        val date = unsafely(Date(Year(1716), CopticMonth.Koiak, Day(22)))
        (copticCalendar.annual(date)(), copticCalendar.mensual(date), copticCalendar.diurnal(date)())
      . assert(_ == (1716, CopticMonth.Koiak, 22))

      test(m"Adding a Coptic month advances within the Coptic calendar"):
        import monthEnds.clampMonthEnd
        val date = unsafely(Date(Year(1716), CopticMonth.Koiak, Day(22)))
        copticCalendar.mensual(date + 1*CopticMonth)
      . assert(_ == CopticMonth.Tobi)

      test(m"A Coptic month after Nasie wraps to the next year"):
        import monthEnds.clampMonthEnd
        val date = unsafely(Date(Year(1716), CopticMonth.Nasie, Day(5)))
        val result = date + 1*CopticMonth
        (copticCalendar.annual(result)(), copticCalendar.mensual(result))
      . assert(_ == (1717, CopticMonth.Thout))

      test(m"A Coptic leap year has 366 days"):
        copticCalendar.daysInYear(Year(1719))
      . assert(_ == 366)

      test(m"Islamic months cannot be added in a Coptic context"):
        demilitarize:
          unsafely(Date(Year(1716), CopticMonth.Thout, Day(1))) + 1*IslamicMonth
      . assert(!_.nil)

    suite(m"Islamic calendar"):
      import calendars.islamicCalendar

      test(m"2000-01-01 Gregorian is 24 Ramadan 1420 in the Islamic calendar"):
        val date = { import calendars.gregorianCalendar; 2000-Jan-1 }
        ( islamicCalendar.annual(date)(),
          islamicCalendar.mensual(date),
          islamicCalendar.diurnal(date)() )
      . assert(_ == (1420, IslamicMonth.Ramadan, 24))

      test(m"An Islamic date round-trips through its Julian day number"):
        val date = unsafely(Date(Year(1420), IslamicMonth.Ramadan, Day(24)))
        ( islamicCalendar.annual(date)(),
          islamicCalendar.mensual(date),
          islamicCalendar.diurnal(date)() )
      . assert(_ == (1420, IslamicMonth.Ramadan, 24))

      test(m"Adding an Islamic month advances within the Islamic calendar"):
        import monthEnds.clampMonthEnd
        val date = unsafely(Date(Year(1420), IslamicMonth.Ramadan, Day(24)))
        islamicCalendar.mensual(date + 1*IslamicMonth)
      . assert(_ == IslamicMonth.Shawwal)

      test(m"An Islamic month after Dhu al-Hijjah wraps to the next year"):
        import monthEnds.clampMonthEnd
        val date = unsafely(Date(Year(1420), IslamicMonth.DhuAlHijjah, Day(1)))
        val result = date + 1*IslamicMonth
        (islamicCalendar.annual(result)(), islamicCalendar.mensual(result))
      . assert(_ == (1421, IslamicMonth.Muharram))

      test(m"An Islamic leap year has 355 days"):
        islamicCalendar.daysInYear(Year(1420))
      . assert(_ == 355)

      test(m"Coptic months cannot be added in an Islamic context"):
        demilitarize:
          unsafely(Date(Year(1420), IslamicMonth.Muharram, Day(1))) + 1*CopticMonth
      . assert(!_.nil)

    suite(m"Ethiopian calendar"):
      import calendars.ethiopianCalendar

      test(m"2000-01-01 Gregorian is 22 Tahsas 1992 in the Ethiopian calendar"):
        val date = { import calendars.gregorianCalendar; 2000-Jan-1 }
        ( ethiopianCalendar.annual(date)(),
          ethiopianCalendar.mensual(date),
          ethiopianCalendar.diurnal(date)() )
      . assert(_ == (1992, EthiopianMonth.Tahsas, 22))

      test(m"A month after Pagume wraps to the next Ethiopian year"):
        import monthEnds.clampMonthEnd
        val result = unsafely(Date(Year(1992), EthiopianMonth.Pagume, Day(5))) + 1*EthiopianMonth
        (ethiopianCalendar.annual(result)(), ethiopianCalendar.mensual(result))
      . assert(_ == (1993, EthiopianMonth.Meskerem))

    suite(m"Persian calendar"):
      import calendars.persianCalendar

      test(m"2000-01-01 Gregorian is 11 Dey 1378 in the Persian calendar"):
        val date = { import calendars.gregorianCalendar; 2000-Jan-1 }
        ( persianCalendar.annual(date)(),
          persianCalendar.mensual(date),
          persianCalendar.diurnal(date)() )
      . assert(_ == (1378, PersianMonth.Dey, 11))

      test(m"A Persian date round-trips through its Julian day number"):
        val date = unsafely(Date(Year(1403), PersianMonth.Farvardin, Day(1)))
        ( persianCalendar.annual(date)(),
          persianCalendar.mensual(date),
          persianCalendar.diurnal(date)() )
      . assert(_ == (1403, PersianMonth.Farvardin, 1))

    suite(m"Indian National calendar"):
      import calendars.{gregorianCalendar, indianCalendar}

      test(m"1 Chaitra 1879 Saka is 22 March 1957"):
        val date = unsafely(Date(using indianCalendar)(Year(1879), IndianMonth.Chaitra, Day(1)))
        ( gregorianCalendar.annual(date)(),
          gregorianCalendar.mensual(date),
          gregorianCalendar.diurnal(date)() )
      . assert(_ == (1957, Mar, 22))

      test(m"1 Chaitra of a Gregorian-leap year starts on 21 March"):
        val date = unsafely(Date(using indianCalendar)(Year(1942), IndianMonth.Chaitra, Day(1)))
        ( gregorianCalendar.annual(date)(),
          gregorianCalendar.mensual(date),
          gregorianCalendar.diurnal(date)() )
      . assert(_ == (2020, Mar, 21))

      test(m"1 Vaishakha 1879 Saka is 21 April 1957"):
        val date = unsafely(Date(using indianCalendar)(Year(1879), IndianMonth.Vaishakha, Day(1)))
        ( gregorianCalendar.annual(date)(),
          gregorianCalendar.mensual(date),
          gregorianCalendar.diurnal(date)() )
      . assert(_ == (1957, Apr, 21))

    suite(m"Hebrew calendar"):
      import calendars.hebrewCalendar

      test(m"2000-01-01 Gregorian is 23 Tevet 5760 in the Hebrew calendar"):
        val date = { import calendars.gregorianCalendar; 2000-Jan-1 }
        ( hebrewCalendar.annual(date)(),
          hebrewCalendar.mensual(date),
          hebrewCalendar.diurnal(date)() )
      . assert(_ == (5760, HebrewMonth.Tevet, 23))

      test(m"A Hebrew date round-trips through its Julian day number"):
        val date = unsafely(Date(Year(5784), HebrewMonth.Nisan, Day(15)))
        ( hebrewCalendar.annual(date)(),
          hebrewCalendar.mensual(date),
          hebrewCalendar.diurnal(date)() )
      . assert(_ == (5784, HebrewMonth.Nisan, 15))

      test(m"5784 is a leap year with 13 months"):
        hebrewCalendar.monthsInYear(Year(5784))
      . assert(_ == 13)

      test(m"5783 is a common year with 12 months"):
        hebrewCalendar.monthsInYear(Year(5783))
      . assert(_ == 12)

      test(m"Adding a month from Adar I reaches Adar II in a leap year"):
        import monthEnds.clampMonthEnd
        val date = unsafely(Date(Year(5784), HebrewMonth.Adar, Day(1)))
        hebrewCalendar.mensual(date + 1*HebrewMonth)
      . assert(_ == HebrewMonth.AdarSheni)

    suite(m"French Republican calendar"):
      test(m"18 Brumaire An VIII is 9 November 1799"):
        import calendars.{gregorianCalendar, frenchRepublicanCalendar}
        val date =
          unsafely(Date(using frenchRepublicanCalendar)
              (Year(8), FrenchRepublicanMonth.Brumaire, Day(18)))

        ( gregorianCalendar.annual(date)(),
          gregorianCalendar.mensual(date),
          gregorianCalendar.diurnal(date)() )
      . assert(_ == (1799, Nov, 9))

    suite(m"Chronometry conversions"):
      val newYear = 1483228800000L // 2017-01-01 00:00:00 UTC, just after the 2016 leap second

      test(m"Converting a POSIX instant to TAI counts elapsed leap seconds"):
        Instant(newYear).over[Tai].long - newYear
      . assert(_ == LeapSeconds.tai(newYear) - newYear)

      test(m"Across the 2016 leap second the TAI offset gains one second"):
        LeapSeconds.tai(newYear) - LeapSeconds.tai(newYear - 60000L)
      . assert(_ == 61000L)

      test(m"A POSIX instant round-trips through TAI"):
        val instant = Instant(newYear)
        instant.over[Tai].over[Unix] == instant
      . assert(_ == true)

      test(m"Subtracting instants on different timelines is a compile error"):
        demilitarize(Instant(newYear).over[Tai] - Instant(newYear))
      . assert(!_.nil)

      test(m"Subtracting instants on different timelines says to convert one"):
        demilitarize(Instant(newYear).over[Tai] - Instant(newYear)).map(_.message)
      . assert(_.exists(_.contains("convert one of them first, with over[Tai]")))

      test(m"An instant given its type converts to another timeline"):
        val launch: Instant over Unix = Instant(newYear)
        val landing: Instant over Tai = Instant(newYear + 1000L).over[Tai]
        val converted: Instant over Tai = launch.over[Tai]
        (landing - converted).value
      . assert(_.coincides(1.0))

      test(m"Two instants converted to TAI are subtracted"):
        val first = Instant(newYear).over[Tai]
        val second = Instant(newYear + 2000L).over[Tai]
        (second - first).value
      . assert(_.coincides(2.0))

      test(m"Adding a month to a date with no policy says how one is chosen"):
        demilitarize:
          import calendars.gregorianCalendar
          (2024-Jan-31) + 1*Month
        . map(_.message)
      . assert(_.exists(_.contains("import monthEnds.clampMonthEnd")))

      test(m"A date literal which is not a date is reported as it is written"):
        demilitarize((1900-Feb-29).jdn).map(_.message)
      . assert(_.exists(_.contains("1900-Feb-29")))

      test(m"A timestamp literal which is not a date is reported as it is written"):
        demilitarize(ts"2024-02-30").map(_.message)
      . assert(_.exists(_.contains("2024-2-30 is not a valid date")))

      test(m"untai inverts the discrete step"):
        LeapSeconds.untai(LeapSeconds.tai(newYear)) == newYear
      . assert(_ == true)

      test(m"Smearing matches discrete TAI far from any leap second"):
        val midYear = 1490000000000L // 2017-03-20, no nearby leap second
        LeapSeconds.smearTai(midYear) == LeapSeconds.tai(midYear)
      . assert(_ == true)

    suite(m"ISO-8601 week dates"):
      import calendars.gregorianCalendar

      test(m"2000-01-01 is in week-year 1999, week 52"):
        val date = 2000-Jan-1
        (WeekDate.weekYear(date)(), WeekDate.weekOfYear(date))
      . assert(_ == (1999, 52))

      test(m"2000-01-03 (Monday) starts week-year 2000, week 1"):
        val date = 2000-Jan-3
        (WeekDate.weekYear(date)(), WeekDate.weekOfYear(date))
      . assert(_ == (2000, 1))

      test(m"WeekDate(1999, 52, Sat) is 2000-01-01"):
        WeekDate(Year(1999), 52, Sat)
      . assert(_ == 2000-Jan-1)

      test(m"A week date round-trips a date"):
        val date = 2021-Jul-15
        WeekDate(WeekDate.weekYear(date), WeekDate.weekOfYear(date), date.weekday) == date
      . assert(_ == true)

      test(m"2004 has 53 ISO weeks"):
        WeekDate.weekOfYear(2004-Dec-31)
      . assert(_ == 53)

    suite(m"Year-offset calendars"):
      test(m"2000 Gregorian is 2543 in the Buddhist calendar"):
        import calendars.buddhistCalendar
        val date = { import calendars.gregorianCalendar; 2000-Jun-1 }
        buddhistCalendar.annual(date)()
      . assert(_ == 2543)

      test(m"2000 Gregorian is year 89 in the Minguo calendar"):
        import calendars.minguoCalendar
        val date = { import calendars.gregorianCalendar; 2000-Jun-1 }
        minguoCalendar.annual(date)()
      . assert(_ == 89)

    suite(m"Calendar display"):
      test(m"A Coptic date displays with its month name"):
        import calendars.copticCalendar
        copticCalendar.format(unsafely(Date(Year(1716), CopticMonth.Koiak, Day(22))))
      . assert(_ == t"22 Koiak 1716")

      test(m"Islamic month names are polished"):
        IslamicMonth.RabiAlAwwal.show
      . assert(_ == t"Rabi I")

      test(m"An Islamic date displays with its month name"):
        import calendars.islamicCalendar
        islamicCalendar.format(unsafely(Date(Year(1445), IslamicMonth.Ramadan, Day(15))))
      . assert(_ == t"15 Ramadan 1445")

      test(m"The Hebrew leap month displays as Adar II"):
        import calendars.hebrewCalendar
        hebrewCalendar.format(unsafely(Date(Year(5784), HebrewMonth.AdarSheni, Day(1))))
      . assert(_ == t"1 Adar II 5784")

    suite(m"Clock"):
      test(m"Clock.fixed returns the same instant"):
        val clock = Clock.fixed(Instant(12345L))
        (clock(), clock())
      . assert(_ == (Instant(12345L), Instant(12345L)))

      test(m"now() uses the implicit clock"):
        given Clock = Clock.fixed(Instant(99999L))
        now()
      . assert(_ == Instant(99999L))

      test(m"today() with fixed clock and UTC"):
        given Clock = Clock.fixed(Instant(0L))
        given Timezone = tz"UTC"
        given calendar: RomanCalendar = calendars.gregorianCalendar
        today()
      . assert(_ == 1970-Jan-1)

      test(m"Clock.offset reflects an offset"):
        val before = java.lang.System.currentTimeMillis
        val clock = Clock.offset(60*Second)
        val result = clock()
        val after = java.lang.System.currentTimeMillis
        result.long >= (before + 60_000L) && result.long <= (after + 60_001L)
      . assert(_ == true)

    suite(m"Period operations"):
      test(m"instant ~ instant constructs a Period"):
        val period = Instant(0L) ~ Instant(1000L)
        (period.start.long, period.finish.long)
      . assert(_ == (0L, 1000L))

      test(m"Period.duration returns the time difference"):
        val period = Instant(0L) ~ Instant(3_600_000L)
        period.duration.value
      . assert(_.coincides(3600.0))

      test(m"Period.duration is zero for zero-length period"):
        val period = Instant(1000L) ~ Instant(1000L)
        period.duration.value
      . assert(_.coincides(0.0))

      test(m"Period constructed via Period(start, finish)"):
        val duration: Duration = 3600*Second
        val period = Period(Instant(0L), Instant(0L) + duration)
        (period.start.long, period.finish.long)
      . assert(_ == (0L, 3_600_000L))

      test(m"Period.intersect of identical periods"):
        val a = Instant(0L) ~ Instant(1000L)
        a.intersect(a).let { p => (p.start.long, p.finish.long) }
      . assert(_ == (0L, 1000L))

      test(m"Period.intersect of disjoint periods is Unset"):
        val a = Instant(0L) ~ Instant(1000L)
        val b = Instant(2000L) ~ Instant(3000L)
        a.intersect(b)
      . assert(_ == Unset)

      test(m"Period.intersect with partial overlap"):
        val a = Instant(0L) ~ Instant(2000L)
        val b = Instant(1000L) ~ Instant(3000L)
        a.intersect(b).let { p => (p.start.long, p.finish.long) }
      . assert(_ == (1000L, 2000L))

      test(m"Period.intersect when one fully contains the other"):
        val a = Instant(0L) ~ Instant(3000L)
        val b = Instant(1000L) ~ Instant(2000L)
        a.intersect(b).let { p => (p.start.long, p.finish.long) }
      . assert(_ == (1000L, 2000L))

      test(m"Period.intersect at exact boundary returns Unset"):
        val a = Instant(0L) ~ Instant(1000L)
        val b = Instant(1000L) ~ Instant(2000L)
        a.intersect(b)
      . assert(_ == Unset)

      test(m"Period.union of overlapping periods is one period"):
        val a = Instant(0L) ~ Instant(2000L)
        val b = Instant(1000L) ~ Instant(3000L)
        a.union(b).map { p => (p.start.long, p.finish.long) }.to[Set]
      . assert(_ == Set((0L, 3000L)))

      test(m"Period.union of disjoint periods is two periods"):
        val a = Instant(0L) ~ Instant(1000L)
        val b = Instant(2000L) ~ Instant(3000L)
        a.union(b).size
      . assert(_ == 2)

      test(m"Period.has is true for a point inside"):
        (Instant(0L) ~ Instant(1000L)).has(Instant(500L))
      . assert(_ == true)

      test(m"Period.has includes the start"):
        (Instant(0L) ~ Instant(1000L)).has(Instant(0L))
      . assert(_ == true)

      test(m"Period.has excludes the finish"):
        (Instant(0L) ~ Instant(1000L)).has(Instant(1000L))
      . assert(_ == false)

      test(m"Period.has is false for a point outside"):
        (Instant(0L) ~ Instant(1000L)).has(Instant(2000L))
      . assert(_ == false)

    suite(m"Period segments"):
      import calendars.gregorianCalendar

      test(m"An evenly-divisible period splits into equal segments"):
        (Instant(0L) ~ Instant(3_600_000L)).segments(15*Minute).size
      . assert(_ == 4)

      test(m"Segment boundaries are consecutive"):
        (Instant(0L) ~ Instant(3_600_000L)).segments(15*Minute).map(_.start.long)
      . assert(_ == List(0L, 900_000L, 1_800_000L, 2_700_000L))

      test(m"A remainder is kept as a short final segment when partial is true"):
        (Instant(0L) ~ Instant(3_600_000L)).segments(25*Minute, partial = true).size
      . assert(_ == 3)

      test(m"A remainder is dropped when partial is false"):
        (Instant(0L) ~ Instant(3_600_000L)).segments(25*Minute, partial = false).size
      . assert(_ == 2)

      test(m"The final partial segment ends at the period's finish"):
        (Instant(0L) ~ Instant(3_600_000L)).segments(25*Minute).last.let(_.finish.long)
      . assert(_ == 3_600_000L)

      test(m"A period can be split by a Duration"):
        (Instant(0L) ~ Instant(3_600_000L)).segments(Quantity[Seconds[1]](1200.0)).size
      . assert(_ == 3)

      test(m"A Timestamp period splits by a Timespan"):
        val period = Period(Timestamp(2024-Jan-1, Clockface(0, 0, 0)),
            Timestamp(2024-Jan-2, Clockface(0, 0, 0)))
        period.segments(6*Hour).size
      . assert(_ == 4)

    suite(m"Point ranges"):
      import calendars.gregorianCalendar

      test(m"by iterates a period's points at a step"):
        (Instant(0L) ~ Instant(3_600_000L)).by(15*Minute).map(_.long).to[List]
      . assert(_ == List(0L, 900_000L, 1_800_000L, 2_700_000L))

      test(m"by excludes the finish (half-open)"):
        (Instant(0L) ~ Instant(1000L)).by(Quantity[Seconds[1]](1.0)).map(_.long).to[List]
      . assert(_ == List(0L))

      test(m"by over a Date period yields each date"):
        Period(2024-Jan-1, 2024-Jan-5).by(1*Day).to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-2, 2024-Jan-3, 2024-Jan-4))

      test(m"by is lazy, so a vast range can be sampled cheaply"):
        Period(2024-Jan-1, 2030-Jan-1).by(1*Day).keep(3).to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-2, 2024-Jan-3))

    suite(m"Monotonic clock"):
      test(m"A Unix instant ticks in milliseconds"):
        (Instant(0L) + 1*Second).long
      . assert(_ == 1000L)

      test(m"A monotonic instant ticks in nanoseconds"):
        val t0 = monotonic()
        (t0 + 1*Second).long - t0.long
      . assert(_ == 1_000_000_000L)

      test(m"The difference of two monotonic readings is a Duration in seconds"):
        val t0 = monotonic()
        ((t0 + 90*Second) - t0).value
      . assert(_.coincides(90.0))

      test(m"Monotonic readings are ordered"):
        val t0 = monotonic()
        (t0 + 1*Second) > t0
      . assert(_ == true)

    suite(m"Recurrence"):
      import calendars.gregorianCalendar

      test(m"A bounded daily recurrence yields its occurrences"):
        Recurrence(2024-Jan-1, 1*Day, 3).occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-2, 2024-Jan-3))

      test(m"A monthly recurrence advances by calendar months"):
        import monthEnds.clampMonthEnd
        Recurrence(2024-Jan-15, 1*Month, 4).occurrences.to[List]
      . assert(_ == List(2024-Jan-15, 2024-Feb-15, 2024-Mar-15, 2024-Apr-15))

      test(m"An unbounded recurrence is bounded by until"):
        Recurrence(2024-Jan-1, 1*Week).until(2024-Jan-22).to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-8, 2024-Jan-15))

      test(m"within filters occurrences to a window"):
        Recurrence(2024-Jan-1, 1*Week).within(Period(2024-Jan-5, 2024-Jan-20)).to[List]
      . assert(_ == List(2024-Jan-8, 2024-Jan-15))

      test(m"A bounded recurrence renders in ISO 8601 repeating-interval form"):
        Recurrence(2024-Jan-1, 1*Day, 5).encode
      . assert(_ == t"R5/2024-01-01/P1D")

      test(m"An unbounded recurrence renders with a bare R"):
        Recurrence(2024-Jan-1, 1*Day).encode
      . assert(_ == t"R/2024-01-01/P1D")

      test(m"A recurrence round-trips from ISO 8601"):
        import monthEnds.clampMonthEnd
        t"R3/2024-01-01/P1M".as[Recurrence of Date by (Timespan of Month.type)].occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Feb-1, 2024-Mar-1))

      test(m"A rec literal builds a date recurrence at compile time"):
        import monthEnds.clampMonthEnd
        rec"R3/2024-01-01/P1M".occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Feb-1, 2024-Mar-1))

      test(m"A rec literal with a time builds a Timestamp recurrence"):
        import monthEnds.clampMonthEnd
        rec"R2/2024-01-01T09:00:00/P1D".occurrences.to[List].size
      . assert(_ == 2)

      test(m"A bounded rec literal round-trips its encoding"):
        rec"R5/2024-06-01/P1D".encode
      . assert(_ == t"R5/2024-06-01/P1D")

      test(m"An unbounded rec literal has no repetition count"):
        rec"R/2024-01-01/P1M".repetitions
      . assert(_ == Unset)

      test(m"A rec literal with an invalid date fails to compile"):
        demilitarize(rec"R5/2024-02-30/P1M")
      . assert(!_.nil)

    suite(m"Rrule expansion"):
      import calendars.gregorianCalendar

      test(m"Monthly on the 15th yields the 15th of each month"):
        Rrule(2024-Jan-15, Frequency.Monthly, count = 4).occurrences.to[List]
      . assert(_ == List(2024-Jan-15, 2024-Feb-15, 2024-Mar-15, 2024-Apr-15))

      test(m"Monthly from the 31st skips months without a 31st (no drift)"):
        Rrule(2024-Jan-31, Frequency.Monthly, count = 3).occurrences.to[List]
      . assert(_ == List(2024-Jan-31, 2024-Mar-31, 2024-May-31))

      test(m"The 3rd Monday of each month"):
        Rrule(2024-Jan-1, Frequency.Monthly, byDay = List(WeekdayOrdinal(Mon, 3)), count = 2)
        . occurrences.to[List]
      . assert(_ == List(2024-Jan-15, 2024-Feb-19))

      test(m"The last Friday of each month"):
        Rrule(2024-Jan-1, Frequency.Monthly, byDay = List(WeekdayOrdinal(Fri, -1)), count = 2)
        . occurrences.to[List]
      . assert(_ == List(2024-Jan-26, 2024-Feb-23))

      test(m"Thanksgiving: the 4th Thursday of November each year"):
        Rrule(2024-Jan-1, Frequency.Yearly, byMonth = List(Nov), byDay = List(WeekdayOrdinal(Thu, 4)),
            count = 2).occurrences.to[List]
      . assert(_ == List(2024-Nov-28, 2025-Nov-27))

      test(m"Weekly on Monday, Wednesday and Friday"):
        Rrule(2024-Jan-1, Frequency.Weekly, byDay = List(WeekdayOrdinal(Mon), WeekdayOrdinal(Wed),
            WeekdayOrdinal(Fri)), count = 4).occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-3, 2024-Jan-5, 2024-Jan-8))

      test(m"Every other week on the start's weekday"):
        Rrule(2024-Jan-1, Frequency.Weekly, interval = 2, count = 3).occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-15, 2024-Jan-29))

      test(m"Daily every third day"):
        Rrule(2024-Jan-1, Frequency.Daily, interval = 3, count = 3).occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-4, 2024-Jan-7))

      test(m"The last weekday of the month via BYSETPOS"):
        Rrule(2024-Jan-1, Frequency.Monthly, byDay = List(WeekdayOrdinal(Mon), WeekdayOrdinal(Tue),
            WeekdayOrdinal(Wed), WeekdayOrdinal(Thu), WeekdayOrdinal(Fri)), bySetPos = List(-1),
            count = 2).occurrences.to[List]
      . assert(_ == List(2024-Jan-31, 2024-Feb-29))

      test(m"UNTIL bounds the occurrences inclusively"):
        Rrule(2024-Jan-1, Frequency.Monthly, until = 2024-Mar-1).occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Feb-1, 2024-Mar-1))

      test(m"A yearly rule repeats the start's date"):
        Rrule(2024-Feb-29, Frequency.Yearly, count = 2).occurrences.to[List]
      . assert(_ == List(2024-Feb-29, 2028-Feb-29))

    suite(m"Rrule RFC 5545 text"):
      import calendars.gregorianCalendar

      test(m"An rrule renders as an RFC 5545 rule string"):
        Rrule(2024-Jan-1, Frequency.Monthly, interval = 2, count = 10,
            byDay = List(WeekdayOrdinal(Mon, 3))).encode
      . assert(_ == t"FREQ=MONTHLY;INTERVAL=2;COUNT=10;BYDAY=3MO")

      test(m"An rrule round-trips through its RFC 5545 string"):
        val rule = Rrule(2024-Jan-1, Frequency.Yearly, byMonth = List(Nov),
            byDay = List(WeekdayOrdinal(Thu, 4)))
        Rrule.parse(rule.encode, 2024-Jan-1).encode == rule.encode
      . assert(_ == true)

      test(m"A parsed rrule generates the right occurrences"):
        Rrule.parse(t"FREQ=MONTHLY;BYDAY=-1FR", 2024-Jan-1).occurrences.keep(2).to[List]
      . assert(_ == List(2024-Jan-26, 2024-Feb-23))

      test(m"An invalid rrule string raises Rrule.Error"):
        capture(Rrule.parse(t"FREQ=FORTNIGHTLY", 2024-Jan-1))
      . matches:
          case _: Rrule.Error =>

    suite(m"RecurrenceSet"):
      import calendars.gregorianCalendar

      test(m"A set unions a rule and rdates, minus exdates"):
        val weekly = Rrule(2024-Jan-1, Frequency.Weekly, count = 4)
        RecurrenceSet(include = List(weekly.occurrences), rdates = List(2024-Jan-10),
            exdates = List(2024-Jan-15)).occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-8, 2024-Jan-10, 2024-Jan-22))

      test(m"A set merges two rules into one ascending stream"):
        val a = Rrule(2024-Jan-1, Frequency.Weekly, count = 2)
        val b = Rrule(2024-Jan-3, Frequency.Weekly, count = 2)
        RecurrenceSet(include = List(a.occurrences, b.occurrences)).occurrences.to[List]
      . assert(_ == List(2024-Jan-1, 2024-Jan-3, 2024-Jan-8, 2024-Jan-10))

    suite(m"Rrule sub-day, time and zones"):
      import calendars.gregorianCalendar

      test(m"An hourly rule steps the clock"):
        Rrule(Timestamp(2024-Jan-1, Clockface(0, 0, 0)), Frequency.Hourly, interval = 6, count = 3)
        . occurrences.to[List]
      . assert(_ == List(Timestamp(2024-Jan-1, Clockface(0, 0, 0)),
            Timestamp(2024-Jan-1, Clockface(6, 0, 0)), Timestamp(2024-Jan-1, Clockface(12, 0, 0))))

      test(m"An hourly rule carries into the next day"):
        Rrule(Timestamp(2024-Jan-1, Clockface(22, 0, 0)), Frequency.Hourly, interval = 3, count = 2)
        . occurrences.to[List]
      . assert(_ == List(Timestamp(2024-Jan-1, Clockface(22, 0, 0)),
            Timestamp(2024-Jan-2, Clockface(1, 0, 0))))

      test(m"A daily rule with byHour expands to several times a day"):
        Rrule(Timestamp(2024-Jan-1, Clockface(0, 0, 0)), Frequency.Daily, byHour = List(9, 17),
            count = 3).occurrences.to[List]
      . assert(_ == List(Timestamp(2024-Jan-1, Clockface(9, 0, 0)),
            Timestamp(2024-Jan-1, Clockface(17, 0, 0)), Timestamp(2024-Jan-2, Clockface(9, 0, 0))))

      test(m"Yearly byYearDay selects the day of the year"):
        Rrule(2024-Jan-1, Frequency.Yearly, byYearDay = List(100), count = 1).occurrences.to[List]
      . assert(_ == List(2024-Apr-9))

      test(m"Yearly byYearDay counts back from the end"):
        Rrule(2024-Jan-1, Frequency.Yearly, byYearDay = List(-1), count = 1).occurrences.to[List]
      . assert(_ == List(2024-Dec-31))

      test(m"Yearly byWeekNo with byDay selects that weekday of the ISO week"):
        Rrule(2024-Jan-1, Frequency.Yearly, byWeekNo = List(20), byDay = List(WeekdayOrdinal(Mon)),
            count = 1).occurrences.to[List]
      . assert(_ == List(2024-May-13))

      test(m"Yearly byWeekNo defaults to the start's weekday"):
        Rrule(2024-Jan-1, Frequency.Yearly, byWeekNo = List(20), count = 1).occurrences.to[List]
      . assert(_ == List(2024-May-13))

      test(m"byWeekNo round-trips through RFC 5545"):
        val rule = Rrule(2024-Jan-1, Frequency.Yearly, byWeekNo = List(20, -1),
            byDay = List(WeekdayOrdinal(Mon)))
        Rrule.parse(rule.encode, 2024-Jan-1).encode == rule.encode
      . assert(_ == true)

      test(m"A Moment rule grounds its occurrences in the timezone"):
        Rrule(Moment(2024-Jan-1, Clockface(9, 0, 0), tz"Europe/London"), Frequency.Daily, count = 2)
        . occurrences.to[List].map(_.date)
      . assert(_ == List(2024-Jan-1, 2024-Jan-2))

      test(m"Sub-day and time fields round-trip through RFC 5545"):
        val rule = Rrule(2024-Jan-1, Frequency.Daily, byHour = List(9, 17), byMinute = List(30))
        Rrule.parse(rule.encode, 2024-Jan-1).encode == rule.encode
      . assert(_ == true)

    suite(m"Recurrence descriptions"):
      import monthFormats.englishMonths
      import weekdays.englishWeekdays
      given Locale[en] = Locale(en)

      test(m"An rrule reads as plain English"):
        Rrule(2024-Jan-1, Frequency.Monthly, byDay = List(WeekdayOrdinal(Mon, 3))).show
      . assert(_ == t"every month on the 3rd Monday")

      test(m"A yearly rule names the month and weekday"):
        Rrule(2024-Jan-1, Frequency.Yearly, byMonth = List(Nov),
            byDay = List(WeekdayOrdinal(Thu, 4))).show
      . assert(_ == t"every year on the 4th Thursday of November")

      test(m"A multi-weekday weekly rule with a count"):
        Rrule(2024-Jan-1, Frequency.Weekly, byDay = List(WeekdayOrdinal(Mon), WeekdayOrdinal(Wed),
            WeekdayOrdinal(Fri)), count = 10).show
      . assert(_ == t"every week on Monday, Wednesday and Friday, 10 times")

      test(m"The last day of the month"):
        Rrule(2024-Jan-1, Frequency.Monthly, byMonthDay = List(-1)).show
      . assert(_ == t"every month on the last day")

      test(m"An interval reads as 'every N units'"):
        Rrule(2024-Jan-1, Frequency.Daily, interval = 3).show
      . assert(_ == t"every 3 days")

      test(m"A Recurrence reads as plain English"):
        import dateFormats.iso8601DateFormat
        Recurrence(2024-Jan-1, 2*Week, 5).show
      . assert(_ == t"every 2 weeks, 5 times from 2024-01-01")

    suite(m"French descriptions"):
      given Locale[fr] = Locale(fr)
      import monthFormats.frenchMonths
      import weekdays.frenchWeekdays
      import timespanFormats.frenchRelativeTimespan

      test(m"The 3rd Monday of each month, in French"):
        Rrule(2024-Jan-1, Frequency.Monthly, byDay = List(WeekdayOrdinal(Mon, 3))).show
      . assert(_ == t"tous les mois le 3e lundi")

      test(m"Thanksgiving, in French"):
        Rrule(2024-Jan-1, Frequency.Yearly, byMonth = List(Nov),
            byDay = List(WeekdayOrdinal(Thu, 4))).show
      . assert(_ == t"tous les ans le 4e jeudi de novembre")

      test(m"A relative timespan, in French"):
        Timespan(minutes = 18).show
      . assert(_ == t"dans 18 minutes")

      test(m"A recurrence, in French"):
        import dateFormats.iso8601DateFormat
        Recurrence(2024-Jan-1, 2*Week, 5).show
      . assert(_ == t"toutes les 2 semaines, 5 fois à partir du 2024-01-01")

    suite(m"German descriptions"):
      given Locale[de] = Locale(de)
      import monthFormats.germanMonths
      import weekdays.germanWeekdays
      import timespanFormats.germanRelativeTimespan

      test(m"The 3rd Monday of each month, in German"):
        Rrule(2024-Jan-1, Frequency.Monthly, byDay = List(WeekdayOrdinal(Mon, 3))).show
      . assert(_ == t"jeden Monat am 3. Montag")

      test(m"Thanksgiving, in German"):
        Rrule(2024-Jan-1, Frequency.Yearly, byMonth = List(Nov),
            byDay = List(WeekdayOrdinal(Thu, 4))).show
      . assert(_ == t"jedes Jahr am 4. Donnerstag im November")

      test(m"A relative timespan, in German"):
        Timespan(minutes = 18).show
      . assert(_ == t"in 18 Minuten")

    suite(m"Spanish descriptions"):
      given Locale[es] = Locale(es)
      import monthFormats.spanishMonths
      import weekdays.spanishWeekdays
      import timespanFormats.spanishRelativeTimespan

      test(m"The 3rd Monday of each month, in Spanish"):
        Rrule(2024-Jan-1, Frequency.Monthly, byDay = List(WeekdayOrdinal(Mon, 3))).show
      . assert(_ == t"cada mes el tercer lunes")

      test(m"Thanksgiving, in Spanish"):
        Rrule(2024-Jan-1, Frequency.Yearly, byMonth = List(Nov),
            byDay = List(WeekdayOrdinal(Thu, 4))).show
      . assert(_ == t"cada año el cuarto jueves de noviembre")

      test(m"A future relative timespan, in Spanish"):
        Timespan(minutes = 18).show
      . assert(_ == t"en 18 minutos")

      test(m"A past relative timespan, in Spanish"):
        Timespan(minutes = -18).show
      . assert(_ == t"hace 18 minutos")

    suite(m"Locale gating"):
      import monthFormats.englishMonths
      import weekdays.englishWeekdays

      test(m"An English description needs a Locale[en] in scope"):
        demilitarize(Rrule(2024-Jan-1, Frequency.Daily).show)
      . assert(!_.nil)

      test(m"With a Locale[en] in scope, the description compiles"):
        given Locale[en] = Locale(en)
        demilitarize(Rrule(2024-Jan-1, Frequency.Daily).show)
      . assert(_.nil)

    suite(m"Moment subtraction"):
      import calendars.gregorianCalendar

      test(m"Subtracting two moments gives the physical duration between them"):
        val later = Moment(2024-Jan-1, Clockface(1, 0, 0), tz"UTC")
        val earlier = Moment(2024-Jan-1, Clockface(0, 0, 0), tz"UTC")
        (later - earlier).value
      . assert(_.coincides(3600.0))

    // A leap second was inserted at 2016-12-31T23:59:60 UTC, so 23:00 + 2h crosses it.
    suite(m"Leap-exact moment arithmetic"):
      import calendars.gregorianCalendar

      test(m"Lenient addition ignores a crossed leap second"):
        val start = Moment(2016-Dec-31, Clockface(23, 0, 0), tz"UTC")
        (start + 2*Hour).instant
      . assert(_ == Moment(2017-Jan-1, Clockface(1, 0, 0), tz"UTC").instant)

      test(m"Exact addition counts a crossed leap second"):
        import leapModes.exactLeapMode
        val start = Moment(2016-Dec-31, Clockface(23, 0, 0), tz"UTC")
        (start + 2*Hour).instant
      . assert(_ == Moment(2017-Jan-1, Clockface(0, 59, 59), tz"UTC").instant)

      test(m"Exact and lenient agree when no leap second is crossed"):
        import leapModes.exactLeapMode
        val start = Moment(2024-Jun-1, Clockface(12, 0, 0), tz"UTC")
        (start + 2*Hour).instant
      . assert(_ == Moment(2024-Jun-1, Clockface(14, 0, 0), tz"UTC").instant)

    suite(m"Moment and Timezone"):
      import calendars.gregorianCalendar

      test(m"Instant 0 in UTC has the correct date and time fields"):
        val moment = Instant(0L).in(tz"UTC")
        (moment.date, moment.time)
      . assert(_ == (1970-Jan-1, Clockface(0, 0, 0)))

      test(m"Moment.instant round-trips an instant in UTC"):
        val original = Instant(1_700_000_000_000L)
        original.in(tz"UTC").instant
      . assert(_ == Instant(1_700_000_000_000L))

      test(m"Moment.timestamp drops the timezone"):
        Instant(0L).in(tz"UTC").timestamp
      . assert(_ == Timestamp(1970-Jan-1, Clockface(0, 0, 0)))

      test(m"Same instant in London during winter is GMT (offset 0)"):
        val winter = t"2024-01-15T12:00:00Z".as[Instant over Unix](using instantDecodables.iso8601InstantDecodable)
        winter.in(tz"Europe/London").time.hour
      . assert(_ == 12)

      test(m"Same instant in London during summer is BST (offset +1)"):
        val summer = t"2024-07-15T12:00:00Z".as[Instant over Unix](using instantDecodables.iso8601InstantDecodable)
        summer.in(tz"Europe/London").time.hour
      . assert(_ == 13)

      test(m"New York winter offset (UTC-5)"):
        val winter = t"2024-01-15T12:00:00Z".as[Instant over Unix](using instantDecodables.iso8601InstantDecodable)
        winter.in(tz"America/New_York").time.hour
      . assert(_ == 7)

      test(m"New York summer offset (UTC-4)"):
        val summer = t"2024-07-15T12:00:00Z".as[Instant over Unix](using instantDecodables.iso8601InstantDecodable)
        summer.in(tz"America/New_York").time.hour
      . assert(_ == 8)

      test(m"An instant in a timezone keeps its milliseconds"):
        Instant.of[Unix](1_721_044_800_250L).in(tz"America/New_York").time
      . assert(_ == Clockface(8, 0, 0, 250_000_000))

      test(m"An instant with milliseconds round-trips through a timezone"):
        Instant.of[Unix](1_721_044_800_250L).in(tz"Europe/London").instant.long
      . assert(_ == 1_721_044_800_250L)

      test(m"The system timezone is the platform's"):
        Timezone.system().name
      . assert(_ == java.time.ZoneId.systemDefault.nn.getId.nn.tt)

      test(m"The system timezone has the offset the platform has now"):
        val now = java.time.Instant.now().nn
        val theirs = java.time.ZoneId.systemDefault.nn.getRules.nn.getOffset(now).nn.getTotalSeconds
        Timezone.system().zone.at(now.getEpochSecond).offset == theirs
      . assert(_ == true)

      test(m"The system timezone is one an instant can be read in"):
        Instant.of[Unix](1_721_044_800_250L).in(Timezone.system()).instant.long
      . assert(_ == 1_721_044_800_250L)

      test(m"Timestamp.instant round-trips through London"):
        given Timezone = tz"Europe/London"
        val ts = Timestamp(2024-Jan-15, Clockface(12, 0, 0))
        ts.instant.in(tz"Europe/London").time.hour
      . assert(_ == 12)

      test(m"Timestamp.instant agrees with Moment.instant in a DST gap"):
        val london = tz"Europe/London"
        given Timezone = london
        val viaTimestamp = Timestamp(2024-Mar-31, Clockface(1, 30, 0)).instant
        val viaMoment = Moment(2024-Mar-31, Clockface(1, 30, 0), london).instant
        viaTimestamp == viaMoment
      . assert(_ == true)

      test(m"Timestamp.instant honours a non-default GapPolicy"):
        import instantDecodables.iso8601InstantDecodable
        import gapPolicies.pushBackwardGapPolicy
        given Timezone = tz"Europe/London"
        val grounded = Timestamp(2024-Mar-31, Clockface(1, 30, 0)).instant
        grounded == t"2024-03-31T00:30:00Z".as[Instant over Unix]
      . assert(_ == true)

      // On 2024-10-27 London clocks go back at 02:00 BST, so 01:30 local occurs twice: first at
      // 00:30 UTC (BST), then again at 01:30 UTC (GMT).
      test(m"DST fall-back: earlier overlap occurrence round-trips through London"):
        import instantDecodables.iso8601InstantDecodable
        val earlier = t"2024-10-27T00:30:00Z".as[Instant over Unix]
        earlier.in(tz"Europe/London").instant == earlier
      . assert(_ == true)

      test(m"DST fall-back: later overlap occurrence round-trips through London"):
        import instantDecodables.iso8601InstantDecodable
        val later = t"2024-10-27T01:30:00Z".as[Instant over Unix]
        later.in(tz"Europe/London").instant == later
      . assert(_ == true)

      test(m"DST fall-back: later overlap occurrence is flagged Second"):
        import instantDecodables.iso8601InstantDecodable
        t"2024-10-27T01:30:00Z".as[Instant over Unix].in(tz"Europe/London").occurrence
      . assert(_ == Occurrence.Second)

      test(m"DST fall-back: earlier overlap occurrence is flagged First"):
        import instantDecodables.iso8601InstantDecodable
        t"2024-10-27T00:30:00Z".as[Instant over Unix].in(tz"Europe/London").occurrence
      . assert(_ == Occurrence.First)

      test(m"The two overlap occurrences ground one hour apart"):
        val london = tz"Europe/London"
        val clock = Clockface(1, 30, 0)
        val earlier = Moment(2024-Oct-27, clock, london).instant
        val later = Moment(2024-Oct-27, clock, london, Occurrence.Second).instant
        later.long - earlier.long
      . assert(_ == 3600000L)

      // On 2024-03-31 London clocks jump 01:00 GMT → 02:00 BST, so 01:30 local never happens.
      test(m"Spring-forward gap pushes forward by default"):
        import instantDecodables.iso8601InstantDecodable
        val grounded = Moment(2024-Mar-31, Clockface(1, 30, 0), tz"Europe/London").instant
        grounded == t"2024-03-31T01:30:00Z".as[Instant over Unix]
      . assert(_ == true)

      test(m"Spring-forward gap can push backward"):
        import instantDecodables.iso8601InstantDecodable
        import gapPolicies.pushBackwardGapPolicy
        val grounded = Moment(2024-Mar-31, Clockface(1, 30, 0), tz"Europe/London").instant
        grounded == t"2024-03-31T00:30:00Z".as[Instant over Unix]
      . assert(_ == true)

      test(m"Spring-forward gap can be rejected"):
        import gapPolicies.rejectGapPolicy
        capture[Moment.Error](Moment(2024-Mar-31, Clockface(1, 30, 0), tz"Europe/London").instant)
      . assert(_ == Moment.Error(_.Gap))

      test(m"Timezone(t\"NotARealZone\") raises Timezone.Error"):
        capture(Timezone(t"NotARealZone"))
      . matches:
          case _: Timezone.Error =>

      test(m"tz\"NotARealZone\" is a compile error"):
        demilitarize(tz"NotARealZone")
      . assert(!_.nil)

    suite(m"ts interpolator"):
      import calendars.gregorianCalendar

      test(m"A bare year produces a Year"):
        val year: Year = ts"2024"
        year
      . assert(_ == Year(2024))

      test(m"A year and month produces a Monthstamp"):
        val monthstamp: Monthstamp = ts"2012-11"
        monthstamp
      . assert(_ == Monthstamp(Year(2012), Nov))

      test(m"A calendar date produces a Date"):
        val date: Date = ts"2020-12-31"
        date
      . assert(_ == 2020-Dec-31)

      test(m"A zoneless date-time produces a Timestamp"):
        val timestamp: Timestamp = ts"2023-05-28T14:30:59"
        timestamp
      . assert(_ == Timestamp(2023-May-28, Clockface(14, 30, 59)))

      test(m"A date-time without seconds produces a Timestamp"):
        val timestamp: Timestamp = ts"2023-05-28T14:30"
        timestamp
      . assert(_ == Timestamp(2023-May-28, Clockface(14, 30, 0)))

      test(m"A zoned date-time with Z produces a Moment"):
        val moment: Moment = ts"1994-11-06T08:49:37Z"
        moment.instant
      . assert(_ == Instant(784111777000L))

      test(m"A zoned date-time with an offset produces a Moment"):
        val moment: Moment = ts"2023-05-28T14:30:59+02:00"
        moment.instant
      . assert(_ == Instant(1685277059000L))

      test(m"An RFC 1123 timestamp produces a Moment"):
        val moment: Moment = ts"Sun, 06 Nov 1994 08:49:37 GMT"
        moment.instant
      . assert(_ == Instant(784111777000L))

      test(m"A zoned leap second produces a Moment flagged Inserted"):
        val moment: Moment = ts"2016-12-31T23:59:60Z"
        moment.leap
      . assert(_ == Leap.Inserted)

      test(m"A zoned leap second grounds to the following second"):
        val moment: Moment = ts"2016-12-31T23:59:60Z"
        moment.instant
      . assert(_ == Instant(1483228800000L))

      test(m"A zoned leap second renders as :60"):
        val moment: Moment = ts"2016-12-31T23:59:60Z"
        moment.show
      . assert(_ == t"2016-12-31T23:59:60Z")

      test(m"A zoneless leap second is a compile error"):
        demilitarize(ts"2016-12-31T23:59:60")
      . assert(!_.nil)

      test(m"A leap second not at :59 is a compile error"):
        demilitarize(ts"2016-12-31T23:30:60Z")
      . assert(!_.nil)

      test(m"A year literal does not typecheck as a Monthstamp"):
        demilitarize:
          val monthstamp: Monthstamp = ts"2024"
      . assert(!_.nil)

      test(m"An unparseable timestamp is a compile error"):
        demilitarize(ts"not-a-timestamp")
      . assert(!_.nil)

      test(m"An empty timestamp is a compile error"):
        demilitarize(ts"")
      . assert(!_.nil)

      test(m"A month above 12 is a compile error"):
        demilitarize(ts"2024-13-15")
      . assert(!_.nil)

      test(m"A nonexistent day is a compile error"):
        demilitarize(ts"2024-06-31")
      . assert(!_.nil)

      test(m"An hour above 23 is a compile error"):
        demilitarize(ts"2024-06-17T25:00:00")
      . assert(!_.nil)

      test(m"An invalid weekday name is a compile error"):
        demilitarize(ts"Xyz, 17 Jun 2024 14:30:45 GMT")
      . assert(!_.nil)

      test(m"A substitution is a compile error"):
        demilitarize(ts"${2024}")
      . assert(!_.nil)

    suite(m"Atomic time (TAI) conversion"):
      import calendars.gregorianCalendar
      import instantDecodables.iso8601InstantDecodable

      test(m"Instant 0 (UNIX epoch) has 10-second TAI offset"):
        LeapSeconds.tai(0L) - 0L
      . assert(_ == 10_000L)

      test(m"Just before Jan 1 1973 (after June 1972 leap) has +11 offset"):
        val justBefore = 94694399999L
        LeapSeconds.tai(justBefore) - justBefore
      . assert(_ == 11_000L)

      test(m"Just after Jan 1 1973 (after Dec 1972 leap) has +12 offset"):
        val justAfter = 94694400001L
        LeapSeconds.tai(justAfter) - justAfter
      . assert(_ == 12_000L)

      test(m"Instant in 2017 has +37 offset"):
        val later = t"2017-06-15T00:00:00Z".as[Instant over Unix](using instantDecodables.iso8601InstantDecodable)
        LeapSeconds.tai(later.long) - later.long
      . assert(_ == 37_000L)

      test(m"Instant.over[Tai] counts leap seconds"):
        val later = t"2017-06-15T00:00:00Z".as[Instant over Unix]
        later.over[Tai].long - later.long
      . assert(_ == 37_000L)

      test(m"An instant round-trips through TAI and back to POSIX"):
        val instant = t"2017-06-15T00:00:00Z".as[Instant over Unix]
        instant.over[Tai].over[Unix] == instant
      . assert(_ == true)

      test(m"unsmearTai inverts smearTai across a leap window"):
        val nearLeap = 1483228800000L
        LeapSeconds.unsmearTai(LeapSeconds.smearTai(nearLeap)) == nearLeap
      . assert(_ == true)

      test(m"An inserted leap second grounds to the following second"):
        val leapMoment = Moment(2016-Dec-31, Clockface(23, 59, 59), tz"UTC", leap = Leap.Inserted)
        leapMoment.instant == t"2017-01-01T00:00:00Z".as[Instant over Unix]
      . assert(_ == true)

      test(m"An inserted leap second's TAI is one second before the following second"):
        val leapMoment = Moment(2016-Dec-31, Clockface(23, 59, 59), tz"UTC", leap = Leap.Inserted)
        val nextSecond = Moment(2017-Jan-1, Clockface(0, 0, 0), tz"UTC")
        nextSecond.tai.long - leapMoment.tai.long
      . assert(_ == 1000L)

    suite(m"Ordering and ISO-8601 durations"):
      import calendars.gregorianCalendar

      test(m"Timestamps sort chronologically"):
        val a = Timestamp(2020-Jan-1, Clockface(0, 0, 0))
        val b = Timestamp(2020-Jan-1, Clockface(12, 0, 0))
        val c = Timestamp(2021-Jan-1, Clockface(0, 0, 0))
        proscenium.Sequence(c, a, b).sort == proscenium.Sequence(a, b, c)
      . assert(_ == true)

      test(m"A Timestamp compares with < to a later Timestamp"):
        Timestamp(2020-Jan-1, Clockface(0, 0, 0)) < Timestamp(2020-Jan-1, Clockface(0, 0, 1))
      . assert(_ == true)

      test(m"Moments sort by their grounded instant"):
        val tz = tz"Europe/London"
        val earlier = Moment(2024-Oct-27, Clockface(1, 30, 0), tz, Occurrence.First)
        val later = Moment(2024-Oct-27, Clockface(1, 30, 0), tz, Occurrence.Second)
        proscenium.Sequence(later, earlier).sort == proscenium.Sequence(earlier, later)
      . assert(_ == true)

      test(m"A Timespan encodes as an ISO-8601 duration"):
        Timespan(years = 1, months = 2, days = 3, hours = 4, minutes = 5, seconds = Quantity(6.0))
        . encode
      . assert(_ == t"P1Y2M3DT4H5M6S")

      test(m"A zero Timespan encodes as PT0S"):
        Timespan().encode
      . assert(_ == t"PT0S")

      test(m"Fractional seconds encode with a decimal point"):
        Timespan(seconds = Quantity(1.5)).encode
      . assert(_ == t"PT1.5S")

      test(m"An ISO-8601 duration parses to a Timespan"):
        t"P1Y2M3DT4H5M6S".as[Timespan]
      . assert(_ == Timespan(years = 1, months = 2, days = 3, hours = 4, minutes = 5,
            seconds = Quantity(6.0)))

      test(m"A week-and-time duration round-trips through text"):
        val span = Timespan(weeks = 2, hours = 12, minutes = 30)
        span.encode.as[Timespan] == span
      . assert(_ == true)

      test(m"A bare P is not a valid duration"):
        capture(t"P".as[Timespan])
      . assert(_ == Timespan.Error(t"P"))

      test(m"A dur literal parses a duration at compile time"):
        dur"P1Y2M3DT4H5M6S"
      . assert(_ == Timespan(years = 1, months = 2, days = 3, hours = 4, minutes = 5,
            seconds = Quantity(6.0)))

      test(m"A dur literal accepts PT0S"):
        dur"PT0S"
      . assert(_ == Timespan())

      test(m"A malformed dur literal is a compile error"):
        demilitarize(dur"P1X")
      . assert(!_.nil)

      test(m"A dur literal with a substitution is a compile error"):
        demilitarize(dur"${1}")
      . assert(!_.nil)

    suite(m"Relative timespan formatting"):
      import timespanFormats.englishRelativeTimespan
      given Locale[en] = Locale(en)

      test(m"A future single component reads as \"in …\""):
        Timespan(minutes = 18).show
      . assert(_ == t"in 18 minutes")

      test(m"A future two-component span joins with \"and\""):
        Timespan(hours = 1, seconds = Quantity(6.0)).show
      . assert(_ == t"in 1 hour and 6 seconds")

      test(m"A past single component reads as \"… ago\""):
        Timespan(minutes = -8).show
      . assert(_ == t"8 minutes ago")

      test(m"A past two-component span reads as \"… ago\""):
        Timespan(hours = -12, minutes = -38).show
      . assert(_ == t"12 hours and 38 minutes ago")

      test(m"A singular component is not pluralised"):
        Timespan(hours = 1).show
      . assert(_ == t"in 1 hour")

      test(m"Three components use commas and a final \"and\""):
        Timespan(hours = 2, minutes = 5, seconds = Quantity(3.0)).show
      . assert(_ == t"in 2 hours, 5 minutes and 3 seconds")

      test(m"A zero timespan reads as \"just now\""):
        Timespan().show
      . assert(_ == t"just now")

    suite(m"Horology sexagesimal"):
      val horology = Horology.sexagesimal

      test(m"addPrimary adds hours"):
        horology.addPrimary(Clockface(0, 0, 0), Base24(5))
      . assert(_ == Clockface(5, 0, 0))

      test(m"addSecondary adds minutes within an hour"):
        horology.addSecondary(Clockface(0, 30, 0), Base60(15))
      . assert(_ == Clockface(0, 45, 0))

      test(m"addSecondary carries minutes into hours"):
        horology.addSecondary(Clockface(0, 30, 0), Base60(45))
      . assert(_ == Clockface(1, 15, 0))

      test(m"addSecondary day-overflow wraps via Base24 modulo"):
        horology.addSecondary(Clockface(23, 30, 0), Base60(45))
      . assert(_ == Clockface(0, 15, 0))

      test(m"addTertiary adds seconds within a minute"):
        horology.addTertiary(Clockface(0, 0, 30), Base60(20))
      . assert(_ == Clockface(0, 0, 50))

      test(m"addTertiary carries seconds into minutes"):
        horology.addTertiary(Clockface(0, 0, 45), Base60(30))
      . assert(_ == Clockface(0, 1, 15))

      test(m"addTertiary cascading carry into hours"):
        horology.addTertiary(Clockface(0, 59, 59), Base60(2))
      . assert(_ == Clockface(1, 0, 1))

    suite(m"Julian calendar"):
      test(m"Year 1900 is a leap year in the Julian calendar"):
        calendars.julianCalendar.leapYear(Year(1900))
      . assert(_ == true)

      test(m"Year 2000 is a leap year in the Julian calendar"):
        calendars.julianCalendar.leapYear(Year(2000))
      . assert(_ == true)

      test(m"Year 1901 is not a leap year"):
        calendars.julianCalendar.leapYear(Year(1901))
      . assert(_ == false)

      test(m"Year 1900 has 366 days under the Julian calendar"):
        calendars.julianCalendar.daysInYear(Year(1900))
      . assert(_ == 366)

    suite(m"Timestamp"):
      import calendars.gregorianCalendar

      test(m"Timestamp Showable produces 'time, date'"):
        import dateFormats.iso8601DateFormat
        import timeFormats.iso8601TimeFormat
        Timestamp(2024-Jan-15, Clockface(14, 30, 59)).show
      . assert(_ == t"14:30:59, 2024-01-15")

      test(m"Timestamp.year accessor"):
        Timestamp(2024-Mar-15, Clockface(0, 0, 0)).year
      . assert(_ == Year(2024))

      test(m"Timestamp.month accessor"):
        Timestamp(2024-Mar-15, Clockface(0, 0, 0)).month
      . assert(_ == Mar)

      test(m"Timestamp.day accessor"):
        Timestamp(2024-Mar-15, Clockface(0, 0, 0)).day()
      . assert(_ == 15)

      test(m"Timestamp.hour/minute/second accessors"):
        val ts = Timestamp(2024-Mar-15, Clockface(14, 30, 59))
        (ts.hour, ts.minute, ts.second)
      . assert(_ == (14, 30, 59))

      test(m"Timestamp.monthstamp"):
        val ms = Timestamp(2024-Mar-15, Clockface(0, 0, 0)).monthstamp
        (ms.year(), ms.month)
      . assert(_ == (2024, Mar))

      test(m"Timestamp.decode 'YYYY-MM-DDTHH:MM:SS'"):
        t"2024-01-15T14:30:59".as[Timestamp]
      . assert(_ == Timestamp(2024-Jan-15, Clockface(14, 30, 59)))

      test(m"Timestamp.decode 'YYYY-MM-DD HH:MM:SS'"):
        t"2024-01-15 14:30:59".as[Timestamp]
      . assert(_ == Timestamp(2024-Jan-15, Clockface(14, 30, 59)))

      test(m"Timestamp.decode rejects malformed input"):
        capture(t"not-a-timestamp".as[Timestamp])
      . matches:
          case _: Timestamp.Error =>

      test(m"Timestamp.decode rejects invalid month"):
        capture(t"2024-13-15T14:30:59".as[Timestamp])
      . matches:
          case _: Timestamp.Error =>

      test(m"Timestamp difference decomposes into days/hours/minutes/seconds"):
        val a = Timestamp(2024-Jan-10, Clockface(8, 0, 0))
        val b = Timestamp(2024-Jan-12, Clockface(11, 30, 15))
        val span = b - a
        (span.days, span.hours, span.minutes, span.seconds.value)
      . assert(_ == (2, 3, 30, 15.0))

      test(m"Timestamp difference of equal timestamps is zero"):
        val a = Timestamp(2024-Jan-10, Clockface(8, 0, 0))
        val span = a - a
        (span.days, span.hours, span.minutes, span.seconds.value)
      . assert(_ == (0, 0, 0, 0.0))

      test(m"Timestamp difference is sign-consistent when negative"):
        val a = Timestamp(2024-Jan-10, Clockface(8, 0, 0))
        val b = Timestamp(2024-Jan-12, Clockface(11, 30, 15))
        val span = a - b
        (span.days, span.hours, span.minutes, span.seconds.value)
      . assert(_ == (-2, -3, -30, -15.0))

      test(m"a Date is a Timestamp (usable where a Timestamp is expected)"):
        def jdnOf(timestamp: Timestamp): Int = timestamp.jdn
        val date: Date = 2024-Jan-15
        jdnOf(date) == date.jdn
      . assert(_ == true)

    suite(m"Time Zone Database"):
      def resource(path: String): Text =
        val stream = runtimeClass(Tests).getResourceAsStream(path).nn
        try scala.io.Source.fromInputStream(stream)(using scala.io.Codec.UTF8).mkString.tt
        finally stream.close()

      val database: Tzdb.Database = Tzdb.Database.bundled

      // The window `etc/update-tzdb.py` reads the reference's transitions in: 1800 to 2100.
      val low: Long = -5364662400L
      val high: Long = 4102444800L

      // A zone's transitions as the reference writes them: what held before the first, and
      // then each instant at which something changed, with what holds from then on.
      def canonical(zone: Tzdb.Zone): List[Text] =
        val (initial, transitions) = zone.transitions(low, high)

        def line(state: Tzdb.State): Text =
          t"${state.offset.show} ${if state.daylight then t"1" else t"0"} ${state.abbreviation}"

        def recur(todo: List[Tzdb.Transition], last: Tzdb.State, done: List[Text]): List[Text] =
          todo match
            case next :: rest =>
              if next.state == last then recur(rest, last, done)
              else recur(rest, next.state, t"${next.instant.show} ${line(next.state)}" :: done)

            case _ =>
              done.reverse

        t"- ${line(initial)}" :: recur(transitions, initial, Nil)

      def digest(lines: List[Text]): Text =
        val hash = java.security.MessageDigest.getInstance("SHA-256").nn
        lines.each: line =>
          hash.update((line.s+"\n").getBytes("UTF-8").nn)

        val bytes = hash.digest().nn
        val hex = new java.lang.StringBuilder()

        def recur(index: Int): Unit = if index < bytes.length then
          hex.append(java.lang.String.format("%02x", java.lang.Byte.valueOf(bytes(index))))
          recur(index + 1)

        recur(0)
        scala.Universal.toString(hex).tt

      // Each zone of `tzdb.transitions`, with how many transitions the reference has for it,
      // and their digest.
      val reference: List[(Text, Int, Text)] =
        resource("/aviation/tzdb.transitions").cut(t"\n").filter: line =>
          !line.starts(t"#") && line.length > 0
        . map: line =>
            line.cut(t"\t").absolve match
              case name :: count :: hash :: _ => (name, count.as[Int], hash)

      test(m"The release which is bundled is the one the reference was made from"):
        database.version
      . assert(_ == t"2026f")

      test(m"Every zone of the release is read"):
        reference.filter { (name, _, _) => database.zones.at(name).absent }.map(_(0))
      . assert(_ == Nil)

      test(m"No zone is read which the release does not have"):
        database.zones.size == reference.size
      . assert(_ == true)

      test(m"Every zone has the transitions the database's own compiler gives it"):
        reference.filter: (name, count, hash) =>
          database.zones.at(name).lay(true): zone =>
            val lines = canonical(zone)
            lines.size - 1 != count || digest(lines) != hash

        . map(_(0))
      . assert(_ == Nil)

      // The zones `tzdb.samples` has in full, so that a zone which goes wrong is seen line by
      // line, and not only as a digest which does not match.
      val samples: List[(Text, List[Text])] =
        // What is before the first zone is the file's heading.
        resource("/aviation/tzdb.samples").cut(t"\nZone ").absolve match
          case _ :: blocks => blocks.map: block =>
            block.cut(t"\n").filter(_.length > 0).absolve match
              case name :: lines => (name, lines)

      test(m"The zones kept in full are those the reference names"):
        samples.map(_(0)).has(t"Europe/London") && samples.size == 12
      . assert(_ == true)

      test(m"Each zone kept in full has every line the reference has"):
        samples.bind: (name, wanted) =>
          val lines = database.zones.at(name).lay(Nil)(canonical(_))

          def recur(ours: List[Text], theirs: List[Text], index: Int): List[Text] =
            (ours, theirs) match
              case (a :: as, b :: bs) =>
                if a == b then recur(as, bs, index + 1)
                else List(t"$name at ${index.show}: ours [$a] theirs [$b]")

              case (a :: _, Nil) => List(t"$name at ${index.show}: ours [$a] theirs []")
              case (Nil, b :: _) => List(t"$name at ${index.show}: ours [] theirs [$b]")
              case _             => Nil

          recur(lines, wanted, 0)
      . assert(_ == Nil)

      test(m"Every zone is inspected as lines which read back as that zone"):
        reference.filter: (name, count, hash) =>
          val read = database.zones.at(name).let: zone =>
            safely(Tzdb.Database.zone(name, zone.inspect))

          read.lay(true)(digest.compose(canonical)(_) != hash)

        . map(_(0))
      . assert(_ == Nil)

      test(m"A name which is a link stands for the zone it links to"):
        (database.canonical(t"Europe/Belfast"), database.canonical(t"Asia/Calcutta"))
      . assert(_ == (t"Europe/London", t"Asia/Kolkata"))

      test(m"A zone found by a link has the link's name"):
        database.zone(t"Europe/Belfast").let(_.name)
      . assert(_ == t"Europe/Belfast")

      test(m"A name the database does not have is no zone"):
        database.zone(t"Illyria/Orsino").absent
      . assert(_ == true)

      // A zone of the release; one which is not there has no eras, and fails what asks of it.
      def zone(name: Text): Tzdb.Zone = database.zone(name).or(Tzdb.Zone(name, Nil))

      val london: Tzdb.Zone = zone(t"Europe/London")
      val lordHowe: Tzdb.Zone = zone(t"Australia/Lord_Howe")

      test(m"What holds at an instant has its offset, saving and name"):
        // Noon UT on 15 July 2024, and on 15 January 2024
        (london.at(1721044800L), london.at(1705320000L))
      . assert(_ == (Tzdb.State(3600, true, t"BST"), Tzdb.State(0, false, t"GMT")))

      test(m"Before a zone's first rule it keeps local mean time"):
        london.at(-5000000000L)
      . assert(_ == Tzdb.State(-75, false, t"LMT"))

      test(m"A zone is answered beyond the year its table is first made for"):
        // Noon UT on 15 July 2300, and on 15 January 2300
        (london.at(10430942400L).offset, london.at(10415217600L).offset)
      . assert(_ == (3600, 0))

      // The clocks of London went from 01:00 to 02:00 on 31 March 2024, and from 02:00 back to
      // 01:00 on 27 October. Times on the clock are counted as though the clock showed UT.
      test(m"A time on the clock which happened once has one offset"):
        london.resolve(1711848600L - 86400L)
      . assert(_ == Tzdb.Resolution.Unique(0))

      test(m"A time on the clock which was skipped is a gap"):
        london.resolve(1711848600L)
      . assert(_ == Tzdb.Resolution.Gap(0, 3600))

      test(m"The first second after a gap is not in it"):
        (london.resolve(1711850399L), london.resolve(1711850400L))
      . assert(_ == (Tzdb.Resolution.Gap(0, 3600), Tzdb.Resolution.Unique(3600)))

      test(m"A time on the clock which happened twice is an overlap"):
        london.resolve(1729992600L)
      . assert(_ == Tzdb.Resolution.Overlap(3600, 0))

      test(m"The first second after an overlap is not in it"):
        (london.resolve(1729994399L), london.resolve(1729994400L))
      . assert(_ == (Tzdb.Resolution.Overlap(3600, 0), Tzdb.Resolution.Unique(0)))

      // Lord Howe Island puts its clocks back by half an hour: at 02:00 on 7 April 2024, to
      // 01:30.
      test(m"An overlap may be of half an hour"):
        (lordHowe.resolve(1712453400L - 1L), lordHowe.resolve(1712453400L), lordHowe.resolve(1712455200L))
      . assert:
          _ == ( Tzdb.Resolution.Unique(39600),
                 Tzdb.Resolution.Overlap(39600, 37800),
                 Tzdb.Resolution.Unique(37800) )

      // A zone written out, with no file: Illyria keeps time an hour ahead of UT, and from 1601
      // puts its clocks forward an hour at 02:00 on the last Sunday of March, and back at 03:00
      // on the first Sunday on or after 25 October.
      val illyria: Tzdb.Zone =
        import Tzdb.*

        val rules: List[Rule] =
          List
            ( Rule(1601, Forever, Mar, Day.Last(Weekday.Sun), 7200, Reckoning.Wall, 3600, true, t"S"),
              Rule(1601, Forever, Oct, Day.After(Weekday.Sun, 25), 10800, Reckoning.Wall, 0, false, t"") )

        Zone
          ( t"Illyria/Orsino",
            List
              ( Era(4520, t"LMT", until = Until(1601)),
                Era(3600, t"I%sT", rules) ) )

      test(m"A zone written in code answers as one from the database does"):
        // Noon UT on 15 July 2024, on 15 January 2024, and in 1600
        (illyria.at(1721044800L), illyria.at(1705320000L), illyria.at(-11670000000L))
      . assert:
          _ == ( Tzdb.State(7200, true, t"IST"),
                 Tzdb.State(3600, false, t"IT"),
                 Tzdb.State(4520, false, t"LMT") )

      test(m"A zone written in code has the transitions its rules give"):
        // The whole of 2024: the clocks change at 01:00 UT on 31 March and on 27 October
        illyria.transitions(1704067200L, 1735689600L)(1).map(_.instant)
      . assert(_ == List(1711846800L, 1729990800L))

      test(m"A zone written in code can be a time zone"):
        import calendars.gregorianCalendar
        Instant.of[Unix](1721044800000L).in(Timezone(illyria)).time
      . assert(_ == Clockface(14, 0, 0))

      test(m"A zone found by a link is inspected under the link's name"):
        val read = database.zone(t"Europe/Belfast").let: zone =>
          safely(Tzdb.Database.zone(t"Europe/Belfast", zone.inspect))

        read.let { zone => (zone.name, canonical(zone)) }
      . assert(_ == (t"Europe/Belfast", canonical(london)))

      test(m"A zone written in code is inspected as the database would write it"):
        illyria.inspect
      . assert:
          _ == t"""Rule A 1601 max - Mar lastSun 2:00 1:00 S
Rule A 1601 max - Oct Sun>=25 3:00 0:00 -
Zone Illyria/Orsino 1:15:20 - LMT 1601 Jan 1 0:00
     1:00 A I%sT"""

      test(m"A time zone is inspected as its zone is"):
        (Timezone(illyria).inspect == illyria.inspect, tz"+05:30".inspect)
      . assert(_ == (true, t"Zone +05:30 5:30 - +05:30"))

      test(m"Eras which follow the same rules are inspected with one set of them"):
        tz"Europe/London".inspect.cut(t"\n").filter(_.starts(t"     ")).map(_.cut(t" ").filter(_.length > 0))
      . assert:
          _ == List
                ( List(t"0:00", t"A", t"%s", t"1968", t"Oct", t"27", t"0:00"),
                  List(t"1:00", t"-", t"BST", t"1971", t"Oct", t"31", t"2:00u"),
                  List(t"0:00", t"A", t"%s", t"1996", t"Jan", t"1", t"0:00"),
                  List(t"0:00", t"B", t"GMT/BST") )

      // The JDK has its own copy of the database, and its own code to read it with. Wherever
      // the two releases say the same, what `Tzdb` works out and what `java.time` does must be
      // the same offset: at each transition from 1970 to 2025, and a second before it. The JDK
      // this was written with has release 2025b, and four zones have had their past changed
      // since: Baja California's 1970s (2025c), Moldova's changes since 2022 (2026a), and the
      // spring of 1992 in Colombia and of 1979 in Iran (2026d). An older JDK is not compared.
      test(m"java.time has the same offsets, but where the database has since changed"):
        val ids = java.time.ZoneId.getAvailableZoneIds.nn
        val release = java.time.zone.ZoneRulesProvider.getVersions("UTC").nn.lastKey.nn

        val revised: List[Text] =
          List(t"America/Bogota", t"America/Tijuana", t"Asia/Tehran", t"Europe/Chisinau")

        if release.compareTo("2025b") < 0 then Nil else reference.bind: (name, _, _) =>
          if !ids.contains(name.s) || revised.has(name) then Nil else
            val rules = java.time.ZoneId.of(name.s).nn.getRules.nn
            val ours: Tzdb.Zone = zone(name)

            def theirs(instant: Long): Int =
              rules.getOffset(java.time.Instant.ofEpochSecond(instant)).nn.getTotalSeconds

            def recur(todo: List[Long]): List[Text] = todo match
              case instant :: rest =>
                val offset: Int = ours.at(instant).offset
                if offset == theirs(instant) then recur(rest)
                else List(t"$name ${instant.show} ${offset.show} ${theirs(instant).show}")

              case _ =>
                Nil

            recur:
              ours.transitions(0L, 1767225600L)(1).bind: change =>
                List(change.instant - 1L, change.instant)
      . assert(_ == Nil)

      // The same, the other way about: a time on the clock, every 37 hours and 13 seconds of
      // the years 2000 to 2025, is a gap, an overlap or neither as `java.time` has it.
      test(m"java.time resolves times on the clock alike"):
        val release = java.time.zone.ZoneRulesProvider.getVersions("UTC").nn.lastKey.nn

        val names: List[Text] =
          List
            ( t"Europe/London", t"America/New_York", t"Australia/Lord_Howe", t"Asia/Kathmandu",
              t"Africa/Casablanca", t"Pacific/Apia", t"America/St_Johns", t"Antarctica/Troll",
              t"Europe/Dublin", t"America/Santiago", t"Pacific/Chatham", t"Asia/Gaza" )

        if release.compareTo("2025b") < 0 then Nil else names.filter: name =>
          val rules = java.time.ZoneId.of(name.s).nn.getRules.nn
          val ours: Tzdb.Zone = zone(name)

          def theirs(local: Long): Tzdb.Resolution =
            val time = java.time.LocalDateTime.ofEpochSecond(local, 0, java.time.ZoneOffset.UTC).nn

            rules.getTransition(time) match
              case null => Tzdb.Resolution.Unique(rules.getOffset(time).nn.getTotalSeconds)

              case transition =>
                val before: Int = transition.getOffsetBefore.nn.getTotalSeconds
                val after: Int = transition.getOffsetAfter.nn.getTotalSeconds

                if transition.isGap then Tzdb.Resolution.Gap(before, after)
                else Tzdb.Resolution.Overlap(before, after)

          def recur(local: Long): Boolean =
            if local >= 1767225600L then false
            else if ours.resolve(local) != theirs(local) then true
            else recur(local + 133213L)

          recur(946684800L)
      . assert(_ == Nil)

      test(m"The database made part of a program has every zone as the reference has it"):
        val embedded: Tzdb.Database = Tzdb.Database.embedded

        val wrong = reference.filter: (name, count, hash) =>
          embedded.zones.at(name).lay(true)(digest.compose(canonical)(_) != hash)

        (embedded.version, embedded.links.size == database.links.size, wrong.map(_(0)))
      . assert(_ == (t"2026f", true, Nil))

      test(m"A zone is found by name, and by a name which links to it"):
        (Timezone(t"Europe/London").zone.at(1721044800L), Timezone(t"GB").zone.at(1721044800L))
      . assert(_ == (Tzdb.State(3600, true, t"BST"), Tzdb.State(3600, true, t"BST")))

      test(m"Two zones of one name are the same zone"):
        Timezone(t"Europe/London") == tz"Europe/London"
      . assert(_ == true)

      // A literal expands to the code which constructs its zone: nothing is read as it runs.
      test(m"A zone written as a literal is the zone the database has"):
        List
          ( tz"Australia/Lord_Howe", tz"Europe/London", tz"Africa/Casablanca", tz"Asia/Gaza",
            tz"America/St_Johns", tz"Europe/Dublin", tz"Asia/Tehran", tz"Antarctica/Troll" )

        . filter { timezone => canonical(timezone.zone) != canonical(zone(timezone.name)) }
        . map(_.name)
      . assert(_ == Nil)

      test(m"A link written as a literal is the zone it links to"):
        (tz"GB".name, tz"GB".zone.at(1721044800L))
      . assert(_ == (t"GB", Tzdb.State(3600, true, t"BST")))

      test(m"An offset is a zone which never changes"):
        List(t"Z", t"+01:00", t"-0330", t"+5", t"UTC+2", t"GMT-08:00", t"+05:30:15").map: name =>
          Timezone(name).zone.at(0L).offset
      . assert(_ == List(0, 3600, -12600, 18000, 7200, -28800, 19815))

      test(m"An offset which cannot be is no zone"):
        List(t"+19:00", t"+01:60", t"+1:00", t"+", t"UTC+", t"+010", t"01:00").map: name =>
          safely(Timezone(name)).absent
      . assert(_ == List(true, true, true, true, true, true, true))

      test(m"A moment shows the offset of its zone at the time"):
        import calendars.gregorianCalendar

        List(tz"Europe/London", tz"Asia/Kolkata", tz"America/St_Johns", tz"UTC", tz"-08:00").map: zone =>
          Instant.of[Unix](1721044800000L).in(zone).show
      . assert:
          _ == List
                ( t"2024-07-15T13:00:00+01:00",
                  t"2024-07-15T17:30:00+05:30",
                  t"2024-07-15T09:30:00-02:30",
                  t"2024-07-15T12:00:00Z",
                  t"2024-07-15T04:00:00-08:00" )

      test(m"A moment before standard time shows the seconds of local mean time"):
        import calendars.gregorianCalendar
        Moment(1800-Jan-1, Clockface(12, 0, 0), tz"Europe/London").show
      . assert(_ == t"1800-01-01T12:00:00-00:01:15")

    suite(m"Compile-time error positioning"):
      test(m"a bad start segment underlines just that segment"):
        demilitarize:
          rec"R5/2024-99-01/P1D"
        . map(_.focus)
      . assert(_ == List("2024-99-01"))

      test(m"a bad period segment underlines just that segment"):
        demilitarize:
          rec"R5/2024-01-01/P1Q"
        . map(_.focus)
      . assert(_ == List("P1Q"))

      test(m"a bad repetition count underlines just that segment"):
        demilitarize:
          rec"Rx/2024-01-01/P1D"
        . map(_.focus)
      . assert(_ == List("Rx"))

    suite(m"Accrual under validation"):
      case class TimeIssues(count: Int = 0)(using Diagnostics)
      extends Error(m"$count time issues"):
        def + : TimeIssues = TimeIssues(count + 1)

      // Inline, with a directly-constructed `Validate`; see rep/DECISIONS.md.
      inline def collectTime(inline block: Unit raises Moment.Error tracks Text): TimeIssues =
        Validate[TimeIssues, [r] =>> r raises Moment.Error, Text]
          (TimeIssues(), { case _: Moment.Error => accrual.+ })
        . protect(block)

      test(m"An RFC 1123 timestamp with several bad fields accrues each error"):
        // Both day digits and one year digit are wrong: three independent format errors,
        // and no phantom `Invalid`-date error from a synthesised fallback date.
        collectTime { Rfc1123.parse(t"Wed, XY Jul 20A2 17:45:00 GMT"); () }.count
      . assert(_ == 3)

      test(m"A truncated ISO 8601 date accrues one error, not a masqueraded today()"):
        collectTime { Iso8601.parse(t"2011-"); () }.count
      . assert(_ == 1)

    suite(m"Native-rendering coverage"):
      test(m"aviation's types inspect natively"):
        Inspectable.fallbacks
         ( (ts"2024": Year).inspect,
           (2024-Jan-15).inspect,
           ts"2024-01-15T09:30:00".inspect,
           dur"P1Y2M3DT4H5M6S".inspect,
           Instant.of[Unix](1720000000000L).inspect,
           (Day(8): Day).inspect,
           WorkingDays(5).inspect,
           (2024-Jan-15).anniversary.inspect,
           rec"R3/2024-01-01/P1M".inspect,
           Rrule(2024-Jan-15, Frequency.Monthly, count = 4).inspect )

      . assert(_ == Nil)

      test(m"a date inspects as an ISO 8601 timestamp"):
        (2024-Jan-15).inspect
      . assert(_ == t"2024-01-15T00:00:00")

      test(m"a timestamp keeps its time of day"):
        ts"2024-01-15T09:30:00".inspect
      . assert(_ == t"2024-01-15T09:30:00")

      // Ascribed: `Year.apply` is `inline`, so an unascribed `ts"2024"` types as the underlying
      // `Int` and would reach `Int`'s instance rather than `Year`'s.
      test(m"a year is not rendered as a bare number"):
        (ts"2024": Year).inspect
      . assert(_ == t"2024ʸ")

      test(m"a day of the month is not rendered as a bare number"):
        (Day(8): Day).inspect
      . assert(_ == t"8ᵈ")

      test(m"a count of working days has its own suffix"):
        WorkingDays(5).inspect
      . assert(_ == t"5ʷᵈ")

      test(m"an instant shows its raw ticks"):
        Instant.of[Unix](1720000000000L).inspect
      . assert(_ == t"⧗1720000000000")

      test(m"an anniversary inspects as an ISO yearless date"):
        (2024-Jan-15).anniversary.inspect
      . assert(_ == t"--01-15")

      test(m"a timespan inspects as an ISO 8601 duration"):
        dur"P1Y2M3DT4H5M6S".inspect
      . assert(_ == t"P1Y2M3DT4H5M6S")

      test(m"a recurrence inspects as an ISO repeating interval"):
        rec"R3/2024-01-01/P1M".inspect
      . assert(_ == t"R3/2024-01-01T00:00:00/P1M")

      test(m"a recurrence rule carries its start"):
        Rrule(2024-Jan-15, Frequency.Monthly, count = 4).inspect
      . assert(_ == t"Rrule(2024-01-15T00:00:00 ╱ FREQ=MONTHLY;COUNT=4)")
