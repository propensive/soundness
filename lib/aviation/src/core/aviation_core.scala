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

import anticipation.*
import contextual.*
import contingency.*
import cosmopolite.Locale, cosmopolite.languages.{de, en, es, fr}
import distillate.*
import gossamer.*
import hieroglyph.*
import prepositional.*
import quantitative.{Measure, Quantity, Radix, Seconds}
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

export protointernal.{Instant, Duration}
export aviation.internal.{Year, Day, Anniversary, WorkingDays}
export aviation.timestampInternal.{Timestamp, Date, Monthstamp}
export Month.{Jan, Feb, Mar, Apr, May, Jun, Jul, Aug, Sep, Oct, Nov, Dec}

// A `MonthRadix` is the "month" radix of some calendar (Gregorian `Month`, `IslamicMonth`,
// `CopticMonth`, …). Each is `Irregular` and distinctly-typed, so a span counted in one calendar's
// months can only be added to a date in that calendar — cross-calendar mixing is a compile error.
trait MonthRadix extends Radix.Irregular

// A regular radix has a fixed length, so it is a duration which quantity arithmetic can take as
// an operand: `Metre/Minute` is a speed, and `Second/Minute` a number. On the right of an
// operator it stands for its length in seconds, under whatever the left operand does with a
// `Quantity[Seconds[1]]`; on the left it does the same for a quantity on the right. (`Hour/Minute`
// is the first, resolved through the second.) The instances are members of each radix object, so
// they are in the implicit scope of its singleton type, and a `Timespan` has their counterparts.
trait RegularRadix(seconds: Double) extends Radix.Regular:
  private def length: Quantity[Seconds[1]] = Quantity(seconds)

  given divisor: [dividend] => (divisible: dividend is Divisible by Quantity[Seconds[1]])
  =>  dividend is Divisible by this.type to divisible.Result =
    Divisible: (left, _) => divisible.divide(left, length)

  given multiplier
  :   [ multiplicand ]
  =>  ( multiplicable: multiplicand is Multiplicable by Quantity[Seconds[1]] )
  =>  multiplicand is Multiplicable by this.type to multiplicable.Result =
    Multiplicable: (left, _) => multiplicable.multiply(left, length)

  given dividend
  :   [ units <: Measure, divisor <: Quantity[units] ]
  =>  ( divisible: Quantity[Seconds[1]] is Divisible by divisor )
  =>  this.type is Divisible by divisor to divisible.Result =
    Divisible: (_, right) => divisible.divide(length, right)

  given multiplicand
  :   [ units <: Measure, multiplier <: Quantity[units] ]
  =>  ( multiplicable: Quantity[Seconds[1]] is Multiplicable by multiplier )
  =>  this.type is Multiplicable by multiplier to multiplicable.Result =
    Multiplicable: (_, right) => multiplicable.multiply(length, right)

// Radices not already represented by an existing companion. `Week`/`Hour`/`Minute` are `Regular`
// (constant ratio to the radix below); `Year` is `Irregular`; months are `MonthRadix`.
object Week extends RegularRadix(604800.0):
  given multiplicable: Int is Multiplicable by Week.type to (Timespan of Week.type) =
    Multiplicable: (n, _) => Timespan(Week, n)

object Hour extends RegularRadix(3600.0):
  given multiplicable: Int is Multiplicable by Hour.type to (Timespan of Hour.type) =
    Multiplicable: (n, _) => Timespan(Hour, n)

object Minute extends RegularRadix(60.0):
  given multiplicable: Int is Multiplicable by Minute.type to (Timespan of Minute.type) =
    Multiplicable: (n, _) => Timespan(Minute, n)

// Phantom precision markers for `Timestamp in <unit>` (the `Form` type member). `Day`, `Year` and
// `Month` already exist as types and double as markers; the sub-day units exist only as radix
// objects, so these traits give them a type to name. They are erased — purely type-level tags.
trait Hour
trait Minute
trait Second

// Phantom chronometry markers for `Instant over <chronometry>` (the `Transport` type member): which
// timeline an instant's `Long` counts on. `Tai` is atomic time; `Unix` is leap-free Unix time;
// `Monotonic` is a `System.nanoTime` reading (nanosecond resolution, arbitrary origin). `Tai` and
// `Unix` have a `Chronometry` (so they ground/convert); `Monotonic` does not — with no fixed
// relation to wall-clock time it only measures elapsed time. Purely type-level tags.
trait Tai
trait Unix
trait Monotonic

package instantDecodables:
  given iso8601InstantDecodable: Tactic[Moment.Error] => (Instant over Unix) is Decodable in Text =
    Iso8601.parse(_)

  given rfc1123InstantDecodable: Tactic[Moment.Error] => (Instant over Unix) is Decodable in Text =
    Rfc1123.parse(_)

package dateFormats:
  private given calendar: RomanCalendar = calendars.gregorianCalendar

  given europeanDateFormat: Date is Showable =
    import dateEndianness.littleEndian, dateNumerics.fixedWidthDateNumerics
    import dateSeparators.dotDateSeparator
    import yearFormats.fullYears
    Timestamp.dateShowable.text(_)

  given americanDateFormat: Date is Showable =
    import dateEndianness.middleEndian, dateNumerics.fixedWidthDateNumerics
    import dateSeparators.slashDateSeparator
    import yearFormats.fullYears
    Timestamp.dateShowable.text(_)

  given unitedKingdomDateFormat: Date is Showable =
    import dateEndianness.littleEndian, dateNumerics.fixedWidthDateNumerics
    import dateSeparators.slashDateSeparator
    import yearFormats.fullYears
    Timestamp.dateShowable.text(_)

  given southEastAsiaDateFormat: Date is Showable =
    import dateEndianness.littleEndian, dateNumerics.fixedWidthDateNumerics
    import dateSeparators.hyphenDateSeparator
    import yearFormats.fullYears
    Timestamp.dateShowable.text(_)

  given iso8601DateFormat: Date is Showable =
    import dateEndianness.bigEndian, dateNumerics.fixedWidthDateNumerics
    import dateSeparators.hyphenDateSeparator
    import yearFormats.fullYears
    Timestamp.dateShowable.text(_)

package dateEndianness:
  given bigEndian: Date.Endianness = Date.Endianness.BigEndian
  given littleEndian: Date.Endianness = Date.Endianness.LittleEndian
  given middleEndian: Date.Endianness = Date.Endianness.MiddleEndian

package dateNumerics:
  given fixedWidthDateNumerics: Date.Numerics = Date.Numerics.FixedWidth
  given variableWidthDateNumerics: Date.Numerics = Date.Numerics.VariableWidth

package dateSeparators:
  given slashDateSeparator: Date.Separation = () => t"/"
  given hyphenDateSeparator: Date.Separation = () => t"-"
  given dotDateSeparator: Date.Separation = () => t"."
  given spaceDateSeparator: Date.Separation = () => t" "

package yearFormats:
  given twoDigitsYears: Years = Years.TwoDigitYear
  given fullYears: Years = Years.FullYear

package weekdays:
  given englishWeekdays: Weekdays =
    case Weekday.Mon => t"Monday"
    case Weekday.Tue => t"Tuesday"
    case Weekday.Wed => t"Wednesday"
    case Weekday.Thu => t"Thursday"
    case Weekday.Fri => t"Friday"
    case Weekday.Sat => t"Saturday"
    case Weekday.Sun => t"Sunday"

  given englishShortWeekdays: Weekdays =
    case Weekday.Mon => t"Mon"
    case Weekday.Tue => t"Tue"
    case Weekday.Wed => t"Wed"
    case Weekday.Thu => t"Thu"
    case Weekday.Fri => t"Fri"
    case Weekday.Sat => t"Sat"
    case Weekday.Sun => t"Sun"

  given oneLetterAmbiguousWeekdays: Weekdays =
    case Weekday.Mon => t"M"
    case Weekday.Tue => t"T"
    case Weekday.Wed => t"W"
    case Weekday.Thu => t"T"
    case Weekday.Fri => t"F"
    case Weekday.Sat => t"S"
    case Weekday.Sun => t"S"

  given shortestUnambiguousWeekdays: Weekdays =
    case Weekday.Mon => t"M"
    case Weekday.Tue => t"Tu"
    case Weekday.Wed => t"W"
    case Weekday.Thu => t"Th"
    case Weekday.Fri => t"F"
    case Weekday.Sat => t"Sa"
    case Weekday.Sun => t"Su"

  given twoLetterWeekdays: Weekdays =
    case Weekday.Mon => t"Mo"
    case Weekday.Tue => t"Tu"
    case Weekday.Wed => t"We"
    case Weekday.Thu => t"Th"
    case Weekday.Fri => t"Fr"
    case Weekday.Sat => t"Sa"
    case Weekday.Sun => t"Su"

  given frenchWeekdays: Weekdays =
    case Weekday.Mon => t"lundi"
    case Weekday.Tue => t"mardi"
    case Weekday.Wed => t"mercredi"
    case Weekday.Thu => t"jeudi"
    case Weekday.Fri => t"vendredi"
    case Weekday.Sat => t"samedi"
    case Weekday.Sun => t"dimanche"

  given germanWeekdays: Weekdays =
    case Weekday.Mon => t"Montag"
    case Weekday.Tue => t"Dienstag"
    case Weekday.Wed => t"Mittwoch"
    case Weekday.Thu => t"Donnerstag"
    case Weekday.Fri => t"Freitag"
    case Weekday.Sat => t"Samstag"
    case Weekday.Sun => t"Sonntag"

  given spanishWeekdays: Weekdays =
    case Weekday.Mon => t"lunes"
    case Weekday.Tue => t"martes"
    case Weekday.Wed => t"miércoles"
    case Weekday.Thu => t"jueves"
    case Weekday.Fri => t"viernes"
    case Weekday.Sat => t"sábado"
    case Weekday.Sun => t"domingo"

package monthFormats:
  given englishMonths: Months =
    case Jan => t"January"
    case Feb => t"February"
    case Mar => t"March"
    case Apr => t"April"
    case May => t"May"
    case Jun => t"June"
    case Jul => t"July"
    case Aug => t"August"
    case Sep => t"September"
    case Oct => t"October"
    case Nov => t"November"
    case Dec => t"December"

  given englishShortMonths: Months =
    case Jan => t"Jan"
    case Feb => t"Feb"
    case Mar => t"Mar"
    case Apr => t"Apr"
    case May => t"May"
    case Jun => t"Jun"
    case Jul => t"Jul"
    case Aug => t"Aug"
    case Sep => t"Sep"
    case Oct => t"Oct"
    case Nov => t"Nov"
    case Dec => t"Dec"

  given frenchMonths: Months =
    case Jan => t"janvier"
    case Feb => t"février"
    case Mar => t"mars"
    case Apr => t"avril"
    case May => t"mai"
    case Jun => t"juin"
    case Jul => t"juillet"
    case Aug => t"août"
    case Sep => t"septembre"
    case Oct => t"octobre"
    case Nov => t"novembre"
    case Dec => t"décembre"

  given germanMonths: Months =
    case Jan => t"Januar"
    case Feb => t"Februar"
    case Mar => t"März"
    case Apr => t"April"
    case May => t"Mai"
    case Jun => t"Juni"
    case Jul => t"Juli"
    case Aug => t"August"
    case Sep => t"September"
    case Oct => t"Oktober"
    case Nov => t"November"
    case Dec => t"Dezember"

  given spanishMonths: Months =
    case Jan => t"enero"
    case Feb => t"febrero"
    case Mar => t"marzo"
    case Apr => t"abril"
    case May => t"mayo"
    case Jun => t"junio"
    case Jul => t"julio"
    case Aug => t"agosto"
    case Sep => t"septiembre"
    case Oct => t"octubre"
    case Nov => t"noviembre"
    case Dec => t"diciembre"

  given oneLetterAmbiguousMonths: Months =
    case Jan => t"J"
    case Feb => t"F"
    case Mar => t"M"
    case Apr => t"A"
    case May => t"M"
    case Jun => t"J"
    case Jul => t"J"
    case Aug => t"A"
    case Sep => t"S"
    case Oct => t"O"
    case Nov => t"N"
    case Dec => t"D"

  given numericMonths: Months = _.numerical.show

  given twoDigitMonths: Months = month =>
    import textMetrics.uniformMetric
    month.numerical.show.pad(2, Rtl, '0')

package timeFormats:
  given militaryTimeFormat: Clockface is Showable =
    import hourFormats.twentyFourHourClock, timeNumerics.fixedWidthTimeNumerics
    import timeSeparators.noneTimeSeparator
    import timeSpecificities.minutesSpecificity
    Clockface.showable.text(_)

  given civilianTimeFormat: Clockface is Showable =
    import hourFormats.twelveHourClock, timeMeridiems.upperMeridiem
    import timeNumerics.fixedWidthTimeNumerics
    import timeSeparators.colonTimeSeparator
    import timeSpecificities.minutesSpecificity

    Clockface.showable.text(_)

  given associatedPressTimeFormat: Clockface is Showable =
    import hourFormats.twelveHourClock, timeMeridiems.lowerPunctuatedMeridiem
    import timeNumerics.variableWidthTimeNumerics, timeSeparators.colonTimeSeparator
    import timeSpecificities.minutesSpecificity
    Clockface.showable.text(_)

  given frenchTimeFormat: Clockface is Showable =
    import hourFormats.twentyFourHourClock, timeNumerics.fixedWidthTimeNumerics
    import timeSeparators.frenchTimeSeparator, timeSpecificities.minutesSpecificity
    Clockface.showable.text(_)

  given iso8601TimeFormat: Clockface is Showable =
    import hourFormats.twentyFourHourSecondsClock, timeNumerics.fixedWidthTimeNumerics
    import timeSeparators.colonTimeSeparator, timeSpecificities.secondsSpecificity
    Clockface.showable.text(_)

  given iso8601MillisecondsTimeFormat: Clockface is Showable =
    import hourFormats.twentyFourHourSecondsClock, timeNumerics.fixedWidthTimeNumerics
    import timeSeparators.colonTimeSeparator, timeSpecificities.millisecondsSpecificity
    Clockface.showable.text(_)

  given ledgerTimeFormat: Clockface is Showable =
    import hourFormats.twentyFourHourClock, timeNumerics.fixedWidthTimeNumerics
    import timeSeparators.dotTimeSeparator
    import timeSpecificities.minutesSpecificity
    Clockface.showable.text(_)

  given railwayTimeFormat: Clockface is Showable =
    import hourFormats.twentyFourHourClock, timeNumerics.fixedWidthTimeNumerics
    import timeSeparators.colonTimeSeparator
    import timeSpecificities.minutesSpecificity
    Clockface.showable.text(_)

package timeMeridiems:
  given upperMeridiem: Meridiem is Showable =
    case Meridiem.Am => t"AM"
    case Meridiem.Pm => t"PM"

  given lowerMeridiem: Meridiem is Showable =
    case Meridiem.Am => t"am"
    case Meridiem.Pm => t"pm"

  given upperPunctuatedMeridiem: Meridiem is Showable =
    case Meridiem.Am => t"A.M."
    case Meridiem.Pm => t"P.M."

  given lowerPunctuatedMeridiem: Meridiem is Showable =
    case Meridiem.Am => t"a.m."
    case Meridiem.Pm => t"p.m."

package hourFormats:
  given twelveHourClock: (Meridiem is Showable) => Clockface.Format:
    def postfix(meridiem: Meridiem): Text = t" ${meridiem}"
    def halfDay: Boolean = true
    def seconds: Boolean = false

  given twelveHourSecondsClock: (Meridiem is Showable) => Clockface.Format:
    def postfix(meridiem: Meridiem): Text = t" ${meridiem}"
    def halfDay: Boolean = true
    def seconds: Boolean = false

  given twentyFourHourClock: Clockface.Format:
    def postfix(meridiem: Meridiem): Text = t""
    def halfDay: Boolean = false
    def seconds: Boolean = false

  given twentyFourHourSecondsClock: Clockface.Format:
    def postfix(meridiem: Meridiem): Text = t""
    def halfDay: Boolean = false
    def seconds: Boolean = true

package timeSpecificities:
  given minutesSpecificity: Clockface.Specificity = Clockface.Specificity.Minutes
  given secondsSpecificity: Clockface.Specificity = Clockface.Specificity.Seconds
  given millisecondsSpecificity: Clockface.Specificity = Clockface.Specificity.Milliseconds

package timeNumerics:
  given fixedWidthTimeNumerics: Clockface.Numerics = Clockface.Numerics.FixedWidth
  given variableWidthTimeNumerics: Clockface.Numerics = Clockface.Numerics.VariableWidth

package timeSeparators:
  given dotTimeSeparator: Clockface.Separation = () => t"."
  given colonTimeSeparator: Clockface.Separation = () => t":"
  given noneTimeSeparator: Clockface.Separation = () => t""
  given frenchTimeSeparator: Clockface.Separation = () => t"h"

// A duration as it is written on a command line — `30m`, `1.5h`, `250ms`, `90` — a decimal count
// followed by a unit (`ms`, `s`, `m`, `h` or `d`), or seconds when there is no unit. A negative
// or malformed text raises `Duration.Error`; zero is a zero duration.
package durationDecodables:
  given compactDurationDecodable: Tactic[Duration.Error] => Duration is Decodable in Text = text =>
    val trimmed: Text = text.trim

    val units: List[(Text, Double)] =
      List(t"ms" -> 0.001, t"s" -> 1.0, t"m" -> 60.0, t"h" -> 3600.0, t"d" -> 86400.0)

    val unit: Optional[(Text, Double)] = units.seek: unit => trimmed.ends(unit(0))
    val factor: Double = unit.lay(1.0)(_(1))

    val number: Text =
      unit.lay(trimmed): unit => trimmed.keep(trimmed.length - unit(0).length).trim

    if !number.s.matches("[0-9]+(\\.[0-9]+)?") then abort(Duration.Error(text))
    else Quantity[Seconds[1]](java.lang.Double.parseDouble(number.s)*factor)

// The compact rendering of a duration: the coarsest unit present first and every unit after it
// down to seconds (`5s`, `2m 5s`, `1h 0m 5s`, `2d 1h 0m 5s`), so that a column of them lines
// up, and milliseconds alone below a second (`420ms`). In place of quantitative's `1.5 s`.
package durationFormats:
  given compactDurationFormat: Duration is Showable = duration =>
    val millis: Long = (duration.value.abs*1000.0).round
    val sign: Text = if duration.value < 0.0 then t"-" else t""

    if millis < 1000L then t"$sign${millis}ms" else
      val seconds: Long = millis/1000L
      val days: Long = seconds/86400L
      val hours: Long = seconds%86400L/3600L
      val minutes: Long = seconds%3600L/60L
      val rest: Long = seconds%60L

      val body: Text =
        if days > 0 then t"${days}d ${hours}h ${minutes}m ${rest}s"
        else if hours > 0 then t"${hours}h ${minutes}m ${rest}s"
        else if minutes > 0 then t"${minutes}m ${rest}s"
        else t"${rest}s"

      t"$sign$body"

// A human-readable, relative rendering of a `Timespan`, in place of the default ISO-8601 duration:
// "in 18 minutes", "8 minutes ago", "just now", and their French/German/Spanish equivalents. Only
// the non-zero components are shown (coarsest first); the sign chooses the future/past form. Import
// the variant for the language(s) you want (e.g. `timespanFormats.frenchRelativeTimespan`); the
// in-scope `Locale` selects which applies.
package timespanFormats:
  given englishRelativeTimespan: Locale[en] => Timespan is Showable =
    Vernacular.english.relativeTimespan(_)

  given frenchRelativeTimespan: Locale[fr] => Timespan is Showable =
    Vernacular.french.relativeTimespan(_)

  given germanRelativeTimespan: Locale[de] => Timespan is Showable =
    Vernacular.german.relativeTimespan(_)

  given spanishRelativeTimespan: Locale[es] => Timespan is Showable =
    Vernacular.spanish.relativeTimespan(_)

package calendars:
  given julianCalendar: RomanCalendar(t"Julian"):
    def leapYear(year: Annual): Boolean = year()%4 == 0
    def leapYearsSinceEpoch(year: Year): Int = year()/4

  given gregorianCalendar: RomanCalendar("Gregorian"):
    def leapYear(year: Annual): Boolean = year()%4 == 0 && year()%100 != 0 || year()%400 == 0
    def leapYearsSinceEpoch(year: Year): Int = year()/4 - year()/100 + year()/400 + 1

  given copticCalendar: CopticCalendar = CopticCalendar()
  given ethiopianCalendar: EthiopianCalendar = EthiopianCalendar()
  given islamicCalendar: IslamicCalendar = IslamicCalendar()
  given persianCalendar: PersianCalendar = PersianCalendar()
  given indianCalendar: IndianCalendar = IndianCalendar()
  given hebrewCalendar: HebrewCalendar = HebrewCalendar()
  given frenchRepublicanCalendar: FrenchRepublicanCalendar = FrenchRepublicanCalendar()

  given buddhistCalendar: OffsetCalendar = OffsetCalendar(gregorianCalendar, 543, t"Buddhist")
  given minguoCalendar: OffsetCalendar = OffsetCalendar(gregorianCalendar, -1911, t"Minguo")

  // Year + day-of-year (no months); construct with `OrdinalCalendar(year, dayOfYear)`.
  given ordinalCalendar: OrdinalCalendar.type = OrdinalCalendar

  // The Julian-to-Gregorian cutovers of the two best-known reforms, as two-segment `Regime`s. The
  // first day of each segment is given as a Julian day number; the gap between (the dates in
  // neither calendar) is rejected. Provided for explicit import, like the calendars above.
  given papalCutover: Regime =
    Regime
      ( t"Papal",
        Regime.Segment(Date.julianDay(Int.MinValue), julianCalendar),
        Regime.Segment(Date.julianDay(2299161), gregorianCalendar) )

  given britishCutover: Regime =
    Regime
      ( t"British",
        Regime.Segment(Date.julianDay(Int.MinValue), julianCalendar),
        Regime.Segment(Date.julianDay(2361222), gregorianCalendar) )

package nonexistentLeapDays:
  // 1 March and 28 February exist in every Gregorian year, so each is built totally.
  given roundUpLeapDay: Anniversary.NonexistentLeapDay = year =>
    calendars.gregorianCalendar.computeJdn(year, Mar, Day(1))

  given roundDownLeapDay: Anniversary.NonexistentLeapDay = year =>
    calendars.gregorianCalendar.computeJdn(year, Feb, Day(28))

  // Raised through the tactic the given captures, not thrown: the `unsafely` that stood here
  // shadowed it, so a missing 29 February escaped the caller as an exception.
  given raiseErrorsLeapDay: Tactic[Moment.Error] => Anniversary.NonexistentLeapDay = year =>
    import calendars.gregorianCalendar
    abort(Moment.Error(_.Invalid(year(), 2, 29, gregorianCalendar)))

// The default interpretation of an `Instant`'s `Long` (used by `Instant(…)`, decoding, etc.).
// Import one of these to choose the timeline bare instants count on; convert with `.over[…]`.
package chronometries:
  given unixChronometry: (Chronometry.Ambient { type Transport = Unix }) =
    new Chronometry.Ambient:
      type Transport = Unix
      def chronometry: Unix is Chronometry = Chronometry.unix

  given taiChronometry: (Chronometry.Ambient { type Transport = Tai }) =
    new Chronometry.Ambient:
      type Transport = Tai
      def chronometry: Tai is Chronometry = Chronometry.tai

// Overrides for the spring-forward DST gap, used to ground a `Moment` whose wall-clock time doesn't
// exist. The ambient default is `GapPolicy.pushForward` (matching `java.time`); import one of these
// to push the other way or to reject the gap.
package gapPolicies:
  given pushBackwardGapPolicy: GapPolicy = (_, backward) => backward

  // `inline`, and with no context of its own, so that it is the policy found wherever it is
  // imported, and asks for its tactic where it is used. Were the tactic its context, then with
  // none in scope it would not be found, and `GapPolicy.pushForward` would be, silently.
  inline given rejectGapPolicy: GapPolicy =
    val tactic = scala.compiletime.summonInline[Tactic[Moment.Error]]
    (_, _) => abort(Moment.Error(_.Gap))(using tactic)

// Switch sub-day `Moment` arithmetic to count leap seconds (the default `LeapMode.Lenient` works on
// the leap-free POSIX line). Import `leapModes.exactLeapMode` so adding a duration that crosses an
// inserted leap second advances by that many real SI seconds.
package leapModes:
  given exactLeapMode: LeapMode = LeapMode.Exact

// Month-end overflow policies for adding months/years to a date (e.g. Jan 31 + 1 month). No default
// is provided, so such arithmetic requires one of these to be imported.
package monthEnds:
  given clampMonthEnd: Disambiguation = new Disambiguation:
    def resolve(using calendar: Calendar)(year: Year, month: calendar.Mensual, day: Int): Date =
      // Clamped to the month's end, so the day is real.
      calendar.computeJdn(year, month, Day(day.min(calendar.daysInMonth(month, year))))

  given overflowMonthEnd: Disambiguation = new Disambiguation:
    def resolve(using calendar: Calendar)(year: Year, month: calendar.Mensual, day: Int): Date =
      val max = calendar.daysInMonth(month, year)
      calendar.computeJdn(year, month, Day(max)).addDays(day - max)

  given raiseMonthEnd: Tactic[Moment.Error] => Disambiguation = new Disambiguation:
    def resolve(using calendar: Calendar)(year: Year, month: calendar.Mensual, day: Int): Date =
      abort(Moment.Error(_.Invalid(year(), calendar.monthOrdinal(year, month) + 1, day, calendar)))

def now()(using clock: Clock): Instant over Unix = clock()

// A reading of the monotonic system clock, for measuring elapsed time. It has an arbitrary origin,
// so it can only be compared/subtracted with other `Monotonic` readings, never grounded to a
// calendar instant. The reading is taken through a `MonotonicClock` (the JVM default reads
// `System.nanoTime`), so a non-JVM backend can supply it instead.
def monotonic()(using clock: MonotonicClock): Instant over Monotonic = clock()

def today()(using clock: Clock, calendar: RomanCalendar, timezone: Timezone): Date =
  (now() in timezone).date

given base60Extractable: [text <: Text] => (Text is Extractable to Int)
=>  text is Extractable to Base60 =

  case As[Int](value: Base60) => value
  case _                      => Unset

given base24Extractable: [text <: Text] => (Text is Extractable to Int)
=>  text is Extractable to Base24 =

  case As[Int](value: Base24) => value
  case _                      => Unset

// Which occurrence of a wall-clock time a `Moment` denotes during a fall-back DST overlap, where
// the same local time happens twice (clocks go back). `First` is the earlier instant (under the
// offset before the transition); `Second` is the later one (after it). For unambiguous times it is
// always `First`, and grounding ignores it.
enum Occurrence derives Discernible:
  case First, Second

// Whether a `Moment` is the leap second inserted at the end of some UTC days (`23:59:60`). A
// `Clockface` second is a `Base60` (0–59), so an inserted leap second is stored as `:59` with this
// flag set; only a `Moment` grounds or renders it as the 61st second. `None` is every other moment.
enum Leap derives Discernible:
  case None, Inserted

extension (inline double: Double)
  inline def am: Clockface = ${aviation.internal.validTime('double, false)}
  inline def pm: Clockface = ${aviation.internal.validTime('double, true)}

// The result type is decided by the literal's precision: a year, year-month, date,
// zoneless date-time, or zoned date-time (also the result for any RFC 1123 literal).
inline given tsInterpolator: (Year | Monthstamp | Date | Timestamp | Moment) is Interpolable:
  transparent inline def interpolate[parts <: Tuple, origins <: Tuple]
    ( inline insertions: Any* )
  :   Year | Monthstamp | Date | Timestamp | Moment =

    ${aviation.internal.tsInterpolator[parts]('insertions)}

inline given recInterpolator: Recurrence.Literal is Interpolable:
  transparent inline def interpolate[parts <: Tuple, origins <: Tuple]
    ( inline insertions: Any* )
  :   Recurrence.Literal =

    ${aviation.internal.recInterpolator[parts, origins]('insertions)}

extension (inline context: StringContext)
  transparent inline def tz: Interpolation = interpolation[Timezone](context)

  transparent inline def dur: Interpolation = interpolation[Timespan](context)

  transparent inline def ts: Interpolation =
    interpolation[Year | Monthstamp | Date | Timestamp | Moment](context)

  transparent inline def rec: Interpolation = interpolation[Recurrence.Literal](context)

// Combinators over any `Recurrent` (a `Recurrence`, an `Rrule`, …): its occurrence stream and ways
// to bound it. `occurrences` is lazy and may be infinite — bound it with `until`/`within`/`take`.
extension [sequence](sequence: sequence)(using recurrent: sequence is Recurrent)
  def occurrences: Chain[recurrent.Topic] = recurrent.occurrences(sequence)

  def until(limit: recurrent.Topic)(using order: recurrent.Topic is Comparable)
  :   Chain[recurrent.Topic] =

    recurrent.occurrences(sequence).keep(order.less(_, limit))

  def within(window: Period[recurrent.Topic])(using order: recurrent.Topic is Comparable)
  :   Chain[recurrent.Topic] =

    recurrent.occurrences(sequence)
    . skip(order.less(_, window.start))
    . keep(order.less(_, window.finish))

  def following(after: recurrent.Topic)(using order: recurrent.Topic is Comparable)
  :   Optional[recurrent.Topic] =

    recurrent.occurrences(sequence).skip(order.atMost(_, after)).head

export Weekday.{Mon, Tue, Wed, Thu, Fri, Sat, Sun}

package hebdomads:
  given europeanHebdomad: Hebdomad:
    def start: Weekday = Weekday.Mon
    def weekend(day: Weekday): Boolean = day.ordinal >= 5

  given northAmericanHebdomad: Hebdomad:
    def start: Weekday = Weekday.Sun
    def weekend(day: Weekday): Boolean = day.ordinal >= 5

  given jewishHebdomad: Hebdomad:
    def start: Weekday = Weekday.Sun
    def weekend(day: Weekday): Boolean = day == Weekday.Fri || day == Weekday.Sat

type Base60 =
  0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16 | 17 | 18 | 19 | 20 |
    21 | 22 | 23 | 24 | 25 | 26 | 27 | 28 | 29 | 30 | 31 | 32 | 33 | 34 | 35 | 36 | 37 | 38 | 39 |
    40 | 41 | 42 | 43 | 44 | 45 | 46 | 47 | 48 | 49 | 50 | 51 | 52 | 53 | 54 | 55 | 56 | 57 | 58 |
    59

type Base24 =
  0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16 | 17 | 18 | 19 | 20 |
    21 | 22 | 23
