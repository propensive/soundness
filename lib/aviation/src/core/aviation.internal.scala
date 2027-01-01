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

import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import contextual.*
import contingency.*
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import hypotenuse.*
import kaleidoscope.*
import prepositional.*
import quantitative.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object internal:
  // Zero-padding for the ISO rendering of an `Anniversary`, below.
  private def pad(value: Int, digits: Int): Text =
    import hieroglyph.textMetrics.uniformMetric
    value.show.pad(digits, Rtl, '0')

  opaque type Year = Int
  opaque type Day = Int
  opaque type WorkingDays = Int
  opaque type Anniversary = Short

  // A `Date` is packed into the same millisecond-since-JDN-epoch grid the `Timestamp` point uses
  // (see `object timestampInternal`), with the time-of-day clamped to zero — so a `Date` is exactly
  // a day-precision `Timestamp`. `jdn`/`julianDay` recover and build the Julian day number; the
  // calendar layer only ever sees that `Int` JDN, so it is unaffected by this representation.
  private[aviation] final val MillisPerDay: Long = 86_400_000L

  extension (anniversary: Anniversary)
    inline def day: Day = anniversary%64

    inline def month: Month = Month.fromOrdinal(anniversary >> 6)


    def apply(year: Year)(using RomanCalendar)(using rounding: Anniversary.NonexistentLeapDay)
    :   Date =

      safely(Date(year, month, day)).or(rounding.round(year))


  object WorkingDays:
    def apply(n: Int): WorkingDays = n

    // A count of working days, distinguished from the `Day`-of-the-month suffix above.
    given inspectable: [workingDays <: WorkingDays] => workingDays is Inspectable = days =>
      t"${(days: Int)}ʷᵈ"

  extension (days: WorkingDays) def apply(): Int = days

  object Anniversary:
    trait NonexistentLeapDay:
      def round(year: Year): Date

    def apply(month: Month, day: Day): Anniversary = ((month.ordinal << 6) + day).toShort

    // ISO 8601's yearless date (`--MM-DD`), which is self-identifying and, unlike the `Showable`,
    // needs no `Date.Endianness`, `Months` or `Separation` in scope — an inspection must always be
    // available. The month is its number, not its name, since a name is a `Months` decision.
    given inspectable: [anniversary <: Anniversary] => anniversary is Inspectable = anniversary =>
      val value: Anniversary = anniversary
      t"--${pad(value.month.numerical, 2)}-${pad(value.day, 2)}"

    given showable: (endianness: Date.Endianness, months: Months, separation: Date.Separation)
    =>  Anniversary is Showable =

      anniversary =>
        val month: Text = months.name(anniversary.month)

        endianness.match
          case Date.Endianness.LittleEndian => t"${anniversary.day}${separation.separator}$month"
          case _                            => t"$month${separation.separator}${anniversary.day}"

  extension (year: Year)
    @targetName("yearValue")
    inline def apply(): Int = year

  extension (day: Day)
    @targetName("dayValue")
    inline def apply(): Int = day

  object Year extends Radix.Irregular:
    inline def apply(year: Int): Year = year

    given discernible: Year is Discernible = summon[Int is Discernible]

    given multiplicable: Int is Multiplicable by Year.type to (Timespan of Year.type) =
      Multiplicable: (n, _) => Timespan(Year, n)

    // The `Showable` is the bare number, which is indistinguishable from an `Int`; the suffix
    // names the type the number belongs to, as hypotenuse's sized numerics do.
    given inspectable: [year <: Year] => year is Inspectable = year => t"${(year: Int)}ʸ"

    given showable: Year is Showable = _.tt
    given addable: Year is Addable by Int to Year = Addable(_ + _)
    given subtractable: Year is Subtractable by Int to Year = Subtractable(_ - _)

    given decodable: (Int is Decodable in Text) => Year is Decodable in Text = year =>
      Year(year.as[Int])

    given orderable: Year is Orderable:
      inline def compare
        ( inline left:        Year,
          inline right:       Year,
          inline strict:      Boolean,
          inline greaterThan: Boolean )
      :   Boolean =

        if left == right then !strict else (left < right)^greaterThan

  object Day extends RegularRadix(86400.0):
    inline def apply(day: Int): Day = day

    given discernible: Day is Discernible = summon[Int is Discernible]

    given multiplicable: Int is Multiplicable by Day.type to (Timespan of Day.type) =
      Multiplicable: (n, _) => Timespan(Day, n)

    given decodable: (Int is Decodable in Text) => Day is Decodable in Text = day =>
      Day(day.as[Int])

    // As `Year`'s, above: a day of the month is an `Int` underneath, and must not render as one.
    given inspectable: [day <: Day] => day is Inspectable = day => t"${(day: Int)}ᵈ"

    given showable: Day is Showable = _.tt

  def tzInterpolator[parts <: Tuple: Lucid](insertions: Term of Variadic[Any]): Macro[Timezone] =
    val name: String = Interpolation.decodeParts[parts] match
      case List(part) => part
      case _          => halt(m"a timezone literal cannot have substitutions")

    // A fixed offset needs nothing more than its name. A zone is looked for in the release of
    // the database this compiler has, and the code which constructs it goes into the program,
    // so that it needs no database where it runs, and reads nothing.
    if Timezone.offset(name).present then '{Timezone.unsafeFrom(${Term(name)})(using Unsafe)}
    else
      val zone: Tzdb.Zone = release.zone(name).or:
        halt(m"${name} is not a valid timezone identifier")

      '{Timezone.unsafeEmbedded(${Term(name)})(${constructed(zone)})(using Unsafe)}

  // The code which constructs a zone. Each rule set is constructed once, and bound to a name
  // which every era that follows it refers to.
  private def constructed(zone: Tzdb.Zone)(using Quotes): Term of Tzdb.Zone =
    def day(day: Tzdb.Day): Term of Tzdb.Day = day match
      case Tzdb.Day.Exact(day) =>
        '{Tzdb.Day.Exact(${Term(day)})}

      case Tzdb.Day.Last(weekday) =>
        '{Tzdb.Day.Last(Weekday.fromOrdinal(${Term(weekday.ordinal)}))}

      case Tzdb.Day.After(weekday, day) =>
        '{Tzdb.Day.After(Weekday.fromOrdinal(${Term(weekday.ordinal)}), ${Term(day)})}

      case Tzdb.Day.Before(weekday, day) =>
        '{Tzdb.Day.Before(Weekday.fromOrdinal(${Term(weekday.ordinal)}), ${Term(day)})}

    def rule(rule: Tzdb.Rule): Term of Tzdb.Rule =
      ' {
          Tzdb.Rule
            ( ${Term(rule.from)},
              ${Term(rule.to)},
              Month.fromOrdinal(${Term(rule.month.ordinal)}),
              ${day(rule.day)},
              ${Term(rule.time)},
              Tzdb.Reckoning.fromOrdinal(${Term(rule.reckoning.ordinal)}),
              ${Term(rule.save)},
              ${Term(rule.daylight)},
              ${Term(rule.letters)} )
        }

    def until(until: Optional[Tzdb.Until]): Term of Optional[Tzdb.Until] =
      until.lay('{Unset: Optional[Tzdb.Until]}): until =>
        ' {
            Tzdb.Until
              ( ${Term(until.year)},
                Month.fromOrdinal(${Term(until.month.ordinal)}),
                ${day(until.day)},
                ${Term(until.time)},
                Tzdb.Reckoning.fromOrdinal(${Term(until.reckoning.ordinal)}) )
            : Optional[Tzdb.Until]
          }

    type Bound = (Text, Term of List[Tzdb.Rule])

    def followed(key: Text, bound: List[Bound]): Term of List[Tzdb.Rule] = bound match
      case (other, rules) :: rest => if other == key then rules else followed(key, rest)
      case _                      => '{Nil: List[Tzdb.Rule]}

    def era(era: Tzdb.Era, bound: List[Bound]): Term of Tzdb.Era =
      ' {
          Tzdb.Era
            ( ${Term(era.offset)},
              ${Term(era.format)},
              ${followed(Tzdb.signature(era.rules), bound)},
              ${Term(era.save)},
              ${Term(era.daylight)},
              ${until(era.until)} )
        }

    def recur(sets: List[(Text, List[Tzdb.Rule])], bound: List[Bound]): Term of Tzdb.Zone =
      sets match
        case (key, rules) :: rest =>
          val made: Term of List[Tzdb.Rule] = Term.list[Tzdb.Rule](rules.map(rule(_)))

          ' {
              val set: List[Tzdb.Rule] = $made
              ${recur(rest, (key, '{set}) :: bound)}
            }

        case _ =>
          val eras: Term of List[Tzdb.Era] = Term.list[Tzdb.Era](zone.eras.map(era(_, bound)))
          '{Tzdb.Zone(${Term(zone.name)}, $eras)}

    recur(Tzdb.sets(zone), Nil)

  // The release of the Time Zone Database this compiler has, among the resources of aviation:
  // what a `tz"…"` literal is checked against, and takes its zone from. It is read
  // here, by the compiler's own class loader, and not through `Tzdb.Database.bundled`: a macro
  // of a Scala.js program runs aviation as it was compiled for Scala.js, where `bundled` has
  // nothing, though the compiler it runs in has the files all the same.
  private def resource(name: Text): Optional[Text] =
    Optional(runtimeClass(this).getResourceAsStream("/aviation/tzdb/"+name)).let: stream =>
      try scala.io.Source.fromInputStream(stream)(using scala.io.Codec.UTF8).mkString
      finally stream.close()

  private lazy val release: Tzdb.Database = Tzdb.Database.load(resource(_))

  def tzdbEmbedded: Macro[Tzdb.Database] =
    val version: Text = release.version.or:
      halt(m"the Time Zone Database is not among this compiler's resources")

    val pieces: List[Term of Text] =
      Tzdb.Database.condensed(resource(_), 40000).map[Term of Text]: piece => Term(piece)

    '{Tzdb.Database.unsafeRead(${Term(version)}, ${Term.list[Text](pieces)})(using Unsafe)}

  // A timestamp literal classified by its precision. The `ts"…"` macro maps each case to a
  // distinct result type: a bare year to `Year`, a year-month to `Monthstamp`, a date to
  // `Date`, a zoneless date-time to `Timestamp`, and a zoned date-time to `Moment`.
  private enum TsParsed:
    case YearOnly(year: Int)
    case MonthOnly(year: Int, month: Int)
    case DateOnly(jdn: Int)
    case TimeOnly(jdn: Int, hour: Int, minute: Int, second: Int, nanos: Int)
    case ZoneOnly(jdn: Int, hour: Int, minute: Int, second: Int, nanos: Int, zone: String)

  private val monthNames: List[String] =
    List("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  // The two patterns are lazy because only the interpolators match against them, as the compiler
  // runs: a program which has them made when this object is links `java.util.regex` (#2815).
  //
  // Canonical ISO 8601: a four-digit year, then optional `-MM`, optional `-DD`, optional
  // `THH:MM` with optional `:SS` and fractional seconds, and an optional `Z`/offset zone.
  private lazy val IsoPattern =
    ("""(\d{4})(?:-(\d{2})(?:-(\d{2})(?:[T ](\d{2}):(\d{2})""" +
      """(?::(\d{2})(?:[.,](\d{1,9}))?)?(Z|[+-]\d{2}:?\d{2}|[+-]\d{2})?)?)?)?""").stdlib.r

  // RFC 1123, e.g. `Tue, 17 Jun 2024 14:30:45 GMT`.
  private lazy val RfcPattern =
    ("""(Mon|Tue|Wed|Thu|Fri|Sat|Sun), (\d{2}) """ +
      """(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec) """ +
      """(\d{4}) (\d{2}):(\d{2}):(\d{2}) GMT""").stdlib.r

  // Validate a date against the given calendar (rejecting e.g. month 13 or 31 February) and return
  // its Julian day number, which the macro emits directly via `Date.julianDay`.
  //
  // `named` says that the month was written as its name, as in `1900-Feb-29`, so that a date
  // which is refused is reported as it was written.
  private def jdnOf
    ( calendar: RomanCalendar, year: Int, month: Int, day: Int, named: Boolean = false )
  :   Either[Message, Int] =

    if month < 1 || month > 12 then Left(m"$month is not a valid month number")
    else
      val computed: Optional[Int] =
        safely(calendar.jdn(Year(year), Month.fromOrdinal(month - 1), Day(day)).jdn)

      val written: Text =
        if named then Month.fromOrdinal(month - 1).identifier else month.show

      val invalid = m"$year-$written-$day is not a valid date in the ${calendar.name} calendar"

      computed.lay(Left(invalid))(Right(_))

  private def checkTime(hour: Int, minute: Int, second: Int): Either[Message, Unit] =
    if hour > 23 then Left(m"$hour is not a valid hour")
    else if minute > 59 then Left(m"$minute is not a valid minute")
    else if second > 59 then Left(m"$second is not a valid number of seconds")
    else Right(())

  private def normalizeZone(zone: String): Either[Message, String] =
    val normalized =
      if zone == "Z" then "Z" else
        val sign = Primitive.charAt(zone, 0)
        val rest = zone.stdlib.drop(1).filter(_ != ':')
        val hours = rest.stdlib.take(2)
        val minutes = if rest.length > 2 then Primitive.substring(rest, 2) else "00"
        s"$sign$hours:$minutes"

    if Timezone.offset(normalized).present then Right(normalized)
    else Left(m"$zone is not a valid timezone offset")

  private def isoTime
    ( jdn:    Int,
      hour:   Int,
      minute: Int,
      second: Int,
      nanos:  Int,
      zone:   String | Null )
  :   Either[Message, TsParsed] =

    zone match
      case null =>
        // A leap second (`:60`) can't be represented zonelessly — it only exists relative to UTC.
        checkTime(hour, minute, second).map: _ =>
          TsParsed.TimeOnly(jdn, hour, minute, second, nanos)

      case zoneText: String =>
        // A leap second is valid only at `:59:60`; it is stored as `:60` for the macro to detect.
        val timeCheck =
          if second == 60 then
            if minute == 59 then checkTime(hour, 59, 59)
            else Left(m"a leap second can only occur at :59:60")
          else
            checkTime(hour, minute, second)

        timeCheck.flatMap: _ =>
          normalizeZone(zoneText).map: zoneName =>
            TsParsed.ZoneOnly(jdn, hour, minute, second, nanos, zoneName)

  private def parseIso(text: String): Either[Message, TsParsed] = text match
    case IsoPattern(year, null, _, _, _, _, _, _) =>
      Right(TsParsed.YearOnly(Integer.parseInt(year.nn)))

    case IsoPattern(year, month, null, _, _, _, _, _) =>
      val monthValue = Integer.parseInt(month.nn)

      if monthValue < 1 || monthValue > 12 then Left(m"$monthValue is not a valid month number")
      else Right(TsParsed.MonthOnly(Integer.parseInt(year.nn), monthValue))

    case IsoPattern(year, month, day, null, _, _, _, _) =>
      jdnOf
        ( calendars.gregorianCalendar,
          Integer.parseInt(year.nn),
          Integer.parseInt(month.nn),
          Integer.parseInt(day.nn) )
      . map(TsParsed.DateOnly(_))

    case IsoPattern(year, month, day, hour, minute, second, frac, zone) =>
      val secondValue = if second == null then 0 else Integer.parseInt(second.nn)

      val nanos =
        if frac == null then 0 else Integer.parseInt((frac.nn + "000000000").stdlib.take(9))

      val parsed =
        jdnOf
          ( calendars.gregorianCalendar,
            Integer.parseInt(year.nn),
            Integer.parseInt(month.nn),
            Integer.parseInt(day.nn) )

      parsed.flatMap: jdn =>
        val hours = Integer.parseInt(hour.nn)
        val minutes = Integer.parseInt(minute.nn)
        isoTime(jdn, hours, minutes, secondValue, nanos, zone)

    case _ =>
      Left(m"$text is not a valid ISO 8601 timestamp")

  private def parseRfc(text: String): Either[Message, TsParsed] = text match
    case RfcPattern(_, day, month, year, hour, minute, second) =>
      val hourValue = Integer.parseInt(hour.nn)
      val minuteValue = Integer.parseInt(minute.nn)
      val secondValue = Integer.parseInt(second.nn)
      val monthName = month.nn
      // As with `indexOf`, an unrecognised name yields `0`, which `jdnOf` rejects.
      val monthValue = monthNames.where(_ == monthName).let(_.n1).or(0)

      val parsed =
        jdnOf
          ( calendars.gregorianCalendar,
            Integer.parseInt(year.nn),
            monthValue,
            Integer.parseInt(day.nn) )

      parsed.flatMap: jdn =>
        checkTime(hourValue, minuteValue, secondValue).map: _ =>
          TsParsed.ZoneOnly(jdn, hourValue, minuteValue, secondValue, 0, "GMT")

    case _ =>
      Left(m"$text is not a valid RFC 1123 timestamp")

  private def parseTimestamp(text: String): Either[Message, TsParsed] =
    if Primitive.isEmpty(text) then Left(m"a timestamp literal cannot be empty")
    else if Primitive.charAt(text, 0).isDigit then parseIso(text)
    else if Primitive.charAt(text, 0).isLetter then parseRfc(text)
    else Left(m"a timestamp must begin with a digit or a weekday name")

  // ISO-8601 duration. `M` is months before the `T`, minutes after it. The whole string must match,
  // with at least one component, so bare `P`/`PT` are rejected. Shared by the runtime `Timespan`
  // decoder and the compile-time `dur"…"` interpolator.
  //
  // It is read by hand, since a pattern would link `java.util.regex` into any Scala.js program
  // which decodes a `Timespan` (#2815).
  def parseDuration(text: String): Either[Message, (Int, Int, Int, Int, Int, Int, Double)] =
    // Where the digits which begin at `from` end.
    def digits(from: Int): Int =
      val end = text.stdlib.indexWhere(char => char < '0' || char > '9', from)
      if end < 0 then text.length else end

    // The number at `from`, if it is one of the given unit, and where what follows it begins.
    def component(from: Int, unit: String): (Optional[String], Int) =
      val end = digits(from)
      if end == from || !Primitive.startsWith(text, unit, end) then (Unset, from)
      else (Primitive.substring(text, from, end), end + 1)

    // Seconds alone may have a fraction, which has at least a digit.
    def seconds(from: Int): (Optional[String], Int) =
      val whole = digits(from)
      val end = if Primitive.startsWith(text, ".", whole) then digits(whole + 1) else whole

      if whole == from || end == whole + 1 || !Primitive.startsWith(text, "S", end)
      then (Unset, from)
      else (Primitive.substring(text, from, end), end + 1)

    def int(digits: Optional[String]): Int = digits.lay(0)(Integer.parseInt(_))

    val (years, monthsFrom) = component(1, "Y")
    val (months, weeksFrom) = component(monthsFrom, "M")
    val (weeks, daysFrom) = component(weeksFrom, "W")
    val (days, dateEnd) = component(daysFrom, "D")
    val timed = Primitive.startsWith(text, "T", dateEnd)
    val (hours, minutesFrom) = if timed then component(dateEnd + 1, "H") else (Unset, dateEnd)
    val (minutes, secondsFrom) = if timed then component(minutesFrom, "M") else (Unset, dateEnd)
    val (secs, end) = if timed then seconds(secondsFrom) else (Unset, dateEnd)

    val vacant =
      years.absent && months.absent && weeks.absent && days.absent && hours.absent &&
        minutes.absent && secs.absent

    if !Primitive.startsWith(text, "P") || end != text.length || vacant
    then Left(m"$text is not a valid ISO 8601 duration")
    else
      Right
        ( ( int(years), int(months), int(weeks), int(days), int(hours), int(minutes),
            secs.lay(0.0)(java.lang.Double.parseDouble(_)) ) )

  // English ordinal ("1st", "2nd", "3rd", "4th", …), used by the English `Vernacular`.
  def englishOrdinal(n: Int): Text =
    val suffix =
      if (n%100)/10 == 1 then "th"
      else n%10 match
        case 1 => "st"
        case 2 => "nd"
        case 3 => "rd"
        case _ => "th"

    t"$n$suffix"

  def tsInterpolator[parts <: Tuple: Lucid](insertions: Term of Variadic[Any])
  :   Macro[Year | Monthstamp | Date | Timestamp | Moment] =

    val part: String = Interpolation.decodeParts[parts] match
      case List(part) => part
      case _          => halt(m"a timestamp literal cannot contain substitutions")

    parseTimestamp(part) match
      case Left(error) =>
        halt(error)

      case Right(parsed) =>
        val result: Term of (Year | Monthstamp | Date | Timestamp | Moment) = parsed match
          case TsParsed.YearOnly(year) =>
            '{Year(${Term(year)})}

          case TsParsed.MonthOnly(year, month) =>
            '{Monthstamp(Year(${Term(year)}), Month.fromOrdinal(${Term(month - 1)}))}

          case TsParsed.DateOnly(jdn) =>
            '{Date.julianDay(${Term(jdn)})}

          case TsParsed.TimeOnly(jdn, hour, minute, second, nanos) =>
            '{Timestamp(Date.julianDay(${Term(jdn)}), Clockface(Base24(${Term(hour)}),
                Base60(${Term(minute)}), Base60(${Term(second)}), ${Term(nanos)}))}

          case TsParsed.ZoneOnly(jdn, hour, minute, second, nanos, zone) =>
            // A leap second is stored as `:60`; build the moment at `:59` and flag it `Inserted`.
            if second == 60 then
              '{Timestamp(Date.julianDay(${Term(jdn)}), Clockface(Base24(${Term(hour)}),
                  Base60(${Term(minute)}), Base60(59), ${Term(nanos)}))
                  .in(Timezone.unsafeFrom(${Term(zone)})(using Unsafe))
                  .copy(leap = Leap.Inserted)}
            else
              '{Timestamp(Date.julianDay(${Term(jdn)}), Clockface(Base24(${Term(hour)}),
                  Base60(${Term(minute)}), Base60(${Term(second)}), ${Term(nanos)}))
                  .in(Timezone.unsafeFrom(${Term(zone)})(using Unsafe))}

        result


  def durInterpolator[parts <: Tuple: Lucid](insertions: Term of Variadic[Any]): Macro[Timespan] =
    val part: String = Interpolation.decodeParts[parts] match
      case List(part) => part
      case _          => halt(m"a duration literal cannot contain substitutions")

    parseDuration(part) match
      case Left(error) =>
        halt(error)

      case Right((years, months, weeks, days, hours, minutes, seconds)) =>
        '{ Timespan(${Term(years)}, ${Term(months)}, ${Term(weeks)}, ${Term(days)},
              ${Term(hours)}, ${Term(minutes)}, Quantity(${Term(seconds)})) }

  // Compile-time `rec"R[n]/<start>/<period>"` literal — an ISO 8601 repeating interval. The start
  // is parsed by the timestamp parser (so its precise `Date`/`Timestamp`/`Moment` type flows out
  // via the transparent inline), and the period by the duration parser, tagged with the Gregorian
  // month radix so its calendar components add correctly.
  def recInterpolator[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( insertions: Term of Variadic[Any] )
  :   Macro[Recurrence.Literal] =

    val parts = Interpolation.decodeParts[parts]

    val literal: String = parts match
      case List(part) => part
      case _          => halt(m"a recurrence literal cannot contain substitutions")

    // The three `/`-separated segments have known extents within the (single-part) literal, so
    // although the segment parsers report no offsets of their own, a failing segment can be
    // underlined in full.
    def segment(offset: Int, length: Int): gigantism.Position =
      Interpolation.sourcePosition
        ( parts, Interpolation.decodeOrigins[origins], 1, offset, length.max(1) )

    literal.cut("/") match
      case List(repeats, start, period) =>
        val startOffset = repeats.length + 1
        val periodOffset = startOffset + start.length + 1

        val repetitions: Option[Int] =
          if repeats == "R" then None
          else if Primitive.startsWith(repeats, "R") && repeats.length > 1 &&
            repeats.skip(1).stdlib.forall(_.isDigit)
          then Some(Integer.parseInt(repeats.stdlib.drop(1)))
          else
            halt
              ( m"$repeats is not a valid repetition count (expected `R` or `Rn`)",
                segment(0, repeats.length) )

        val period2: Term of (Timespan of Month.type) = parseDuration(period) match
          case Left(error) =>
            halt(error, segment(periodOffset, period.length))

          case Right((y, mo, w, d, h, mi, s)) =>
            ' {
                Universal.cast[Timespan of Month.type]
                  ( Timespan
                      ( ${Term(y)}, ${Term(mo)}, ${Term(w)}, ${Term(d)}, ${Term(h)}, ${Term(mi)},
                        Quantity(${Term(s)}) ) )
              }

        def build[point: Lucid](start: Term of point)
        :   Term of (Recurrence of point by (Timespan of Month.type)) =

          repetitions match
            case None =>
              '{Recurrence[point, Timespan of Month.type]($start, $period2)}

            case Some(n) =>
              '{Recurrence[point, Timespan of Month.type]($start, $period2, ${Term(n)})}

        parseTimestamp(start) match
          case Left(error) =>
            halt(error, segment(startOffset, start.length))

          case Right(TsParsed.DateOnly(jdn)) =>
            build[Date]('{Date.julianDay(${Term(jdn)})})

          case Right(TsParsed.TimeOnly(jdn, hour, minute, second, nanos)) =>
            build[Timestamp]:
              '{Timestamp(Date.julianDay(${Term(jdn)}), Clockface(Base24(${Term(hour)}),
                  Base60(${Term(minute)}), Base60(${Term(second)}), ${Term(nanos)}))}

          case Right(TsParsed.ZoneOnly(jdn, hour, minute, second, nanos, zone)) =>
            if second == 60 then
              build[Moment]:
                '{Timestamp(Date.julianDay(${Term(jdn)}), Clockface(Base24(${Term(hour)}),
                    Base60(${Term(minute)}), Base60(59), ${Term(nanos)}))
                    .in(Timezone.unsafeFrom(${Term(zone)})(using Unsafe))
                    .copy(leap = Leap.Inserted)}
            else
              build[Moment]:
                '{Timestamp(Date.julianDay(${Term(jdn)}), Clockface(Base24(${Term(hour)}),
                    Base60(${Term(minute)}), Base60(${Term(second)}), ${Term(nanos)}))
                    .in(Timezone.unsafeFrom(${Term(zone)})(using Unsafe))}

          case Right(_) =>
            halt
              ( m"a recurrence must start at a date or date-time, not a bare year or month",
                segment(startOffset, start.length) )

      case _ =>
        halt(m"a recurrence literal must have the form `R[n]/<start>/<period>`")

  // The inline `Monthstamp - day` operator splices here. When the year, month and day are all
  // compile-time literals (the `2012-Mar-8` form), validate the date against the Gregorian
  // calendar at compile time and emit its Julian day number directly. Otherwise emit the runtime
  // check, preserving today's behaviour. (Calendar-awareness is layered on in a later step.)
  def monthstampMinus(left: Term of Monthstamp, right: Term of Int): Macro[Date] =
    // The names which inlining bound to the operators' arguments are replaced by those
    // arguments; any `val` which is left in either tree is gathered, so that a reference to it
    // can be followed to its value.
    val left2 = left.underlying
    val right2 = right.underlying

    def gather(statement: Statement, env: Map[Symbol, Term]): Map[Symbol, Term] =
      def all(statements: List[Statement], env: Map[Symbol, Term]): Map[Symbol, Term] =
        statements.fold(env): (env, statement) => gather(statement, env)

      statement match
        case Definition.Val(symbol, body) =>
          body.lay(env): body => gather(body, Map.define(env, symbol, body))

        case Term.Inlined(bindings, body) => gather(body, all(bindings, env))
        case Term.Block(statements, body) => gather(body, all(statements, env))
        case Term.Typed(body, _)          => gather(body, env)
        case Term.TypeApply(function, _*) => gather(function, env)
        case Term.Select(qualifier, _)    => gather(qualifier, env)
        case application: Term.Apply      => all(application.args, gather(application.fun, env))
        case _                            => env

    val env: Map[Symbol, Term] = gather(right2, gather(left2, Map()))

    // Matches the synthesized `asInstanceOf`/`$asInstanceOf$` casts inlining inserts.
    object Cast:
      def unapply(term: Term): Option[Term] = term match
        case Term.TypeApply(Term.Select(body, name), _*)
        if name == "asInstanceOf" || name == "$asInstanceOf$" =>
          Some(body)

        case _ =>
          None

    // Strip the wrappers inlining inserts (`Typed`, `Block`, `Inlined`, casts) and follow proxy
    // `Ident`s to their bound right-hand sides.
    def strip(term: Term): Term = term match
      case Term.Inlined(_, body) => strip(body)
      case Term.Typed(body, _)   => strip(body)
      case Term.Block(_, body)   => strip(body)
      case Cast(body)            => strip(body)
      case ident: Term.Ident     => ident.symbol.let(env.at(_)).lay(term)(strip(_))
      case _                     => term

    def named(function: Term, names: Text*): Boolean =
      function.symbol.lay(false): symbol => names.has(symbol.name)

    // An `Int` constant, also peering through opaque wrappers like `Year(_)`/`Day(_)`.
    def constInt(term: Term): Optional[Int] = strip(term) match
      case Term.Literal(value: Int)                                   => value
      case Term.Apply(function, argument) if named(function, "apply") => constInt(argument)
      case _                                                          => Unset

    // The zero-based ordinal of a `Month` enum-case reference (e.g. `Mar`).
    def monthOrdinal(term: Term): Optional[Int] =
      strip(term).symbol.let(_.name).let: name => monthNames.where(_ == name).let(_.n0)

    // The calendar contextually in scope, if any. Used at runtime for the deferred check, and at
    // compile time when we recognise it as one whose validation we can run here.
    val summoned: Optional[Term of (? <: RomanCalendar)] = Term.summon[RomanCalendar]

    // `Monthstamp - day` is for dates the expansion can check: when a year, month, day or
    // calendar is not known here, the expression is a compile error naming it, rather than a
    // check deferred to runtime. A date made of values computed at runtime is built with the
    // calendar's `jdn`, under a `Tactic[Moment.Error]`.
    def unresolved(what: Message): Nothing =
      halt
        ( m"""
            $what, so this date cannot be checked at compile time; a `Monthstamp - day` needs
            literal operands, and a date computed at runtime is made with the calendar's `jdn`
            under a `Tactic[Moment.Error]`
          """ )

    // Identify a contextual calendar as one of this module's calendar givens (matched by leaf name,
    // since it may be reached through the `soundness` re-export rather than its `aviation` origin;
    // the `.calendars.` guard stops an unrelated user calendar being misidentified). A local
    // alias of one (`given julian: RomanCalendar = calendars.julianCalendar`) is followed to its
    // right-hand side, which is available for a definition in the current compilation unit.
    // Anything else is `Unset`, and the expansion halts.
    def recognise(term: Term): Optional[RomanCalendar] = strip(term).symbol.let: symbol =>
      if symbol.fullName.contains(".calendars.") then symbol.name match
        case "gregorianCalendar" => calendars.gregorianCalendar
        case "julianCalendar"    => calendars.julianCalendar
        case "papalCutover"      => calendars.papalCutover
        case "britishCutover"    => calendars.britishCutover
        case _                   => Unset
      else symbol match
        case field: Symbol.Field => field.body.let(recognise(_))
        case _                   => Unset

    // The calendar to validate against at compile time: the recognised contextual one, or the
    // Gregorian default when none is in scope.
    val staticCalendar: Optional[RomanCalendar] =
      summoned.lay[Optional[RomanCalendar]](calendars.gregorianCalendar)(recognise(_))

    // Validate a literal `Monthstamp(Year(y), month)` minus a literal `day` at compile time. Note
    // the plain control flow (no `Optional.lay`/`let` around the quoted trees): wrapping inline
    // `Optional` combinators around quotes crashes the compiler in `pickleQuotes`.
    strip(left2) match
      case Term.Apply(function, yearArg, monthArg)
      if named(function, "apply", "<init>") =>
        (constInt(yearArg), monthOrdinal(monthArg), constInt(right2)) match
          case (year: Int, month: Int, day: Int) =>
            staticCalendar match
              case calendar: RomanCalendar =>
                jdnOf(calendar, year, month + 1, day, named = true) match
                  case Right(jdn)  => '{Date.julianDay(${Term(jdn)})}
                  case Left(error) => halt(error)

              case _ =>
                unresolved(m"the calendar in scope is not one of the standard calendars")

          case _ =>
            unresolved(m"the year, month or day is not a literal")

      case _ =>
        unresolved(m"the month is not a literal `Monthstamp`")

  def validTime(time: Term of Double, pm: Boolean): Macro[Clockface] =
    time.uninlined match
      case lit @ Term.Literal(d: Double) =>
        val hour = d.toInt
        val Base60(minutes: Base60) = ((d - hour) * 100 + 0.5).toInt: @unchecked

        val position = lit.position

        if minutes >= 60 then halt(73, 2, m"a time cannot have a minute value above 59", position)
        if hour < 0 then halt(73, 11, m"a time cannot be negative", position)
        if hour > 12 then halt(73, 1, m"a time cannot have an hour value above 12", position)

        val Base24(hours: Base24) = (hour + (if pm^(hour == 12) then 12 else 0))%24: @unchecked

        Position.expansion.source.or("") match
          case r"[0-9][0-9]?\.[0-9][0-9][^0-9]*" =>

          case other =>
            halt(73, 7, m"the time should have exactly two minutes digits", lit.position)

        '{Clockface(${Term[Base24, Base24](hours)}, ${Term[Base60, Base60](minutes)}, 0)}

      case _ =>
        halt(73, 8, m"expected a literal double value")
