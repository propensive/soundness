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
import denominative.*
import fulminate.*
import gossamer.*
import hieroglyph.*, textMetrics.uniformMetric
import hypotenuse.*
import prepositional.*
import spectacular.*
import symbolism.*

object Moment:
  given generic: RomanCalendar => Moment is Abstractable across Instants to Long =
    _.instant.generic

  // Moments order by their grounded instant (so a `Second`-occurrence overlap sorts after the
  // `First`, and zones are compared on absolute time), hence the `RomanCalendar`/`GapPolicy` need.
  given orderable: (RomanCalendar, GapPolicy) => Moment is Orderable =
    summon[(Instant over Unix) is Orderable].contramap(_.instant)

  given comparable: (RomanCalendar, GapPolicy) => Moment is Comparable =
    Comparable.long.on(_.instant.long)

  // The physical time between two moments — the difference of their grounded instants, in seconds —
  // so it honours DST and (under a counting interpretation) leap seconds.
  given subtractable: (RomanCalendar, GapPolicy) => Moment is Subtractable by Moment to Duration =
    Subtractable: (later, earlier) => later.instant - earlier.instant

  // An ISO-8601 zoned date-time, e.g. `2016-12-31T23:59:60+00:00`. An inserted leap second renders
  // as the 61st second (`:60`); the offset is the zone's offset at this moment's instant.
  given showable: (RomanCalendar, GapPolicy) => Moment is Showable = moment =>
    def pad(value: Int, width: Int): Text = value.show.pad(width, Bidi.Rtl, '0')

    val second = moment.leap match
      case Leap.None     => moment.time.second: Int
      case Leap.Inserted => 60

    // The offset as ISO 8601 writes it: `Z` for none, and seconds only where there are any.
    val ahead: Int = moment.timezone.zone.at(Math.floorDiv(moment.instant.long, 1000L)).offset
    val size: Int = Math.abs(ahead)
    val seconds: Text = if size%60 == 0 then t"" else t":${pad(size%60, 2)}"

    val offset: Text =
      if ahead == 0 then t"Z"
      else t"${if ahead < 0 then t"-" else t"+"}${pad(size/3600, 2)}:${pad(size/60%60, 2)}$seconds"

    val year = pad(moment.date.year(), 4)
    val month = pad(moment.date.month.numerical, 2)
    val day = pad(moment.date.day(), 2)
    val hour = pad(moment.time.hour, 2)
    val minute = pad(moment.time.minute, 2)

    t"$year-$month-${day}T$hour:$minute:${pad(second, 2)}$offset"

  // TimeError → Moment.Error
  object Error:
    inline def apply(inline lambda: Reason.type => Reason)(using Diagnostics): Error =
      Error(lambda(Reason))

    // By what it says: a `Format` reason carries an issue whose type depends on its format,
    // which no derived instance can compare.
    given discernible: Error is Discernible = Discernible.by[Error](_.message.text)

    object Reason:
      given Reason is Communicable =
        case reason@Format(text, format, offset) =>
          m"$text does not conform to format ${format.name} (${reason.issue} at ${offset.n0})"

        case Invalid(year, month, day, calendar) =>
          m"$year-$month-$day does not exist in the calendar ${calendar.name}"

        case Unknown(text, kind) =>
          m"$text is not a recognized $kind"

        case Gap =>
          m"the wall-clock time does not exist in its timezone (a spring-forward DST gap)"

    enum Reason(val number: Int) extends Clarification:
      case Format(text: Text, format: Date.Format, offset: Ordinal)(val issue: format.Issue)
      extends Reason(1)

      case Invalid(year: Int, month: Int, day: Int, calendar: Calendar) extends Reason(2)
      case Unknown(text: Text, kind: Text) extends Reason(3)
      case Gap extends Reason(4)

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(73, 3, reason.number)(m"the date was not valid because $reason")

case class Moment
  ( date:       Date,
    time:       Clockface,
    timezone:   Timezone,
    occurrence: Occurrence = Occurrence.First,
    leap:       Leap       = Leap.None ) derives Discernible:

  // A `Moment` grounds to the Unix/POSIX timeline, in milliseconds. The date is taken by its
  // Julian day, which is the same day whatever calendar it was written in.
  def instant(using calendar: RomanCalendar, gap: GapPolicy): Instant over Unix =
    // The time on the clock, in seconds since the start of 1970, as though the clock showed UT.
    val local: Long =
      (date.jdn - 2440588L)*86400L + time.hour*3600L + time.minute*60L + time.second

    def at(offset: Int): Instant over Unix =
      Instant.of[Unix]((local - offset)*1000L + time.nanos/1000000L)

    // A gap (the wall-clock time was skipped) is resolved by the contextual policy; an
    // overlap (the wall-clock time occurs twice) is resolved by the stored `occurrence`.
    val base = timezone.zone.resolve(local) match
      case Tzdb.Resolution.Unique(offset)     => at(offset)
      case Tzdb.Resolution.Gap(before, after) => gap.resolve(at(before), at(after))

      case Tzdb.Resolution.Overlap(before, after) => occurrence match
        case Occurrence.First  => at(before)
        case Occurrence.Second => at(after)

    // An inserted leap second is stored as `:59`; on the (leap-free) Unix line it shares the next
    // second's instant, so grounding it advances by one second.
    leap match
      case Leap.None     => base
      case Leap.Inserted => Instant.of[Unix](base.long + 1000L)

  // The absolute SI instant on the atomic (TAI) timeline. For an inserted leap second the TAI value
  // is exactly one SI second before the following second's.
  def tai(using RomanCalendar, GapPolicy): Instant over Tai = leap match
    case Leap.None     => instant.over[Tai]
    case Leap.Inserted => Instant.of[Tai](instant.over[Tai].long - 1000L)

  def timestamp: Timestamp = Timestamp(date, time)
