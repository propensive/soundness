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

import java.time as jt

import anticipation.*
import fulminate.*
import gossamer.*
import hypotenuse.*
import prepositional.*
import quantitative.*
import rudiments.*
import spectacular.*
import symbolism.*

object protointernal:
  // An `Instant` is an absolute point in time, stored as a `Long` whose interpretation — which
  // timeline it counts on (Unix/POSIX, TAI, …) — is the phantom `Transport` set by `over`. So
  // `Instant over Unix` and `Instant over Tai` are distinct types over the same grid; a
  // `Chronometry` given converts between them (through TAI). The unrefined `Instant` is abstract in
  // its chronometry and is rarely used directly.
  opaque type Instant = Long

  private def raw(instant: Instant): Long = instant

  type Duration = Quantity[Seconds[1]]

  object Duration:
    def apply(millis: Long): Duration = Quantity(millis/1000.0)

    case class Error(text: Text)(using Diagnostics)
    extends fulminate.Error(73, 5, 0)(m"$text is not a recognized duration") derives Discernible

    given generic: [units <: Measure: Normalizable to Seconds[1]]
    =>  Quantity[units] is Abstractable & Instantiable across Durations from Long to Long =

      new Abstractable with Instantiable:
        type Self = Quantity[units]
        type Origin = Long
        type Result = Long
        type Domain = Durations

        def apply(nanoseconds: Long): Quantity[units] =
          Quantity(nanoseconds.toDouble/1_000_000_000.0/units.ratio())

        def genericize(duration: Quantity[units]): Long =
          (duration.normalize.value*1_000_000_000L).toLong

  object Instant:
    // An instant is its count of ticks, so it is compared as that `Long`, in any chronometry.
    given discernible: [instant <: Instant] => instant is Discernible =
      Universal.cast[instant is Discernible](summon[Long is Discernible])

    // What an `Instant`'s ticks mean is fixed by its phantom `Transport` — the timeline's
    // `Resolution` is a typeclass, not runtime state — so a rendering which is always available
    // (no context parameters) can only show the raw tick count. The hourglass keeps it from
    // reading as the `Long` it erases to; converting it to a date needs `.in(timezone)`.
    given inspectable: [instant <: Instant] => instant is Inspectable = instant =>
      t"⧗${raw(instant)}"

    def Min[transport]: Instant over transport = Universal.cast[Instant over transport]
      ( Long.MinValue )
    def Max[transport]: Instant over transport = Universal.cast[Instant over transport]
      ( Long.MaxValue )

    // Construct in an explicit chronometry from its raw tick value (grounding code uses
    // `Instant.of[Unix]` with epoch milliseconds; `monotonic` uses `Instant.of[Monotonic]` with
    // nanoseconds).
    def of[transport](ticks: Long): Instant over transport =
      Universal.cast[Instant over transport](ticks)

    // Construct in the import-selected default chronometry.
    def apply(millis: Long)(using ambient: Chronometry.Ambient): Instant over ambient.Transport =
      Universal.cast[Instant over ambient.Transport](millis)

    inline given underlying: [transport] => Underlying[Instant over transport, Long] = !!

    // Generic interop: an instant on any timeline abstracts to/from an epoch `Long` (the `Long` is
    // tagged with the transport, not reinterpreted — conversion between timelines is `.over`).
    given generic: [transport]
    =>  (Instant over transport) is Abstractable & Instantiable across Instants to Long from Long =

      new Abstractable with Instantiable:
        type Self = Instant over transport
        type Origin = Long
        type Result = Long
        type Domain = Instants
        def apply(long: Long): Self = Universal.cast[Self](long)
        def genericize(instant: Self): Long = raw(instant)

    inline given orderable: [transport] => (Instant over transport) is Orderable:
      inline def compare
        ( inline left:        Instant over transport,
          inline right:       Instant over transport,
          inline strict:      Boolean,
          inline greaterThan: Boolean )
      :   Boolean =

        if left.long == right.long then !strict else (left.long < right.long) ^ greaterThan

    given comparable: [transport] => (Instant over transport) is Comparable =
      Universal.cast[(Instant over transport) is Comparable](Comparable.long)

    // Arithmetic converts a `Duration` (seconds) to the timeline's own ticks via its `Resolution`,
    // so it works whatever the resolution (milliseconds for `Unix`/`Tai`, nanoseconds for
    // `Monotonic`).
    private def ticks(seconds: Double, resolution: Long): Long =
      (seconds*1_000_000_000.0/resolution).toLong

    given plus: [transport, units <: Measure: Normalizable to Seconds[1]]
    =>  ( resolution: transport is Resolution )
    =>  (Instant over transport) is Addable by Quantity[units] to (Instant over transport) =
      Addable: (instant, duration) =>
        Instant.of(raw(instant) + ticks(duration.normalize.value, resolution.nanos))

    // The difference of two instants on the same timeline is a `Duration` in seconds; subtracting
    // across timelines is a type error (convert with `.over`).
    given minus: [transport]
    =>  ( resolution: transport is Resolution )
    =>  (Instant over transport) is Subtractable by (Instant over transport) to Duration =
      Subtractable: (left, right) =>
        Quantity((raw(left) - raw(right))*resolution.nanos/1_000_000_000.0)

    // What `instant.over[target]` means, for the `over` of any value (in perihelion), which is
    // the one in scope where all of Soundness is imported.
    given transferable: [transport, target]
    =>  ( from: transport is Chronometry, to: target is Chronometry )
    =>  (Instant over transport) is Transferable by target to (Instant over target) =
      new Transferable:
        type Self = Instant over transport
        type Operand = target
        type Result = Instant over target

        def transfer(instant: Instant over transport): Instant over target =
          Instant.of(to.fromTai(from.toTai(raw(instant))))

    // Never found: it says why two instants are not subtracted. See `diagnosis`.
    @scala.annotation.internal.diagnostic
    transparent inline given unsubtracted: [left, right]
    =>  (Instant over left) is Subtractable by (Instant over right) =
      ${
          aviation.diagnosis.unsubtracted
            [left, right, (Instant over left) is Subtractable by (Instant over right)]
       }

    given minusDuration: [transport, units <: Measure: Normalizable to Seconds[1]]
    =>  ( resolution: transport is Resolution )
    =>  (Instant over transport) is Subtractable by Quantity[units] to (Instant over transport) =
      Subtractable: (instant, duration) =>
        Instant.of(raw(instant) - ticks(duration.normalize.value, resolution.nanos))

  extension [transport](instant: Instant over transport)
    def long: Long = raw(instant)

    // Re-interpret this instant on another timeline, composing through TAI.
    def over[target](using from: transport is Chronometry, to: target is Chronometry)
    :   Instant over target =

      Instant.of(to.fromTai(from.toTai(raw(instant))))

    @targetName("to")
    infix def ~ (that: Instant over transport): Period[Instant over transport] =
      Period(instant, that)

    infix def in (using RomanCalendar, transport is Chronometry)(timezone: Timezone): Moment =
      val unix = instant.over[Unix].long
      val seconds: Long = Math.floorDiv(unix, 1000L)
      val offset: Int = timezone.zone.at(seconds).offset

      // The time on the clock, in seconds since the start of 1970, as though it showed UT.
      val local: Long = seconds + offset

      // The Julian day straight from the day counted from 1970: total, and the same day
      // whatever calendar is contextual.
      val date = Date.julianDay((Math.floorDiv(local, 86400L) + 2440588L).toInt)
      val second: Int = Math.floorMod(local, 86400L).toInt
      val nanos: Int = Math.floorMod(unix, 1000L).toInt*1000000

      val time = (second/3600, second/60%60, second%60).absolve match
        case (Base24(hour), Base60(minute), Base60(second)) =>
          Clockface(hour, minute, second, nanos)

      // During a fall-back overlap the same wall-clock time occurs twice; if this instant uses the
      // post-transition (later) offset, it is the second occurrence — record that so grounding the
      // `Moment` back to an `Instant` round-trips instead of silently picking the earlier offset.
      val laterOffset: Boolean = timezone.zone.resolve(local) match
        case Tzdb.Resolution.Overlap(_, after) => after == offset
        case _                                 => false

      Moment(date, time, timezone, if laterOffset then Occurrence.Second else Occurrence.First)

    def timestamp(using RomanCalendar, transport is Chronometry, Timezone): Timestamp =
      in(summon[Timezone]).timestamp

  extension (duration: Duration)
    def from[transport](instant: Instant over transport)(using resolution: transport is Resolution)
    :   Period[Instant over transport] =

      val ticks = (duration.value*1_000_000_000.0/resolution.nanos).toLong
      Period(instant, Instant.of(raw(instant) + ticks))
