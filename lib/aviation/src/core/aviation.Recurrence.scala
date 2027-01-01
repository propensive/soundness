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
import contingency.*
import cosmopolite.Locale, cosmopolite.languages.{de, en, es, fr}
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import quantitative.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

// A recurrent event in the ISO 8601 "repeating interval" form `R[n]/<start>/<period>`: an event at
// `start` that repeats every `period` (an ISO duration). `repetitions` is the count of occurrences
// (`Unset` is unbounded, ISO's `R/`); the occurrences are `start`, `start + period`,
// `start + 2·period`, … The period's type is preserved so it adds correctly — `1*Month` honours
// calendar months, `8*Hour` is a fixed physical span — so a recurrence is typed by its point
// (`Topic`, via `of`) and its period (`Operand`, via `by`): a `Recurrence of Date by (Timespan of
// Month.type)`.
object Recurrence:
  // The result of a `rec"…"` literal: an ISO 8601 repeating interval whose start type follows the
  // literal's precision (the period is tagged with the Gregorian month radix so it adds correctly).
  type Literal =
    (Recurrence of Date by (Timespan of Month.type)) |
      (Recurrence of Timestamp by (Timespan of Month.type)) |
      (Recurrence of Moment by (Timespan of Month.type))

  def apply[point, span](start: point, period: span, repetitions: Optional[Int] = Unset)
  :   Recurrence of point by span =

    Impl(start, period, repetitions)

  private case class Impl[point, span](start: point, period: span, repetitions: Optional[Int])
  extends Recurrence:
    type Topic = point
    type Operand = span

  given encodable: [point: Encodable in Text, span <: Timespan]
  =>  (Recurrence of point by span) is Encodable in Text =

    recurrence =>
      val number = recurrence.repetitions.lay(""): repetitions => repetitions.show

      val period: Timespan = recurrence.period
      t"R$number/${recurrence.start.encode}/${period.encode}"

  // The ISO 8601 repeating-interval form, as `encodable` produces, but built from the point's and
  // the period's own inspections rather than their encodings — so it is available for any point
  // type which can be inspected, and asks for none of the `Locale` context the `Showable`s do.
  given inspectable
  :   [ point: Inspectable, span <: Timespan, recurrence <: (Recurrence of point by span) ]
  =>  recurrence is Inspectable =

    recurrence =>
      val number = recurrence.repetitions.lay(""): repetitions => repetitions.show
      val period: Timespan = recurrence.period
      t"R$number/${recurrence.start.inspect}/${period.inspect}"

  // A natural-language description, e.g. "every 2 weeks, 5 times from <start>". `.encode` is the
  // ISO wire form; `.show` is for people. Each language is a `Vernacular`, gated on its `Locale`.
  given englishShowable: [point: Showable, span <: Timespan] => Locale[en]
  =>  (Recurrence of point by span) is Showable =
    r => Vernacular.english.recurrence(r.period, r.repetitions, r.start.show)

  given frenchShowable: [point: Showable, span <: Timespan] => Locale[fr]
  =>  (Recurrence of point by span) is Showable =
    r => Vernacular.french.recurrence(r.period, r.repetitions, r.start.show)

  given germanShowable: [point: Showable, span <: Timespan] => Locale[de]
  =>  (Recurrence of point by span) is Showable =
    r => Vernacular.german.recurrence(r.period, r.repetitions, r.start.show)

  given spanishShowable: [point: Showable, span <: Timespan] => Locale[es]
  =>  (Recurrence of point by span) is Showable =
    r => Vernacular.spanish.recurrence(r.period, r.repetitions, r.start.show)

  // Parsing erases the period's static radix set, so the caller names the period type they expect
  // (e.g. `decode[Recurrence of Timestamp by (Timespan of Month.type)]`); the parsed duration is
  // tagged with it. A mismatched topic mis-reads the duration, so name the one the data uses.
  given decodable: [point: Decodable in Text, topic <: Radix]
  =>  ( Tactic[Recurrence.Error], Tactic[Moment.Error], Tactic[Timespan.Error] )
  =>  (Recurrence of point by (Timespan of topic)) is Decodable in Text =

    text =>
      text.cut("/") match
        case List(repeats, start, period) =>
          val repetitions =
            if repeats == "R" then Unset else
              val digits = repeats.skip(1)

              if repeats.starts("R") && !Primitive.isEmpty(digits) &&
                digits.stdlib.forall(_.isDigit)
              then Integer.parseInt(digits)
              else abort(Recurrence.Error(text))

          val span = Universal.cast[Timespan of topic](period.as[Timespan])

          Recurrence(start.as[point], span, repetitions)

        case _ =>
          abort(Recurrence.Error(text))

  // A `Recurrence` is `Recurrent`: its occurrences are `start`, `start + period`, … bounded by
  // `repetitions` if set, otherwise infinite. The `Addable` it needs is captured here, so generic
  // `Recurrent` code (`occurrences`/`until`/`within`) works on a `Recurrence`.
  given recurrent: [point, span] => (addable: point is Addable by span to point)
  =>  ( (Recurrence of point by span) is Recurrent { type Topic = point } ) =

    sequence =>
      val all = Chain.iterate(sequence.start)(addable.add(_, sequence.period))
      sequence.repetitions.lay(all): n => all.keep(n)

  // RecurrenceError → Recurrence.Error
  case class Error(value: Text)(using Diagnostics)
  extends fulminate.Error(m"the value $value is not a valid ISO 8601 repeating interval")

trait Recurrence extends Topical, Operable:
  def start: Topic
  def period: Operand
  def repetitions: Optional[Int]
