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

import scala.annotation.tailrec

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gossamer.*
import murmuration.to
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

// The IANA Time Zone Database, as values: what its source files say of a time zone, and what
// follows from it, with nothing asked of the platform. A `Tzdb.Zone` is the specification of
// one time zone, as the database writes it: a succession of eras, each with a standard
// offset from UT, the rules which say when its clocks change, and the form its abbreviations
// take. It can be read from the database's own text (`Tzdb.Database`), or written out in
// code, and either way it answers the same questions: what the offset is at an instant, and
// which instants a time on the clock stands for.
//
// The calculation follows the database's own compiler, `zic`, step for step, so that it gives
// what a compiled zone gives. The suite holds it to that: for every zone of the release in
// `res/core/aviation/tzdb`, every transition from 1800 to 2100 is compared with what `zic`
// makes of the same files (`etc/update-tzdb.py`).
object Tzdb:
  // How a time of day in the database is reckoned: by the clock on the wall, daylight saving
  // time included; by the zone's standard time; or by UT.
  enum Reckoning derives Discernible:
    case Wall, Standard, Universal

  // The day of a month a rule takes effect on, or an era ends on: a day by its number; the last
  // of a weekday in the month; or the first of a weekday on or after, or the last on or before,
  // a numbered day, which may fall in the month after, or before.
  enum Day derives Discernible:
    case Exact(day: Int)
    case Last(weekday: Weekday)
    case After(weekday: Weekday, day: Int)
    case Before(weekday: Weekday, day: Int)

  // The last year of a rule which has no last year.
  val Forever: Int = Int.MaxValue

  // One line of a rule set: in each year from `from` to `to`, at `time` (in seconds after
  // midnight, which may be more than a day's worth) on `day` of `month`, the clocks are put
  // `save` seconds ahead of standard time, and the abbreviation's variable part is `letters`.
  case class Rule
    ( from:      Int,
      to:        Int,
      month:     Month,
      day:       Day,
      time:      Int,
      reckoning: Reckoning = Reckoning.Wall,
      save:      Int       = 0,
      daylight:  Boolean   = false,
      letters:   Text      = "" )

  // When an era ends: the first moment which is not part of it.
  case class Until
    ( year:      Int,
      month:     Month     = Month.Jan,
      day:       Day       = Day.Exact(1),
      time:      Int       = 0,
      reckoning: Reckoning = Reckoning.Wall )

  // A stretch of a zone's history: standard time is `offset` seconds ahead of UT, the clocks
  // follow `rules`, or, if there are none, stay `save` seconds ahead of standard time, and the
  // abbreviation is made from `format`: `%s` is a rule's letters, `%z` the offset in figures,
  // and of `GMT/BST` the first is for standard time and the second for daylight saving time.
  // The last era of a zone has no `until`.
  case class Era
    ( offset:   Int,
      format:   Text,
      rules:    List[Rule]      = Nil,
      save:     Int             = 0,
      daylight: Boolean         = false,
      until:    Optional[Until] = Unset )

  // What holds in a zone at some time: how far its clocks are ahead of UT, in seconds, whether
  // that is daylight saving time, and what the time is called.
  case class State(offset: Int, daylight: Boolean, abbreviation: Text) derives Discernible

  // An instant, in seconds since the start of 1970 in UT, and what holds from then on.
  case class Transition(instant: Long, state: State) derives Discernible

  // What a time on the clock stands for in a zone: one instant, at an offset; none, having been
  // skipped as the clocks went forward; or two, as they went back. A gap and an overlap have
  // the offset before the change, and the offset after it.
  enum Resolution derives Discernible:
    case Unique(offset: Int)
    case Gap(before: Int, after: Int)
    case Overlap(before: Int, after: Int)

  // The last year a zone's table of transitions is worked out for when it is first asked
  // anything; a later instant is answered by working further, each time.
  private val horizon: Int = 2100

  // The widest a zone's clocks have been from UT is under sixteen hours; a time on the clock
  // is looked for among what held within this many seconds of it.
  private val reach: Long = 26*3600L

  // ---- the calendar the database is written in: the proleptic Gregorian one

  private def leap(year: Int): Boolean = year%4 == 0 && (year%100 != 0 || year%400 == 0)

  private def length(year: Int, month: Int): Int =
    if month == 2 then (if leap(year) then 29 else 28)
    else if month == 4 || month == 6 || month == 9 || month == 11 then 30
    else 31

  // The days from the start of 1970 to a date.
  private def days(year: Int, month: Int, day: Int): Long =
    val shifted: Int = if month <= 2 then year - 1 else year
    val era: Int = Math.floorDiv(shifted, 400)
    val yearOfEra: Int = shifted - era*400
    val dayOfYear: Int = (153*((month + 9)%12) + 2)/5 + day - 1
    val dayOfEra: Int = yearOfEra*365 + yearOfEra/4 - yearOfEra/100 + dayOfYear
    era*146097L + dayOfEra - 719468L

  // The year an instant falls in, in UT.
  private def year(seconds: Long): Int =
    val shifted: Long = Math.floorDiv(seconds, 86400L) + 719468L
    val era: Long = Math.floorDiv(shifted, 146097L)
    val dayOfEra: Long = shifted - era*146097L
    val yearOfEra: Long = (dayOfEra - dayOfEra/1460 + dayOfEra/36524 - dayOfEra/146096)/365
    val dayOfYear: Long = dayOfEra - (365*yearOfEra + yearOfEra/4 - yearOfEra/100)
    val month: Long = (5*dayOfYear + 2)/153
    (yearOfEra + era*400 + (if month >= 10 then 1 else 0)).toInt

  // The day of the week of a day counted from the start of 1970, which was a Thursday: Monday
  // is nought, as it is the first of `Weekday`.
  private def weekday(day: Long): Int = Math.floorMod(day + 3L, 7L).toInt

  // The seconds from the start of 1970 to a time of day on a day of a month of a year, with
  // no offset applied: the moment as the clock in question would show it.
  private def occurrence(year: Int, month: Month, day: Day, time: Int): Long =
    val number: Int = month.numerical

    def seek(from: Long, wanted: Int, step: Int): Long =
      if weekday(from) == wanted then from else seek(from + step, wanted, step)

    val date: Long = day match
      case Day.Exact(day)           => days(year, number, day)

      case Day.Last(weekday) =>
        seek(days(year, number, length(year, number)), weekday.ordinal, -1)

      case Day.After(weekday, day)  => seek(days(year, number, day), weekday.ordinal, 1)
      case Day.Before(weekday, day) => seek(days(year, number, day), weekday.ordinal, -1)

    date*86400L + time

  // ---- abbreviations

  private def figures(value: Int): String =
    if value < 10 then "0"+Integer.toString(value).nn else Integer.toString(value).nn

  // An offset as `%z` writes it: `+02`, `-0330`, `+001234`.
  private def numeric(offset: Int): String =
    val size: Int = Math.abs(offset)
    val sign: String = if offset < 0 then "-" else "+"
    val hours: String = figures(size/3600)
    val minutes: Int = size/60%60
    val seconds: Int = size%60

    if seconds != 0 then sign+hours+figures(minutes)+figures(seconds)
    else if minutes != 0 then sign+hours+figures(minutes)
    else sign+hours

  private def designation(format: String, letters: String, daylight: Boolean, total: Int): Text =
    val slash: Int = Primitive.indexOf(format, '/')

    if slash >= 0
    then
      if daylight then Primitive.substring(format, slash + 1)
      else Primitive.substring(format, 0, slash)
    else
      val offset: Int = Primitive.indexOf(format, "%z")

      if offset >= 0
      then
        Primitive.substring(format, 0, offset)+numeric(total)+
          Primitive.substring(format, offset + 2)

      else
        val variable: Int = Primitive.indexOf(format, "%s")

        if variable < 0 then format
        else
          Primitive.substring(format, 0, variable)+letters+Primitive.substring(format, variable + 2)

  // ---- the transitions of a zone, as `zic` finds them

  // Where the working out of an era stands: the saving in force; whether the era's first
  // moment has yet to be given a transition of its own, and if so the offset then and the
  // abbreviation, if one is known; the transitions so far, the latest first; and what held
  // before any of them.
  private case class Progress
    ( save:    Int,
      opening: Boolean,
      offset:  Int,
      name:    Optional[Text],
      done:    List[Transition],
      initial: Optional[State] )

  private def subtracted(reckoning: Reckoning, offset: Int, save: Int): Long = reckoning match
    case Reckoning.Wall      => offset.toLong + save
    case Reckoning.Standard  => offset.toLong
    case Reckoning.Universal => 0L

  private def ended(until: Until): Long = occurrence(until.year, until.month, until.day, until.time)

  // An era whose clocks follow rules. Each year's occurrences of the rules are taken in the
  // order they happen in, the time of each depending on the saving the one before it left.
  private def ruled(era: Era, start: Long, last: Int, begun: Progress): Progress =
    val format: String = era.format

    def state(rule: Rule): State =
      val total: Int = era.offset + rule.save
      State(total, rule.daylight, designation(format, rule.letters, rule.daylight, total))

    def first(rules: List[Rule], least: Int): Int = rules match
      case rule :: rest => first(rest, if rule.from < least then rule.from else least)
      case _            => least

    def due(rules: List[Rule], year: Int, done: List[(Rule, Long)]): List[(Rule, Long)] =
      rules match
        case rule :: rest =>
          if rule.from <= year && year <= rule.to
          then due(rest, year, (rule, occurrence(year, rule.month, rule.day, rule.time)) :: done)
          else due(rest, year, done)

        case _ =>
          done.reverse

    def instant(entry: (Rule, Long), save: Int): Long =
      entry(1) - subtracted(entry(0).reckoning, era.offset, save)

    // The entry which happens first, and the rest in the order they were in.
    def earliest
      ( todo: List[(Rule, Long)],
        save: Int,
        best: (Rule, Long),
        rest: List[(Rule, Long)] )
    :   ((Rule, Long), List[(Rule, Long)]) =

      todo match
        case entry :: more =>
          if instant(entry, save) < instant(best, save)
          then earliest(more, save, entry, best :: rest)
          else earliest(more, save, best, entry :: rest)

        case _ =>
          (best, rest.reverse)

    def within(todo: List[(Rule, Long)], progress: Progress): Progress = todo match
      case head :: tail =>
        val (entry, rest) = earliest(tail, progress.save, head, Nil)
        val rule: Rule = entry(0)
        val time: Long = instant(entry, progress.save)

        val over: Boolean = era.until.lay(false): until =>
          time >= ended(until) - subtracted(until.reckoning, era.offset, progress.save)

        if over then
          if progress.name.absent && era.offset + rule.save == progress.offset
          then progress.copy(name = state(rule).abbreviation)
          else progress
        else
          val opening: Boolean = progress.opening && time != start

          if opening && time < start then
            within
              ( rest,
                progress.copy
                  ( save   = rule.save,
                    offset = era.offset + rule.save,
                    name   = state(rule).abbreviation ) )
          else
            val name: Optional[Text] =
              if opening && progress.name.absent && progress.offset == era.offset + rule.save
              then state(rule).abbreviation
              else progress.name

            val initial: Optional[State] =
              if progress.initial.absent && !rule.daylight then state(rule) else progress.initial

            within
              ( rest,
                Progress
                  ( rule.save,
                    opening,
                    progress.offset,
                    name,
                    Transition(time, state(rule)) :: progress.done,
                    initial ) )

      case _ =>
        progress

    def years(year: Int, progress: Progress): Progress =
      if year > last then progress else years(year + 1, within(due(era.rules, year, Nil), progress))

    val progress: Progress = years(first(era.rules, Forever), begun)

    if !progress.opening then progress else
      val daylight: Boolean = progress.offset != era.offset

      val name: Text = progress.name.or:
        designation(format, "", daylight, era.offset + progress.save)

      val state: State = State(progress.offset, daylight, name)

      progress.copy
        ( opening = false,
          done    = Transition(start, state) :: progress.done,
          initial = if progress.initial.absent && !daylight then state else progress.initial )

  // Every transition of a succession of eras, through the year `last`, in the order they were
  // found in, the latest first; and what held before any of them.
  private def expand(eras: List[Era], last: Int): (Optional[State], List[Transition]) =
    def recur
      ( todo:    List[Era],
        opening: Boolean,
        start:   Long,
        done:    List[Transition],
        initial: Optional[State] )
    :   (Optional[State], List[Transition]) =

      todo match
        case era :: rest =>
          def next(save: Int): Long = era.until.lay(0L): until =>
            ended(until) - subtracted(until.reckoning, era.offset, save)

          if era.rules.nil then
            val total: Int = era.offset + era.save
            val name: Text = designation(era.format, "", era.daylight, total)
            val state: State = State(total, era.daylight, name)

            if opening
            then recur(rest, true, next(era.save), Transition(start, state) :: done, initial)
            else recur(rest, true, next(era.save), done, state)
          else
            val limit: Int = era.until.lay(last)(_.year)
            val begun: Progress = Progress(0, opening, era.offset, Unset, done, initial)
            val progress: Progress = ruled(era, start, limit, begun)
            recur(rest, true, next(progress.save), progress.done, progress.initial)

        case _ =>
          (initial, done)

    recur(eras, false, 0L, Nil, Unset)

  // A stable sort of transitions by their instants.
  private def sorted(transitions: List[Transition]): List[Transition] =
    def merge(left: List[Transition], right: List[Transition], done: List[Transition])
    :   List[Transition] =

      left match
        case first :: more => right match
          case second :: others =>
            if second.instant < first.instant then merge(left, others, second :: done)
            else merge(more, right, first :: done)

          case _ =>
            join(done, left)

        case _ =>
          join(done, right)

    def join(reversed: List[Transition], tail: List[Transition]): List[Transition] =
      reversed match
        case head :: rest => join(rest, head :: tail)
        case _            => tail

    def split
      ( todo: List[Transition], left: List[Transition], right: List[Transition], count: Int )
    :   (List[Transition], List[Transition]) =

      if count == 0 then (left.reverse, todo) else todo match
        case head :: rest => split(rest, head :: left, right, count - 1)
        case _            => (left.reverse, Nil)

    def size(todo: List[Transition], count: Int): Int = todo match
      case _ :: rest => size(rest, count + 1)
      case _         => count

    def sort(todo: List[Transition], count: Int): List[Transition] =
      if count < 2 then todo else
        val (left, right) = split(todo, Nil, Nil, count/2)
        merge(sort(left, count/2), sort(right, count - count/2), Nil)

    sort(transitions, size(transitions, 0))

  // What `zic` leaves of the transitions it has found: one which, by the clock, is no later
  // than the one before it takes that one's place, and one which changes nothing is dropped.
  private def settled(transitions: List[Transition], initial: State): List[Transition] =
    def recur(todo: List[Transition], kept: List[Transition]): List[Transition] = todo match
      case next :: rest => kept match
        case last :: before =>
          val prior: Int = before match
            case earlier :: _ => earlier.state.offset
            case _            => initial.offset

          if next.instant + last.state.offset <= last.instant + prior
          then recur(rest, Transition(last.instant, next.state) :: before)
          else if last.state != next.state then recur(rest, next :: kept)
          else recur(rest, kept)

        case _ =>
          recur(rest, next :: Nil)

      case _ =>
        kept.reverse

    recur(transitions, Nil)

  // A zone's transitions through some year, held so that what holds at an instant is found
  // by halving.
  //
  // The transitions are reached by their place, with `Sequence.at`, as a search by halving
  // must: each place is between bounds which begin as nought and the count of them.
  private final class Table
    ( val initial: State, val transitions: Sequence[Transition], val end: Long ):
    val count: Int = Sequence.size(transitions)

    // How many transitions have happened by an instant.
    def passed(instant: Long): Int =
      def recur(low: Int, high: Int): Int =
        if low >= high then low else
          val middle: Int = (low + high)/2

          if Sequence.read(transitions, middle).instant <= instant then recur(middle + 1, high)
          else recur(low, middle)

      recur(0, count)

    // What holds after so many transitions.
    def state(passed: Int): State =
      if passed == 0 then initial else Sequence.read(transitions, passed - 1).state

    // The instant the state after so many transitions begins at, and the one it ends at.
    def begins(passed: Int): Long =
      if passed == 0 then Long.MinValue else Sequence.read(transitions, passed - 1).instant

    def ends(passed: Int): Long =
      if passed >= count then Long.MaxValue else Sequence.read(transitions, passed).instant

  private def table(eras: List[Era], last: Int): Table =
    val (found, unordered) = expand(eras, last)
    val ordered: List[Transition] = sorted(unordered.reverse)

    val initial: State = found.or:
      ordered match
        case first :: _ => first.state
        case _          => State(0, false, "")

    Table
      ( initial,
        settled(ordered, initial).to[Sequence],
        days(last + 1, 1, 1)*86400L )

  // ---- a zone, as the database would write it

  private val monthNames: String = "JanFebMarAprMayJunJulAugSepOctNovDec"
  private val weekdayNames: String = "MonTueWedThuFriSatSun"

  private def monthName(month: Month): String =
    Primitive.substring(monthNames, 3*month.ordinal, 3*month.ordinal + 3)

  private def weekdayName(weekday: Weekday): String =
    Primitive.substring(weekdayNames, 3*weekday.ordinal, 3*weekday.ordinal + 3)

  // A length of time as the database writes one: `2:00`, `-0:01:15`, `25:00`.
  private def span(seconds: Int): String =
    val size: Int = Math.abs(seconds)
    val base: String = Integer.toString(size/3600).nn+":"+figures(size/60%60)
    val whole: String = if size%60 == 0 then base else base+":"+figures(size%60)
    if seconds < 0 then "-"+whole else whole

  private def dayName(day: Day): String = day match
    case Day.Exact(day)           => Integer.toString(day).nn
    case Day.Last(weekday)        => "last"+weekdayName(weekday)
    case Day.After(weekday, day)  => weekdayName(weekday)+">="+Integer.toString(day).nn
    case Day.Before(weekday, day) => weekdayName(weekday)+"<="+Integer.toString(day).nn

  private def reckoned(time: Int, reckoning: Reckoning): String = reckoning match
    case Reckoning.Wall      => span(time)
    case Reckoning.Standard  => span(time)+"s"
    case Reckoning.Universal => span(time)+"u"

  // A saving: it is daylight saving time if there is any, unless a last letter says otherwise.
  private def saved(save: Int, daylight: Boolean): String =
    if daylight == (save != 0) then span(save)
    else if daylight then span(save)+"d"
    else span(save)+"s"

  // A rule, as the fields which follow the name of its set on a `Rule` line.
  private def fields(rule: Rule): String =
    val last: String =
      if rule.to == Forever then "max"
      else if rule.to == rule.from then "only"
      else Integer.toString(rule.to).nn

    val letters: String = if rule.letters.length == 0 then "-" else rule.letters

    Integer.toString(rule.from).nn + " " + last + " - " + monthName(rule.month) + " " +
      dayName(rule.day) + " " + reckoned(rule.time, rule.reckoning) + " " +
      saved(rule.save, rule.daylight) + " " + letters

  // The rule sets of a zone's eras, each once, in the order they are first used. A set has no
  // name in a `Zone`, and is told from another by what its rules are: the text is those,
  // written out, and two eras whose rules are the same have the same set.
  private[aviation] def sets(zone: Zone): List[(Text, List[Rule])] =
    def recur(eras: List[Era], found: List[(Text, List[Rule])]): List[(Text, List[Rule])] =
      eras match
        case era :: rest =>
          val key: Text = signature(era.rules)

          if era.rules.nil || found.exists(_(0) == key) then recur(rest, found)
          else recur(rest, (key, era.rules) :: found)

        case _ =>
          found.reverse

    recur(zone.eras, Nil)

  private[aviation] def signature(rules: List[Rule]): Text = rules.map(fields(_)).join("\n")

  // The lines which define a zone, as the database would have them: a `Rule` line for each
  // rule of each set its eras follow, and a `Zone` line, continued for each era after the
  // first. The sets are named `A`, `B` and so on, since a `Zone` does not keep the names the
  // database gives them. `Database.zone` reads the lines back as the same zone.
  private def written(zone: Zone): Text =
    val found: List[(Text, List[Rule])] = sets(zone)

    def named(key: Text, todo: List[(Text, List[Rule])], index: Int): String = todo match
      case (other, _) :: rest =>
        if other == key then Character.toString('A' + index).nn else named(key, rest, index + 1)

      case _ =>
        "-"

    def rules(todo: List[(Text, List[Rule])], index: Int, done: List[Text]): List[Text] =
      todo match
        case (_, set) :: rest =>
          val name: String = Character.toString('A' + index).nn

          rules
            ( rest,
              index + 1,
              set.map { rule => ("Rule "+name+" "+fields(rule)) }.reverse + done )

        case _ =>
          done.reverse

    def until(until: Until): String =
      " " + Integer.toString(until.year).nn + " " + monthName(until.month) + " " +
        dayName(until.day) + " " + reckoned(until.time, until.reckoning)

    def era(era: Era): String =
      val policy: String =
        if !era.rules.nil then named(signature(era.rules), found, 0)
        else if era.save == 0 && !era.daylight then "-"
        else saved(era.save, era.daylight)

      span(era.offset)+" "+policy+" "+era.format+era.until.lay("")(until(_))

    def eras(todo: List[Era], first: Boolean, done: List[Text]): List[Text] = todo match
      case next :: rest =>
        val start: String = if first then "Zone "+zone.name+" " else "     "
        eras(rest, false, (start+era(next)) :: done)

      case _ =>
        done.reverse

    (rules(found, 0, Nil) + eras(zone.eras, true, Nil)).join("\n")

  object Zone:
    // A zone is inspected as its definition, in the database's own notation.
    given inspectable: Zone is Inspectable = written(_)

  // The specification of one time zone: its name, and its eras, the earliest first.
  case class Zone(name: Text, eras: List[Era]):
    private lazy val known: Table = table(eras, horizon)

    private def covering(instant: Long): Table =
      if instant < known.end - reach then known else table(eras, year(instant) + 2)

    // What holds at an instant, in seconds since the start of 1970 in UT.
    def at(instant: Long): State =
      val table: Table = covering(instant)
      table.state(table.passed(instant))

    // What a time on the clock stands for: `local` is that time, in seconds since the start of
    // 1970, counted as though the clock showed UT.
    def resolve(local: Long): Resolution =
      val table: Table = covering(local + reach)
      val low: Int = table.passed(local - reach)
      val high: Int = table.passed(local + reach)

      // The offsets of the stretches in which the time on the clock is an instant of theirs.
      def valid(index: Int, found: List[Int]): List[Int] =
        if index > high then found.reverse else
          val offset: Int = table.state(index).offset
          val instant: Long = local - offset

          if table.begins(index) <= instant && instant < table.ends(index)
          then valid(index + 1, offset :: found)
          else valid(index + 1, found)

      // The change the time on the clock was skipped by.
      def skipped(index: Int): Resolution =
        if index > high then Resolution.Unique(table.state(low).offset) else
          val before: Int = table.state(index - 1).offset
          val after: Int = table.state(index).offset
          val change: Long = table.begins(index)

          if change + before <= local && local < change + after then Resolution.Gap(before, after)
          else skipped(index + 1)

      valid(low, Nil) match
        case only :: Nil     => Resolution.Unique(only)
        case first :: second => Resolution.Overlap(first, last(second, first))
        case _               => skipped(low + 1)

    private def last(offsets: List[Int], otherwise: Int): Int = offsets match
      case only :: Nil  => only
      case _ :: rest    => last(rest, otherwise)
      case _            => otherwise

    // The transitions at or after `from` and before `until`, and what holds just before the
    // first of them.
    def transitions(from: Long, until: Long): (State, List[Transition]) =
      val table: Table = covering(until)
      val low: Int = table.passed(from - 1)
      val high: Int = table.passed(until - 1)

      def recur(index: Int, done: List[Transition]): List[Transition] =
        if index <= low then done
        else recur(index - 1, Sequence.read(table.transitions, index - 1) :: done)

      (table.state(low), recur(high, Nil))

  // ---- the database's own text

  object Database:
    // The files of a release which define its zones and its links.
    val files: List[Text] =
      List
        ( "africa", "antarctica", "asia", "australasia", "etcetera", "europe",
          "northamerica", "southamerica", "backward" )

    // The release this version of Soundness was built with, read from where the platform keeps
    // resources. A platform which keeps none, as Scala.js does not, has a database of no zones:
    // a zone written as `tz"Europe/London"` is constructed by the code it expands to, and needs
    // none.
    lazy val bundled: Database = load(TzdbResources.read(_))

    // The release whose files `read` gives, each by its name.
    private[aviation] def load(read: Text => Optional[Text]): Database =
      val sources: List[Text] = files.map(read(_)).compact
      val version: Optional[Text] = read("version").let(_.trim)
      val database: Database = unsafely(parse(sources))
      Database(version, database.zones, database.links)

    given default: Database = bundled

    // Every zone of the release this compiler has, made part of the program: its lines, less
    // their comments, are constants of the code this expands to, and are read when it runs.
    // It is for a platform which keeps no resources, where a zone must be found by a name
    // known only as the program runs, and it is 155 kB of text; a program which names its
    // zones as `tz"…"` literals needs none of it. To have it found wherever a database is
    // wanted, give it: `given Tzdb.Database = Tzdb.Database.embedded`.
    inline def embedded: Database = ${aviation.internal.tzdbEmbedded}

    // For `embedded`, which passes the release's own lines: the gate asserts they are those.
    def unsafeRead(version: Text, pieces: List[Text])(using erased unsafe: Unsafe): Database =
      val database: Database = unsafely(parse(List(pieces.join)))
      Database(version, database.zones, database.links)

    // The lines of a release which say anything, without their comments, in pieces
    // of about `size` characters, each of whole lines: a class file holds a constant of no
    // more than 65535 bytes.
    private[aviation] def condensed(read: Text => Optional[Text], size: Int): List[Text] =
      val builder: java.lang.StringBuilder = java.lang.StringBuilder()

      def lines(source: String, start: Int, done: List[Text]): List[Text] =
        if start >= source.length then done else
          val ending: Int = Primitive.indexOf(source, '\n', start)
          val end: Int = if ending < 0 then source.length else ending
          val comment: Int = Primitive.indexOf(source, '#', start)
          val cut: Int = if comment >= 0 && comment < end then comment else end
          val kept: String = Primitive.stripTrailing(Primitive.substring(source, start, cut))

          if kept.length > 0 then builder.append(kept).nn.append('\n')

          if builder.length >= size then
            val piece: Text = scala.Universal.toString(builder)
            builder.setLength(0)
            lines(source, end + 1, piece :: done)
          else
            lines(source, end + 1, done)

      def recur(todo: List[Text], done: List[Text]): List[Text] = todo match
        case file :: rest =>
          recur(rest, read(file).lay(done) { text => lines(text, 0, done) })

        case _ =>
          if builder.length > 0 then scala.Universal.toString(builder) :: done else done

      recur(files, Nil).reverse

    // A zone, from lines which define it as the database would: what a zone's `inspect` gives.
    def zone(name: Text, source: Text): Zone raises Tzdb.Error =
      parse(List(source)).zone(name).or:
        abort(Tzdb.Error(Tzdb.Error.Reason.BadName(name), 0))

    private val months: List[String] =
      List
        ( "January", "February", "March", "April", "May", "June", "July", "August", "September",
          "October", "November", "December" )

    private val weekdays: List[String] =
      List("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")

    // An era as it is written, before the rules it names are known.
    private case class Draft(offset: Int, policy: String, format: String, until: Optional[Until])

    // Whether a word is a keyword, or a beginning of it, in any case: the database may shorten
    // one to as little as tells it from the others.
    private def abbreviates(word: String, keyword: String): Boolean =
      word.length > 0 && word.length <= keyword.length &&
        Primitive.regionMatches(keyword, true, 0, word, 0, word.length)

    private def position(word: String, names: List[String], index: Int): Int = names match
      case name :: rest =>
        if abbreviates(word, name) then index else position(word, rest, index + 1)

      case _ =>
        -1

    // The words of a line, without its comment.
    private def words(line: String): List[String] =
      def recur(index: Int, start: Int, done: List[String]): List[String] =
        val ended: Boolean = index >= line.length || Primitive.codePointAt(line, index) == '#'

        val space: Boolean =
          ended || Primitive.codePointAt(line, index) == ' ' ||
            Primitive.codePointAt(line, index) == '\t'

        val found: List[String] =
          if space && start >= 0 then Primitive.substring(line, start, index) :: done else done

        if ended then found.reverse
        else if space then recur(index + 1, -1, found)
        else recur(index + 1, if start < 0 then index else start, found)

      recur(0, -1, Nil)

    def parse(sources: List[Text]): Database raises Tzdb.Error =
      def fail(reason: Tzdb.Error.Reason, line: Int): Nothing = abort(Tzdb.Error(reason, line))

      def number(word: String, line: Int): Int =
        def recur(index: Int, total: Int): Int =
          if index >= word.length then total else
            val digit: Int = Primitive.codePointAt(word, index) - '0'

            if digit < 0 || digit > 9 then fail(Tzdb.Error.Reason.BadNumber(word), line)
            else recur(index + 1, total*10 + digit)

        if word.length == 0 then fail(Tzdb.Error.Reason.BadNumber(word), line) else recur(0, 0)

      // A length of time, `h`, `h:mm` or `h:mm:ss`, which may be negative, as seconds; `-` is
      // none.
      def span(word: String, line: Int): Int =
        if word == "-" then 0 else
          val negative: Boolean = Primitive.startsWith(word, "-")

          val size: String =
            if negative || Primitive.startsWith(word, "+")
            then Primitive.substring(word, 1)
            else word

          val first: Int = Primitive.indexOf(size, ':')
          val second: Int = if first < 0 then -1 else Primitive.indexOf(size, ':', first + 1)

          def part(from: Int, to: Int): Int =
            // A fraction of a second is not kept.
            val text: String = Primitive.substring(size, from, to)
            val point: Int = Primitive.indexOf(text, '.')
            number(if point < 0 then text else Primitive.substring(text, 0, point), line)

          val seconds: Int =
            if first < 0 then part(0, size.length)*3600
            else if second < 0 then part(0, first)*3600 + part(first + 1, size.length)*60
            else
              part(0, first)*3600 + part(first + 1, second)*60 + part(second + 1, size.length)

          if negative then -seconds else seconds

      // A time of day, and how it is reckoned: a last letter says, and the wall clock is meant
      // where there is none.
      def moment(word: String, line: Int): (Int, Reckoning) =
        val last: Int = if word.length == 0 then 0 else Primitive.codePointAt(word, word.length - 1)
        def rest: String = Primitive.substring(word, 0, word.length - 1)

        if last == 's' then (span(rest, line), Reckoning.Standard)
        else if last == 'u' || last == 'g' || last == 'z'
        then (span(rest, line), Reckoning.Universal)
        else if last == 'w' then (span(rest, line), Reckoning.Wall)
        else (span(word, line), Reckoning.Wall)

      // An amount the clocks are put forward by, and whether that is daylight saving time:
      // it is if there is any, unless a last letter says otherwise.
      def saving(word: String, line: Int): (Int, Boolean) =
        val last: Int = if word.length == 0 then 0 else Primitive.codePointAt(word, word.length - 1)
        def rest: String = Primitive.substring(word, 0, word.length - 1)

        if last == 's' then (span(rest, line), false)
        else if last == 'd' then (span(rest, line), true)
        else
          val amount: Int = span(word, line)
          (amount, amount != 0)

      def month(word: String, line: Int): Month =
        val index: Int = position(word, months, 0)
        if index < 0 then fail(Tzdb.Error.Reason.UnparsableDate, line) else Month.fromOrdinal(index)

      def weekday(word: String, line: Int): Weekday =
        val index: Int = position(word, weekdays, 0)

        if index < 0 then fail(Tzdb.Error.Reason.UnparsableDate, line)
        else Weekday.fromOrdinal(index)

      def day(word: String, line: Int): Day =
        val after: Int = Primitive.indexOf(word, ">=")
        val before: Int = Primitive.indexOf(word, "<=")

        if Primitive.startsWith(word, "last") then
          Day.Last(weekday(Primitive.substring(word, 4), line))
        else if after > 0 then
          Day.After
            ( weekday(Primitive.substring(word, 0, after), line),
              number(Primitive.substring(word, after + 2), line) )
        else if before > 0 then
          Day.Before
            ( weekday(Primitive.substring(word, 0, before), line),
              number(Primitive.substring(word, before + 2), line) )
        else
          Day.Exact(number(word, line))

      def rule(fields: List[String], line: Int): (Text, Rule) = fields match
        case name :: from :: to :: _ :: in :: on :: at :: save :: letters :: _ =>
          val first: Int = number(from, line)

          val last: Int =
            if abbreviates(to, "maximum") then Forever
            else if abbreviates(to, "only") then first
            else number(to, line)

          val (time, reckoning) = moment(at, line)
          val (amount, daylight) = saving(save, line)
          val variable: Text = if letters == "-" then "" else letters

          ( name,
            Rule
              ( first, last, month(in, line), day(on, line), time, reckoning, amount, daylight,
                variable ) )

        case _ =>
          fail(Tzdb.Error.Reason.UnexpectedRule, line)

      def until(fields: List[String], line: Int): Optional[Until] = fields match
        case year :: in :: on :: at :: _ =>
          val (time, reckoning) = moment(at, line)
          Until(number(year, line), month(in, line), day(on, line), time, reckoning)

        case year :: in :: on :: _ => Until(number(year, line), month(in, line), day(on, line))
        case year :: in :: _       => Until(number(year, line), month(in, line))
        case year :: _             => Until(number(year, line))
        case _                     => Unset

      def draft(fields: List[String], line: Int): Draft = fields match
        case offset :: policy :: format :: rest =>
          Draft(span(offset, line), policy, format, until(rest, line))

        case _ =>
          fail(Tzdb.Error.Reason.BadZoneInfo(fields), line)

      val rules: Registry[Text, List[Rule]] = Registry()
      val drafts: Registry[Text, List[Draft]] = Registry()
      val links: Registry[Text, Text] = Registry()

      // The lines of one source: `zone` is the zone whose eras are still being read, which is
      // one whose last era so far says when it ends.
      @tailrec
      def read(lines: List[Text], number: Int, zone: Optional[Text]): Unit = lines match
        case line :: rest =>
          val fields: List[String] = words(line)

          def era(name: Text, fields: List[String]): Optional[Text] =
            val made: Draft = draft(fields, number)
            drafts(name) = made :: drafts.fetch(name, Nil)
            if made.until.present then name else Unset

          // The zone still being read after this line. The lines of a source are a long
          // list, and are gone through without the stack growing.
          val next: Optional[Text] = fields match
            case Nil =>
              zone

            case keyword :: tail =>
              if zone.present then era(zone.or(""), fields)
              else if abbreviates(keyword, "Rule") then
                val (name, made) = rule(tail, number)
                rules(name) = made :: rules.fetch(name, Nil)
                Unset
              else if abbreviates(keyword, "Zone") then
                tail match
                  case name :: fields => era(name, fields)
                  case _              => fail(Tzdb.Error.Reason.UnexpectedZoneInfo, number)
              else if abbreviates(keyword, "Link") then
                tail match
                  case target :: name :: _ =>
                    links(name) = target
                    Unset

                  case _ =>
                    fail(Tzdb.Error.Reason.UnexpectedLink, number)
              else
                Unset

          read(rest, number + 1, next)

        case _ =>
          ()

      sources.each: source => read(source.cut("\n"), 1, Unset)

      // A fixed saving is written where a rule set would be named, and is told from a name by
      // beginning as a number does.
      def fixed(policy: String): Boolean =
        policy == "-" || policy.length > 0 && {
          val first: Int = Primitive.codePointAt(policy, 0)
          first >= '0' && first <= '9' || (first == '-' || first == '+') && policy.length > 1
        }

      def era(made: Draft): Era =
        if fixed(made.policy) then
          val (amount, daylight) = saving(made.policy, 0)
          Era(made.offset, made.format, Nil, amount, daylight, made.until)
        else
          val named: List[Rule] = rules.fetch(made.policy, Nil).reverse
          if named.nil then fail(Tzdb.Error.Reason.UnknownRules(made.policy), 0)
          Era(made.offset, made.format, named, 0, false, made.until)

      val zones: Map[Text, Zone] = Map.build[Text, Zone]: map =>
        drafts.each: (name, made) => map(name) = Zone(name, made.reverse.map(era(_)))

      Database(Unset, zones, links.snapshot())

  // The time zones of a release of the database: each zone by its name, and each other name
  // which stands for one.
  case class Database(version: Optional[Text], zones: Map[Text, Zone], links: Map[Text, Text]):

    // The name of the zone a name stands for, which is itself if it is a zone's.
    def canonical(name: Text): Optional[Text] =
      def recur(name: Text, steps: Int): Optional[Text] =
        if zones.at(name).present then name
        else if steps > 8 then Unset
        else links.at(name).let(recur(_, steps + 1))

      recur(name, 0)

    // The zone a name stands for, under that name.
    def zone(name: Text): Optional[Zone] = canonical(name).let: target =>
      zones.at(target).let: found => if target == name then found else Zone(name, found.eras)

  // TzdbError → Tzdb.Error
  object Error:
    given communicable: Reason is Communicable =
      case Reason.CouldNotParseTime(time) => m"could not parse time $time"
      case Reason.UnexpectedRule          => m"unexpected rule"
      case Reason.UnexpectedLink          => m"unexpected link"
      case Reason.UnexpectedZoneInfo      => m"unexpected zone info"

      case Reason.BadZoneInfo(line) =>
        m"bad zone information: ${line.join("[", "   ", "]")}"

      case Reason.BadName(name)           => m"the name $name is not valid"
      case Reason.UnparsableDate          => m"the date could not be parsed"

      case Reason.NoTzdbFile(name) =>
        m"the zonefile $name could not be found on the classpath"

      case Reason.BadNumber(text)         => m"$text is not a number"
      case Reason.UnknownRules(name)      => m"no rules are called $name"

    enum Reason(val number: Int) extends Clarification:
      case CouldNotParseTime(time: Text) extends Reason(1)
      case UnexpectedRule extends Reason(2)
      case UnexpectedLink extends Reason(3)
      case UnexpectedZoneInfo extends Reason(4)
      case UnparsableDate extends Reason(5)
      case BadZoneInfo(line: List[Text]) extends Reason(6)
      case BadName(name: Text) extends Reason(7)
      case NoTzdbFile(name: Text) extends Reason(8)
      case BadNumber(text: Text) extends Reason(9)
      case UnknownRules(name: Text) extends Reason(10)

  case class Error(reason: Tzdb.Error.Reason, line: Int)(using Diagnostics)
  extends fulminate.Error(73, 6, reason.number)
    ( m"the timezone could not be parsed at line $line: $reason" )
