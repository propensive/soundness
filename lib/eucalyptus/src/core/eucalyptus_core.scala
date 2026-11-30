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
package eucalyptus

import scala.language.experimental.pureFunctions

import anticipation.*
import aviation.*
import fulminate.*
import gossamer.*
import prepositional.*
import spectacular.*

package logFormats:
  given textLevelLogFormat: Log.Level is Showable =
    case Log.Level.Fine => t"FINE"
    case Log.Level.Info => t"INFO"
    case Log.Level.Warn => t"WARN"
    case Log.Level.Fail => t"FAIL"

  given timestampedLogFormat: [event: Communicable] => event is Inscribable in Text =
    (event, level, timestamp) =>
      t"${timestampText(timestamp)} [$level] ${event.communicate}\n"

  given untimestampedLogFormat: [event: Communicable] => event is Inscribable in Text =
    (event, level, timestamp) => t"[$level] ${event.communicate}\n"

// The time a record was logged, as the timestamped formats write it: the date and the time of
// day to the millisecond, in the system's timezone, as `2026-11-04 09:30:00.250`. The text has
// the same width for every time, which `ansiTimestampedLogFormat` relies on to indent.
private[eucalyptus] def timestampText(millis: Long): Text =
  import calendars.gregorianCalendar
  import dateFormats.iso8601DateFormat, timeFormats.iso8601MillisecondsTimeFormat

  val moment: Moment = Instant.of[Unix](millis) in Timezone.system()

  t"${moment.date} ${moment.time}"

// Runs `lambda` with logging of `event` suppressed, regardless of any ambient `LogSink`s. The
// silent
// `event is Loggable` is supplied directly to the block, so (as a lexically-scoped given) it takes
// precedence over the companion-scoped `Loggable.fanOut`.
def mute[event](using erased void: Void)[result](lambda: (event is Loggable) ?=> result): result =
  val silent: event is Loggable = new Loggable:
    type Self = event
    def log(level: Log.Level, timestamp: Long, event: => event): Unit = ()

  lambda(using silent)

package logging:
  // A silent logger; imported explicitly (`import logging.silentLogging`) it outranks the
  // companion-scoped `Loggable.fanOut`, suppressing all logging for the file.
  given silentLogging: [event] => ((event is Loggable)^{}) = Loggable.silent[event]
