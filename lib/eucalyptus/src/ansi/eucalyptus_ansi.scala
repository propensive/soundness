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

import anticipation.*
import contingency.*
import digression.*
import escapade.*
import fulminate.*
import gossamer.*
import iridescence.*
import murmuration.{bind, map}
import prepositional.*
import spectacular.*
import symbolism.*

package logFormats:
  given teletypeableLogFormat: (palette: LogPalette) => Log.Level is Teletypeable = level =>
    val color = level match
      case Log.Level.Fine => palette.subdued
      case Log.Level.Info => palette.informative
      case Log.Level.Warn => palette.warning
      case Log.Level.Fail => palette.error

    e"${Bg(color)}[${palette.black}($Bold( ${level.show} ))]"

  private val indent = e" "*46

  given ansiTimestampedLogFormat: (palette: LogPalette) => Message is Inscribable in Teletype =
    (event, level, timestamp) =>
      insulate(timestamped(event, level, timestamp)): error =>
        e"${error.stackTrace.show}"

  private def timestamped(event: Message, level: Log.Level, timestamp: Long)(using LogPalette)
  :   Teletype =

    event.teletype.cut(t"\n").bind(_.slices(76)).absolve match
      case Nil => e""

      case head :: tail =>
        val date = dateFormat.format(java.time.Instant.ofEpochMilli(timestamp)).nn.tt
        val color = summon[LogPalette].subdued
        val first = e"$color($date) $level > $head"

        (first :: tail.map(indent+_)).join(e"", e"\n", e"\n")

type LogPalette = Palette:
  type Form = Srgb
  def error: Color in Srgb
  def informative: Color in Srgb
  def warning: Color in Srgb
  def subdued: Color in Srgb
