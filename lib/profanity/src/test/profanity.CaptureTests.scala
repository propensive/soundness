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
package profanity

import soundness.*

import logging.silentLogging
import strategies.throwUnsafely

// `interactive` lends the raw-mode tty session to its block as a `Terminal` capability, and
// capture checking confines it to that block: raw mode and stdin are torn down in the
// method's `finally`, so nothing may retain the session past it.
object CaptureTests extends Suite("terminal-capture", m"Terminal confinement tests"):
  def run(): Unit =
    test(m"the Terminal capability cannot be returned from interactive"):
      demilitarize:
        def attempt(using Console, Monitor, Probate, Environment, Every[Terminal.Feature])
        :   Terminal =
          interactive(summon[Terminal])
      . map(_.message)
    . assert(!_.nil)

    // The closures call a method on the terminal: selecting a PURE field (like `events`)
    // discharges the capability path under capture checking, so only a use that charges the
    // terminal itself demonstrates confinement.
    test(m"a closure over the Terminal cannot escape interactive"):
      demilitarize:
        def attempt(using Console, Monitor, Probate, Environment, Every[Terminal.Feature])
        :   () => Int =
          interactive(() => summon[Terminal].knownColumns)
    . assert(!_.nil)

    test(m"the Terminal cannot be stashed in an outer variable"):
      demilitarize:
        def attempt(using Console, Monitor, Probate, Environment, Every[Terminal.Feature]): Unit =
          var stash: () => Unit = () => ()
          interactive:
            stash = () => { summon[Terminal].knownColumns; () }
    . assert(!_.nil)

    // The event iterator drains the terminal's own relay, so it is confined with the terminal
    // (#2900): it was once typed as a pure value, which could leave the block and be shared.
    test(m"the event iterator can be read inside interactive"):
      demilitarize:
        def attempt(using Console, Monitor, Probate, Environment, Every[Terminal.Feature]): Unit =
          interactive: terminal ?=>
            val events = terminal.eventIterator()
            events.next()
            ()
      . map(_.message.tt)
    . assert(_ == Nil)

    test(m"the event iterator cannot be returned from interactive"):
      demilitarize:
        def attempt(using Console, Monitor, Probate, Environment, Every[Terminal.Feature])
        :   murmuration.Iterator[Terminal.Event] =
          interactive(summon[Terminal].eventIterator())
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"outlives its scope")))

    test(m"the event iterator cannot be asked of a read-only Terminal"):
      demilitarize:
        def attempt(terminal: Terminal): Unit =
          terminal.eventIterator()
          ()
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"read-only")))
