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
package parasite

import java.lang as jl

import scala.caps
import scala.language.experimental.pureFunctions

import anticipation.*
import nomenclature.*
import prepositional.*
import rudiments.*
import Async.nominative
import abstractables.epochMillisecondsAbstractable

object Timeout:
  // The action runs on the watchdog task, so, like any task body, it may capture only shared
  // capabilities.
  def apply[duration: Abstractable across Durations to Long](timeout0: duration)
    ( action: ->{caps.any.only[anticipation.Durable]} Unit )
    ( using monitor: Monitor^, probate: Probate.Shared )
  :   Timeout^{action, monitor, probate} =

    val timeout = timeout0.generic/1_000_000L

    // The timeout's own watchdog task is supervised bookkeeping recreated on each `reset`; its
    // handle is held only to cancel it, never returned.
    def process(expiry: Atomic[Long]): (Task[Unit] & Cancellable)^{action, monitor, probate} =
      task(n"timeout"):
        // The deadline is given up only if it is still the one which was seen to have passed:
        // a nudge which moves it in between is honoured, and the wait goes on.
        var expired = false

        while !expired do
          val deadline = expiry()

          if jl.System.currentTimeMillis < deadline then snooze(deadline)
          else expired = expiry.replace(deadline, Long.MinValue)

        action
        relent()

    // As for `Task.apply`: the declared result tracks the retained capabilities; the
    // instance's own fresh capability is laundered.
    // [construction-fresh] new Timeout instance laundered at factory
    caps.unsafe.unsafeAssumePure(new Timeout(timeout, process))


// A shared capability: a timeout is nudged from whichever task sees activity — every
// connection handler of a server, say — and its state is an atomic deadline.
class Timeout private
  ( duration: Long,
    makeProcess: Atomic[Long] ->{caps.any.only[anticipation.Durable]}
                   (Task[Unit] & Cancellable)^{caps.any.only[anticipation.Durable]} )
extends anticipation.Durable:
  private val expiry: Atomic[Long] = Atomic(jl.System.currentTimeMillis + duration)

  // [synchronized] written only by the call to `reset` which re-armed the deadline, one at a
  // time; volatile, so that the next such call cancels the watchdog this one started
  @scala.caps.unsafe.untrackedCaptures @volatile
  private var process: (Task[Unit] & Cancellable)^{caps.any.only[anticipation.Durable]} =
    makeProcess(expiry)

  def alive: Boolean = expiry() != Long.MinValue

  // A deadline which has passed is not moved: a timeout which has fired stays fired, however
  // late a nudge arrives, until it is reset.
  def nudge(): Unit =
    val next: Long = jl.System.currentTimeMillis + duration
    expiry.since(deadline => if deadline == Long.MinValue then deadline else next).unit

  // Of several calls, the one which takes the deadline out of its fired state starts the new
  // watchdog.
  def reset(): Unit =
    if expiry.replace(Long.MinValue, jl.System.currentTimeMillis + duration) then
      process.cancel()
      process = makeProcess(expiry)
