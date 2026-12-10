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
package vivisection


import contingency.*
import proscenium.*
import rudiments.*
import vacuous.*

// A revocable handle on a source-position breakpoint: the executable locations it has bound to so
// far, growing as matching classes are prepared. A frontend reads an empty list as an unverified
// breakpoint, and a binding arriving later as its verification. `clear()` removes every bound
// breakpoint and revokes the prepare request which would bind more.
class SourceBreakpoint private[vivisection] (debug: Debug, prepare: Int):
  // Bindings arrive on the dispatcher (as classes prepare) while the handle may be
  // read, bound from the registration pass, or cleared. `record` settles each race by handing
  // back any request its caller must revoke — a duplicate binding, or one that lost against
  // `clear()`.
  private val closed: Atomic[Boolean] = Atomic(false)
  private val bindings: Registry.Shared[Jdwp.Location, Int] = Registry.Shared()

  // The locations this breakpoint has bound to so far; empty while every matching class remains
  // unloaded.
  def locations: List[Jdwp.Location] = bindings(_.keys).to[List]

  def bound: Boolean = bindings(_.size) > 0

  // Whether a binding at this location would currently be admitted — the cheap pre-check which
  // spares installing a breakpoint destined for revocation.
  private[vivisection] def admits(location: Jdwp.Location): Boolean =
    !closed() && !bindings(_.defines(location))

  // Removes a binding and gives its request, in one step: of two threads, one gets it.
  private def withdraw(location: Jdwp.Location): Optional[Int] = bindings: bindings =>
    val request = bindings.at(location)
    bindings.remove(location)
    request

  // Binds `location` to `request` unless it is bound already, and says whether it was.
  private def claimed(location: Jdwp.Location, request: Int): Boolean = bindings: bindings =>
    bindings.defines(location) || { bindings(location) = request; false }

  private[vivisection] def record(location: Jdwp.Location, request: Int): Optional[Int] =
    if closed() then request
    else if claimed(location, request) then request
    else if closed() then
      // `clear` may have run between the write and this check; whichever of the two removes the
      // entry owns its revocation.
      withdraw(location)
    else
      Unset

  def clear()(using Tactic[Debugger.Error]): Unit =
    closed() = true
    debug.removePrepare(prepare)

    bindings(_.keys).each: location =>
      withdraw(location).let(debug.remove(Jdwp.EventKind.Breakpoint, _))
