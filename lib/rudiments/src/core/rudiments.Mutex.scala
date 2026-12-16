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
package rudiments

import java.util.concurrent.locks as juclo

import vacuous.*

object Mutex:
  // Something which may become true of the state a `Mutex` protects, and which threads wait for.
  // Every operation is for a thread which holds the mutex, within its block:
  //
  //     mutex:
  //       arrived.until(!queue.nil)    // wait for another thread to make it so
  //       ...
  //
  //     mutex:
  //       queue.add(item)
  //       arrived.broadcast()          // tell those waiting to look again
  //
  // Waiting gives the mutex up, however many times the thread holds it, and takes it back before
  // returning; a thread may be woken when nothing has changed, so it waits in a loop, as `until`
  // does. A virtual thread which waits releases its carrier.
  final class Condition private[rudiments] (private val condition: juclo.Condition):
    // Waits to be signalled.
    def await(): Unit = condition.await()

    // Waits to be signalled, for at most `milliseconds`: `false` if that time passed first.
    def await(milliseconds: Long): Boolean =
      condition.await(milliseconds, java.util.concurrent.TimeUnit.MILLISECONDS)

    // Waits until `predicate`, which is evaluated while holding the mutex, is true.
    inline def until(inline predicate: => Boolean): Unit = while !predicate do await()

    // Wakes one thread which is waiting.
    def signal(): Unit = condition.signal()

    // Wakes every thread which is waiting.
    def broadcast(): Unit = condition.signalAll()

class Mutex():
  private val lock: juclo.ReentrantLock = juclo.ReentrantLock()

  // `block` is not an `inline` parameter: Proscala 1.8.0 reads an inline by-name parameter back
  // from TASTy as pure, so a block capturing any tracked capability would be refused in every
  // module but this one.
  inline def apply[result](block: => result): result =
    lock.lock()
    try block finally lock.unlock()

  // A new condition of the state this mutex protects, for threads which hold it to wait on.
  def condition(): Mutex.Condition = Mutex.Condition(lock.newCondition().nn)

// A value bound to the current thread for the extent of a block. The store is a `ThreadLocal`
// over `value | Null`, so the unbound state is `null` and reads back as `Unset`; when a block
// unwinds to that state, the entry is removed rather than reset to `null`, so a pooled thread
// does not retain a stale map entry after its last binding ends.
//
// This lives beside `Mutex` rather than in `rudiments.Scoped.scala` because the compiler
// (3.9.0-p16) fails a clean build of this module as soon as package `rudiments` has a
// thirteenth compilation unit — even an empty one: the package object's `export
// rudiments.internal.{Memory, Digit}` is elaborated before `internal` is entered, and the
// import-suggestion fallback then reports cyclic references in `Atomic`. Move it out once
// that is fixed.
object Scoped:
  def apply[value](): Scoped[value] = new Scoped[value]()

class Scoped[value]():
  private val local: ThreadLocal[value | Null] = ThreadLocal()

  def apply(): Optional[value] = Optional(local.get())

  inline def apply[result](value: value)(inline block: => result): result =
    val previous: value | Null = local.get()
    local.set(value)

    try block finally if previous == null then local.remove() else local.set(previous)
