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

import java.util.concurrent.locks as jucl

import scala.compiletime.asMatchable
import scala.language.experimental.pureFunctions

object Strand:
  // The strand handle of an eagerly-completed task (`Supervisor.Javascript`): by construction
  // the task ran to completion at `fork` time, so joining is immediate, interruption has
  // nothing to cancel, and — since such a strand is never parked — unparking is empty. A
  // single object: on a single-threaded platform the calling strand is always the same one,
  // and `Promise`'s waiter-set semantics only need identity to coincide.
  case object Eager extends Strand:
    def interrupt(): Unit = ()
    def join(): Unit = ()
    def unpark(): Unit = ()

  // A handle on a thread has the thread's own number, so that two handles on one thread,
  // however they were obtained, are one waiter of a `Promise`.
  //
  // The number is asked for as `getId`, which Java 19 deprecates for `threadId`: Android and
  // Scala.js have only the older name, and it is the same number wherever there are both.
  final class Threaded(val thread: Thread) extends Strand:
    @scala.annotation.nowarn("cat=deprecation")
    override val serial: Long = thread.getId()
    def interrupt(): Unit = thread.interrupt()
    def join(): Unit = thread.join()
    def unpark(): Unit = jucl.LockSupport.unpark(thread)

  // The numbers of the strands which are not threads: negative, so that none is a thread's.
  private val serials: java.util.concurrent.atomic.AtomicLong =
    java.util.concurrent.atomic.AtomicLong(0L)

  private[parasite] def next(): Long = serials.decrementAndGet()

// The abstract handle on a unit of execution forked by a `Supervisor`: the minimal surface that
// supervision (`Worker.cancel`) and wakeup (`Promise`) require. On the JVM it wraps a `Thread`; an
// event-loop supervisor (Wasm/WASIp3) would implement it over a run-queue entry. `unpark` lives
// here rather than on `Supervisor` because the wake side of a `Promise` (`fulfill`/`offer`/
// `cancel`) runs with no `Monitor` in scope, possibly on a foreign strand: a strand must be
// self-wakeable.
trait Strand:
  // The number by which a `Promise` knows this strand among those waiting for it: two handles
  // with one number are one waiter.
  val serial: Long = Strand.next()

  def interrupt(): Unit   // request cancellation of the strand
  def join(): Unit        // block until the strand has terminated
  def unpark(): Unit      // release the strand from a `Supervisor.park`
