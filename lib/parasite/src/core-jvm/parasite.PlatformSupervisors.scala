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

import anticipation.*
import nomenclature.*
import vacuous.*

import Async.nominative

// Whether this virtual machine has Loom's virtual threads, which is a fixed property of it and so
// is asked once, with a thread which does nothing, rather than of every fork. Two answers are
// "no", and only they are kept: an `UnsupportedOperationException` from a JVM which has the
// method but not the feature, and a `NoSuchMethodError` from Android, whose `Thread` has no such
// method. Anything else (an `OutOfMemoryError`, say) propagates and the question is asked again,
// so a passing failure cannot pin the process to platform threads.
private[parasite] object Loom:
  lazy val available: Boolean =
    try
      Thread.ofVirtual().nn.start: () => ()
      true
    catch
      case error: UnsupportedOperationException => false
      case error: NoSuchMethodError             => false

// The supervisors which differ by platform, mixed into `object Supervisor` so that they are
// `Supervisor.Virtual`, `Supervisor.Adaptive` and `Supervisor.Pooled` on every platform. This is
// the JVM's: its virtual threads come from Loom, and Scala Native compiles twins (in
// `core-native`) which fork platform threads instead, since there is no Loom on native. Nor is
// there on Android, which runs this source: there each of the three does as its Scala Native
// twin does, since `Virtual` is a request for cheap concurrency, honoured with the cheapest
// there is.
private[parasite] trait PlatformSupervisors extends anticipation.Durable:
  this: Supervisor.type^ =>

  object Virtual extends ThreadSupervisor uses PlatformSupervisors.this:
    def name: Name[Async] = n"virtual"

    def fork(name: () => Optional[Text])(block: => Unit): Strand =
      if Loom.available then Strand.Threaded(Thread.ofVirtual().nn.start{ () => block }.nn)
      else Platform.fork(name)(block)

  object Adaptive extends ThreadSupervisor uses PlatformSupervisors.this:
    def name: Name[Async] = n"adaptive"

    def fork(name: () => Optional[Text])(block: => Unit): Strand = Virtual.fork(name)(block)

  // The JVM pooling supervisor: its carriers are virtual threads, so a task which blocks its
  // carrier costs nothing more than a parked virtual thread, and a burst of blocked tasks grows
  // the pool without occupying platform threads. Without Loom its carriers are platform threads.
  object Pooled extends Supervisor.Pooling:
    def name: Name[Async] = n"pooled"

    protected def spawn(runnable: Runnable^): Thread =
      if Loom.available then Thread.ofVirtual().nn.start(runnable).nn else
        val thread = new Thread(runnable)
        thread.start()
        thread
