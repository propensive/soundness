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

// The supervisors which differ by platform, mixed into `object Supervisor` so that they are
// `Supervisor.Virtual`, `Supervisor.Adaptive` and `Supervisor.Pooled` on every platform. This is
// the JVM's: its virtual threads come from Loom, and Scala Native compiles twins (in
// `core-native`) which fork platform threads instead, since there is no Loom on native.
private[parasite] trait PlatformSupervisors extends anticipation.Durable:
  this: Supervisor.type^ =>

  object Virtual extends ThreadSupervisor:
    def name: Name[Async] = n"virtual"

    def fork(name: () => Optional[Text])(block: => Unit): Strand =
      Strand.Threaded(Thread.ofVirtual().nn.start{ () => block }.nn)

  object Adaptive extends ThreadSupervisor uses PlatformSupervisors.this:
    def name: Name[Async] = n"adaptive"

    // Virtual-thread support is a deterministic property of the JVM, so it is probed once with
    // a no-op thread rather than trial-forked per task. A dedicated probe means a transient
    // failure (e.g. OutOfMemoryError) on a real fork cannot mis-pin the process to platform
    // threads: only `UnsupportedOperationException` — the deterministic outcome — is cached;
    // anything else propagates and the probe is retried on the next fork.
    private lazy val virtual: Boolean =
      try
        Thread.ofVirtual().nn.start: () => ()
        true
      catch case error: UnsupportedOperationException => false

    def fork(name: () => Optional[Text])(block: => Unit): Strand =
      if virtual then Virtual.fork(name)(block) else Platform.fork(name)(block)

  // The JVM pooling supervisor: its carriers are virtual threads, so a task which blocks its
  // carrier costs nothing more than a parked virtual thread, and a burst of blocked tasks grows
  // the pool without occupying platform threads.
  object Pooled extends Supervisor.Pooling:
    def name: Name[Async] = n"pooled"
    protected def spawn(runnable: Runnable^): Thread = Thread.ofVirtual().nn.start(runnable).nn
