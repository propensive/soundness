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
package soundness

export
  parasite
  . { async, Async, cancel, Cancellable, Probate, Daemon, daemon, transfer, Destruction, Fault,
      Fulfillment, Hook, intercept, Interceptable, Lane, Monitor, monitor, Observation,
      Perseverance, Promise, Relenting, relent, retry, Schedulable, Shutdown, sleep, snooze,
      Strand, supervise, Task, task, Tenacity, Threading, Timeout, Transgression,
      contain, Containment, Worker, AsyncTactic, Remedy, concurrent, concurrently }

// `Supervisor` is exported as its type alone: its companion holds the supervisors, which are
// capabilities, and a forwarder to it would be a top-level definition which retains them. A
// supervisor is chosen by importing a `Threading` from `threads`, or named as
// `parasite.Supervisor.Platform`.
type Supervisor = parasite.Supervisor

object threads extends anticipation.Durable uses parasite.threads:
  given adaptiveThreads: Threading = parasite.threads.adaptiveThreads
  given javascriptThreads: Threading = parasite.threads.javascriptThreads
  given platformThreads: Threading = parasite.threads.platformThreads
  given pooledThreads: Threading = parasite.threads.pooledThreads
  given virtualThreads: Threading = parasite.threads.virtualThreads
  export parasite.threads.stackThreads

package probates:
  export parasite.probates.{awaitProbate, cancelProbate, panicProbate}

object supervisors extends anticipation.Durable uses parasite.supervisors:
  given globalSupervisor: Supervisor = parasite.supervisors.globalSupervisor

object unsupervised extends anticipation.Durable uses parasite.unsupervised:
  given orphanMonitor: Monitor = parasite.unsupervised.orphanMonitor

package retryTenacities:
  export
    parasite.retryTenacities
    . { exponentialFiveTimesTenacity, exponentialForeverTenacity, exponentialTenTimesTenacity,
        fixedNoDelayFiveTimesTenacity, fixedNoDelayForeverTenacity, fixedNoDelayTenTimesTenacity }
