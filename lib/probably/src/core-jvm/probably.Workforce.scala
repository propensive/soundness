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
package probably

import java.util.concurrent as juc

import denominative.*
import proscenium.dysasymptotics.linearSize
import rudiments.*
import symbolism.*
import vacuous.*
import murmuration.to

// The threads which run what a runner queues, where its host has asked for workers. They start
// when the first job is queued, so a run which queues nothing has no threads.
private[probably] final class Workforce(count: Int):
  private val stop: Runnable = () => ()
  private val queue: juc.LinkedBlockingQueue[Runnable] = juc.LinkedBlockingQueue()
  private val mutex: Mutex = Mutex()

  // [synchronized] worker thread list var in workforce
  @scala.caps.unsafe.untrackedCaptures
  private var workers: List[Thread] = Nil

  def enqueue(job: Runnable): Unit =
    mutex { if workers.nil then workers = (0 until count).to(List).map(start(_)) }
    queue.put(job)

  private def start(index: Int): Thread =
    val name = s"probably-worker-$index"

    // Android's `Thread` has no `ofVirtual`, so a worker there is a platform thread
    val thread =
      try Thread.ofVirtual().nn.name(name).nn.unstarted{ () => work() }.nn
      catch case error: NoSuchMethodError =>
        val runnable: Runnable = () => work()
        new Thread(runnable, name)

    thread.start()
    thread

  private def work(): Unit =
    var running = true

    while running do
      val job: Runnable = queue.take().nn
      if Universal.eq(job, stop) then running = false else job.run()

  // Waits for every job which has been queued.
  def finish(): Unit =
    val running: List[Thread] = mutex { workers.also { workers = Nil } }
    running.each { _ => queue.put(stop) }
    running.each(_.join())

  // Abandons what is queued, and waits for what is in flight.
  def abandon(): Unit =
    queue.clear()
    finish()
