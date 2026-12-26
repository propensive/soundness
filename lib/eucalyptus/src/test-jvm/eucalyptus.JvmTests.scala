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

import soundness.*

import java.util.concurrent as juc

// The tests which need the JVM: a timestamp is checked against the JDK's own rendering of the
// same instant in the same zone, which is what it was once made with, and only the JVM has
// `java.time`.
object JvmTests extends Suite("logging-jvm", m"Eucalyptus tests against java.time"):
  def run(): Unit =
    def expected(millis: Long): Text =
      val formatter =
        java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS").nn
        . withZone(java.time.ZoneId.systemDefault).nn

      formatter.format(java.time.Instant.ofEpochMilli(millis)).nn.tt

    def timestamped(millis: Long): Text =
      logFormats.timestampedLogFormat[Message].formatter(m"hello", Log.Level.Info, millis)

    test(m"A timestamped record has the date and time to the millisecond"):
      timestamped(1_721_044_800_250L)

    . assert(_ == t"${expected(1_721_044_800_250L)} [INFO] hello\n")

    test(m"A timestamp with no milliseconds still shows them"):
      timestamped(1_721_044_800_000L)

    . assert(_ == t"${expected(1_721_044_800_000L)} [INFO] hello\n")

    test(m"A timestamp in winter is in the zone's winter time"):
      timestamped(1_705_320_000_007L)

    . assert(_ == t"${expected(1_705_320_000_007L)} [INFO] hello\n")

    // The formatter runs on the thread which logs, so one shared between threads must be safe.
    test(m"Timestamps formatted on many threads at once are all right"):
      val wrong = juc.atomic.AtomicInteger(0)

      def worker(thread: Int): Thread =
        val task: Runnable = () =>
          var index = 0
          while index < 500 do
            val millis = 1_700_000_000_000L + thread*86_400_000L + index*1_234_567L
            val right = t"${expected(millis)} [INFO] hello\n"
            if timestamped(millis) != right then wrong.incrementAndGet()
            index += 1

        new Thread(task)

      val threads: List[Thread] = List.range(0, 8).map(worker(_))
      threads.each(_.start())
      threads.each(_.join())
      wrong.get

    . assert(_ == 0)
