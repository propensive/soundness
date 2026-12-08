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

import errorDiagnostics.stackTracesDiagnostics
import logFormats.untimestampedLogFormat
import probates.cancelProbate
import strategies.throwUnsafely
import threads.platformThreads

import scala.unsafeExceptions.canThrowAny

import java.util.concurrent as juc

object Tests extends Suite("logging", m"Eucalyptus tests"):

  // A `Writable` that captures each formatted line into a blocking queue, so a test can `take` the
  // exact lines the asynchronous writer produced without depending on timing.
  case class Capture(queue: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue())

  object Capture:
    given writable: Capture is Writable by Text = (capture, stream) =>
      zephyrine.chain(Universal.cast[(Stream[Text] over Credit)^](Universal.cast[AnyRef](stream)))
      . each(capture.queue.put)

  // A `Writable` that `raise`s a `Truncation.Error` for each line, to exercise the typed `handle` path.
  case class Failing()

  object Failing:
    given writable: (streamCut: Emit[Truncation.Error])
    =>  ((Failing is Writable by Text)^{streamCut}) =
      (failing, stream) =>
        zephyrine.chain(Universal.cast[(Stream[Text] over Credit)^](Universal.cast[AnyRef](stream)))
        . each(_ => raise(Truncation.Error(0.b)))

  // An event enum whose cases carry *different* categories. Because the marker traits are
  // transparent, `Log.info(Signal.Net(…))` is typed at the general `Signal`, so the concrete case's
  // category is known only at runtime — exactly what a category-filtered `Logger` must test.
  enum Signal:
    case Net(text: Text) extends Signal, Log.Network
    case Fs(text: Text) extends Signal, Log.Filesystem

  object Signal:
    given communicable: Signal is Communicable =
      case Net(text) => m"net: $text"
      case Fs(text)  => m"fs: $text"

  def run(): Unit =
    test(m"A Warn-threshold logger drops Fine and Info but keeps Warn and Fail"):
      supervise:
        val capture = Capture()
        // The test logger is this test's single owner; no aliased writer.
        // [construction-fresh] fresh test Logger instance laundered as given
        given Logger[Any, Message] = scala.caps.unsafe.unsafeAssumePure(Logger(capture, level = Log.Level.Warn))
        Log.fine(m"alpha")
        Log.info(m"beta")
        Log.warn(m"gamma")
        Log.fail(m"delta")
        List(capture.queue.take(), capture.queue.take())

    . assert(_ == List(t"[WARN] gamma\n", t"[FAIL] delta\n"))

    // The timestamped format against the JDK's own rendering of the same instant in the same
    // zone, which is what it was once made with.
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

    test(m"A timestamp is the same width for every time"):
      List(0L, 1_705_320_000_007L, 1_721_044_800_250L, 4_102_444_799_999L).map: millis =>
        timestamped(millis).length

    . assert(_ == List(37, 37, 37, 37))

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

    test(m"Two loggers in scope both receive the message"):
      supervise:
        val first = Capture()
        val second = Capture()
        // The test logger is this test's single owner; no aliased writer.
        // [construction-fresh] fresh test Logger instance laundered as given
        given firstLog: Logger[Any, Message] = scala.caps.unsafe.unsafeAssumePure(Logger(first))
        // The test logger is this test's single owner; no aliased writer.
        // [construction-fresh]
        given secondLog: Logger[Any, Message] = scala.caps.unsafe.unsafeAssumePure(Logger(second))
        Log.info(m"hello")
        List(first.queue.take(), second.queue.take())

    . assert(_ == List(t"[INFO] hello\n", t"[INFO] hello\n"))

    test(m"A write failure is handled by an enclosing handler"):
      supervise:
        val errors: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

        handle:
          case Truncation.Error(_) => errors.put(t"cut")
        . protect:
            // The test logger is this test's single owner; no aliased writer.
            // [construction-fresh] fresh test Logger instance laundered as given
            given Logger[Any, Message] = scala.caps.unsafe.unsafeAssumePure(Logger(Failing()))
            Log.info(m"trigger")
            errors.take()

    . assert(_ == t"cut")

    test(m"A category-filtered logger records only events in its categories"):
      supervise:
        val capture = Capture()
        // The test logger is this test's single owner; no aliased writer.
        // [construction-fresh] fresh test Logger instance laundered as given
        given Logger[Any, Message] = scala.caps.unsafe.unsafeAssumePure(Logger(capture, categories = Set(Log.Network)))
        Log.info(Signal.Net(t"a"))
        Log.info(Signal.Fs(t"b"))
        capture.queue.take()

    . assert(_ == t"[INFO] net: a\n")

    test(m"A logger with no categories records events of every category"):
      supervise:
        val capture = Capture()
        // The test logger is this test's single owner; no aliased writer.
        // [construction-fresh] fresh test Logger instance laundered as given
        given Logger[Any, Message] = scala.caps.unsafe.unsafeAssumePure(Logger(capture))
        Log.info(Signal.Net(t"a"))
        Log.info(Signal.Fs(t"b"))
        List(capture.queue.take(), capture.queue.take())

    . assert(_ == List(t"[INFO] net: a\n", t"[INFO] fs: b\n"))
