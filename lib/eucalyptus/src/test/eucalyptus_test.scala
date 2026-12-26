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

  // A `Writable` that `raise`s a `Truncation.Error` for each line, and handles it itself. A
  // logger's writer runs on the logger's daemon for the rest of the program, so it may capture
  // only what is `Durable`: a handler of its caller's is not, and it brings its own (#2899).
  case class Failing(errors: juc.LinkedBlockingQueue[Text])

  object Failing:
    given writable: Failing is Writable by Text =
      (failing, stream) =>
        handle:
          case Truncation.Error(_) => failing.errors.put(t"cut")
        . protect:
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
        given Logger[Any, Message] = (Logger(capture, level = Log.Level.Warn))
        Log.fine(m"alpha")
        Log.info(m"beta")
        Log.warn(m"gamma")
        Log.fail(m"delta")
        List(capture.queue.take(), capture.queue.take())

    . assert(_ == List(t"[WARN] gamma\n", t"[FAIL] delta\n"))

    def timestamped(millis: Long): Text =
      logFormats.timestampedLogFormat[Message].formatter(m"hello", Log.Level.Info, millis)

    test(m"A timestamp is the same width for every time"):
      List(0L, 1_705_320_000_007L, 1_721_044_800_250L, 4_102_444_799_999L).map: millis =>
        timestamped(millis).length

    . assert(_ == List(37, 37, 37, 37))

    test(m"Two loggers in scope both receive the message"):
      supervise:
        val first = Capture()
        val second = Capture()
        given firstLog: Logger[Any, Message] = (Logger(first))
        given secondLog: Logger[Any, Message] = (Logger(second))
        Log.info(m"hello")
        List(first.queue.take(), second.queue.take())

    . assert(_ == List(t"[INFO] hello\n", t"[INFO] hello\n"))

    // The old shape of the test below: a writer which raises through a handler of its
    // caller's. The logger's daemon would keep that handler for the rest of the program.
    test(m"A writer capturing its caller's handler cannot make a logger"):
      demilitarize:
        case class Leaky()

        given leaky: (streamCut: Emit[Truncation.Error]) => ((Leaky is Writable by Text)^{streamCut}) =
          (leaky, stream) => ()

        def attempt(using Emit[Truncation.Error], Monitor, Probate): Logger[Any, Message] =
          Logger(Leaky())
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"Durable")))

    test(m"A write failure is handled by the writer's own handler"):
      supervise:
        val errors: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()
        given Logger[Any, Message] = (Logger(Failing(errors)))
        Log.info(m"trigger")
        errors.take()

    . assert(_ == t"cut")

    test(m"A category-filtered logger records only events in its categories"):
      supervise:
        val capture = Capture()
        given Logger[Any, Message] = (Logger(capture, categories = Set(Log.Network)))
        Log.info(Signal.Net(t"a"))
        Log.info(Signal.Fs(t"b"))
        capture.queue.take()

    . assert(_ == t"[INFO] net: a\n")

    test(m"A logger with no categories records events of every category"):
      supervise:
        val capture = Capture()
        given Logger[Any, Message] = (Logger(capture))
        Log.info(Signal.Net(t"a"))
        Log.info(Signal.Fs(t"b"))
        List(capture.queue.take(), capture.queue.take())

    . assert(_ == List(t"[INFO] net: a\n", t"[INFO] fs: b\n"))
