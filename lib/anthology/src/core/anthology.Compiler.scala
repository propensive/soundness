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
package anthology

import ambience.*
import anticipation.*
import contingency.*
import denominative.*
import digression.*
import fulminate.*
import gossamer.*
import hellenism.*
import parasite.*
import prepositional.*
import rudiments.Atomic
import rudiments.reverse
import turbulence.*
import vacuous.*
import zephyrine.*

object Compiler:
  enum Importance derives Discernible:
    case Info, Warning, Error

  // CompilerError → Compiler.Error
  case class Error()(using Diagnostics)
  extends fulminate.Error(137, 3, 0)(m"there was a problem with the compiler configuration")

  object Event:
    given communicable: Event is Communicable =
      case Start              => m"starting compilation"
      case CompilerCrash      => m"the compiler crashed"
      case Notice(diagnostic) => m"the compiler emitted a diagnostic: $diagnostic"
      case Running(arguments) => m"running the compiler with arguments ${arguments.join(t" ")}"

    // Relays a compiler's diagnostics onto the toolchain's own event channel, so a build watching
    // one path's events sees compilation and linking alike. Compile edges install this for the
    // duration of a compile, since a `Tool` is given the link channel and the compilers speak
    // their own.
    // Capture-polymorphic over the link channel's own capabilities, so the relay honestly carries
    // whatever the toolchain's channel captures.
    def relay[cap^](using linkEvents: (Link.Event is Loggable)^{cap})
    :   (Event is Loggable)^{cap, scala.caps.any} =

      new Loggable:
        type Self = Event

        def log(level: Log.Level, timestamp: Long, event: => Event): Unit =
          linkEvents.log(level, timestamp, Link.Event.Message(event.communicate.text))

  enum Event:
    case Start extends Event, Log.Compiler
    case CompilerCrash extends Event, Log.Compiler
    case Notice(diagnostic: Text) extends Event, Log.Compiler
    case Running(arguments: List[Text]) extends Event, Log.Compiler

  object Process:
    // One element of the live update feed: a diagnostic or a progress tick, in
    // arrival order across the compilation.
    enum Update:
      case Noticed(notice: Notice)
      case Progressed(progress: Progress)

  // `version` is the version of the compiler that ran, so a completed compilation can report what
  // produced its output without the caller keeping the compiler in hand.
  class Process(val version: Text):
    // Cleared by `abort` on the caller's thread and polled by the compiler thread through its
    // progress callback, so it is atomic: a plain field would let the compiler miss the abort.
    private val continuing: Atomic[Boolean] = Atomic(true)

    private val completion: Promise[Result] = Promise()
    private val relay: Relay[Process.Update] = Relay()

    // The compiler's task writes these while the caller, on its own thread, reads them: a
    // process is returned before its compilation has finished. So each is an atomic cell, as
    // `continuing` is; a plain field would let the caller read a count or a list of notices
    // which the compiler had long since moved on from.
    private val compilation: Atomic[Optional[Task[Unit]]] = Atomic(Unset)
    private val errorCount: Atomic[Int] = Atomic(0)
    private val warningCount: Atomic[Int] = Atomic(0)
    // Newest-first; reversed by the `notices` accessor.
    private val noticeList: Atomic.Ref[List[Notice]] = Atomic.Ref(Nil)

    def put(notice: Notice): Unit =
      noticeList.since(notice :: _)
      relay.put(Process.Update.Noticed(notice))

      notice.importance match
        case Importance.Error   => errorCount.since(_ + 1)
        case Importance.Warning => warningCount.since(_ + 1)
        case _                  => ()

    def put(progress: Progress): Unit =
      relay.put(Process.Update.Progressed(progress))

    def put(result: Result): Unit = completion.offer(result)

    // Settles the process when its compiler ends with `error`, whatever it is. A result is
    // owed for a fatal error too (a `StackOverflowError`, which a compiler raises on deeply
    // nested code when its thread has an ordinary stack, or a `LinkageError`), or `complete()`
    // would wait for ever. An interruption is asserted again once the result is in, so that
    // a task which was cancelled finds that it was.
    private[anthology] def crash(error: Throwable): Unit =
      completion.offer(Result.Crash(error.stackTrace))

      error match
        case error: InterruptedException => Thread.currentThread.nn.interrupt()
        case _                           => ()

    def put(task: Task[Unit]): Unit = compilation() = task
    def errors: Int = errorCount()
    def warnings: Int = warningCount()

    def complete()(using Monitor)
      ( using Tactic[Async.Error], (Event is Loggable)^ )
    :   Result =

      try completion.await() finally
        safely(compilation().let(_.await()))
        safely(relay.stop())

    def abort(): Unit = continuing() = false
    def cancelled: Boolean = !continuing()
    private[anthology] def continue: Boolean = continuing()

    // The live update feed: a single-owner, separation-checked pull endpoint over the
    // relay, whose refill blocks for the first update and then drains whatever else has
    // arrived into the same window. Claim it once; consume element-wise with
    // `updates.records`. It ends when the compilation completes (`complete` stops the
    // relay), so a claim after completion replays the whole feed and then ends.
    def updates(using Buffering)
    :   (Stream[Array[Process.Update]^{}] over Credit)^ =

      relay.stream

    // The diagnostics reported so far, oldest first: a strict snapshot for post-hoc
    // inspection, complete once `complete()` has returned. Live consumers should prefer
    // `updates`.
    def notices: List[Notice] = noticeList().reverse

  enum Result derives Discernible:
    case Failure
    case Success
    case Crash(error: StackTrace)

  case class Progress(complete: Double, stage: Text)

  object Notice:
    // Another place a notice concerns, and what it has to do with it: where the name which
    // was not found had been defined, or which of two definitions the other one is.
    case class Related(file: Text, span: Optional[Span], message: Text) derives Discernible

    // One change to a source: the text which is to stand where `span` is.
    case class Edit(file: Text, span: Span, replacement: Text) derives Discernible

    // Edits which would mend what a notice reports, under the title the compiler gives them.
    case class Fix(title: Text, edits: List[Edit]) derives Discernible

  // A diagnostic the compiler reported. `code` is its bolt code, `↯/p.1.7`, where the compiler
  // gives it one: Proscala does, for an error or a warning, under `-Zbolt-codes`
  // (`scalacOptions.boltCodes`). `related` and `fixes` are what the Scala compiler says of the
  // other places a diagnostic concerns and of how it may be mended; the others give none.
  case class Notice
    ( importance: Importance,
      file:       Text,
      message:    Text,
      span:       Optional[Span],
      markup:     Optional[Text]           = Unset,
      code:       Optional[fulminate.Bolt] = Unset,
      related:    List[Notice.Related]     = Nil,
      fixes:      List[Notice.Fix]         = Nil )
  derives Discernible

trait Compiler:
  // The version of the compiler this drives, as the compiler itself reports it (`3.9.0-p16`,
  // `25.0.4`, `2.4.10`): what a build records as the tool that produced an output, and what
  // its memoization key must include so that a rebuild misses when the compiler changes.
  def version: Text

  def apply
    ( classpath: LocalClasspath )
    [ path: Abstractable across Paths to Text ]
    ( sources: Map[Text, Text], out: path )
    ( using System, Monitor )
  :   Compiler.Process logs Compiler.Event raises Compiler.Error
