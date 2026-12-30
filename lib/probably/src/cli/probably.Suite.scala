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

import java.lang as jl

import anticipation.*
import contingency.*
import fulminate.*
import gossamer.*
import hieroglyph.*
import prepositional.*
import rudiments.*
import turbulence.*
import vacuous.*

// A suite is not a main class. The compiler plugin lists every `Suite` object in the
// `META-INF/services/probably.Suite` index of the jar it compiles, and a host — the fume test
// runner — discovers suites from that index and drives each one through `invoke`, receiving
// its results as a stream of `TestEvent`s (`probably.Streamer` in the `events` module carries
// them across a classloader boundary as BinTEL frames). Nothing is rendered here.
//
// A suite has a title and an ID. The id is what a selection and a path know it by — `fume run
// html` runs `object Tests extends Suite("html", m"Honeycomb Tests")` — and it is either given,
// as a string literal, or derived from the title (`Suite(m"Honeycomb Tests")` has the id
// `honeycomb-tests`: see `Suite.derive`). A given id is also the suite's `Topic`, so that a
// method which declares tests for the suite can say so (`using Testable of "html"`); a suite
// with a derived id has the topic `Derived`, and the compiler plugin attributes the tests in
// its body to it by where they are written (see `Testable`). The plugin's index of tests,
// `META-INF/probably/tests`, is built from that.
object Suite:
  // What gives a suite declared by its title alone the topic `Derived`: the one instance fixes
  // the type parameter which nothing else in `Suite(title)` constrains.
  final class Derivation[topic]
  given derivation: Derivation[Derived] = Derivation()

  // The id derived from a title: its letters and digits in lower case, with each run of
  // anything else as one `-`, and none at either end; `suite` if that leaves nothing.
  def derive(title: Text): Text =
    val builder: TextBuilder^ = TextBuilder()

    title.s.toLowerCase.nn.foreach: char =>
      if char.alphanumeric then builder.append(char)
      else if builder.length > 0 && builder.last != '-'
      then builder.append('-')

    if builder.length > 0 && builder.last == '-' then builder.truncate(builder.length - 1)

    if builder.length == 0 then t"suite" else builder()

  // The plain-`java` entry point: a suite has no `main` (a host, normally fume, drives it through
  // `invoke`), so a repository wanting one — for CI, or for a host too old to read the jar's
  // event schema — runs its suites here, printing a line per completed test, its details, and a
  // summary, and answering the suites' status: 0 passed, 1 failures, 2 a suite threw. `main`
  // is the same, then exits with it; a test object's own `main` is `Suite.main(arguments, Tests)`.
  def run(arguments: Text, suites: (Suite[?]^)*)(using Stdio): Int =
    val passes: Atomic[Int] = Atomic(0)
    val failures: Atomic[Int] = Atomic(0)

    // What was thrown, and whatever caused it, each with the frames nearest the throw
    def thrown(trace: TestEvent.Trace): Unit =
      import proscenium.dysasymptotics.linearSize

      trace.components.each: component =>
        Out.println(t"    ${component.className}: ${component.message}")

        component.frames.keep(16).each: frame =>
          val line: Text = frame.line.lay(t"")(line => t"$line")
          Out.println(t"      at ${frame.className}.${frame.method} (${frame.file}:$line)")

    val statuses: List[Int] = suites.map: suite =>
      suite.invoke(arguments, event => event match
        case TestEvent.TestCompleted(test, _, _, outcome, _, _) =>
          // An aspiration which is not yet met is neither: the suite's status does not count it
          val passed: Boolean = outcome.outcome == t"pass" || outcome.outcome == t"aspire-pass"
          val aspired: Boolean = outcome.outcome == t"aspire-fail"
          if passed then passes.since(_ + 1) else if !aspired then failures.since(_ + 1)
          Out.println(t"[${outcome.outcome}] ${test.path.join(t" / ")}")

          outcome.stack.let(thrown(_))

        case TestEvent.DetailMessage(_, message) =>
          Out.println(t"    $message")

        case TestEvent.DetailCompare(_, expected, found, _) =>
          Out.println(t"    expected: $expected")
          Out.println(t"    found:    $found")

        case TestEvent.DetailDissection(_, _, rows, _) =>
          rows.each: row =>
            val indent: Text = ("  "*(row.depth + 2)).tt
            Out.println(t"$indent${row.code}  ${row.value}")

        case TestEvent.RunTerminated(error, _, _) =>
          Out.println(t"suite threw: ${error.components.map(_.message).join(t"; ")}")
          thrown(error)

        case _ =>
          ())

    Out.println(t"${passes()} passed, ${failures()} failed")
    statuses.fold(0)(_.max(_))

  def main(arguments: scala.Array[String], suites: (Suite[?]^)*): Unit =
    import stdios.javaLangSystemStdio, termcapDefinitions.basicTermcap

    val words: Text =
      List.from(scala.collection.immutable.ArraySeq.unsafeWrapArray(arguments)).map(_.tt).join(t" ")

    Exit(run(words, suites*)).terminate()

abstract class Suite[topic <: Label] private (key0: Text, suiteName: Message, unit: Unit)
extends Testable(suiteName, Nil, Unset, key0):
  type Topic = topic

  def this(id: topic, title: Message) = this(id.tt, title, ())

  def this(title: Message)(using Suite.Derivation[topic]) =
    this(Suite.derive(title.text), title, ())

  // A `Reporter[Report]` whose report emits every datum as a `TestEvent` through the sink,
  // with execution brackets becoming progress events — the consumer owns all presentation.
  private def eventReporter(sink: TestEvent -> Unit): Reporter[Report] =
    new Reporter[Report]:
      def report(): Report =
        val report = Report()
        report.stream(sink)
        report

      def declare(report: Report, suite: Testable): Unit = report.declare(suite)

      def fail(report: Report, error: Throwable, active: Set[Test.Id]): Unit =
        report.fail(error, active)

      def complete(report: Report): Unit = report.complete()

      override def started(report: Report, id: Test.Id, suite: Boolean): Unit =
        if !suite then
          report.emit:
            TestEvent.TestStarted(TestEvent.Ref.of(id), jl.System.currentTimeMillis)

      override def ended(report: Report, id: Test.Id, suite: Boolean): Unit =
        report.emit:
          if suite then TestEvent.SuiteEnded(TestEvent.Ref.of(id), jl.System.currentTimeMillis)
          else TestEvent.TestEnded(TestEvent.Ref.of(id), jl.System.currentTimeMillis)

      // A queued assertion is announced as the listing announces a test, so a host can show
      // the row before a worker reaches it; a plain check has no axes and no duration.
      override def scheduled(report: Report, id: Test.Id): Unit =
        report.emit:
          TestEvent.TestScheduled
            ( TestEvent.Ref.of(id),
              TestEvent.kindName(Entry.Kind.Check),
              Unset,
              id.tags.map(_.text),
              Nil )

  // How many workers this suite's queued assertions may run on, when the host queues at all
  // (`--workers=<n>`): the larger of the host's count and this. One, the default, keeps
  // declaration order; more runs assertions beside one another. Only assertions the
  // compiler has verified pure are queued (see `Test.assert`), so nothing scoped by the
  // suite's blocks can be shared between workers; effects the checker does not track —
  // raw JDK I/O, system properties, a thread-affine library — remain the suite's own
  // responsibility, and a suite that depends on their order keeps the default.
  def workers: Int = 1

  private def makeRunner(selection: Selection, sink: Optional[TestEvent -> Unit])
  :   Runner[Report] =

    val count: Int = if selection.workers > 0 then selection.workers.max(workers) else 0
    Runner(selection, count)(using sink.lay(Reporter.report)(eventReporter(_)))

  // A suite is run from whichever thread its host calls it on, so its current runner is kept
  // in an atomic cell.
  val runner0: Atomic.Ref[Runner[Report]] = Atomic.Ref(makeRunner(Selection.all, Unset))

  // Inline, so every summons reads the CURRENT runner: a memoized alias would keep the first
  // runner a suite ever saw, which is wrong for a suite invoked more than once in one
  // classloader — by a host running several suites through one loader, or by another suite
  // that invokes this one as a nested suite before the host invokes it on its own.
  inline given runner: Runner[Report] = runner0()

  // A pure `Testable` view of this suite rather than `this`: the suite itself captures its
  // runner and deferred test blocks, so it is a capability, which `Testable`'s pure type
  // (rightly) forbids. `Testable` equality is structural (name and parent), so the view is
  // interchangeable with the suite wherever tests are grouped or reported.
  private val testableView: Testable of topic = Testable.of[topic](suiteName, Unset, Unset, key0)
  given testable: Testable of topic = testableView

  def run(): Unit

  def apply()(using runner: Runner[Report]): Unit =
    runner0() = runner
    runner.suite(testableView, run())

  // Runs the suite with an EVENT SINK and RETURNS the exit status — 0 = passed, 1 = failures,
  // 2 = the suite threw — instead of terminating the JVM, so a host can invoke suites
  // in-process without each one bringing the process down. A host may invoke any number of
  // suites, any number of times, through ONE classloader: the per-run state in `runner0` is
  // replaced on every invocation and never memoized (see `runner`), which `Streamer.reentrant`
  // advertises to hosts that must also handle suites built before this was so. The arguments
  // are selection terms, newline-separated in one `Text` (a term can
  // never contain a newline), the empty `Text` meaning none. The report still accumulates
  // (for `passed` and selection accounting), but every result leaves as a `TestEvent`
  // through `sink`, ending with `RunCompleted`. A `--list` selection emits one
  // `TestScheduled` per admitted test — the run's schedule, with each test's REAL `Ref`
  // (full path segments, file and line), which no text format could carry unambiguously
  // (test and suite names may contain any character).
  final def invoke(arguments: Text, sink: TestEvent -> Unit): Int =
    val selection = Selection.parse(arguments.cut(t"\n").filter(_ != t""))

    if selection.listOnly then
      runner0() = makeRunner(selection, sink)

      try
        runner.suite(testableView, run())

        runner.listed.each: scheduled =>
          sink:
            TestEvent.TestScheduled
              ( TestEvent.Ref.of(scheduled.id),
                TestEvent.kindName(scheduled.kind),
                scheduled.expected,
                scheduled.tags.map(_.text),
                scheduled.axes.map(TestEvent.AxisSchedule.of(_)) )

        0
      catch case Survivable(error) => 2
    else
      runner0() = makeRunner(selection, sink)

      try
        runner.suite(testableView, run())
        // The traversal is done; the queued assertions, if any, are not. `passed` is decided
        // by `complete` from what has been recorded, so every worker finishes first.
        runner.drain()
        if runner.admitted == 0 && !selection.trivial then sink(TestEvent.NothingMatched(0))
        runner.complete()
        if runner.report.passed then 0 else 1

      catch case Survivable(error) =>
        runner.terminate(error)
        2
