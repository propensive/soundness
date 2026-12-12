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

import anticipation.*
import chiaroscuro.*
import denominative.dysasymptotics.linearSize
import digression.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*
import murmuration.to

// The typed event stream a test run produces: the low-level counterpart of the `Report`
// accumulator, for consumers — a test-running tool such as fume — which render results
// themselves (as terminal output, HTML, or anything else). Events are RICH but WIRE-SAFE: every
// payload is a flat case class of scalars, `Optional`s, `List`s and `Map[Text, Text]`, so the
// whole enum derives a BinTEL schema and codec with no hand-written instances (nested sums,
// recursion, tuples and live `Exception`s are all excluded by construction). Recursive
// structures are flattened STRUCTURALLY, not pre-rendered: a stack trace becomes its cause
// chain in order, a `Juxtaposition` becomes depth-indexed rows from which a renderer can
// rebuild the tree, and a metrics `Ledger` becomes a list of labelled values. One deliberate
// simplification: a `Message`'s rope structure is rendered to `Text` at this boundary.
object TestEvent:
  object Ref:
    def of(id: Test.Id): Ref =
      def names(id: Test.Id, inner: List[Text]): List[Text] =
        val all = id.label.or(id.name.text) :: inner
        id.suite.lay(all) { suite => names(suite.id, all) }

      Ref(id.id, id.name.text, id.label, names(id, Nil), id.codepoint.source, id.codepoint.line)

  // A test's (or suite's) identity on the wire: the stable 6-hex hash, the display name, the
  // optional moniker, the full name-or-moniker path from the root suite to this entry (`path`
  // includes the entry itself, so tree reconstruction needs no other context), and the
  // declaration site.
  case class Ref
    ( id:      Text,
      name:    Text,
      moniker: Optional[Text],
      path:    List[Text],
      file:    Text,
      line:    Int ):

    // What the test is known by wherever its path and its id are all there is to go on: the
    // name its coverage is recorded under (see `Coverage`).
    def key: Text = t"${path.join(t"/")}#$id"

  case class Frame(className: Text, method: Text, file: Text, line: Optional[Int])

  // One hot method of a profile: the (demangled) class and method names and how many
  // execution samples landed in it (self time).
  case class Hotspot(className: Text, method: Text, samples: Long)

  // One component of a flattened cause chain: the outermost exception first, each with its
  // class name, rendered message and frames.
  case class TraceComponent(className: Text, message: Text, frames: List[Frame])

  object Trace:
    def of(stack: StackTrace): Trace =
      def component(stack: StackTrace): TraceComponent =
        val frames = stack.frames.map: frame =>
          Frame(frame.method.className, frame.method.method, frame.file, frame.line)

        TraceComponent(stack.className, stack.message.text, frames)

      def recur(stack: StackTrace, chain: List[TraceComponent]): List[TraceComponent] =
        stack.cause.lay((component(stack) :: chain).reverse): cause =>
          recur(cause, component(stack) :: chain)

      Trace(recur(stack, Nil))

  case class Trace(components: List[TraceComponent])

  object Outcome:
    def of(verdict: Verdict): Outcome = verdict match
      case Verdict.Pass(duration)       => Outcome(t"pass", duration, Unset)
      case Verdict.Fail(duration)       => Outcome(t"fail", duration, Unset)
      case Verdict.AspirePass(duration) => Outcome(t"aspire-pass", duration, Unset)
      case Verdict.AspireFail(duration) => Outcome(t"aspire-fail", duration, Unset)

      case Verdict.Throws(exception, duration) =>
        Outcome(t"throws", duration, Trace.of(StackTrace(exception)))

      case Verdict.CheckThrows(exception, duration) =>
        Outcome(t"check-throws", duration, Trace.of(StackTrace(exception)))

  // A verdict without its live `Exception`: the outcome vocabulary is `pass`, `fail`,
  // `throws`, `check-throws`, `aspire-pass` or `aspire-fail`, with the stack trace present for
  // the two throwing outcomes.
  case class Outcome(outcome: Text, duration: Long, stack: Optional[Trace])

  object CompareRow:
    def flatten(juxtaposition: Juxtaposition): List[CompareRow] =
      def recur(label: Text, juxtaposition: Juxtaposition, depth: Int): List[CompareRow] =
        juxtaposition match
          case Juxtaposition.Same(value) =>
            List(CompareRow(depth, label, t"same", value, value, Unset))

          case Juxtaposition.Different(left, right, difference) =>
            List(CompareRow(depth, label, t"different", left, right, difference))

          case Juxtaposition.Collation(typeName, comparison, left, right) =>
            CompareRow(depth, label, t"collation", left, right, typeName) ::
              comparison.bind[List[CompareRow], CompareRow, List[CompareRow]]:
                (entry: (Text, Juxtaposition)) => recur(entry(0), entry(1), depth + 1)

      recur(t"", juxtaposition, 0)

  // One row of a flattened `Juxtaposition`, pre-order with depth, from which the comparison
  // tree can be rebuilt: `kind` is `same`, `different` or `collation` (whose type name travels
  // in `difference`).
  case class CompareRow
    ( depth:      Int,
      label:      Text,
      kind:       Text,
      left:       Text,
      right:      Text,
      difference: Optional[Text] )

  // One intermediate value of a dissected predicate, pre-order with depth, so that the tree of
  // subexpressions can be rebuilt. `start` and `end` are offsets into the predicate's source
  // (the `source` of the `DetailDissection` it belongs to), of which `code` is that slice;
  // `kind` is `value`, or `thrown` for a subexpression which threw, whose `value` is then the
  // exception.
  case class DissectRow
    ( depth: Int,
      code:  Text,
      start: Int,
      end:   Int,
      value: Text,
      kind:  Text )

  object Coordinate:
    def of(spec: Axis.Spec, value: Axis.Value): Coordinate =
      val domain = spec.domain match
        case Axis.Domain.Discrete => t"discrete"
        case Axis.Domain.Integral => t"integral"
        case Axis.Domain.Decimal  => t"decimal"

      value match
        case Axis.Value.Discrete(label) =>
          Coordinate(spec.label, domain, spec.emergent, label, Unset, Unset)

        case Axis.Value.Integral(number) =>
          Coordinate(spec.label, domain, spec.emergent, Unset, number, Unset)

        case Axis.Value.Decimal(number) =>
          Coordinate(spec.label, domain, spec.emergent, Unset, Unset, number)

    def of(coordinates: List[(Axis.Spec, Axis.Value)]): List[Coordinate] =
      coordinates.map: (coordinate: (Axis.Spec, Axis.Value)) => of(coordinate(0), coordinate(1))

  // An axis coordinate: the `Axis.Spec` fields plus the `Axis.Value`, its enum flattened into three
  // `Optional`s of which exactly one is present, according to `domain` (`discrete`, `integral`
  // or `decimal`).
  case class Coordinate
    ( axis:     Text,
      domain:   Text,
      emergent: Boolean,
      discrete: Optional[Text],
      integral: Optional[Long],
      decimal:  Optional[Double] )

  object MetricValue:
    def of(metrics: Ledger[Metric, Double]): List[MetricValue] =
      metrics.to[List].map: (entry: (Metric, Double)) => MetricValue(entry(0).identifier, entry(1))

  // One metric of a result, keyed by the `Metric` enum case's NAME (stable across versions in
  // a way its display label is not).
  case class MetricValue(metric: Text, value: Double)

  object AxisSchedule:
    def of(schedule: Axis.Schedule): AxisSchedule =
      val domain = schedule.spec.domain match
        case Axis.Domain.Discrete => t"discrete"
        case Axis.Domain.Integral => t"integral"
        case Axis.Domain.Decimal  => t"decimal"

      AxisSchedule
        ( schedule.spec.label,
          domain,
          schedule.spec.emergent,
          schedule.values.map(_.text),
          schedule.least,
          schedule.most )

  // One axis of a scheduled test: the `Axis.Spec` fields, the labels of the values of the
  // admitted cells (`Axis.Value#text`, in first-appearance order; none for an emergent axis) and,
  // for an emergent axis with declared bounds, the least and greatest values the run will
  // produce.
  case class AxisSchedule
    ( axis:     Text,
      domain:   Text,
      emergent: Boolean,
      values:   List[Text],
      least:    Optional[Double],
      most:     Optional[Double] )

  def kindName(kind: Entry.Kind): Text = kind match
    case Entry.Kind.Check   => t"check"
    case Entry.Kind.Bench   => t"bench"
    case Entry.Kind.Stress  => t"stress"
    case Entry.Kind.Profile => t"profile"

enum TestEvent:
  // The SCHEDULE: one per test a `--list` selection admits, before anything runs, so a
  // consumer can pre-render every expected row and fill it in as results arrive. For the
  // timed kinds, `expected` estimates (from declared metadata, in nanoseconds, under any
  // `--scale` in force) how long the test will spend measuring, so a host can budget a
  // whole run before staging anything; plain checks carry no estimate. `tags` are the
  // test's declared tags and `axes` its axes with the values (or bounds) of the admitted
  // cells, from which a host can complete `tag:` terms and axis constraints.
  case TestScheduled
    ( test:     TestEvent.Ref,
      kind:     Text,
      expected: Optional[Long],
      tags:     List[Text],
      axes:     List[TestEvent.AxisSchedule] )

  case SuiteStarted(suite: TestEvent.Ref, timestamp: Long)
  case SuiteEnded(suite: TestEvent.Ref, timestamp: Long)

  // Progress only: `TestStarted`/`TestEnded` bracket a test's execution (driving a live
  // display), while `TestCompleted` carries its result and follows `TestEnded`.
  case TestStarted(test: TestEvent.Ref, timestamp: Long)
  case TestEnded(test: TestEvent.Ref, timestamp: Long)

  case TestCompleted
    ( test:        TestEvent.Ref,
      kind:        Text,
      coordinates: List[TestEvent.Coordinate],
      outcome:     TestEvent.Outcome,
      metrics:     List[TestEvent.MetricValue],
      timestamp:   Long )

  case DetailCaptures(test: TestEvent.Ref, values: Map[Text, Text])

  case DetailCompare
    ( test:     TestEvent.Ref,
      expected: Text,
      found:    Text,
      rows:     List[TestEvent.CompareRow] )

  case DetailDissection
    ( test:         TestEvent.Ref,
      source:       Text,
      rows:         List[TestEvent.DissectRow],
      reproducible: Boolean )

  case DetailMessage(test: TestEvent.Ref, message: Text)
  case DetailThrows(test: TestEvent.Ref, check: Boolean, stack: TestEvent.Trace)

  case BenchmarkRecorded
    ( test:          TestEvent.Ref,
      coordinates:   List[TestEvent.Coordinate],
      nanoseconds:   Long,
      iterations:    Long,
      runs:          Int,
      mean:          Double,
      min:           Double,
      max:           Double,
      sd:            Double,
      confidence:    Int,
      operationSize: Optional[Text],
      operationRate: Optional[Text],
      // Bytes allocated per operation across the timed batches, when the harness measured it.
      allocation:    Optional[Long],
      timestamp:     Long )

  case StrainRecorded
    ( test:        TestEvent.Ref,
      coordinates: List[TestEvent.Coordinate],
      concurrency: Int,
      operations:  Long,
      nanoseconds: Long,
      allocation:  Long,
      peakHeap:    Long,
      retained:    Long,
      gcCount:     Long,
      gcTime:      Long,
      p50:         Optional[Long],
      p90:         Optional[Long],
      p99:         Optional[Long],
      p999:        Optional[Long],
      compliance:  Optional[Double],
      sustained:   Boolean,
      timestamp:   Long )

  case HotspotsRecorded
    ( test:        TestEvent.Ref,
      coordinates: List[TestEvent.Coordinate],
      total:       Long,
      frames:      List[TestEvent.Hotspot],
      timestamp:   Long )

  case AnchorRecorded
    ( test:     TestEvent.Ref,
      axis:     Text,
      discrete: Optional[Text],
      integral: Optional[Long],
      decimal:  Optional[Double],
      compare:  Text,
      metric:   Text,
      mode:     Text )

  case NothingMatched(admitted: Int)
  case RunTerminated(error: TestEvent.Trace, active: List[TestEvent.Ref], timestamp: Long)
  case RunCompleted(passed: Boolean, timestamp: Long)
