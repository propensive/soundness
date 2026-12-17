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
package sedentary

import java.lang as jl

import scala.collection.mutable as scm
import scala.quoted.*

import ambience.*
import anthology.*
import anticipation.*
import contingency.*
import digression.*
import fulminate.*
import galilei.*
import gossamer.*
import hellenism.*
import jacinta.*
import parasite.*
import prepositional.*
import probably.{Entry, *}
import serpentine.*
import superlunary.*
import vacuous.*

import systems.javaBaseSystem

object Stress:
  object Search:
    // At most this many windows are spent probing around the peak, and as many again looking
    // for the knee; halving a factor-of-two bracket down to the 6% tolerance takes four.
    val MaxProbes: Int = 12

    // A count whose throughput is within this fraction of the best is as good as the best: on
    // a curve which flattens out, the search reports the smallest such count, the knee.
    val Plateau: Double = 0.05

    // How many times the search starts again from its re-measurements, when they show that the
    // peak it found was a lucky window.
    val Restarts: Int = 2

    enum Phase derives Discernible:
      case Ascent, Boundary, Peak, Knee, Confirmation, StepDown, Done

  // Chooses the worker count for each window of a `Stress` measurement, from the outcome of the
  // windows before it. It runs inside the measurement JVM, called from the staged loop, and is
  // kept out of the quote so that the search can be tested without staging anything.
  //
  // Every search begins with an ascent, doubling the worker count from `start`:
  //
  //  - Without an SLO, the ascent is the whole of a plain sweep. It stops at `cap`, or at a
  //    window which ran out of memory or spent more than half its time collecting garbage.
  //  - With an SLO, the ascent stops at the first window that misses the compliance target,
  //    and the boundary between the largest compliant and the smallest non-compliant count is
  //    then binary-searched to about 12%. The largest compliant count is confirmed over an
  //    extended window, stepping down about 12% at a time, up to three times, if it fails.
  //
  // With `refine`, the search looks for the optimum count: the smallest one whose throughput
  // is within `Plateau` (5%) of the highest. On a curve with a sharp peak, that is the peak; on
  // one which flattens out, it is the knee, where adding workers stops paying. After the ascent
  // (and, with an SLO, the boundary search), it works in two stages, each probing halfway
  // across a gap until the gap is within about 6%:
  //
  //  1. The peak: between the fastest feasible count and its nearest measured neighbours.
  //  2. The knee: between the smallest count within 5% of the fastest and the measured count
  //     just below it.
  //
  // A window which failed, or missed the SLO, bounds the probing but is never a candidate. The
  // knee, the count just below it and the peak are then re-measured over extended windows, which
  // guards against a lucky or unlucky window, and the smallest of them within 5% of the fastest
  // re-measurement wins. If the peak's re-measurement falls more than 5% short of what it first
  // measured, the peak was a lucky window, and it steered the knee search: the re-measurements
  // replace the first measurements and the search starts again from the peak, up to `Restarts`
  // times. If none of the candidates is feasible, the search falls back to stepping down from
  // the knee.
  //
  // The winning window, if there is one, is reported as `winner`: an ordinal counting every
  // window recorded, from zero.
  final class Search(start: Int, cap: Int, slo: Boolean, refine: Boolean):
    import Stress.Search.{MaxProbes, Phase, Plateau, Restarts}

    private var phase: Phase = Phase.Ascent
    private var count: Int = start
    private var low: Int = 0
    private var high: Int = 0
    private var stepDowns: Int = 0
    private var probes: Int = 0
    private var windows: Int = 0
    private var winner0: Int = -1
    private var knee: Int = 0
    private var peakCount: Int = 0
    private var peakThroughput: Double = 0.0
    private var restarts: Int = 0

    // Throughput of every feasible window measured before the confirmation, by worker count;
    // every worker count measured at all, feasible or not, which bound the probing; the counts
    // still to confirm; and each confirmation's ordinal, count, throughput and feasibility.
    private val feasible: scm.HashMap[Int, Double] = scm.HashMap()
    private val measured: scm.TreeSet[Int] = scm.TreeSet()
    private val confirmations: scm.Queue[Int] = scm.Queue()
    private val confirmed: scm.ArrayBuffer[(Int, Int, Double, Boolean)] = scm.ArrayBuffer()

    def done: Boolean = phase == Phase.Done

    // The worker count the next window should use.
    def current: Int = count

    // Whether the next window is a confirmation, which runs three times longer.
    def extended: Boolean = phase == Phase.Confirmation || phase == Phase.StepDown

    def winner: Int = winner0

    // Records the outcome of the window just run at `current` workers: its throughput in
    // operations per nanosecond, whether it was feasible (no failure, no memory exhaustion,
    // no thrashing, and within the SLO if there is one), and whether it ran out of memory or
    // thrashed, which ends a plain sweep's ascent.
    def record(throughput: Double, ok: Boolean, exhausted: Boolean): Unit =
      val window = windows
      windows += 1

      if refine && !extended then
        measured += count
        if ok then feasible(count) = throughput

      phase match
        case Phase.Ascent =>
          if !slo then
            if exhausted || count >= cap then finishAscent() else double()
          else if ok then
            low = count
            if count >= cap then finishBoundary() else double()
          else if low == 0 then
            phase = Phase.Done
          else
            high = count
            phase = Phase.Boundary
            count = low + (high - low)/2

        case Phase.Boundary =>
          if ok then low = count else high = count

          if high - low <= (if low > 8 then low/8 else 1) then finishBoundary()
          else count = low + (high - low)/2

        case Phase.Peak =>
          peak()

        case Phase.Knee =>
          descend()

        case Phase.Confirmation =>
          confirmed += ((window, count, throughput, ok))
          if !confirmations.isEmpty then count = confirmations.dequeue() else choose()

        case Phase.StepDown =>
          if ok then
            winner0 = window
            phase = Phase.Done
          else
            stepDowns += 1
            count = count - (if count > 8 then count/8 else 1)
            if stepDowns >= 3 || count < start then phase = Phase.Done

        case Phase.Done =>
          ()

    private def double(): Unit = count = if count >= cap/2 then cap else count*2

    private def tolerance(count: Int): Int = if count > 16 then count/16 else 1

    private def fastest: (Int, Double) = feasible.maxBy(_(1))

    // The least throughput counted as being on the plateau below `best`, which it always meets.
    private def near(best: Double): Double = best - Math.abs(best)*Plateau

    // A plain sweep's ascent is over.
    private def finishAscent(): Unit =
      if refine && !feasible.isEmpty then
        phase = Phase.Peak
        peak()
      else
        phase = Phase.Done

    // An SLO search has found the largest compliant count, `low`.
    private def finishBoundary(): Unit =
      if refine then
        phase = Phase.Peak
        peak()
      else
        count = low
        phase = Phase.StepDown

    // Probes around the fastest feasible count until its measured neighbours are close.
    private def peak(): Unit =
      val (best, _) = fastest
      val below = measured.maxBefore(best).fold(0)(best - _)
      val above = measured.minAfter(best + 1).fold(0)(_ - best)
      val close = tolerance(best)

      if probes >= MaxProbes || below <= close && above <= close then
        phase = Phase.Knee
        probes = 0
        descend()
      else
        probes += 1
        count = if above >= below then best + above/2 else best - below/2

    // Probes below the smallest count within `Plateau` of the fastest, until the measured count
    // beneath it is close.
    private def descend(): Unit =
      val (best, throughput) = fastest
      knee = feasible.filter(_(1) >= near(throughput)).keySet.min
      val below = measured.maxBefore(knee).fold(0)(knee - _)

      if probes >= MaxProbes || below <= tolerance(knee) then
        peakCount = best
        peakThroughput = throughput
        confirm(best)
      else
        probes += 1
        count = knee - below/2

    // Re-measures the knee, the feasible count just below it, and the peak.
    private def confirm(best: Int): Unit =
      val counts = feasible.keySet.to(scm.TreeSet)
      confirmations += knee
      counts.maxBefore(knee).foreach(confirmations += _)

      if best != knee then confirmations += best
      else counts.minAfter(knee + 1).foreach(confirmations += _)

      phase = Phase.Confirmation
      count = confirmations.dequeue()

    // Chooses the smallest confirmed count within `Plateau` of the fastest confirmation, unless
    // the confirmations show the peak to have been a lucky window.
    private def choose(): Unit =
      val passed = confirmed.filter(_(3))
      val peaks = passed.filter(_(1) == peakCount)
      val reproduced = !peaks.isEmpty && peaks.map(_(2)).max >= near(peakThroughput)

      if !reproduced && restarts < Restarts then
        restarts += 1

        confirmed.foreach: (_, count, throughput, ok) =>
          if ok then feasible(count) = throughput else feasible -= count

        confirmed.clear()
        probes = 0

        if feasible.isEmpty then stepDown(knee)
        else
          phase = Phase.Peak
          peak()
      else if passed.isEmpty then
        stepDown(knee)
      else
        val threshold = near(passed.map(_(2)).max)
        val (window, _, _, _) = passed.filter(_(2) >= threshold).minBy(_(1))
        winner0 = window
        phase = Phase.Done

    private def stepDown(from: Int): Unit =
      phase = Phase.StepDown
      stepDowns = 0
      count = from - (if from > 8 then from/8 else 1)
      if count < start then phase = Phase.Done

// A stress test: the memory/scaling counterpart of `Bench`. Where `Bench` times one operation
// repeated serially on the calling thread, `Stress` runs the body concurrently on `concurrency`
// platform threads for a fixed wall-clock window and measures memory behaviour over that
// window: total allocation (hence allocation per operation), peak heap, the live set retained
// after a post-run GC, GC count/time, and per-operation latency percentiles. Each measurement
// is reported as a `Strain` row.
//
// Setting `sweep` turns the measurement into a scaling sweep: the window is run repeatedly with
// the worker count doubling from `concurrency` (default 1) up to `sweep`, emitting one `Strain`
// row per step, so the report shows throughput/latency/memory as curves against N. The sweep
// stops early if a step ends in `OutOfMemoryError` or spends more than half its window in GC —
// so in a constrained heap (the `heap` constructor parameter, e.g. `Stress(heap = t"128m")`)
// the last emitted row is the maximum sustainable concurrency for that heap.
//
// Setting `threshold` and `compliance` together turns the run into a capacity search: find
// the maximum sustained throughput such that at least `compliance` percent of operations
// complete within `threshold`. The search grows the worker count from `concurrency` while
// each window meets the target (up to `sweep`, default 1024), binary-searches the boundary
// to ~12% resolution, then confirms the winner over a window three times longer; the
// confirmed row is flagged `sustained` and its throughput is the headline number. This is a
// closed-loop search — operation latency includes queuing inside the body's own pipeline —
// which honestly answers "how many concurrent pipelines, each completing promptly?".
//
// Setting `refine` looks for the optimum worker count rather than settling for a power of
// two (in a sweep) or the largest compliant count (in a capacity search): the smallest count
// whose throughput is within 5% of the highest — the peak of a peaked curve, or the knee of
// one which flattens out. Once the ascent — and, with an SLO, the boundary search — is over,
// the search probes to about 6% around the peak and then down to the knee, re-measures the
// candidates over extended windows, and flags the winner `sustained`. The probes are extra
// rows on the same `N` axis, so the curve is simply denser where it matters. It typically
// costs up to twice `Stress.Search.MaxProbes` more windows, plus three extended ones, and
// more if a lucky window forces the search to start again. See `Stress.Search`.
//
// `cpus` limits the measurement JVM's processors (see `BenchmarkDevice.invoke` for the
// pinning caveat), and `heap` its memory, so the search runs under pinned resources. `gc`
// selects its collector (`-XX:+Use<gc>GC`, default `Serial`): Serial keeps microbenchmark
// pauses deterministic, but a saturated multi-threaded workload measuring tail latency
// should select `t"G1"` so single-threaded stop-the-world pauses don't dominate p99.
//
// The contextual `Threading` (from parasite: `threads.platformThreads`,
// `threads.virtualThreads` or `threads.adaptiveThreads`) selects the workers' thread
// kind. Under virtual threading, a high-concurrency measurement multiplexes its pipelines
// over the carrier pool rather than asking the OS scheduler to juggle one thread per worker —
// the model a massively-concurrent application would use. Worker allocation is still fully
// accounted: virtual-thread allocation is attributed to its carrier, which
// `getTotalThreadAllocatedBytes` covers.
case class Stress
  ( heap: Optional[Text] = Unset, cpus: Optional[Int] = Unset, gc: Optional[Text] = Unset )
  ( using Classloader, Environment )
  ( using device: BenchmarkDevice )
extends Rig:
  type Result[output] = output
  type Form = Text
  type Target = Path on Local
  type Transport = Json


  inline def apply[duration: Abstractable across Durations to Long, report, topic <: Label]
    ( name: Message, tags: Tag* )
    ( target:      duration,
      concurrency: Optional[Int]      = Unset,
      sweep:       Optional[Int]      = Unset,
      threshold:   Optional[duration] = Unset,
      compliance:  Optional[Int]      = Unset,
      refine:      Boolean            = false )
    ( body0: (References over Transport) ?=> Quotes ?=> Expr[Any] )
    ( using System, TemporaryDirectory, Stageable over Transport in Form )
    ( using runner:    Runner[report],
            inclusion: Inclusion[report, Strain],
            threading: Threading,
            @missingContext(Testable.orphan)
            suite:     Testable of topic,
            codepoint: Codepoint )
  :   Unit raises Compiler.Error raises Rig.Error =

    val concurrency0: Optional[Int] = concurrency
    val start: Int = concurrency0.or(1)
    // Whether the ambient `Threading` forks virtual threads, probed with a no-op fork so
    // adaptive and custom supervisors classify by what they actually do. The remote JVM runs
    // the same `java`, so the probe's answer holds there. A non-thread-backed strand (an
    // event-loop supervisor) classifies as not virtual.
    val virtual2: Boolean = threading.supervisor().fork{ () => Unset }(()) match
      case strand: Strand.Threaded => strand.thread.isVirtual
      case _                       => false

    val threshold0: Optional[Long] = threshold.let(_.generic)
    val compliance0: Optional[Int] = compliance

    if threshold0.present != compliance0.present
    then panic(m"a capacity search needs both `threshold` and `compliance`, or neither")

    val searching: Boolean = threshold0.present
    val sweep0: Optional[Int] = sweep
    val limit: Int = sweep0.or(if searching then 1024 else start)
    val sweeping: Boolean = sweep0.present || searching
    val scaledTarget: Long = Bench.scaled(target.generic, runner.scale)

    // The threshold's histogram bucket index, computed with the same log-linear formula the
    // workers use; operations in buckets strictly below it completed within the threshold
    // (conservative to within the histogram's ~±3% quantisation). -1 disables the check.
    val thresholdIndex: Int = threshold0.lay(-1): nanos =>
      val time = if nanos < 1L then 1L else nanos
      val bits = 63 - jl.Long.numberOfLeadingZeros(time)

      val index =
        if bits < 4 then time.toInt else (bits - 4)*16 + ((time >> (bits - 4)) & 15L).toInt + 16

      if index > 1023 then 1023 else index

    // The compliance target in basis points, e.g. 95% -> 9500.
    val complianceBp: Long = compliance0.lay(-1L)(_*100L)

    val body: (References over Transport) ?=> Quotes ?=> Expr[List[Long]] =
      // Scaled by the run's duration multiplier; the `threshold` below deliberately is
      // not, being a latency criterion rather than a length of time to run for.
      val target2: Expr[Long] = Expr(scaledTarget)
      ' {
          // Blackhole sink, exactly as in `Bench`: each body result is written here via
          // lazySet so that the JIT cannot prove the body's value is unused and elide it. The
          // never-true read at the end forces the AtomicReference to escape, preventing
          // escape-analysis from scalarising the writes away.
          val sink = new java.util.concurrent.atomic.AtomicReference[Any](null)

          // The body, bound once as a method of its own, exactly as in `Bench`: spliced into the
          // loops of this run-once method, it could only be JIT-compiled by on-stack replacement.
          def operation(): Any = $body0

          // Run 10 times initially as untimed, single-threaded warmup
          var w = 0

          while w < 10 do
            sink.lazySet(operation())
            w += 1

          val pools = java.lang.management.ManagementFactory.getMemoryPoolMXBeans.nn
          val gcs = java.lang.management.ManagementFactory.getGarbageCollectorMXBeans.nn
          val memory = java.lang.management.ManagementFactory.getMemoryMXBean.nn

          // `getTotalThreadAllocatedBytes` (JDK 21+) accumulates over terminated threads too,
          // and virtual-thread allocation is attributed to its carrier platform thread, so
          // bodies which spawn their own workers are still accounted for.
          val threadMx =
            Universal.cast[com.sun.management.ThreadMXBean]:
              java.lang.management.ManagementFactory.getThreadMXBean.nn

          val results = scala.collection.mutable.ListBuffer[Long]()
          val startN: Int = ${Expr(start)}
          val capN: Int = ${Expr(limit)}
          val thresholdIndex2: Int = ${Expr(thresholdIndex)}
          val targetBp: Long = ${Expr(complianceBp)}
          val slo = thresholdIndex2 >= 0

          // `Stress.Search` chooses each window's worker count from the ones before it.
          val search = new sedentary.Stress.Search(startN, capN, slo, ${Expr(refine)})

          // Where each window's `sustained` flag sits in `results`, or -1 for a window which
          // was not reported; the winner is only known once the search is over.
          val flags = scala.collection.mutable.ArrayBuffer[Int]()

          while !search.done do
            val n: Int = search.current
            val window: Long = if search.extended then $target2*3L else $target2

            // Preallocate every measurement structure before the allocation snapshot, so none
            // of it pollutes the allocation-per-operation figure.
            val ops = new scala.Array[Long](n)
            val histograms = new scala.Array[scala.Array[Long] | Null](n)
            val threads = new scala.Array[java.lang.Thread | Null](n)
            val oom = new java.util.concurrent.atomic.AtomicBoolean(false)
            // The first failure of a worker in this window, if any: a body that throws (a
            // benchmark client whose server stopped answering, say) fails the window rather
            // than dying as an uncaught exception, which would print a stack trace per worker.
            val failure = new java.util.concurrent.atomic.AtomicReference[Throwable | Null](null)
            var k = 0

            while k < n do
              histograms(k) = new scala.Array[Long](1024)
              k += 1

            var i = 0

            while i < pools.size do
              val pool = pools.get(i).nn
              if pool.getType == java.lang.management.MemoryType.HEAP then pool.resetPeakUsage()
              i += 1

            var gcCount = 0L
            var gcTime = 0L
            i = 0

            while i < gcs.size do
              val gc = gcs.get(i).nn
              gcCount -= gc.getCollectionCount
              gcTime -= gc.getCollectionTime
              i += 1

            val allocated0 = threadMx.getTotalThreadAllocatedBytes
            val t0 = jl.System.nanoTime
            val deadline = t0 + window
            k = 0

            while k < n do
              val slot = k

              val runnable: java.lang.Runnable = () =>
                try
                  val histogram = histograms(slot).nn
                  var count = 0L
                  var before = jl.System.nanoTime

                  while before < deadline do
                    sink.lazySet(operation())
                    val after = jl.System.nanoTime

                    // Log-linear bucketing with 16 sub-buckets per power of two, in the style
                    // of HDR histograms: ~±3% quantisation in 8 KiB per worker.
                    val time = if after > before then after - before else 1L
                    val bits = 63 - java.lang.Long.numberOfLeadingZeros(time)

                    val index =
                      if bits < 4 then time.toInt
                      else (bits - 4)*16 + ((time >> (bits - 4)) & 15L).toInt + 16

                    histogram(if index > 1023 then 1023 else index) += 1L
                    count += 1L
                    before = after

                  ops(slot) = count

                catch
                  case error: java.lang.OutOfMemoryError => oom.set(true)
                  case Survivable(error)                 => failure.compareAndSet(null, error)

              val thread =
                if ${Expr(virtual2)} then java.lang.Thread.ofVirtual.nn.start(runnable).nn
                else
                  val started = new java.lang.Thread(runnable)
                  started.start()
                  started

              threads(k) = thread
              k += 1

            k = 0

            while k < n do
              threads(k).nn.join()
              k += 1

            val elapsed = jl.System.nanoTime - t0
            val allocated = threadMx.getTotalThreadAllocatedBytes - allocated0

            var peak = 0L
            i = 0

            while i < pools.size do
              val pool = pools.get(i).nn

              if pool.getType == java.lang.management.MemoryType.HEAP
              then peak += pool.getPeakUsage.nn.getUsed

              i += 1

            i = 0

            while i < gcs.size do
              val gc = gcs.get(i).nn
              gcCount += gc.getCollectionCount
              gcTime += gc.getCollectionTime
              i += 1

            // Retained live set: collect, let the collector settle, then read the heap. A
            // bounded-memory design shows a flat, small value here regardless of how much
            // data flowed during the window. The sink is cleared first so the last body
            // result doesn't count as retained.
            sink.lazySet(null)
            jl.System.gc()
            java.lang.Thread.sleep(100L)
            val retained = memory.getHeapMemoryUsage.nn.getUsed

            var total = 0L
            k = 0

            while k < n do
              total += ops(k)
              k += 1

            // Merge the worker histograms and extract the latency percentiles.
            val merged = new scala.Array[Long](1024)
            k = 0

            while k < n do
              val histogram = histograms(k).nn
              i = 0

              while i < 1024 do
                merged(i) += histogram(i)
                i += 1

              k += 1

            def percentile(fraction: Double): Long =
              if total == 0L then 0L else
                var remaining = (total*fraction).toLong + 1L
                var index = 0

                while index < 1024 && remaining > merged(index) do
                  remaining -= merged(index)
                  index += 1

                if index >= 1024 then index = 1023

                if index < 16 then index.toLong else (16L + (index - 16)%16) << ((index - 16)/16)

            // Compliant fraction in basis points: operations in buckets strictly below the
            // threshold's bucket completed within the threshold. -1 when there is no SLO.
            val compliantBp: Long =
              if !slo || total == 0L then -1L else
                var below = 0L
                var b = 0

                while b < thresholdIndex2 do
                  below += merged(b)
                  b += 1

                below*10000L/total

            val thrash = gcTime*2000000L > elapsed
            val failed = failure.get != null

            // Through the system stdio, never `java.lang.System.err` itself: a host running the
            // suite in-process diverts the JVM's streams to keep its own display intact, and a
            // diversion is reached only by way of a `Stdio` that reads them.
            if failed then
              import turbulence.stdios.javaLangSystemStdio
              import termcapDefinitions.basicTermcap
              turbulence.Err.println(s"a worker failed at N=$n: ${failure.get}".tt)

            val ok = !oom.get && !failed && !thrash && (!slo || compliantBp >= targetBp)

            // A step which ran out of memory is not reported; every other window is,
            // including a failing confirmation — it is still a valid measurement at that N.
            if !oom.get then
              results += n.toLong
              results += total
              results += elapsed
              results += allocated
              results += peak
              results += retained
              results += gcCount
              results += gcTime
              results += percentile(0.5)
              results += percentile(0.9)
              results += percentile(0.99)
              results += percentile(0.999)
              results += compliantBp
              flags += results.length
              results += 0L
            else
              flags += -1

            val throughput = if elapsed == 0L then 0.0 else total.toDouble/elapsed
            search.record(throughput, ok, oom.get || thrash)

          val winner = search.winner
          if winner >= 0 && flags(winner) >= 0 then results(flags(winner)) = 1L

          if jl.System.nanoTime < 0L then jl.System.err.nn.println(sink.get)

          results.to(List)
        }

    // Every step lands under the SAME test id: the probed concurrency is a coordinate on
    // the test's emergent `N` axis (supplied by `Strain`'s inclusion), so a sweep's steps
    // accumulate as cells of one entry rather than as separately-named tests.
    val testId = Test.Id(name, suite, codepoint, Unset, tags)

    // For a listing: the emergent `N` axis, bounded by the starting and maximum worker
    // counts, so a host can offer `N=<lo>..<hi>` constraints before any cell exists. (The
    // same spec `Strain`'s inclusion attaches to each measurement.)
    runner.declare
      ( testId,
        Entry.Kind.Stress,
        Axis.Spec(t"N", Axis.Domain.Integral, emergent = true),
        start.toDouble,
        limit.toDouble )

    // The expected measuring time: one window per concurrency step, so a plain stress is a
    // single (scaled) target and a sweep or capacity search is bounded by a doubling ascent
    // plus a binary search plus the sustained-confirmation windows — roughly logarithmic in
    // `limit`. A budgeting estimate, not a promise.
    val steps: Long =
      if !sweeping then 1L else
        val search = 2L*(64 - java.lang.Long.numberOfLeadingZeros(limit.max(1).toLong)) + 6L
        // Peak and knee probes and three 3x confirmations, once and for each restart, then up
        // to three 3x step-downs.
        val cycle = 2L*Stress.Search.MaxProbes + 9L
        if refine then search + (Stress.Search.Restarts + 1)*cycle + 9L else search

    if !runner.skip(testId, Entry.Kind.Stress, Nil, scaledTarget*steps) then
      dispatch(body).stdlib.grouped(14).toList.foreach: step =>
        val n = step(0).toInt
        val compliance2: Optional[Double] = if step(12) < 0L then Unset else step(12)/10000.0
        val sustained: Boolean = step(13) == 1L

        val strain =
          Strain
            ( n, step(1), step(2), step(3), step(4), step(5), step(6), step(7),
              step(8), step(9), step(10), step(11), compliance2, sustained )

        inclusion.include(runner.report, testId, strain)


  def stage(out: Path on Local)(using Tactic[Rig.Error]): Path on Local = stageOn(device, out)

  protected val scalac: Scalac[3.7, Toolchain.Universe.Classfile] =
    Scalac(List(scalacOptions.experimental))

  protected def invoke[output](stage: Stage[output, Text, Path on Local])(using Tactic[Rig.Error])
  :   output =

    stage.remote: input =>
      mitigate:
        case error: Bench.Error =>
          Rig.Error(Rig.Error.Reason.Invocation, error.message)(using error.diagnostics)

      . protect(device.invoke(stage.target, input, heap, cpus, gc))
