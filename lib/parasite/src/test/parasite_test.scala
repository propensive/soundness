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

import java.lang as jl
import java.util.concurrent as juc
import juc.atomic as juca

import soundness.*

import strategies.throwUnsafely
import errorDiagnostics.emptyDiagnostics

import probates.cancelProbate
import Async.nominative

case class CueError(value: Int)(using Diagnostics) extends Error(m"cue missed: $value")
case class LineError(label: Text)(using Diagnostics) extends Error(m"line forgotten: $label")

object Tests extends Suite("threads", m"Parasite tests"):

  // Names made outside `exercise`: the `n""` interpolator loses its precise type inside an
  // inline method.
  private val named: Name[Async] = n"named"
  private val worker: Name[Async] = n"worker"

  // Not in `exercise`: `handle` does not expand inside an inline method.
  private def daemonSucceeds()(using Threading): (Boolean, Boolean) =
    supervise:
      val trapped = juca.AtomicBoolean(false)
      val ran = juca.AtomicBoolean(false)

      handle:
        case CueError(_) => trapped.set(true)
      . protect:
          daemon:
            if false then raise(CueError(0))
            ran.set(true)

          . attend()

      (ran.get(), trapped.get())

  // Not in `exercise`: `handle` does not expand inside an inline method.
  private def daemonEscalates()(using Threading): (Int, Int) =
    supervise:
      // A daemon body is hygienic: it cannot capture an enclosing handler's `Emit`. It is given
      // its own label-free tactic, so a raised error fails the worker and escalates like a
      // thrown exception — it does not reach the surrounding `handle`.
      val caught = juca.AtomicInteger(0)
      val signal = Promise[Int]()

      val hook = Vm.intercept[Fault]:
        signal.offer(1)

      handle:
        case CueError(n) => caught.set(n)
      . protect:
          daemon(raise(CueError(5)))

      val delivered = safely(signal.await(2.0*Second)).or(0)
      hook.cancel()
      (caught.get(), delivered)

  // Every behavioural suite runs twice: under the thread-per-task supervisor and under the
  // pooling one, since the pool must be indistinguishable from a thread per task in every
  // respect but cost. The pool-specific suites cover what only a pool can get wrong.
  def run(): Unit =
    suite(m"Virtual threads"):
      exercise()(using threads.virtualThreads)

    suite(m"Pooled supervisor"):
      exercise()(using threads.pooledThreads)
      pooled()

  def pooled()(using Testable of "threads"): Unit =
    import threads.pooledThreads

    suite(m"Carrier reuse"):
      test(m"Sequential tasks share a small number of carriers"):
        supervise:
          val threads = juc.ConcurrentHashMap.newKeySet[Thread]().nn
          var i = 0
          while i < 2000 do
            async(threads.add(Thread.currentThread.nn)).await()
            i += 1
          threads.size
      . assert(_ <= 4)

      test(m"A burst of blocked tasks all complete"):
        supervise:
          import probates.awaitProbate
          val gate = Promise[Unit]()
          val started = juc.CountDownLatch(500)
          val tasks = (1 to 500).map: i =>
            async:
              started.countDown()
              gate.await()
              i
          started.await()
          gate.fulfill(())
          tasks.map(_.await()).sum
      . assert(_ == (1 to 500).sum)

    suite(m"No starvation"):
      test(m"Deeply nested awaits complete however many carriers are blocked"):
        supervise:
          def nest(depth: Int): Int = if depth == 0 then 1 else async(nest(depth - 1) + 1).await()
          nest(300)
      . assert(_ == 301)

      test(m"Tasks blocked outside park do not stall the pool"):
        supervise:
          val latch = juc.CountDownLatch(1)
          val blocked = (1 to 100).map: i =>
            async:
              latch.await()
              i
          val meanwhile = async(7).await()
          latch.countDown()
          meanwhile + blocked.map(_.await()).sum
      . assert(_ == 7 + (1 to 100).sum)

      test(m"Tasks sleeping on the JDK clock do not stall the pool"):
        supervise:
          val sleepers = (1 to 50).map: i =>
            async:
              Thread.sleep(20)
              i
          val meanwhile = async(7).await()
          meanwhile + sleepers.map(_.await()).sum
      . assert(_ == 7 + (1 to 50).sum)

    suite(m"Interrupt hygiene"):
      test(m"A cancelled task's interrupt does not reach the next task on its carrier"):
        supervise:
          var leaked = 0
          var round = 0
          while round < 500 do
            val gate = Promise[Unit]()
            val victim = async:
              relent(gate.await())
            victim.cancel()
            safely(victim.await())
            // The next task very likely lands on the carrier the victim just released.
            if async(Thread.currentThread.nn.isInterrupted).await() then leaked += 1
            round += 1
          leaked
      . assert(_ == 0)

      test(m"Cancelling a task racing its own completion leaves no stale interrupt"):
        supervise:
          var leaked = 0
          var round = 0
          while round < 2000 do
            val current = round
            val victim = async(relent(current))
            victim.cancel()
            safely(victim.await())
            if async(Thread.currentThread.nn.isInterrupted).await() then leaked += 1
            round += 1
          leaked
      . assert(_ == 0)

      test(m"A task cancelled before it mounts still settles"):
        supervise:
          var settled = 0
          var round = 0
          while round < 500 do
            val current = round
            val task = async(relent(current))
            task.cancel()
            safely(task.await()).let(_ => ())
            if task.ready then settled += 1
            round += 1
          settled
      . assert(_ == 500)

      test(m"Cancelling one of two tasks leaves the other running"):
        supervise:
          val gate = Promise[Unit]()
          val survivorStarted = Promise[Unit]()
          val victim = async(relent(gate.await()))
          val survivor = async:
            survivorStarted.fulfill(())
            gate.await()
            42
          survivorStarted.await()
          victim.cancel()
          safely(victim.await())
          gate.fulfill(())
          survivor.await()
      . assert(_ == 42)

    suite(m"Self-cancellation"):
      test(m"A task cancelling itself releases its carrier"):
        supervise:
          // Tasks from earlier suites may still be sleeping on carriers, so the invariant is
          // that this test leaves no more carriers active than it found.
          val before = Supervisor.Pooled.active
          var round = 0
          while round < 100 do
            val task = async:
              summon[Worker].cancel()
              42
            safely(task.await())
            round += 1

          // Every carrier returns to the idle list once its task has finished; a task stuck in
          // its own cancellation would hold one for ever.
          var waited = 0
          while Supervisor.Pooled.active > before && waited < 100 do
            Thread.sleep(10)
            waited += 1
          Supervisor.Pooled.active <= before
      . assert(_ == true)

      test(m"A task cancelled from outside and inside at once settles and releases"):
        supervise:
          val before = Supervisor.Pooled.active
          var round = 0
          while round < 100 do
            val task = async:
              summon[Worker].cancel()
              relent(42)
            task.cancel()
            safely(task.await())
            round += 1
          var waited = 0
          while Supervisor.Pooled.active > before && waited < 100 do
            Thread.sleep(10)
            waited += 1
          Supervisor.Pooled.active <= before
      . assert(_ == true)

    suite(m"Waking"):
      test(m"A pooled task wakes a joiner on a platform thread"):
        supervise:
          val result = juca.AtomicInteger(0)
          val gate = Promise[Unit]()
          val task = async:
            gate.await()
            5
          val scope: Monitor = summon[Monitor]
          // [test-harness] a JDK thread takes a pure `Runnable`; the join from outside any task
          // is what is being tested
          val runnable: Runnable =
            scala.caps.unsafe.unsafeAssumePure(() => result.set(task.await()(using scope)))
          val joiner = Thread(runnable)
          joiner.start()
          Thread.sleep(20)
          gate.fulfill(())
          joiner.join()
          result.get()
      . assert(_ == 5)

      test(m"Promise waiters on carriers are woken exactly as on threads"):
        supervise:
          val promise = Promise[Int]()
          val started = juc.CountDownLatch(50)
          val tasks = (1 to 50).map: _ =>
            async:
              started.countDown()
              promise.await()
          started.await()
          promise.fulfill(9)
          tasks.map(_.await()).sum
      . assert(_ == 450)

  inline def exercise()(using inline threading: Threading, testable: Testable of "threads"): Unit =

    suite(m"Promise basic state"):
      test(m"New promise is not ready"):
        Promise[Int]().ready
      . assert(_ == false)

      test(m"New promise is not complete"):
        Promise[Int]().complete
      . assert(_ == false)

      test(m"New promise is not cancelled"):
        Promise[Int]().cancelled
      . assert(_ == false)

      test(m"New promise apply returns Unset"):
        Promise[Int]().apply()
      . assert(_ == Unset)

      test(m"Fulfilled promise is ready"):
        val promise = Promise[Int]()
        promise.fulfill(42)
        promise.ready
      . assert(_ == true)

      test(m"Fulfilled promise is complete"):
        val promise = Promise[Int]()
        promise.fulfill(42)
        promise.complete
      . assert(_ == true)

      test(m"Fulfilled promise is not cancelled"):
        val promise = Promise[Int]()
        promise.fulfill(42)
        promise.cancelled
      . assert(_ == false)

      test(m"Fulfilled promise apply returns value"):
        val promise = Promise[Int]()
        promise.fulfill(42)
        promise.apply()
      . assert(_ == 42)

      test(m"Cancelled promise is ready"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.ready
      . assert(_ == true)

      test(m"Cancelled promise is not complete"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.complete
      . assert(_ == false)

      test(m"Cancelled promise is cancelled"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.cancelled
      . assert(_ == true)

      test(m"Cancelled promise apply returns Unset"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.apply()
      . assert(_ == Unset)

    suite(m"Promise fulfill / offer / cancel"):
      test(m"Fulfilling a fulfilled promise raises AlreadyComplete"):
        val promise = Promise[Int]()
        promise.fulfill(1)
        capture(promise.fulfill(2))
      . assert(_ == Async.Error(Async.Error.Reason.AlreadyComplete))

      test(m"Fulfilling a cancelled promise raises Cancelled"):
        val promise = Promise[Int]()
        promise.cancel()
        capture(promise.fulfill(1))
      . assert(_ == Async.Error(Async.Error.Reason.Cancelled))

      test(m"Offer on incomplete promise sets value"):
        val promise = Promise[Int]()
        promise.offer(1)
        promise.apply()
      . assert(_ == 1)

      test(m"Offer twice keeps the first value"):
        val promise = Promise[Int]()
        promise.offer(1)
        promise.offer(2)
        promise.apply()
      . assert(_ == 1)

      test(m"Offer with a null value completes the promise"):
        val promise = Promise[Text]()
        promise.offer(Universal.cast[Text](null))
        promise.complete
      . assert(_ == true)

      test(m"Offer on cancelled promise leaves it cancelled"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.offer(1)
        promise.cancelled
      . assert(_ == true)

      test(m"Cancel on a fulfilled promise leaves it complete"):
        val promise = Promise[Int]()
        promise.fulfill(7)
        promise.cancel()
        promise.complete
      . assert(_ == true)

      test(m"Cancel on a fulfilled promise does not change value"):
        val promise = Promise[Int]()
        promise.fulfill(7)
        promise.cancel()
        promise.apply()
      . assert(_ == 7)

    suite(m"Promise await / attend"):
      test(m"Await on already-fulfilled promise returns value"):
        supervise:
          val promise = Promise[Int]()
          promise.fulfill(99)
          promise.await()
      . assert(_ == 99)

      test(m"Await on already-cancelled promise raises Cancelled"):
        supervise:
          val promise = Promise[Int]()
          promise.cancel()
          capture(promise.await())
      . assert(_ == Async.Error(Async.Error.Reason.Cancelled))

      test(m"Await with timeout on incomplete promise raises Timeout"):
        supervise:
          val promise = Promise[Int]()
          capture(promise.await(50.0*Milli(Second)))
      . assert(_ == Async.Error(Async.Error.Reason.Timeout))

      test(m"Await with timeout returns value if fulfilled in time"):
        supervise:
          val promise = Promise[Int]()
          promise.fulfill(123)
          promise.await(1.0*Second)
      . assert(_ == 123)

      test(m"Attend on already-fulfilled promise returns immediately"):
        supervise:
          val promise = Promise[Int]()
          promise.fulfill(1)
          promise.attend()
          promise.complete
      . assert(_ == true)

      test(m"Attend on already-cancelled promise returns without error"):
        supervise:
          val promise = Promise[Int]()
          promise.cancel()
          promise.attend()
          promise.cancelled
      . assert(_ == true)

      test(m"Attend with timeout on incomplete promise returns silently"):
        supervise:
          val promise = Promise[Int]()
          promise.attend(50.0*Milli(Second))
          promise.ready
      . assert(_ == false)

      test(m"Await wakes up when promise fulfilled from another thread"):
        supervise:
          val ready = juc.CountDownLatch(1)
          val promise = Promise[Int]()
          val daemon0 = daemon:
            ready.await()
            promise.fulfill(7)
          ready.countDown()
          promise.await()
      . assert(_ == 7)

      test(m"Await wakes up when promise cancelled from another thread"):
        supervise:
          val ready = juc.CountDownLatch(1)
          val promise = Promise[Int]()
          val daemon0 = daemon:
            ready.await()
            promise.cancel()
          ready.countDown()
          capture(promise.await())
      . assert(_ == Async.Error(Async.Error.Reason.Cancelled))

      test(m"Multiple waiters all wake up on fulfill"):
        supervise:
          val promise = Promise[Int]()
          val started = juc.CountDownLatch(5)
          val results = juca.AtomicInteger(0)
          val tasks = (1 to 5).map: _ =>
            async:
              started.countDown()
              val n = promise.await()
              results.addAndGet(n)
              n
          started.await()
          Thread.sleep(20)
          promise.fulfill(11)
          tasks.each(_.await())
          results.get()
      . assert(_ == 55)

      test(m"Multiple waiters all wake up on cancel"):
        supervise:
          val promise = Promise[Int]()
          val started = juc.CountDownLatch(5)
          val cancelled = juca.AtomicInteger(0)
          val tasks = (1 to 5).map: _ =>
            async:
              started.countDown()
              try
                promise.await()
                0
              catch case _: Async.Error =>
                cancelled.incrementAndGet()
                1
          started.await()
          Thread.sleep(20)
          promise.cancel()
          tasks.each(t => safely(t.await()))
          cancelled.get()
      . assert(_ == 5)

    suite(m"Task / async basics"):
      test(m"Simple task produces a result"):
        supervise:
          async(42).await()
      . assert(_ == 42)

      test(m"Async strand completing with null delivers null"):
        supervise:
          Universal.cast[AnyRef](async(Universal.cast[Text](null)).await())
      . assert(_ == null)

      test(m"Task with side effect produces effect"):
        supervise:
          val counter = juca.AtomicInteger(0)
          async(counter.incrementAndGet()).await()
          counter.get()
      . assert(_ == 1)

      test(m"Map produces a transformed task"):
        supervise:
          async(10).map(_ * 2).await()
      . assert(_ == 20)

      test(m"Bind chains tasks"):
        supervise:
          async(3).bind(x => async(x + 4)).await()
      . assert(_ == 7)

      test(m"Multiple maps chain"):
        supervise:
          async(1).map(_ + 1).map(_ * 5).map(_ - 2).await()
      . assert(_ == 8)

      test(m"Independent tasks run in parallel"):
        supervise:
          val gate = Promise[Unit]()
          val counter = juca.AtomicInteger(0)
          val a = async:
            counter.incrementAndGet()
            gate.attend()
            t"A"
          val b = async:
            counter.incrementAndGet()
            gate.attend()
            t"B"
          while counter.get() < 2 do Thread.`yield`()
          gate.fulfill(())
          a.await(); b.await()
          counter.get()
      . assert(_ == 2)

      test(m"Task ready becomes true after completion"):
        supervise:
          val task = async(7)
          task.attend()
          task.ready
      . assert(_ == true)

      test(m"Task can be awaited twice"):
        supervise:
          val task = async(99)
          task.await()
          task.await()
      . assert(_ == 99)

      test(m"Task with name has name reflected"):
        supervise:
          val gate = Promise[Unit]()
          val captured = juca.AtomicReference[Optional[Name[Async]]](Unset)
          val t = task(named)(captured.set(summon[Worker].name))
          t.await()

          // Bound at a val: the deindexed reference's RC5 typer skolem otherwise
          // intersects the Optional union and the equality no longer sees an Optional.
          val current: Optional[Name[Async]] = captured.get().nn
          current
      . assert(_.lay(false)(_ == t"named"))

    suite(m"Task error handling"):
      test(m"Awaiting a cancelled task raises Cancelled"):
        supervise:
          val gate = Promise[Unit]()
          val task = async:
            gate.attend()
            relent(42)
          task.cancel()
          gate.fulfill(())
          capture(task.await())
      . assert(_ == Async.Error(Async.Error.Reason.Cancelled))

      test(m"Cancelling an already-cancelled task is a no-op"):
        supervise:
          val task = async:
            snooze(0.05*Second)
            relent()
          task.cancel()
          task.cancel()
          safely(task.await())
      . assert(_ == Unset)

      test(m"Cancelling a completed task does not affect its result"):
        supervise:
          val task = async(relent(11))
          task.attend()
          task.cancel()
          task.await()
      . assert(_ == 11)

      test(m"Failure in task propagates"):
        supervise:
          val task = async[Int, Nothing]:
            throw new RuntimeException("boom")
          val result = try task.await() catch case _: RuntimeException => -1
          result
      . assert(_ == -1)

    suite(m"Cancellation propagation"):
      test(m"Snooze is interrupted by cancel"):
        supervise:
          val started = Promise[Unit]()
          val task = async:
            started.fulfill(())
            snooze(10.0*Second)
            relent(42)
          started.await()
          task.cancel()
          safely(task.await())
      . assert(_ == Unset)

      test(m"Relent throws after cancel"):
        supervise:
          val started = Promise[Unit]()
          val canStart = Promise[Unit]()
          val counter = juca.AtomicInteger(0)
          val task = async:
            started.fulfill(())
            canStart.await()
            while true do
              counter.incrementAndGet()
              relent()

            relent()

          started.await()
          task.cancel()
          canStart.fulfill(())
          safely(task.await())
          counter.get() <= 1
      . assert(_ == true)

      test(m"Cancel while waiting on Promise raises Cancelled"):
        supervise:
          val outerStarted = Promise[Unit]()
          val unblocker = Promise[Int]()
          val task = async:
            outerStarted.fulfill(())
            relent(unblocker.await())

          outerStarted.await()
          task.cancel()
          safely(task.await())
      . assert(_ == Unset)

      test(m"Cancel while waiting on child task aborts parent"):
        supervise:
          val parentStarted = Promise[Unit]()
          val childGate = Promise[Unit]()
          val task = async:
            parentStarted.fulfill(())
            val child = async:
              childGate.await()
              5
            child.await()
            relent(10)

          parentStarted.await()
          task.cancel()
          safely(task.await())
      . assert(_ == Unset)

    suite(m"Cooperative cancellation"):
      test(m"Under the cancel probate a snoozing child stops early"):
        supervise:
          val started = Promise[Unit]()
          val written = juca.AtomicInteger(0)
          val parent = async:
            async:
              started.offer(())
              for i <- 0 to 10 do
                snooze(20.0*Milli(Second))
                written.incrementAndGet()

            started.attend()
            t"complete"

          val result = parent.await()
          val before = written.get()
          snooze(100.0*Milli(Second))
          (result, before < 11, written.get() == before)
      . assert(_ == (t"complete", true, true))

      test(m"Under the cancel probate a sleeping child finishes its loop"):
        supervise:
          val started = Promise[Unit]()
          val written = juca.AtomicInteger(0)
          val parent = async:
            async:
              started.offer(())
              for i <- 0 to 10 do
                sleep(5.0*Milli(Second))
                written.incrementAndGet()

            started.attend()
            t"complete"

          (parent.await(), written.get())
      . assert(_ == (t"complete", 11))

      test(m"Cancelling a body which relents only at its end waits for it"):
        supervise:
          val started = Promise[Unit]()
          val finished = juca.AtomicBoolean(false)
          val task = async:
            started.offer(())
            val end = jl.System.nanoTime + 100_000_000L
            while jl.System.nanoTime < end do ()
            finished.set(true)
            relent(7)

          started.await()
          task.cancel()
          val done = finished.get()
          (done, capture[Async.Error](task.await()).reason)
      . assert(_ == (true, Async.Error.Reason.Cancelled))

      test(m"A timed await on a snoozing task raises Timeout"):
        supervise:
          val task = async(snooze(10.0*Second))
          val reason = capture[Async.Error](task.await(50.0*Milli(Second))).reason
          task.cancel()
          reason
      . assert(_ == Async.Error.Reason.Timeout)

      test(m"A timed await on a sleeping task raises Timeout"):
        supervise:
          val task = async(sleep(0.3*Second))
          capture[Async.Error](task.await(50.0*Milli(Second))).reason
      . assert(_ == Async.Error.Reason.Timeout)

      test(m"A timed await under safely gives Unset"):
        supervise:
          val task = async(snooze(10.0*Second))
          val result: Optional[Unit] = safely(task.await(50.0*Milli(Second)))
          task.cancel()
          result
      . assert(_ == Unset)

      test(m"A timed await which times out leaves its task running"):
        supervise:
          val gate = Promise[Unit]()
          val task = async:
            gate.await()
            7

          val first: Optional[Int] = safely(task.await(50.0*Milli(Second)))
          gate.fulfill(())
          (first, task.await())
      . assert(_ == (Unset, 7))

      test(m"With await probate a supervise block waits for its child"):
        import probates.awaitProbate
        val finished = juca.AtomicBoolean(false)
        supervise:
          async:
            snooze(100.0*Milli(Second))
            finished.set(true)

          ()

        finished.get()
      . assert(_ == true)

      test(m"With cancel probate a supervise block cancels its child"):
        supervise:
          import probates.cancelProbate
          val finished = juca.AtomicBoolean(false)
          val stopped = juca.AtomicBoolean(false)
          supervise:
            // A task cancelled before its body starts never runs it, so wait for the start.
            val started = Promise[Unit]()
            async:
              started.fulfill(())
              try snooze(10.0*Second) finally stopped.set(true)
              finished.set(true)

            started.await()

          (finished.get(), stopped.get())
      . assert(_ == (false, true))

      test(m"A supervise block cancels its daemons when it ends"):
        supervise:
          import probates.awaitProbate
          val stopped = juca.AtomicBoolean(false)
          supervise:
            val started = Promise[Unit]()
            daemon:
              started.fulfill(())
              try snooze(10.0*Second) finally stopped.set(true)

            started.await()

          stopped.get()
      . assert(_ == true)

      test(m"A supervise block settles its child when the block fails"):
        supervise:
          import probates.cancelProbate
          val stopped = juca.AtomicBoolean(false)
          capture[CueError]:
            supervise:
              val started = Promise[Unit]()
              async:
                started.fulfill(())
                try snooze(10.0*Second) finally stopped.set(true)

              started.await()
              abort(CueError(1))

          stopped.get()
      . assert(_ == true)

    suite(m"Probates"):
      test(m"With await probate parent waits for incomplete child"):
        supervise:
          import probates.awaitProbate
          val parentReady = Promise[Unit]()
          val childDone = juca.AtomicBoolean(false)
          val task = async:
            val child = async:
              snooze(50.0*Milli(Second))
              childDone.set(true)
            parentReady.fulfill(())

          task.await()
          childDone.get()
      . assert(_ == true)

      test(m"With cancel probate parent cancels incomplete child"):
        supervise:
          import probates.cancelProbate
          val parentReady = Promise[Unit]()
          val childGate = Promise[Unit]()
          val childCompleted = juca.AtomicBoolean(false)
          val task = async:
            val child = async:
              childGate.await()
              childCompleted.set(true)
            parentReady.fulfill(())

          task.await()
          childCompleted.get()
      . assert(_ == false)

      test(m"Probates only affect non-daemon children for daemons"):
        supervise:
          import probates.cancelProbate
          val daemonRunning = Promise[Unit]()
          val daemonCompleted = juca.AtomicBoolean(false)
          val task = async:
            val d = daemon:
              daemonRunning.fulfill(())
              snooze(10.0*Second)
              daemonCompleted.set(true)
            daemonRunning.await()

          task.await()
          daemonCompleted.get()
      . assert(_ == false)

    suite(m"Combinators"):
      test(m"Sequence collects results in order"):
        supervise:
          Task.sequence(List(async(1), async(2), async(3), async(4))).await()
      . assert(_ == List(1, 2, 3, 4))

      test(m"Sequence runs tasks in parallel"):
        supervise:
          val barrier = juc.CyclicBarrier(3)
          val tasks = List(
            async { barrier.await(); 10 },
            async { barrier.await(); 20 },
            async { barrier.await(); 30 } )
          Task.sequence(tasks).await().fold(0)(_ + _)
      . assert(_ == 60)

      test(m"Race returns first completed result"):
        supervise:
          val gate = Promise[Unit]()
          val winner = Promise[Unit]()
          val tasks = Sequence(
            async { winner.await(); t"first" },
            async { gate.await(); t"second" },
            async { gate.await(); t"third" } )
          val raceTask = async(tasks.race())
          winner.fulfill(())
          val result = raceTask.await()
          gate.fulfill(())
          result
      . assert(_ == t"first")

      test(m"Race with all tasks succeeding picks one"):
        supervise:
          val tasks = (1 to 5).map: i =>
            async(i)
          val result = async(tasks.race()).await()
          (1 to 5).has(result)
      . assert(_ == true)

    suite(m"Retry / Tenacity"):
      import retryTenacities.fixedNoDelayFiveTimesTenacity

      test(m"Retry returns successfully on first try"):
        supervise:
          retry: (surrender, persevere) ?=>
            42
      . assert(_ == 42)

      test(m"Retry persists on persevere"):
        supervise:
          val attempts = juca.AtomicInteger(0)
          val result = retry: (surrender, persevere) ?=>
            val n = attempts.incrementAndGet()
            if n < 3 then persevere()
            else n
          (result, attempts.get())
      . assert(_ == (3, 3))

      test(m"Retry surrenders on surrender"):
        supervise:
          val attempts = juca.AtomicInteger(0)
          val result = capture[Tenacity.Error](retry: (surrender, persevere) ?=>
            attempts.incrementAndGet()
            surrender())
          (result, attempts.get())
      . assert(_ == (Tenacity.Error(1), 1))

      test(m"Retry exceeds limit gives Tenacity.Error"):
        supervise:
          val attempts = juca.AtomicInteger(0)
          val result = capture[Tenacity.Error](retry: (surrender, persevere) ?=>
            attempts.incrementAndGet()
            persevere())
          (attempts.get() <= 6, result.count == 5)
      . assert(_ == (true, true))

      test(m"Tenacity.fixed first attempt has zero delay"):
        val tenacity = Tenacity.fixed(100.0*Milli(Second))
        tenacity.delay(Prim).or(-1L)
      . assert(_ == 0L)

      test(m"Tenacity.fixed subsequent attempts have fixed delay"):
        val tenacity = Tenacity.fixed(100.0*Milli(Second))
        tenacity.delay(Prim + 1).or(-1L)
      . assert(_ == 100_000_000L)

      test(m"Tenacity.exponential first attempt has zero delay"):
        val tenacity = Tenacity.exponential(10.0*Milli(Second), 2.0)
        tenacity.delay(Prim).or(-1L)
      . assert(_ == 0L)

      test(m"Tenacity.exponential second attempt has initial delay"):
        val tenacity = Tenacity.exponential(10.0*Milli(Second), 2.0)
        tenacity.delay(Prim + 1).or(-1L)
      . assert(_ == 10_000_000L)

      test(m"Tenacity.exponential third attempt is base * initial"):
        val tenacity = Tenacity.exponential(10.0*Milli(Second), 2.0)
        tenacity.delay(Prim + 2).or(-1L)
      . assert(_ == 20_000_000L)

      test(m"Tenacity.limit aborts after specified attempts"):
        val base = Tenacity.fixed(0.0*Milli(Second)).limit(3)
        val result = capture[Tenacity.Error](base.delay(Prim + 3))
        result.count
      . assert(_ == 3)

      test(m"Tenacity.limit allows attempts up to limit"):
        val base = Tenacity.fixed(0.0*Milli(Second)).limit(3)
        base.delay(Prim + 2).or(-1L)
      . assert(_ == 0L)

    suite(m"Daemon"):
      test(m"Daemon runs to completion"):
        supervise:
          val done = Promise[Unit]()
          daemon(done.fulfill(()))
          done.await(1.0*Second)
          done.complete
      . assert(_ == true)

      test(m"Daemon is cancelled when parent task ends"):
        supervise:
          val daemonStarted = Promise[Unit]()
          val gate = Promise[Unit]()
          val reachedEnd = juca.AtomicBoolean(false)
          val parent = async:
            val d = daemon:
              daemonStarted.fulfill(())
              gate.attend()
              reachedEnd.set(true)
            daemonStarted.await()
          parent.await()
          reachedEnd.get()
      . assert(_ == false)

    suite(m"Concurrent stream"):
      test(m"Concurrent on a complete stream returns same elements"):
        supervise:
          Chain(1, 2, 3, 4, 5).concurrent.to[List]
      . assert(_ == List(1, 2, 3, 4, 5))

      test(m"Concurrent on empty stream is empty"):
        supervise:
          Chain[Int]().concurrent.to[List]
      . assert(_ == List())

    suite(m"Bounded concurrency"):
      test(m"Results come back in job order"):
        supervise:
          concurrently(100, 4)(i => i*i).to[List]
      . assert(_ == List.tabulate(100)(i => i*i))

      test(m"No more than `parallelism` jobs run at once"):
        supervise:
          val running = juca.AtomicInteger(0)
          val peak = juca.AtomicInteger(0)

          concurrently(64, 3): i =>
            val now = running.incrementAndGet()
            peak.accumulateAndGet(now, (a, b) => Math.max(a, b))
            Thread.sleep(2)
            running.decrementAndGet()
            i

          peak.get()
      . assert(_ == 3)

      test(m"Every job runs exactly once"):
        supervise:
          val counts = juca.AtomicIntegerArray(200)
          concurrently(200, 8) { i => counts.incrementAndGet(i) }
          (0 until 200).forall(counts.get(_) == 1)
      . assert(_ == true)

      test(m"Zero jobs yields an empty result and starts nothing"):
        supervise:
          concurrently(0, 8)(i => i).length
      . assert(_ == 0)

      test(m"Fewer jobs than workers starts only as many tasks as jobs"):
        supervise:
          concurrently(2, 8)(i => i + 1).to[List]
      . assert(_ == List(1, 2))

      // `Unset` is `null` at runtime, so a slot which holds it is not a slot left unwritten.
      test(m"A job may result in Unset"):
        supervise:
          def job(i: Int): Optional[Int] = if i%2 == 0 then Unset else i
          concurrently(6, 2)(job(_)).to[List]
      . assert(_ == List(Unset, 1, Unset, 3, Unset, 5))

      test(m"A failing job surfaces its exception at the join"):
        supervise:
          try
            concurrently(10, 2) { i => if i == 5 then throw RuntimeException("job 5") else i }
            "no failure"
          catch case error: RuntimeException => error.getMessage
      . assert(_ == "job 5")

    suite(m"High contention"):
      test(m"Many concurrent fulfill attempts result in one success"):
        supervise:
          val promise = Promise[Int]()
          val barrier = juc.CyclicBarrier(50)
          val successes = juca.AtomicInteger(0)
          val tasks = (1 to 50).map: i =>
            async:
              barrier.await()
              try { promise.fulfill(i); successes.incrementAndGet() }
              catch case _: Async.Error => ()
          tasks.each(_.await())
          successes.get()
      . assert(_ == 1)

      test(m"Many concurrent offers all see same final value"):
        supervise:
          val promise = Promise[Int]()
          val barrier = juc.CyclicBarrier(50)
          val tasks = (1 to 50).map: i =>
            async:
              barrier.await()
              promise.offer(i)
          tasks.each(_.await())
          promise.complete && promise().or(-1) > 0 && promise().or(-1) <= 50
      . assert(_ == true)

      test(m"Concurrent fulfill and cancel: at most one wins"):
        supervise:
          val fulfillSucceeded = juca.AtomicInteger(0)
          val cancelSucceeded = juca.AtomicInteger(0)
          val rounds = 100
          (1 to rounds).each: _ =>
            val promise = Promise[Int]()
            val start = juc.CountDownLatch(1)
            val a = async:
              start.await()
              try { promise.fulfill(1); fulfillSucceeded.incrementAndGet() }
              catch case _: Async.Error => ()
            val b = async:
              start.await()
              promise.cancel()
              if promise.cancelled then cancelSucceeded.incrementAndGet()
            start.countDown()
            a.await()
            b.await()
          val fulfilled = fulfillSucceeded.get()
          val cancelled = cancelSucceeded.get()
          (fulfilled + cancelled >= rounds, fulfilled > 0, cancelled > 0)
      . assert: (sumOk, anyFulfill, anyCancel) =>
          sumOk && (anyFulfill || anyCancel)

      test(m"Many awaiters all see same value"):
        supervise:
          val promise = Promise[Int]()
          val started = juc.CountDownLatch(100)
          val mismatches = juca.AtomicInteger(0)
          val tasks = (1 to 100).map: _ =>
            async:
              started.countDown()
              val v = promise.await()
              if v != 7 then mismatches.incrementAndGet()
              v
          started.await()
          promise.fulfill(7)
          tasks.each(_.await())
          mismatches.get()
      . assert(_ == 0)

      test(m"Many tasks, all complete"):
        supervise:
          val n = 200
          val counter = juca.AtomicInteger(0)
          val tasks = (1 to n).map: _ =>
            async(counter.incrementAndGet())
          tasks.each(_.await())
          counter.get()
      . assert(_ == 200)

      test(m"Stress test: pipeline of bind operations"):
        supervise:
          val n = 50
          def chain(count: Int)(using monitor: Monitor): Task[Int]^{monitor} =
            if count == 0 then async(0) else chain(count - 1).bind(x => async(x + 1))

          chain(n).await()
      . assert(_ == 50)

      test(m"Many promises with many waiters each"):
        supervise:
          val promises = (1 to 10).map(_ => Promise[Int]())
          val total = juca.AtomicInteger(0)
          val started = juc.CountDownLatch(100)

          val waiters = promises.zipWithIndex.flatMap: (promise, i) =>
            (1 to 10).map: _ =>
              async:
                started.countDown()
                total.addAndGet(promise.await())

          started.await()
          promises.zipWithIndex.each: (p, i) =>
            p.fulfill(i + 1)

          waiters.each(_.await())
          total.get()
      . assert(_ == 550)

      test(m"Concurrent cancel of awaiting tasks"):
        supervise:
          val gate = Promise[Unit]()
          val cancelled = juca.AtomicInteger(0)
          val started = juc.CountDownLatch(20)

          val tasks = (1 to 20).map: _ =>
            async:
              started.countDown()
              try gate.await() catch case _: Async.Error => cancelled.incrementAndGet()
              relent()

          started.await()
          tasks.each(_.cancel())
          tasks.each(t => safely(t.await()))
          gate.cancel()
          cancelled.get()
      . assert(_ <= 20)

    suite(m"Race conditions in delegate"):
      test(m"Probate await with multiple children"):
        supervise:
          import probates.awaitProbate
          val numChildren = 30
          val completed = juca.AtomicInteger(0)
          val task = async:
            (1 to numChildren).each: _ =>
              async:
                snooze(20.0*Milli(Second))
                completed.incrementAndGet()

          task.await()
          completed.get()
      . assert(_ == 30)

      test(m"Probate cancel cancels all incomplete children"):
        supervise:
          import probates.cancelProbate
          val numChildren = 30
          val gate = Promise[Unit]()
          val completed = juca.AtomicInteger(0)
          val task = async:
            (1 to numChildren).each: _ =>
              async:
                gate.await()
                completed.incrementAndGet()

          task.await()
          completed.get()
      . assert(_ == 0)

    suite(m"Tenacity sleep behavior"):
      test(m"Retry with fixed tenacity actually delays between attempts"):
        supervise:
          given tenacity: Tenacity = Tenacity.fixed(40.0*Milli(Second)).limit(3)
          val attempts = juca.AtomicInteger(0)
          val start = jl.System.currentTimeMillis
          val result = capture[Tenacity.Error]:
            retry: (surrender, persevere) ?=>
              attempts.incrementAndGet()
              persevere()
          val elapsed = jl.System.currentTimeMillis - start
          (attempts.get(), elapsed >= 80L)
      . assert: (n, ok) =>
          n >= 3 && n <= 4 && ok

    suite(m"Promise edge cases"):
      test(m"Cancel on a new promise marks it cancelled"):
        val promise = Promise[Int]()
        promise.cancel()
        (promise.cancelled, promise.complete, promise.ready)
      . assert(_ == (true, false, true))

      test(m"Multiple cancels are idempotent"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.cancel()
        promise.cancel()
        promise.cancelled
      . assert(_ == true)

      test(m"Multiple offers do not change value once set"):
        val promise = Promise[Int]()
        promise.offer(5)
        promise.offer(10)
        promise.offer(15)
        promise.apply()
      . assert(_ == 5)

      test(m"Await on pre-fulfilled promise returns immediately, no waiters"):
        supervise:
          val promise = Promise[Int]()
          promise.fulfill(99)
          val before = jl.System.currentTimeMillis
          val result = promise.await()
          val elapsed = jl.System.currentTimeMillis - before
          (result, elapsed < 100L)
      . assert(_ == (99, true))

    suite(m"Task lifecycle"):
      test(m"Task ready before completion is false"):
        supervise:
          val gate = Promise[Unit]()
          val task = async(gate.await())
          val readyBefore = task.ready
          gate.fulfill(())
          task.await()
          (readyBefore, task.ready)
      . assert(_ == (false, true))

      test(m"Task ready transitions correctly"):
        supervise:
          val gate = Promise[Unit]()
          val task = async:
            gate.await()
            42
          val before = task.ready
          gate.fulfill(())
          task.await()
          (before, task.ready)
      . assert(_ == (false, true))

      test(m"Task await with timeout returns value"):
        supervise:
          async(7).await(1.0*Second)
      . assert(_ == 7)

      test(m"Task await with too-short timeout raises Timeout"):
        supervise:
          val gate = Promise[Unit]()
          val task = async(gate.await())
          val result = capture[Async.Error](task.await(50.0*Milli(Second)))
          gate.fulfill(())
          task.await()
          result.reason
      . assert(_ == Async.Error.Reason.Timeout)

    suite(m"Cancellation edge cases"):
      test(m"Cancelling a task before it has started still works"):
        supervise:
          val task = async:
            relent(42)
          task.cancel()
          val res = safely(task.await())
          res
      . assert(r => r == Unset || r == 42)

      test(m"Self-cancellation from within a task"):
        supervise:
          val task = async:
            summon[Worker].cancel()
            42
          val result = safely(task.await())
          result
      . assert(r => r == Unset || r == 42)

      test(m"Concurrent self-cancel and external cancel"):
        supervise:
          val task = async:
            summon[Worker].cancel()
            relent(42)
          task.cancel()
          safely(task.await())
      . assert(r => r == Unset || r == 42)

      test(m"Task cancelled while in promise.await raises Cancelled"):
        supervise:
          val gate = Promise[Unit]()
          val task = async:
            gate.attend()
            relent(42)
          task.cancel()
          gate.fulfill(())
          capture(task.await())
      . assert(_ == Async.Error(Async.Error.Reason.Cancelled))

    suite(m"Children of children"):
      test(m"Nested tasks with await probate all complete"):
        supervise:
          import probates.awaitProbate
          val counter = juca.AtomicInteger(0)
          val task = async:
            val a = async:
              counter.incrementAndGet()
              val b = async:
                counter.incrementAndGet()
                val c = async:
                  counter.incrementAndGet()
                  ()
                ()
              ()
            ()
          task.await()
          counter.get()
      . assert(_ == 3)

      test(m"Cancelling outer cancels nested children"):
        supervise:
          import probates.cancelProbate
          val gate = Promise[Unit]()
          val started = juc.CountDownLatch(3)
          val completed = juca.AtomicInteger(0)
          val task = async:
            val depth = async:
              started.countDown()
              async:
                started.countDown()
                async:
                  started.countDown()
                  gate.await()
                  completed.incrementAndGet()
                . await()
              . await()
            . await()

            relent(depth)
          started.await()
          task.cancel()
          safely(task.await())
          completed.get()
      . assert(_ == 0)

    suite(m"Worker introspection"):
      test(m"Worker has access to monitor inside body"):
        supervise:
          val found = juca.AtomicBoolean(false)
          val task = async:
            val worker: Worker = summon[Worker]
            found.set(!worker.ready)
          task.await()
          found.get()
      . assert(_ == true)

      test(m"Worker.relentlessness is non-negative"):
        supervise:
          val readout = juca.AtomicReference[Double](-1.0)
          val task = async:
            relent()
            relent()
            readout.set(summon[Worker].relentlessness)
            ()
          task.await()
          readout.get().nn >= 0.0
      . assert(_ == true)

    suite(m"Promise multiple-thread interactions"):
      test(m"Multiple threads racing to fulfill: only one wins"):
        supervise:
          val rounds = 50
          var allOk = true
          // A method, and not the lambda itself: `each` inlines its lambda, and the tasks made
          // in one inlined here would lose the capture sets inferred for them.
          def attempt(): Unit =
            val promise = Promise[Int]()
            val barrier = juc.CyclicBarrier(10)
            val winners = juca.AtomicInteger(0)
            val tasks = (1 to 10).map: i =>
              async:
                barrier.await()
                try
                  promise.fulfill(i)
                  winners.incrementAndGet()
                catch case _: Async.Error => ()
            tasks.each(_.await())
            if winners.get() != 1 then allOk = false

          (1 to rounds).each(_ => attempt())
          allOk
      . assert(_ == true)

      test(m"Mixed offer/cancel/fulfill leave promise in consistent state"):
        supervise:
          val rounds = 100
          var allOk = true
          (1 to rounds).each: _ =>
            val promise = Promise[Int]()
            val barrier = juc.CyclicBarrier(3)
            val a = async:
              barrier.await()
              promise.offer(1)
            val b = async:
              barrier.await()
              promise.cancel()
            val c = async:
              barrier.await()
              try promise.fulfill(2) catch case _: Async.Error => ()
            a.await(); b.await(); c.await()
            val isReady = promise.ready
            val isComplete = promise.complete
            val isCancelled = promise.cancelled
            // Either complete or cancelled; ready true; cannot be both complete and cancelled
            if !isReady then allOk = false
            if isComplete && isCancelled then allOk = false
          allOk
      . assert(_ == true)

    suite(m"Combinator edge cases"):
      test(m"Empty sequence returns an empty list"):
        supervise:
          Task.sequence(List[Task[Int]]()).await()
      . assert(_ == List[Int]())

      test(m"Single element sequence"):
        supervise:
          Task.sequence(List(async(42))).await()
      . assert(_ == List(42))

      test(m"Race with one already-complete task picks it"):
        supervise: (monitor: Monitor) ?=>
          val ready = async(99)
          ready.attend()
          val later = async:
            snooze(1.0*Second)
            relent(-1)
          val result = async(Sequence[Task[Int]^{monitor}](ready, later).race()).await()
          later.cancel()
          result
      . assert(_ == 99)

    suite(m"Stress with virtual threads"):
      test(m"1000 concurrent Promise.fulfill races"):
        supervise:
          val winners = juca.AtomicInteger(0)
          val tasks = (1 to 1000).map: _ =>
            async:
              val promise = Promise[Int]()
              val barrier = juc.CyclicBarrier(2)
              val a = async:
                barrier.await()
                try { promise.fulfill(1); 1 } catch case _: Async.Error => 0
              val b = async:
                barrier.await()
                try { promise.fulfill(2); 1 } catch case _: Async.Error => 0
              val w = a.await() + b.await()
              if w == 1 then winners.incrementAndGet()
              w
          val results = tasks.map(_.await())
          (results.forall(_ == 1), winners.get())
      . assert: (allOne, total) =>
          allOne && total == 1000

      test(m"Spawning tasks under load - no lost promises"):
        supervise:
          val n = 200
          import probates.awaitProbate
          val sums = juca.AtomicInteger(0)
          val outer = async:
            (1 to n).each: i =>
              async(sums.addAndGet(i))
          outer.await()
          sums.get()
      . assert(_ == (1 to 200).sum)

    suite(m"Daemon edge cases"):
      test(m"Daemon completes if not cancelled"):
        supervise:
          val done = Promise[Int]()
          val parent = async:
            val d = daemon:
              done.fulfill(42)
            done.await()
          parent.await()
          done.apply()
      . assert(_ == 42)

      test(m"Multiple daemons all started and cancelled"):
        supervise:
          import probates.cancelProbate
          val started = juc.CountDownLatch(10)
          val gate = Promise[Unit]()
          val finished = juca.AtomicInteger(0)
          val parent = async:
            (1 to 10).each: _ =>
              daemon:
                started.countDown()
                gate.attend()
                finished.incrementAndGet()
            started.await()
          parent.await()
          finished.get()
      . assert(_ == 0)

    suite(m"Snooze and sleep"):
      test(m"Snooze sleeps for approximately the given duration"):
        supervise:
          val gate = Promise[Long]()
          val task = async:
            val start = jl.System.currentTimeMillis
            snooze(50.0*Milli(Second))
            gate.fulfill(jl.System.currentTimeMillis - start)
          task.await()
          gate.apply().or(0L) >= 40L
      . assert(_ == true)

      // A permit left by an earlier `unpark` of the thread makes `parkNanos` return at once,
      // and a pooled carrier handed a task while it is still spinning keeps one. Only
      // cancellation may cut a snooze short, so it must still last its full duration.
      test(m"Snooze outlasts a stale park permit"):
        supervise:
          val gate = Promise[Long]()
          val task = async:
            java.util.concurrent.locks.LockSupport.unpark(jl.Thread.currentThread)
            val start = jl.System.currentTimeMillis
            snooze(50.0*Milli(Second))
            gate.fulfill(jl.System.currentTimeMillis - start)
          task.await()
          gate.apply().or(0L) >= 40L
      . assert(_ == true)

      test(m"Sleep waits out a duration"):
        supervise:
          val gate = Promise[Long]()
          val task = async:
            val start = jl.System.currentTimeMillis
            sleep(50.0*Milli(Second))
            gate.fulfill(jl.System.currentTimeMillis - start)
          task.await()
          gate.apply().or(0L) >= 40L
      . assert(_ == true)

      test(m"Sleep waits until an instant"):
        supervise:
          import abstractables.epochMillisecondsAbstractable
          val gate = Promise[Long]()
          val task = async:
            val start = jl.System.currentTimeMillis
            sleep(start + 50L)
            gate.fulfill(jl.System.currentTimeMillis - start)
          task.await()
          gate.apply().or(0L) >= 40L
      . assert(_ == true)

      test(m"Snooze until an instant is interrupted by cancel"):
        supervise:
          import abstractables.epochMillisecondsAbstractable
          val started = Promise[Unit]()
          val task = async:
            started.fulfill(())
            snooze(jl.System.currentTimeMillis + 10_000L)
            relent(42)
          started.await()
          task.cancel()
          safely(task.await())
      . assert(_ == Unset)

      test(m"Sleep is not cut short by cancel"):
        supervise:
          val started = Promise[Unit]()
          val gate = Promise[Long]()
          val task = async:
            started.fulfill(())
            val start = jl.System.currentTimeMillis
            sleep(100.0*Milli(Second))
            gate.fulfill(jl.System.currentTimeMillis - start)
            relent()
          started.await()
          task.cancel()
          safely(task.await())
          gate.apply().or(0L) >= 80L
      . assert(_ == true)

      test(m"Snooze inside cancelled task throws"):
        supervise:
          val started = Promise[Unit]()
          val task = async:
            started.fulfill(())
            snooze(10.0*Second)
            relent()
          started.await()
          task.cancel()
          safely(task.await())
      . assert(_ == Unset)

    suite(m"Race extension"):
      test(m"Race propagates result of fastest"):
        supervise:
          val gate = Promise[Unit]()
          val tasks = Sequence(
            async:
              snooze(200.0*Milli(Second))
              t"slow",
            async:
              gate.await()
              t"fast" )
          val task = async(tasks.race())
          gate.fulfill(())
          val result = task.await()
          result
      . assert(_ == t"fast")

      test(m"Race cancels losing tasks"):
        supervise:
          val loserGate = Promise[Unit]()
          val winnerGate = Promise[Unit]()
          val loser = async:
            loserGate.await()
            t"loser"
          val winner = async:
            winnerGate.await()
            t"winner"
          val tasks = Sequence(winner, loser)
          val raceTask = async(tasks.race())
          winnerGate.fulfill(())
          raceTask.await()
          snooze(200.0*Milli(Second))
          loser.ready
      . assert(_ == true)

    suite(m"Heap"):
      test(m"Heap.used returns a positive number of bytes"):
        Heap.used.long > 0L
      . assert(_ == true)

      test(m"Heap.limit is unset, or no less than what is used"):
        Heap.limit.lay(true)(_.long >= Heap.used.long)
      . assert(_ == true)

    suite(m"Hook"):
      test(m"Hook can be cancelled"):
        val cancelled = juca.AtomicBoolean(false)
        val hook = Hook(() => cancelled.set(true))
        hook.cancel()
        cancelled.get()
      . assert(_ == true)

    suite(m"Threads with a given stack size"):
      def descend(depth: Int): Int = if depth == 0 then 0 else 1 + descend(depth - 1)

      test(m"a deep recursion completes on a thread with a large stack"):
        given Threading = threads.stackThreads(512.mib)
        supervise(async(descend(400000)).await())
      . assert(_ == 400000)

      test(m"the same recursion exhausts a thread with a small stack"):
        given Threading = threads.stackThreads(256.kib)

        try supervise(async(descend(400000)).await()) yet t"completed"
        catch case error: StackOverflowError => t"exhausted"
      . assert(_ == t"exhausted")

      test(m"a task under stack threads runs on a platform thread"):
        given Threading = threads.stackThreads(1.mib)
        supervise(async(Thread.currentThread.nn.isVirtual).await())
      . assert(_ == false)

    suite(m"A lane's dedicated thread"):
      def descend(depth: Int): Int = if depth == 0 then 0 else 1 + descend(depth - 1)

      test(m"a submitted block's result is its task's"):
        val lane = Lane(t"illyria")
        import threads.virtualThreads
        supervise(lane.submit(() => 42).await()).also(lane.close())
      . assert(_ == 42)

      test(m"every submission runs on the lane's one thread"):
        val lane = Lane(t"illyria")
        import threads.virtualThreads

        supervise:
          val first = lane.submit(() => Thread.currentThread.nn)
          val second = async(lane.submit(() => Thread.currentThread.nn).await())
          (Universal.eq(first.await(), second.await()), first.await().getName.nn.tt)
        . also(lane.close())
      . assert(_ == (true, t"illyria"))

      test(m"a lane's thread is not the submitter's"):
        val lane = Lane(t"illyria")
        import threads.virtualThreads
        supervise(lane.submit(() => lane.current).await() -> lane.current).also(lane.close())
      . assert(_ == (true, false))

      test(m"blocks run in the order they were submitted"):
        val lane = Lane(t"illyria")
        val seen = java.util.concurrent.ConcurrentLinkedQueue[Int]()
        import threads.virtualThreads

        supervise:
          val tasks = (1 to 20).map: index =>
            val task = lane.submit { () => seen.add(index) }
            Thread.sleep(2)
            task

          tasks.foreach(_.await())

        lane.close()
        scala.List.from(seen.iterator.nn.asScala)
      . assert(_ == (1 to 20).toList)

      test(m"what a block throws is delivered when its task is awaited"):
        val lane = Lane(t"illyria")
        import threads.virtualThreads

        try supervise(lane.submit[Int](() => throw IllegalStateException("adrift")).await()).show
        catch case error: IllegalStateException => error.getMessage.nn.tt
        finally lane.close()
      . assert(_ == t"adrift")

      test(m"a lane goes on after a block has thrown"):
        val lane = Lane(t"illyria")
        import threads.virtualThreads

        supervise:
          val failed = lane.submit[Int](() => throw IllegalStateException("adrift"))
          val next = lane.submit(() => 7)
          safely(failed.await())
          next.await()
        . also(lane.close())
      . assert(_ == 7)

      test(m"a lane's thread has the stack it was given"):
        val lane = Lane(t"illyria", 512.mib)
        import threads.virtualThreads
        supervise(lane.submit(() => descend(400000)).await()).also(lane.close())
      . assert(_ == 400000)

      test(m"a closed lane's thread ends"):
        val lane = Lane(t"illyria")
        import threads.virtualThreads
        val thread = supervise(lane.submit(() => Thread.currentThread.nn).await())
        lane.close()
        thread.join(2000)
        thread.isAlive
      . assert(_ == false)

    suite(m"Multiple supervisors"):
      test(m"Platform supervisor can be used"):
        import threads.platformThreads
        supervise(async(42).await())
      . assert(_ == 42)

      test(m"Adaptive supervisor can be used"):
        import threads.adaptiveThreads
        supervise(async(42).await())
      . assert(_ == 42)

      test(m"Virtual supervisor can be used"):
        import threads.virtualThreads
        supervise(async(42).await())
      . assert(_ == 42)

    // The eager single-threaded model (issue #1450): platform-neutral, so its semantics are
    // pinned here on the JVM, though its purpose is Scala.js.
    suite(m"Javascript supervisor"):
      import threads.javascriptThreads

      test(m"a forked task runs eagerly and awaits immediately"):
        supervise(async(42).await())
      . assert(_ == 42)

      test(m"tasks fork in order and gather their results"):
        supervise:
          val order = juca.AtomicInteger(0)
          val tasks = List(async(order.incrementAndGet()), async(order.incrementAndGet()))
          Task.sequence(tasks).await()
      . assert(_ == List(1, 2))

      test(m"a task's failure is contained as on other supervisors"):
        supervise:
          import unsafeExceptions.canThrowAny
          val task = async { throw Exception("boom") }
          async(7).await()
      . assert(_ == 7)

      test(m"sleep completes instantly"):
        val start = java.lang.System.currentTimeMillis
        supervise(async(snooze(1.0*Second)).await())
        java.lang.System.currentTimeMillis - start < 500
      . assert(_ == true)

    suite(m"Promise.cancelled state queries"):
      test(m"Cancelled promise after fulfill remains cancelled.cancelled"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.cancelled
      . assert(_ == true)

      test(m"Promise after cancel reports complete=false"):
        val promise = Promise[Int]()
        promise.cancel()
        promise.complete
      . assert(_ == false)

    suite(m"Timeout"):
      test(m"Timeout fires action after duration"):
        supervise:
          val fired = Promise[Unit]()
          val t = Timeout(50.0*Milli(Second)):
            fired.fulfill(())
          fired.await(1.0*Second)
          fired.complete
      . assert(_ == true)

      test(m"Timeout.alive is true before firing"):
        supervise:
          val fired = Promise[Unit]()
          val t = Timeout(2.0*Second):
            fired.fulfill(())
          val before = t.alive
          before
      . assert(_ == true)

      test(m"Timeout.nudge extends the deadline"):
        supervise:
          val fired = juca.AtomicBoolean(false)
          val t = Timeout(50.0*Milli(Second)):
            fired.set(true)
          // Nudge it a few times before timeout
          (1 to 3).each: _ =>
            snooze(20.0*Milli(Second))
            t.nudge()
          fired.get()
      . assert(_ == false)

      test(m"A timeout which has fired is no longer alive"):
        supervise:
          val fired = Promise[Unit]()
          val t = Timeout(20.0*Milli(Second)):
            fired.fulfill(())
          fired.await(1.0*Second)
          t.alive
      . assert(_ == false)

      test(m"A nudge after a timeout has fired does not revive it"):
        supervise:
          val fired = Promise[Unit]()
          val t = Timeout(20.0*Milli(Second)):
            fired.fulfill(())
          fired.await(1.0*Second)
          t.nudge()
          t.alive
      . assert(_ == false)

      test(m"A timeout which is reset fires again"):
        supervise:
          val count = juca.AtomicInteger(0)
          val t = Timeout(20.0*Milli(Second)):
            count.incrementAndGet()
          snooze(150.0*Milli(Second))
          t.reset()
          snooze(150.0*Milli(Second))
          count.get()
      . assert(_ == 2)

      test(m"Of several resets at once, one restarts the timeout"):
        supervise:
          val count = juca.AtomicInteger(0)
          val gate = juca.AtomicBoolean(false)
          val t = Timeout(20.0*Milli(Second)):
            count.incrementAndGet()
          snooze(150.0*Milli(Second))

          val resets = (1 to 8).map: _ =>
            async:
              while !gate.get() do Thread.onSpinWait()
              t.reset()

          gate.set(true)
          resets.each(_.await())
          snooze(150.0*Milli(Second))
          count.get()
      . assert(_ == 2)

    suite(m"Stack & chain"):
      test(m"Worker stack contains the supervisor name"):
        supervise:
          val captured = juca.AtomicReference[Optional[Text]](Unset)
          val task = async:
            captured.set(summon[Worker].stack)
          task.await()
          val current: Optional[Text] = captured.get().nn
          val expected: Text = summon[Threading].supervisor().name
          current.lay(false)(_.contains(expected))
      . assert(_ == true)

      test(m"Nested workers' stack reflects nesting"):
        supervise:
          val captured = juca.AtomicReference[Optional[Text]](Unset)
          val task = async:
            val inner = async:
              captured.set(summon[Worker].stack)
            inner.await()
          task.await()
          val current: Optional[Text] = captured.get().nn
          current.lay(false)(_.contains(t"//"))
      . assert(_ == true)

    suite(m"Async names"):
      test(m"A valid name is accepted at compiletime"):
        val name: Name[Async] = worker
        name
      . assert(_ == t"worker")

      test(m"A name containing a separator is not a valid Async name"):
        demilitarize:
          val name: Name[Async] = n"bad/name"
      . assert(!_.nil)

      test(m"Constructing an invalid Async name raises Name.Error"):
        capture[Name.Error](Name[Async](t"bad/name")).message.show
      . assert(_ == t"the name bad/name is not valid because it must match [A-Za-z][A-Za-z0-9_-]*")

    suite(m"Concurrent stream details"):
      test(m"Concurrent stream preserves head element with delays"):
        supervise:
          val gate = Promise[Unit]()
          // [test-harness] a chain which waits on the gate under the monitor, evaluated by a task
          val stream: Chain[Int] = scala.caps.unsafe.unsafeAssumePure:
            1 #:: { gate.await(); 2 } #:: { 3 } #:: Chain.empty

          val task = async(stream.concurrent.head)
          gate.fulfill(())
          task.await()
      . assert(_ == 1)

    suite(m"Bidirectional cancellation"):
      test(m"Cancel propagates from parent to child via probate"):
        supervise:
          import probates.cancelProbate
          val childGate = Promise[Unit]()
          val childResult = juca.AtomicInteger(0)
          val task = async:
            val child = async:
              childGate.await()
              childResult.set(42)
            ()  // parent's body completes immediately
          // child is incomplete; probate.cancel cancels it
          task.await()
          childResult.get()
      . assert(_ == 0)

      test(m"Multiple sibling tasks all cancelled by probate"):
        supervise:
          import probates.cancelProbate
          val gate = Promise[Unit]()
          val started = juc.CountDownLatch(5)
          val completed = juca.AtomicInteger(0)
          val task = async:
            (1 to 5).each: _ =>
              async:
                started.countDown()
                gate.await()
                completed.incrementAndGet()
            started.await()
          task.await()
          completed.get()
      . assert(_ == 0)

    suite(m"Promise cancel/fulfill interleaving"):
      test(m"Awaiter sees fulfilled value if fulfill wins"):
        supervise:
          val promise = Promise[Int]()
          val barrier = juc.CyclicBarrier(2)
          val sawCancelled = juca.AtomicBoolean(false)
          val sawFulfilled = juca.AtomicBoolean(false)

          val awaiter = async:
            try
              val v = promise.await()
              if v == 42 then sawFulfilled.set(true)
            catch case _: Async.Error => sawCancelled.set(true)

            relent()

          val rounds = 100
          var fulfillFirst = 0
          var cancelFirst = 0
          (1 to rounds).each: _ =>
            val p = Promise[Int]()
            val a = async:
              p.offer(1)
            val b = async:
              p.cancel()
            a.await()
            b.await()
            if p.complete then fulfillFirst += 1
            else if p.cancelled then cancelFirst += 1

          awaiter.cancel()
          fulfillFirst + cancelFirst >= rounds
      . assert(_ == true)

    suite(m"Promise consistency"):
      test(m"State is monotonic: never goes backwards"):
        supervise:
          val rounds = 50
          var allMonotonic = true
          (1 to rounds).each: _ =>
            val promise = Promise[Int]()
            val sawIncomplete = juca.AtomicBoolean(false)
            val sawComplete = juca.AtomicBoolean(false)
            val sawCancelled = juca.AtomicBoolean(false)
            val barrier = juc.CyclicBarrier(3)

            val checker = async:
              barrier.await()
              (1 to 100).each: _ =>
                if promise.complete then sawComplete.set(true)
                if promise.cancelled then sawCancelled.set(true)
                if !promise.ready then sawIncomplete.set(true)
            val finisher = async:
              barrier.await()
              promise.offer(1)
            val canceller = async:
              barrier.await()
              promise.cancel()

            checker.await()
            finisher.await()
            canceller.await()

            // never both complete and cancelled
            if sawComplete.get() && sawCancelled.get() then allMonotonic = false
          allMonotonic
      . assert(_ == true)

    suite(m"Panic probate"):
      test(m"Panic probate with all children complete passes"):
        supervise:
          import probates.panicProbate
          val task = async:
            async(()).await()
          task.await()
          true
      . assert(_ == true)

    suite(m"Mixed scenarios"):
      test(m"Cancel a task while many are awaiting same promise"):
        supervise:
          val gate = Promise[Int]()
          val started = juc.CountDownLatch(20)
          val first = async:
            started.countDown()
            relent(gate.await())
          val rest = (1 to 19).map: _ =>
            async:
              started.countDown()
              gate.await()
          started.await()
          first.cancel()
          gate.fulfill(7)
          Set.from(rest.map(_.await()))
      . assert(_ == Set(7))

      test(m"Awaiting a promise from many tasks each with timeouts"):
        supervise:
          val promise = Promise[Int]()
          val timedOut = juca.AtomicInteger(0)
          val tasks = (1 to 10).map: _ =>
            async:
              try
                promise.await(50.0*Milli(Second))
              catch case _: Async.Error =>
                timedOut.incrementAndGet()
                -1
          tasks.each(_.await())
          timedOut.get()
      . assert(_ == 10)

      test(m"Heavy parent-child cancellation cascade"):
        supervise:
          import probates.cancelProbate
          val depth = 20
          val gate = Promise[Unit]()
          val completed = juca.AtomicInteger(0)
          val started = juc.CountDownLatch(1)

          def make(d: Int)(using monitor: Monitor, probate: Probate.Shared)
          :   ((Task[Unit] & Cancellable) emits Async.Error)^{monitor, probate} =
            async:
              if d == 0 then
                started.countDown()
                gate.await()
                completed.incrementAndGet()
              else
                make(d - 1).await()

              relent()

          val task = make(depth)
          started.await()
          task.cancel()
          safely(task.await())
          completed.get()
      . assert(_ == 0)

      test(m"Promise.await with multiple cancellations"):
        supervise:
          val promise = Promise[Int]()
          val barrier = juc.CyclicBarrier(20)
          val cancelled = juca.AtomicInteger(0)
          val completed = juca.AtomicInteger(0)
          val tasks = (1 to 20).map: _ =>
            async:
              barrier.await()
              try
                promise.await()
                completed.incrementAndGet()
              catch case _: Async.Error =>
                cancelled.incrementAndGet()
          Thread.sleep(10)
          promise.cancel()
          tasks.each(_.await())
          (cancelled.get(), completed.get())
      . assert: (c, ok) =>
          c == 20 && ok == 0

    suite(m"Sequence error propagation"):
      test(m"Sequence with one cancelled task raises"):
        supervise: (monitor: Monitor) ?=>
          val good = async(1)
          val bad = async:
            snooze(1.0*Second)
            relent(2)
          bad.cancel()
          val seq = Task.sequence(List[Task[Int]^{monitor}](good, bad))
          val result = capture[Async.Error](seq.await())
          result.reason
      . assert(_ == Async.Error.Reason.Cancelled)

    suite(m"Tenacity exponential limits"):
      test(m"Exponential.limit aborts at limit"):
        val tenacity: Tenacity = Tenacity.exponential(1.0*Milli(Second), 1.5).limit(2)
        val result = capture[Tenacity.Error](tenacity.delay(Prim + 2))
        result.count
      . assert(_ == 2)

      test(m"Retry exponential delays grow"):
        supervise:
          given tenacity: Tenacity = Tenacity.exponential(10.0*Milli(Second), 2.0).limit(4)
          val attempts = juca.AtomicInteger(0)
          val start = jl.System.currentTimeMillis
          val result = capture[Tenacity.Error]:
            retry: (surrender, persevere) ?=>
              attempts.incrementAndGet()
              persevere()
          val elapsed = jl.System.currentTimeMillis - start
          // 4 attempts: delays 0, 10, 20, 40 = 70ms total minimum
          (attempts.get(), elapsed >= 60L)
      . assert: (n, ok) =>
          n == 4 && ok

    suite(m"Typed asynchronous errors"):
      test(m"Awaiting a failed task delivers its body's typed error"):
        supervise:
          capture[CueError](async(abort(CueError(7))).await()).value
      . assert(_ == 7)

      test(m"Awaiting a successful task delivers its value"):
        supervise:
          async(2 + 3).await()
      . assert(_ == 5)

      test(m"A raised (non-aborting) error still fails the task"):
        supervise:
          capture[CueError]:
            async:
              raise(CueError(4))
              99
            . await()
          . value
      . assert(_ == 4)

      test(m"An error handled inside the task does not surface at await"):
        supervise:
          async:
            safely(abort(CueError(1))).or(99)
          . await()
      . assert(_ == 99)

      test(m"Cancellation surfaces as Async.Error, not the body's error type"):
        supervise:
          val task = async:
            snooze(1.0*Second)
            relent(abort(CueError(1)))
          task.cancel()
          capture[Async.Error](task.await()).reason
      . assert(_ == Async.Error.Reason.Cancelled)

      test(m"A task that raises one of two error types delivers the one that occurred"):
        supervise:
          def make(flag: Boolean) = async:
            if flag then abort(CueError(1)) else abort(LineError(t"b"))
          capture[CueError](make(true).await()).value
      . assert(_ == 1)

    suite(m"Asynchronous error handlers"):
      test(m"A daemon's raised error escalates to Fault, not an enclosing handler"):
        daemonEscalates()
      . assert(_ == (0, 1))

      test(m"A successful daemon never invokes the handler"):
        daemonSucceeds()
      . assert(_ == (true, false))

      test(m"A thrown exception in a daemon escalates rather than vanishing silently"):
        supervise:
          val signal = Promise[Int]()
          val hook = Vm.intercept[Fault]:
            signal.offer(1)

          daemon(throw RuntimeException("boom"))
          val delivered = safely(signal.await(2.0*Second)).or(0)
          hook.cancel()
          delivered
      . assert(_ == 1)

      test(m"A shutdown hook can be registered and cancelled"):
        val hook = Vm.intercept[Shutdown](())
        hook.cancel()
        true
      . assert(_ == true)

    suite(m"Failures while a strand is shutting down"):
      // A probate whose `trap` throws stands in for anything which can fail on the way out of a
      // dead strand — in the reported case, the classload of `Fulfillment.Failed` against a jar
      // replaced underneath a long-running daemon. The strand dies either way; what must never
      // happen is that its promise is left unsettled, parking every joiner on it forever.
      object brokenProbate extends Probate:
        def cleanup(monitor: Monitor): Unit = ()

        override def trap(worker: Worker, error: Error): Remedy =
          throw RuntimeException("trap failed")

      test(m"A daemon whose trap throws still settles its promise"):
        supervise:
          given probate: Probate = brokenProbate
          val signal = Promise[Int]()
          val hook = Vm.intercept[Fault](signal.offer(1))
          val d = daemon(raise(CueError(1)))

          // Attended from a separate strand so that the assertion can time out rather than hang if
          // the promise is never settled.
          val attended = async(d.attend() yet true)
          val settled = safely(attended.await(5.0*Second)).or(false)
          hook.cancel()
          settled
      . assert(_ == true)

      test(m"A daemon whose trap throws escalates the failure"):
        supervise:
          given probate: Probate = brokenProbate
          val signal = Promise[Int]()
          val hook = Vm.intercept[Fault](signal.offer(1))
          daemon(throw RuntimeException("boom"))
          val delivered = safely(signal.await(5.0*Second)).or(0)
          hook.cancel()
          delivered
      . assert(_ == 1)
