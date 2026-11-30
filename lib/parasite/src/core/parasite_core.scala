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

import scala.caps
import scala.language.experimental.pureFunctions
import scala.reflect.ClassTag

import anticipation.*
import contingency.*
import denominative.*
import digression.*
import fulminate.*
import nomenclature.*
import prepositional.*
import rudiments.Atomic
import symbolism.*
import vacuous.*
import abstractables.nanosecondsAbstractable

// Objects rather than packages, since their givens are capabilities, and a field of capability type
// must live in an object that is one; each declares the global supervisors it hands out.
object threads
extends anticipation.Durable
uses PlatformSupervisor, VirtualSupervisor, AdaptiveSupervisor, PooledSupervisor,
  JavascriptSupervisor:

  given platformThreads: Threading = () => PlatformSupervisor
  given virtualThreads: Threading = () => VirtualSupervisor
  given adaptiveThreads: Threading = () => AdaptiveSupervisor
  // Tasks on reusable carrier threads (see `PoolingSupervisor`): for fine-grained fan-out,
  // where a thread start per task would dominate.
  given pooledThreads: Threading = () => PooledSupervisor

  // Every task on a platform thread of its own with a stack of `stack` bytes, for work which
  // recurses deeply. Not a given, since it takes the size: bind it for a `supervise` block,
  // as `given Threading = threads.stackThreads(256.mib)`.
  def stackThreads(stack: rudiments.Memory): Threading =
    val supervisor: StackSupervisor = StackSupervisor(stack)
    () => supervisor

  // The model for Scala.js (issue #1450): tasks run eagerly at `fork`, so structured
  // gather-style concurrency works on the event loop, with the limitations documented on
  // `JavascriptSupervisor`.
  given javascriptThreads: Threading = () => JavascriptSupervisor

package probates:
  // Cleanup runs on the completing scope's own strand, with no ambient `Monitor`: the scope
  // itself — a dying worker, or the root of a `supervise` block — licenses the suspension.
  given awaitProbate: Probate = monitor => monitor.delegate(_.attend()(using monitor))

  given cancelProbate: Probate = _.delegate(_.cancel())

  given panicProbate: Probate = _.delegate: child =>
    if !child.ready then fulminate.panic(m"asynchronous child task did not complete")

  // The only capturing probate: its instance closes over the ambient `Tactic`, so it is
  // `Probate.Shared`.
  given failProbate: (tactic: Tactic[Async.Error]) => (Probate^{tactic}) = _.delegate: child =>
    if !child.ready then raise(Async.Error(Async.Error.Reason.Incomplete))

object supervisors extends anticipation.Durable uses PlatformSupervisor:
  given globalSupervisor: Supervisor = PlatformSupervisor

// A process-lifetime monitor for blocking *outside* any `supervise` scope: it parks the calling
// platform thread and supervises nothing. A deliberate, explicitly-imported escape hatch for
// call sites (daemon lifecycles, process-lifetime waits) where no supervision scope can exist;
// prefer `supervise` wherever the blocking region is already scoped. (An object, not a `package`,
// because a top-level field of capability type must live in an object extending `Capability`;
// `Durable`, like the monitor it holds, so that a durable class may start a task under it.)
object unsupervised extends anticipation.Durable uses PlatformSupervisor:
  given orphanMonitor: Monitor = Root(PlatformSupervisor)

package retryTenacities:
  // This file reads a bare `Long` duration as nanoseconds (see the import of
  // `nanosecondsAbstractable` above), which is the unit `Tenacity#delay` yields; the exponential
  // backoffs are stated in milliseconds, so they are scaled here rather than written raw.
  private val millisecond: Long = 1_000_000L

  given exponentialForeverTenacity: Tenacity = Tenacity.exponential(10L*millisecond, 1.2)

  given exponentialFiveTimesTenacity: Tenacity =
    Tenacity.exponential(10L*millisecond, 1.2).limit(5)

  given exponentialTenTimesTenacity: Tenacity =
    Tenacity.exponential(10L*millisecond, 1.2).limit(10)

  given fixedNoDelayForeverTenacity: Tenacity = Tenacity.fixed(0L)
  given fixedNoDelayFiveTimesTenacity: Tenacity = Tenacity.fixed(0L).limit(5)
  given fixedNoDelayTenTimesTenacity: Tenacity = Tenacity.fixed(0L).limit(10)

transparent inline def monitor: Monitor^ = infer[Monitor^]

// Like `async`, but fire-and-forget: a daemon is never joined, so an error cannot surface at a
// join. The body runs on a worker thread that outlives the call, so — unlike `async`, which is
// awaited within the capturing scope — it must be *hygienic*: it may not capture any capability
// from an enclosing scope (a `boundary.Label`, a `using`-block file handle, …) whose lifetime could
// end before the worker. This is expressed by the pure context-function arrow `?->{}`: capturing a
// plain value is fine, and the body may freely *open and own* its own capabilities, but it may not
// close over an outer one. So, like `async`, the daemon supplies its own label-free `AsyncTactic`
// rather than letting the body capture an ambient `Emit`; a raised error fails the worker and
// reaches the nearest `contain`/`Probate`.
def daemon[error <: Hazard](using Codepoint)
  ( evaluate: (Worker, Tactic[error]) ?->{} Unit )
  ( using monitor: Monitor^, probate: Probate.Shared )
:   Daemon^{monitor, probate} =

  val tactic = AsyncTactic[error]()
  Daemon: worker => evaluate(using worker, tactic)


// Contains *thrown* exceptions escaping a region of fire-and-forget work:
// `contain { case … => … }.protect { … }`. The handler maps an escaped exception to a `Remedy`; the
// containment is a child supervision scope of the enclosing `Monitor`, so unmatched or rejected
// errors chain outwards to the parent scope's probate, up to the root. Distinct from the typed
// `trap` (declared emitted errors).
def contain(handler: PartialFunction[Error, Remedy]^{caps.any.only[anticipation.Durable]})
  ( using outer: Probate.Shared )
:   Containment^{handler, outer} =

  Containment(handler, outer)

// `X emits error` is the one concept "X can produce these errors as an out-of-band side-channel",
// reified two ways. For a `Task`, it is the bound `Task[result] { type Error <: e }` on its member;
// the bound (not an equality) keeps the error covariant, so a task failing only with `Async.Error`
// is usable where `emits ActError` is expected, and `await`'s `raises (Error | Async.Error)` simply
// converts the emission to a value-replacing exit in the caller's scope. For anything else it is
// the side-effect obligation `Emit[error] ?=> X` — the weaker sibling of `raises error`
// (`Tactic[error] ?=>`). The `Task` branch reduces to a refinement, not a context function, so it
// avoids the match-type-in-return-position erasure crash documented on `raising`.
infix type emits[left, error <: Hazard] = left match
  case Task[?] => left { type Error <: error }
  case _       => Emit[error] ?=> left

// `error` is the union of error types the body may `raise`, inferred exactly as for synchronous
// `raises`, and carried in the task's `Error` member so it can be delivered, still typed, at the
// join. The body is evaluated with an `AsyncTactic[error]` that records a raised error as the
// worker's `Failed` outcome instead of trying to break a stack-confined `boundary` across threads.
//
// The handle's type follows the body's (`Spawnable`): a body which is `Relenting[result]` —
// one which ends at a cancellation point — gives a `Task[result] & Cancellable`, and any other
// body gives a `Task` which cannot be cancelled through its handle.
def async[body, error <: Hazard](using Codepoint)
  ( evaluate: (Worker, Tactic[error]) ?->{caps.any.only[anticipation.Durable]} body )
  ( using monitor: Monitor^, probate: Probate.Shared, spawnable: body is Spawnable )
:   ((Task[spawnable.Result] & spawnable.Mark) emits (error | Async.Error))^{evaluate, monitor,
      probate} =

  // The tactic is per-task bookkeeping owned by the worker; laundered so the handle's
  // capture set need not name a local.
  // [construction-fresh] fresh AsyncTactic per task laundered
  val tactic = caps.unsafe.unsafeAssumePure(AsyncTactic[error]())
  Task[spawnable.Result, error | Async.Error]
    ( worker => spawnable.result(evaluate(using worker, tactic)), name = Unset )


def task[body, error <: Hazard](using Codepoint)(name: Name[Async])
  ( evaluate: (Worker, Tactic[error]) ?->{caps.any.only[anticipation.Durable]} body )
  ( using monitor: Monitor^, probate: Probate.Shared, spawnable: body is Spawnable )
:   ((Task[spawnable.Result] & spawnable.Mark) emits (error | Async.Error))^{evaluate, monitor,
      probate} =

  // As in `async` above.
  // [construction-fresh] fresh AsyncTactic per task laundered
  val tactic = caps.unsafe.unsafeAssumePure(AsyncTactic[error]())
  Task[spawnable.Result, error | Async.Error]
    ( worker => spawnable.result(evaluate(using worker, tactic)), name = name )


// A task that OWNS an exclusive resource. A task body may capture only shared capabilities
// (the handle is a shared `Monitor`, and retains the body), so an exclusive resource — a
// `Producer^` to feed, a `Stream^` to pump, a loop object to run — cannot be closed over. It
// is transferred instead: `consume` takes it from the caller, which can no longer use it, and
// the body receives it as its sole user, as its first context parameter:
//
//     producer.transfer: (producer, _, _) ?=> producer().put(…)
//
// The worker's retention of the resource is asserted here, once: the transfer is what makes
// it honest.
extension [resource](consume resource: resource^)
  def transfer[body, error <: Hazard](using Codepoint)
    ( evaluate: (Task.Owned[resource], Worker, Tactic[error])
                  ?->{caps.any.only[anticipation.Durable]} body )
    ( using monitor: Monitor^, probate: Probate.Shared, spawnable: body is Spawnable )
  :   ((Task[spawnable.Result] & spawnable.Mark) emits (error | Async.Error))^{evaluate,
        monitor, probate} =

    // [construction-fresh] fresh AsyncTactic per task laundered
    val tactic = caps.unsafe.unsafeAssumePure(AsyncTactic[error]())
    val owned = Task.Owned[resource](resource.asInstanceOf[AnyRef])

    // Pure by assertion: the body's only non-shared capture is the resource just transferred,
    // whose previous owner consumed it.
    val run: Worker -> spawnable.Result =
      // [transfer] body captures resource consumed by previous owner
      caps.unsafe.unsafeAssumePure: (worker: Worker) =>
        spawnable.result(evaluate(using owned, worker, tactic))

    Task[spawnable.Result, error | Async.Error](run, name = Unset)

  // As `transfer`, for a named task.
  def transfer[body, error <: Hazard](using Codepoint)(name: Name[Async])
    ( evaluate: (Task.Owned[resource], Worker, Tactic[error])
                  ?->{caps.any.only[anticipation.Durable]} body )
    ( using monitor: Monitor^, probate: Probate.Shared, spawnable: body is Spawnable )
  :   ((Task[spawnable.Result] & spawnable.Mark) emits (error | Async.Error))^{evaluate,
        monitor, probate} =

    // [construction-fresh] fresh AsyncTactic per task laundered
    val tactic = caps.unsafe.unsafeAssumePure(AsyncTactic[error]())
    val owned = Task.Owned[resource](resource.asInstanceOf[AnyRef])

    val run: Worker -> spawnable.Result =
      // [transfer] body captures resource consumed by previous owner
      caps.unsafe.unsafeAssumePure: (worker: Worker) =>
        spawnable.result(evaluate(using owned, worker, tactic))

    Task[spawnable.Result, error | Async.Error](run, name = name)


// The cancellation point: a cancelled task stops here. The second form yields its argument, for
// the last line of a body whose result is computed before it. Each gives a `Relenting`,
// which is what makes a task whose body ends in one `Cancellable`.
def relent()(using Worker): Relenting[Unit] = Relenting(monitor.relent())

def relent[result](value: result)(using Worker): Relenting[result] =
  monitor.relent()
  Relenting(value)

def cancel[result]()(using Monitor^): Unit = monitor.cancel()

// Pauses the current strand until a duration has elapsed or an instant has arrived, whichever
// kind of value is given (`Schedulable`). A snooze is a cancellation point: a cancelled task wakes
// from it at once.
def snooze[time: Schedulable](time: time)(using Monitor^): Relenting[Unit] =
  Relenting(monitor.snooze(time.remaining))

// As `snooze`, but waits out its whole deadline. It parks through the supervisor rather than
// the monitor, whose `snooze` would refuse a cancelled task at once, and an early wakeup —
// spurious, or the interrupt a cancellation delivers — re-parks for the time still remaining,
// consuming the interrupt so that the next park is not cut short by it. The task's cancelled
// state persists, so it still stops at its next `snooze` or `relent()`.
def sleep[time: Schedulable](time: time)(using Monitor^): Unit =
  val deadline = jl.System.nanoTime + time.remaining

  while deadline > jl.System.nanoTime do
    monitor.supervisor.sleep(deadline - jl.System.nanoTime)
    if monitor.supervisor.interrupted() then ()

extension [result](stream: Chain[result])
  def concurrent(using monitor: Monitor^, probate: Probate.Shared)
  :   (Tactic[Async.Error]^) ?->{monitor, probate} Chain[result] =

    // The task is created and awaited under the same monitor; there is no aliased writer.
    if async(stream.nil).await() then Chain() else stream match
      // The `nil` check above already forced the first cell (inside a task, since forcing may
      // block on a live source), so this match forces nothing further.
      case head #:: tail => head #:: tail.concurrent
      case _             => Chain()


// The block's parameter is named so that a capture-checking error about a task which would
// outlive its supervisor names `monitor`, and not a synthetic `contextual$1`.
//
// The scope owns the tasks started directly under it: when the block ends, normally or not, the
// probate decides the fate of each one still running — awaited, cancelled, or reported — exactly
// as it does for the children of a task. So `supervise` does not return while a child runs.
def supervise[result](block: (monitor: Monitor) ?=> result)
  ( using threading: Threading, codepoint: Codepoint, probate: Probate.Shared )
:   (Tactic[Async.Error]^) ?->{block, threading, probate} result =

  val root = Root(threading.supervisor())
  try block(using root) finally probate.cleanup(root)


// Runs the numbered jobs `job(0)` to `job(count - 1)` across at most `parallelism` tasks, each
// taking the next index from a shared counter, and returns every result in index order once all
// have completed. This is the bounded fan-out for a batch of small jobs: a task is a virtual
// thread, whose start and join cost a few microseconds, so the spawn cost here is paid
// `parallelism` times rather than `count` times — the form to prefer over one `async` per element
// whenever the elements outnumber the cores and each is cheap. Results are kept in a plain array
// indexed by job number, so the output is ordered by job, not by completion. A job's exception
// fails its task and surfaces here at that task's join, as it would from an `await`.
def concurrently[result: ClassTag](count: Int, parallelism: Int)
  ( job: Int ->{caps.any.only[anticipation.Durable]} result )
  ( using monitor: Monitor^, probate: Probate.Shared, codepoint: Codepoint )
:   (Tactic[Async.Error]^) ?->{job, monitor, probate} Array[result]^{} =

  val index: Atomic[Int] = Atomic(0)

  // The slots are a thread-safe Java array, which the checker sees as a plain value: every worker
  // writes only the indices it has claimed through the counter, and the array is read only after
  // every worker has joined. (An exclusive `Array[result]^` could not be shared by the task
  // bodies, which may capture only shared capabilities.)
  val output = java.util.concurrent.atomic.AtomicReferenceArray[result](count)

  // Sealed to pure handles as the `sequence` façade does: the workers are started and joined
  // inside this one call, so their captures (the job, the scope) never escape.
  val tasks: List[Task[Unit]] =
    List.fill(parallelism.min(count).max(0)):
      // [construction-fresh] fresh worker task handles sealed pure
      caps.unsafe.unsafeAssumePure:
        async:
          var running = true

          while running do
            // `ere` yields the counter's prior value: the index this worker has claimed.
            val i = index.ere(_ + 1)
            if i >= count then running = false else output.set(i, job(i))

  // Joined here rather than through `sequence`, which would start one more task for the join;
  // through the stdlib bridge because a `Task` join inside an `each` lambda trips the compiler.
  tasks.stdlib.foreach: (task: Task[Unit]) => task.join()

  Array.tabulate(count)(output.get(_).nn)


def retry[value](evaluate: (surrender: () => Nothing, persevere: () => Nothing) ?=> value)
  ( using tenacity: Tenacity, monitor: Monitor )
:   (Tactic[Tenacity.Error]^) ?->{evaluate, monitor} value =

  @tailrec
  def recur(attempt: Ordinal): value =
    boundary[Perseverance[value]]: label ?=>
      monitor.snooze(summon[Tenacity].delay(attempt).lest(Tenacity.Error(attempt.n1)))
      def surrender(): Nothing = boundary.break(Perseverance.Surrender)
      def persevere(): Nothing = boundary.break(Perseverance.Persevere)

      Perseverance.Prevail(evaluate(using surrender, persevere))

    . match
      case Perseverance.Surrender      => abort(Tenacity.Error(attempt.n1))
      case Perseverance.Prevail(value) => value
      case Perseverance.Persevere      => recur(attempt + 1)

  recur(Prim)


extension [target](value: target)
  def intercept[event](using interceptable: event is Interceptable onto target)
    ( action: (event: event) ?=> Unit )
  :   Hook^ =

    Hook(interceptable.register(value, action(using _)))
