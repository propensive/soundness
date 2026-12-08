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

import scala.annotation.targetName
import scala.caps
import scala.language.experimental.pureFunctions

import anticipation.*
import contingency.*
import digression.*
import fulminate.Hazard
import mercator.*
import nomenclature.*
import prepositional.*
import rudiments.{each, map}
import vacuous.*

object Task:
  def apply[result, error <: Hazard]
    ( evaluate: Worker ->{caps.any.only[anticipation.Durable]} result, name: Optional[Name[Async]] )
    ( using monitor: Monitor^, codepoint: Codepoint, probate: Probate.Shared )
  :   ((Task[result] & Cancellable) { type Error = error })^{monitor, probate, evaluate} =

    // The handle is a fresh (`^`) capability — a `Task` IS a `Worker` — so both the handle
    // and its body closure are honestly tracked (D6 ruling, 2026-07-16). Composition over
    // collections of tasks goes through the sealed pure façade (`Task.monad` and the
    // `sequence` extensions below).
    val evaluate0: Worker^ ->{evaluate} result = evaluate
    inline def name0: Optional[Name[Async]] = name

    // The handle retains the monitor, probate and body — the declared result type says so —
    // but the fresh capability the new `Worker` instance itself constitutes cannot flow into
    // that set, so it is laundered away here, once, at the construction site.
    // [construction-fresh] new Worker with Task handle laundered at construction
    scala.caps.unsafe.unsafeAssumePure:
      new Worker(codepoint, monitor, probate) with Task[result] with Cancellable:
        type Result = result
        type Error = error
        def name: Optional[Name[Async]] = name0
        def daemon: Boolean = false
        protected[parasite] def halt(): Unit = cancel()
        def evaluate(worker: Worker): Result = evaluate0(worker)

        def await()(using monitor: Monitor^)
        :   (Tactic[error | Async.Error]^) ?->{this, monitor} result =

          deliver[error]()

        def await[duration: Abstractable across Durations to Long](duration: duration)
          ( using monitor: Monitor^ )
        :   (Tactic[error | Async.Error]^) ?->{this, monitor} result =

          deliver[error, duration](duration)


  // The transferred resource as a task body receives it: a pure carrier of the exclusive
  // capability the spawner consumed, read as a fresh exclusive reference on each access (the
  // `Reader` classes' `AnyRef` rim). A carrier rather than the capability itself because a body
  // parameter typed `resource^` references the root capability, which the uses check rejects.
  final class Owned[+resource] private[parasite] (resource0: AnyRef):
    inline def apply(): resource^ = Universal.cast[resource^](resource0)

  // THE PURE FAÇADE (D6 ruling, option c): `mercator.Monad[Task]` abstracts over `Task` as a
  // *pure* type constructor, but a `Task` handle is an honest capability (a `Worker`), so the
  // fresh handles produced by `async`/`bind`/`map` are sealed to the pure `Task` the `Monad`
  // interface demands — once, here, at the composition boundary. The capture is recoverable
  // bookkeeping: the tasks are bound and awaited within the same `Monitor` scope this given
  // requires.
  // [field-purity] monad[Task] given captures resolution-scoped monitor
  given monad: (Monitor^, Probate.Shared) => Monad[Task] = caps.unsafe.unsafeAssumePure:
    new Monad[Task]:
      // `Monad`'s lambdas are unrestricted; a task body may capture only shared capabilities, so
      // the façade asserts that of the lambda as it does purity of the handle.
      def bind[value, value2](value: Task[value])(lambda: value => Task[value2]): Task[value2] =
        // [construction-fresh] fresh bound Task handle sealed for pure fa\u00e7ade
        caps.unsafe.unsafeAssumePure(value.bind(caps.unsafe.unsafeAssumePure(lambda)))

      // [construction-fresh] fresh async Task handle sealed for pure fa\u00e7ade
      def point[value](value: value): Task[value] = caps.unsafe.unsafeAssumePure(async(value))

      def apply[value, value2](value: Task[value])(lambda: value => value2): Task[value2] =
        // [construction-fresh] fresh mapped Task handle sealed for pure fa\u00e7ade
        caps.unsafe.unsafeAssumePure(value.map(caps.unsafe.unsafeAssumePure(lambda)))

  // The monadic form of `snooze`: a task which completes after the duration, for composition
  // with `bind`/`map` without suspending the calling strand.
  def sleep[time: Schedulable](time: time)
    ( using monitor: Monitor^, probate: Probate.Shared, codepoint: Codepoint )
  :   ((Task[Unit] & Cancellable) emits Async.Error)^{monitor, probate} =

    async(snooze(time))


  // The joined handle captures what each task does, and the scope it is started under: like
  // any task, it cannot leave the `supervise` block. `scope` is the tasks' common capture set.
  extension [result, scope^ <: {caps.any.only[anticipation.Durable]}]
    ( tasks: List[Task[result]^{scope}] )

    def sequence(using monitor: Monitor^, probate: Probate.Shared)
    :   ((Task[List[result]] & Cancellable) emits Async.Error)^{scope, monitor, probate} =

      async(relent(tasks.map(_.join())))

  // One `race` per collection, not one through `Traversable`: a typeclass instance resolved for
  // an element type which captures (a tracked task) does not conform at the use site. As with
  // `sequence`, `scope` is the tasks' common capture set.
  extension [result, scope^ <: {caps.any.only[anticipation.Durable]}]
    ( tasks: List[Task[result]^{scope}] )

    def race()(using monitor: Monitor^, probate: Probate.Shared)
    :   (Tactic[Async.Error]^) ?->{scope, monitor, probate} result =

      contest(tasks)

  extension [result, scope^ <: {caps.any.only[anticipation.Durable]}]
    ( tasks: Sequence[Task[result]^{scope}] )

    @targetName("raceSequence")
    def race()(using monitor: Monitor^, probate: Probate.Shared)
    :   (Tactic[Async.Error]^) ?->{scope, monitor, probate} result =

      contest(List.from(Sequence.iterator(tasks)))

  extension [result, scope^ <: {caps.any.only[anticipation.Durable]}]
    ( tasks: Chain[Task[result]^{scope}] )

    @targetName("raceChain")
    def race()(using monitor: Monitor^, probate: Probate.Shared)
    :   (Tactic[Async.Error]^) ?->{scope, monitor, probate} result =

      contest(List.from(Chain.iterator(tasks)))

  extension [result, scope^ <: {caps.any.only[anticipation.Durable]}]
    ( tasks: Set[Task[result]^{scope}] )

    @targetName("raceSet")
    def race()(using monitor: Monitor^, probate: Probate.Shared)
    :   (Tactic[Async.Error]^) ?->{scope, monitor, probate} result =

      contest(List.from(Set.iterator(tasks)))

  extension [result, scope^ <: {caps.any.only[anticipation.Durable]}]
    ( tasks: Iterable[Task[result]^{scope}] )

    @targetName("raceIterable")
    def race()(using monitor: Monitor^, probate: Probate.Shared)
    :   (Tactic[Async.Error]^) ?->{scope, monitor, probate} result =

      contest(List.from(tasks))

  private def contest[result, scope^ <: {caps.any.only[anticipation.Durable]}]
    ( list: List[Task[result]^{scope}] )
    ( using monitor: Monitor^, probate: Probate.Shared )
  :   (Tactic[Async.Error]^) ?->{scope, monitor, probate} result =

    val promise: Promise[result] = Promise()

    list.map: task =>
      task.map(promise.offer(_))
      ()

    try promise.await() finally list.map(_.halt())

// A task carries the error type its body may raise as the `Error` member, refined by the `emits`
// alias (`Task[result] emits error` = `Task[result] { type Error <: error }`). It is preserved to
// `await`, where it is delivered through the caller's in-scope `Tactic`. `Async.Error`
// (cancellation or timeout) is always a possible outcome, so it is added at the `await` site, not
// the member.
trait Task[+result]:
  type Error <: Hazard

  def ready: Boolean
  def attend()(using Monitor^): Unit

  // Cancellation is not a member: a task is `Cancellable` only if its body was `Relenting`
  // (see `Spawnable`). This is the same operation for parasite's own combinators, which may
  // cancel any task: `race` cancels its losers, whatever they are.
  protected[parasite] def halt(): Unit

  def await()(using monitor: Monitor^): (Tactic[Error | Async.Error]^) ?->{this, monitor} result

  def await[duration: Abstractable across Durations to Long](duration: duration)
    ( using monitor: Monitor^ )
  :   (Tactic[Error | Async.Error]^) ?->{this, monitor} result

  // The raw join, for parasite-internal combinators that do not track the error type.
  protected[parasite] def join()(using monitor: Monitor^)
  :   (Tactic[Async.Error]^) ?->{this, monitor} result

  protected[parasite] def join[duration: Abstractable across Durations to Long](duration: duration)
    ( using monitor: Monitor^ )
  :   (Tactic[Async.Error]^) ?->{this, monitor} result

  // The task the function returns is tracked, as any task is: it may capture what a task body
  // may.
  def bind[result2]
    ( lambda: result ->{caps.any.only[anticipation.Durable]}
                Task[result2]^{caps.any.only[anticipation.Durable]} )
    ( using monitor: Monitor^, probate: Probate.Shared )
  :   ((Task[result2] & Cancellable) emits Async.Error)^{this, lambda, monitor, probate}

  def map[result2](lambda: result ->{caps.any.only[anticipation.Durable]} result2)
    ( using monitor: Monitor^, probate: Probate.Shared )
  :   ((Task[result2] & Cancellable) emits Async.Error)^{this, lambda, monitor, probate}
