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
package contingency

import scala.caps
import scala.language.experimental.pureFunctions
import scala.quoted.*

import fulminate.*
import rudiments.*
import vacuous.*

// A `Tactic` is an `Emit` that can additionally `abort`: a value-replacing abnormal exit. `raises
// error` (`Tactic[error] ?=>`) is therefore the stronger obligation than `emits error`; code with a
// `Tactic` can satisfy either, but a fire-and-forget context offering only an `Emit` cannot supply
// the `abort` half. See [[Emit]].
trait Tactic[-error <: Hazard] extends Emit[error]:
  private inline def tactic: this.type = this
  def abort(error: Diagnostics ?=> error): Nothing

  // The flush point of an aggregation scope: if `tainted`, `certify` does not return — it
  // surrenders the scope to its accumulated errors; otherwise it is a no-op. On a fail-fast
  // tactic it is always a no-op, since a recorded error would already have escaped.
  def certify(): Unit

  // Whether any error has been recorded in this tactic's aggregation scope. Truthfully `false`
  // on every fail-fast tactic (`record` never returns there), and forwarded through `contramap`
  // so that taint is visible across `mitigate`d library boundaries.
  def tainted: Boolean = false

  // Runs `block` and discards whatever it raises: its result, or `Unset` once an error has been
  // recorded or the block aborts. The lever for a codec that tolerates a fault in an optional
  // slot. The default catches the escape every fail-fast tactic makes (a thrown error or a
  // boundary break); an accruing tactic overrides it to roll its accrual back as well.
  def tolerate[result](block: => result): Optional[result] =
    try block catch case _: Exception => Unset

  override def contramap[error2 <: Hazard](lambda: error2 -> error)
  :   Tactic[error2]^{this} =

    new Tactic[error2]:
      def diagnostics: Diagnostics = tactic.diagnostics
      def record(error: Diagnostics ?=> error2): Unit = tactic.record(lambda(error))
      def abort(error: Diagnostics ?=> error2): Nothing = tactic.abort(lambda(error))
      def certify(): Unit = tactic.certify()
      override def tainted: Boolean = tactic.tainted
      override def tolerate[result](block: => result): Optional[result] = tactic.tolerate(block)

object Tactic:
  class Either[error <: Hazard, success](label: boundary.Label[scala.util.Either[error, success]])
    ( using Diagnostics )
  extends Tactic[error]:
    def diagnostics: Diagnostics = summon[Diagnostics]
    def record(error: Diagnostics ?=> error): Unit = boundary.break(Left(error))(using label)
    def abort(error: Diagnostics ?=> error): Nothing = boundary.break(Left(error))(using label)
    def certify(): Unit = ()

  class Optional[error <: Hazard, success](label: boundary.Label[vacuous.Optional[success]])
  extends Tactic[error]:
    type Result = vacuous.Optional[success]
    type Return = vacuous.Optional[success]

    def diagnostics: Diagnostics = Diagnostics.omit
    def record(error: Diagnostics ?=> error): Unit = boundary.break(Unset)(using label)
    def abort(error: Diagnostics ?=> error): Nothing = boundary.break(Unset)(using label)
    def certify(): Unit = ()

  class Attempt[error <: Hazard, success]
    ( label: boundary.Label[contingency.Attempt[success, error]] )
    ( using Diagnostics )
  extends Tactic[error]:
    private given boundary.Label[contingency.Attempt[success, error]] = label

    type Result = contingency.Attempt[success, error]
    type Return = contingency.Attempt[success, error]

    def diagnostics: Diagnostics = summon[Diagnostics]
    def record(error: Diagnostics ?=> error): Unit =
      boundary.break(contingency.Attempt.Failure(error))

    def abort(error: Diagnostics ?=> error): Nothing =
      boundary.break(contingency.Attempt.Failure(error))

    def certify(): Unit = ()

  class Amalgamate[error <: Hazard, success]
    ( label: boundary.Label[success | error] )
    ( using Diagnostics )
  extends Tactic[error]:
    type Result = success | error
    type Return = success | error

    def diagnostics: Diagnostics = summon[Diagnostics]
    def record(error: Diagnostics ?=> error): Unit = boundary.break(error)(using label)
    def abort(error: Diagnostics ?=> error): Nothing = boundary.break(error)(using label)
    def certify(): Unit = ()

  // The tactic interposed by `venture(…)` between its block and the ambient tactic. `record`
  // forwards to the ambient tactic — errors accrue exactly as they would outside the venture, and
  // under a fail-fast ambient tactic the forwarded `record` escapes immediately, preserving
  // fail-fast semantics verbatim. `abort`, however, is DELIMITED: it records the error to the
  // ambient accrual but abandons only the venture, yielding `Venture.Failed` — so a leaf may abort
  // honestly without destroying the enclosing aggregation scope. The tactic is also the venture's
  // own `Guard`: forcing a failed venture within the block escapes here, failing this venture
  // without recording anything further.
  class Venture[error <: Hazard, value]
    ( outer: Tactic[error]^, label: boundary.Label[contingency.Venture[value]] )
  extends Tactic[error], Guard:
    private given boundary.Label[contingency.Venture[value]] = label

    // An atomic box rather than a `var`, like `AccrueTactic`'s accumulator: a `var` would classify
    // the tactic as `Stateful`, imposing update-method discipline on the whole `Tactic` interface.
    // `Atomic.Int` is an opaque type over `AtomicInteger` and, like the raw class, carries no
    // capture-checking classification, so it keeps that property.
    private val count: Atomic[Int] = Atomic(0)

    def diagnostics: Diagnostics = outer.diagnostics

    // Whether errors were recorded during THIS venture's evaluation — the condition under which the
    // completed block's value is discarded as `Failed`. Distinct from `tainted`, which also
    // reflects the ambient scope: an earlier venture's failure must not fail this one.
    def failed: Boolean = count() > 0

    override def tainted: Boolean = failed || outer.tainted

    def record(error: Diagnostics ?=> error): Unit =
      count.since(_ + 1)
      outer.record(error)

    def abort(error: Diagnostics ?=> error): Nothing =
      count.since(_ + 1)
      outer.record(error)
      boundary.break(contingency.Venture.failed)

    def certify(): Unit = if failed then boundary.break(contingency.Venture.failed)

    // The ambient tactic rolls back what the block forwarded to it; this venture's own count, which
    // the forwarding bumped, is restored so a tolerated fault does not fail the venture.
    override def tolerate[result](block: => result): vacuous.Optional[result] =
      val mark = count()
      val result = outer.tolerate(block)
      count() = mark
      result

    def escape(): Nothing = boundary.break(contingency.Venture.failed)

  class Track[error <: Hazard, accrual, result, supplement]
    ( label: boundary.Label[Option[result]], initial: accrual, foci: Foci[supplement] )
    ( using Diagnostics )
  extends Tactic[error]:
    private given boundary.Label[Option[result]] = label

    def diagnostics: Diagnostics = summon[Diagnostics]
    def record(error: Diagnostics ?=> error): Unit = foci.register(error)
    def finish(): Unit = ()
    def certify(): Unit = if foci.tainted then boundary.break(None)
    override def tainted: Boolean = foci.tainted

    // Errors the block registered are dropped from the foci; its `abort` breaks, which the catch
    // absorbs.
    override def tolerate[result](block: => result): vacuous.Optional[result] =
      val mark = foci.length
      val result = try block catch case _: Exception => Unset

      if foci.length > mark then
        foci.truncate(mark)
        Unset
      else
        result

    def abort(error: Diagnostics ?=> error): Nothing =
      foci.register(error)
      boundary.break(None)

  open class Halt[error <: Error, success]()(using Quotes) extends Tactic[error]:
    given diagnostics: Diagnostics = Diagnostics.omit

    def record(error: Diagnostics ?=> error): Unit = halt(error.labelled)
    def abort(error: Diagnostics ?=> error): Nothing = halt(error.labelled)
    def certify(): Unit = ()

  object Throw:
    // The ambient throwing tactic behind `strategies.throwUnsafely`: a pure value, as upstream's
    // `unsafeExceptions.canThrowAny` is (`caps.unsafe.unsafeErasedValue`, sealed by design). An
    // unscoped throw retains no return point, so nothing is lost by not tracking it, and tracking
    // it would be worse than useless: a fresh tactic per summon cannot satisfy a `raises` resolved
    // inside a derivation's synthesised by-name thunk, and a static tracked one would be captured
    // by every lambda that raises through it. The scoped tactics stay tracked `caps.Control`
    // capabilities, which is what keeps them out of a body that runs on another thread.
    // [ambient-strategy]
    val ambient: Tactic.Throw[Hazard]^{} = caps.unsafe.unsafeAssumePure(Tactic.Throw())

  // A throwing tactic captures nothing (`CanThrow` is erased), so it is the natural ambient
  // strategy; the scoped forms (`unsafely`, `throwErrors`) mint their own. Contravariant in `error`
  // so that the ambient `Tactic.Throw[Hazard]` satisfies every `Tactic[error]`.
  // The `CanThrow` evidence lives on the `strategies` givens that provide throwing tactics, not on
  // the class: even an erased constructor parameter is a retained capture under capture checking.
  class Throw[-error <: Hazard]() extends Tactic[error]:
    def diagnostics: Diagnostics = Diagnostics.capture

    // `canThrowAny` is imported method-locally rather than retained from the constructor: the
    // caller's `CanThrow` evidence is erased type-level permission, and holding it as a field
    // would make the tactic capture a scoped control capability.
    def record(error: Diagnostics ?=> error): Unit =
      import unsafeExceptions.canThrowAny
      throw error(using diagnostics)

    def abort(error: Diagnostics ?=> error): Nothing =
      import unsafeExceptions.canThrowAny
      throw error(using diagnostics)

    def certify(): Unit = ()

  object Unchecked:
    // The ambient instance behind `strategies.uncheckedErrors`: pure, for the reasons
    // `Tactic.Throw.ambient` is.
    // [ambient-strategy]
    val ambient: Tactic.Unchecked[Hazard]^{} = caps.unsafe.unsafeAssumePure(Tactic.Unchecked())

  // A tactic that throws its error unchecked, evidenced at the summon site by `error is Unchecked`
  // (an erased obligation carried by `strategies.uncheckedErrors`, not retained here: even an
  // erased constructor parameter is a capture under capture checking).
  class Unchecked[-error <: Hazard]() extends Tactic[error]:
    given diagnostics: Diagnostics = errorDiagnostics.stackTracesDiagnostics

    def record(error: Diagnostics ?=> error): Unit =
      import unsafeExceptions.canThrowAny
      throw error

    def abort(error: Diagnostics ?=> error): Nothing =
      import unsafeExceptions.canThrowAny
      throw error

    def certify(): Unit = ()

  // A tactic that terminates the process with the error's exit status, for errors marked `Fatal`.
  // The `Fatal` evidence is an ordinary (untracked) typeclass instance. Ambient like
  // `Tactic.Throw`, and provided pure by `strategies.fatalErrors` for the same reasons.
  class Fatal[exception <: Hazard]()(using fatal: exception is contingency.Fatal)
  extends Tactic[exception]:
    given diagnostics: Diagnostics = errorDiagnostics.stackTracesDiagnostics

    def record(error: Diagnostics ?=> exception): Unit = fatal.status(error).terminate()
    def abort(error: Diagnostics ?=> exception): Nothing = fatal.status(error).terminate()
    def certify(): Unit = ()

