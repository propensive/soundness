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
import scala.language.unsafeNulls
import scala.quoted.*
import scala.util.boundary

import denominative.*
import fulminate.*
import prepositional.*
import vacuous.*

package strategies:
  // The ambient strategies are pure values (see `Tactic.Throw.ambient`): no scoped return point
  // is retained by throwing unchecked or terminating in place, and a tracked ambient tactic
  // would either fail the level check inside a derivation's synthesised by-name thunk (if fresh)
  // or be captured by every lambda raising through it (if static). `throwSafely` is the scoped
  // one: it retains the `CanThrow` evidence it throws under, a `caps.Control` capability.
  given throwUnsafely: (Tactic.Throw[Hazard]^{}) = Tactic.Throw.ambient

  given throwSafely: [error <: Hazard] => (erased canThrow: CanThrow[error])
  =>  ( Tactic.Throw[error]^{canThrow} ) =

    Tactic.Throw.ambient

  given mitigation: [error <: Hazard, error2 <: Hazard: Mitigable to error]
  =>  ( tactic: Tactic[error]^ )
  =>  ( Tactic[error2]^ ) =

    tactic.contramap(error2.mitigate(_))

  // [ambient-strategy] a fatal tactic terminates in place; pure like `Tactic.Throw.ambient`
  given fatalErrors: [exception <: Hazard: Fatal] => (Tactic.Fatal[exception]^{}) =
    caps.unsafe.unsafeAssumePure(Tactic.Fatal())

  given uncheckedErrors: [error <: Hazard] => (erased unchecked: error is Unchecked)
  =>  ( Tactic.Unchecked[error]^{} ) =

    Tactic.Unchecked.ambient

def certify[error <: Hazard](using tactic: Tactic[error]^)(): Unit = tactic.certify()


def raise[exception <: Hazard]
  ( error: Diagnostics ?=> exception )
  ( using emitter: Emit[exception]^ )
:   Unit =

  emitter.record(error)


def abort[success, exception <: Hazard](error: Diagnostics ?=> exception)
  ( using tactic: Tactic[exception]^ )
:   Nothing =

  tactic.abort(error)


// The block's `Diagnostics`, `Tactic.Optional` and `CanThrow` are provided in a single context-
// function layer rather than two (`… ?=> CanThrow ?=> success`). Under capture checking a second
// layer would be a `CanThrow ?=> success` arrow that closes over the scoped `Tactic.Optional`, and
// that arrow's capture set cannot be reconciled with the block's expected type (the tactic is
// created inside `safely`, after the block value). Collapsing the layers makes the block's result
// the plain `success` value, which retains nothing.
def safely[error <: Hazard](using erased void: Void)[success]
  ( block: ( diagnostics: Diagnostics,
             tactic:      Tactic.Optional[error, success]^,
             canThrow:    CanThrow[Exception] )
           ?=> success )
:   Optional[success] =

  try boundary: label ?=>
    block(using Diagnostics.omit, Tactic.Optional(label), summon[CanThrow[Exception]])
  catch case error: Exception => Unset


def unsafely[error <: Hazard](using erased void: Void)[success]
  ( block: (Unsafe, Tactic.Throw[error]^, CanThrow[Exception]) ?=> success )
:   success =

  // `Unsafe`, the injected `Tactic.Throw` and the block's `CanThrow` are provided in a SINGLE
  // context-function layer (see `safely`: a separate inner arrow would close over the scoped
  // tactic bound by the outer layer, and under capture checking that arrow's capture cannot be
  // reconciled with the block's expected type — a curried `Unsafe ?=> … ?=> success` block was
  // rejected wherever the argument was a `raises`-typed expression). The `CanThrow[Exception]`
  // comes from the enclosing `try`, not the universal `canThrowAny`, so it leaves no capture in
  // `unsafely`'s type; the `catch` rethrows, preserving the original fire-and-forget propagation
  // semantics.
  boundary: label ?=>
    try block(using Unsafe, Tactic.Throw(), summon[CanThrow[Exception]])
    catch case error: Exception =>
      import unsafeExceptions.canThrowAny
      throw error


// Runs foreign code — code written without Soundness, whose failures are thrown, and are not
// all `Exception`s — and raises whatever it throws as a `Disturbance`, which the ordinary
// handlers (`safely`, `recover`, `mitigate`) can then deal with. That is every non-fatal
// throwable, in the sense of `NonFatal`, and also the errors which a tool driving a compiler
// or a classloader has to survive: a failed assertion, an exhausted stack and a linkage error.
// A Soundness error passes through untouched, as does the `Break` by which a tactic leaves a
// block, so `pacify` does not interfere with errors raised properly inside it. Anything else
// (an exhausted heap, an interrupt) is fatal to more than the block, and propagates.
// The tactic is a `using` parameter, not a `raises` result: a context-function result would
// close over the by-name block, which separation checking forbids of an unconsumed parameter.
def pacify[result](block: => result)(using tactic: Tactic[Disturbance]^): result =
  try block catch
    case Survivable(error) if !error.isInstanceOf[fulminate.Error] => abort(Disturbance(error))

// `safely`, for a block which may also fail as foreign code does: it yields `Unset` for any
// `Survivable` throwable — a linkage error from a class which cannot be loaded, say — and not
// only for an `Exception`. For best-effort reflection, classloading and the like, whose failure
// means only that the result is unavailable.
def harmlessly[error <: Hazard](using erased void: Void)[success]
  ( block: ( diagnostics: Diagnostics,
             tactic:      Tactic.Optional[error, success]^,
             canThrow:    CanThrow[Exception] )
           ?=> success )
:   Optional[success] =

  try boundary: label ?=>
    block(using Diagnostics.omit, Tactic.Optional(label), summon[CanThrow[Exception]])
  catch
    case error: boundary.Break[?] => throw error
    case _: Exception             => Unset
    case Survivable(_)            => Unset


// Runs `block`, and if it fails in any way, runs `undo` before the failure continues on its way:
// the half-written file is deleted, or the arena closed, only if what was begun cannot finish.
// An `abort` is a failure too, so `undo` runs when a tactic leaves the block. A failure of `undo`
// itself, an `abort` included, is suppressed, so that the block's failure is the one reported;
// and its result, if it has one, is discarded.
def rescind[result](undo: => Any)(block: => result): result =
  var completed = false

  try
    val result = block
    completed = true
    result
  finally
    if !completed then
      try undo catch case Survivable(_) | _: boundary.Break[?] => ()

// The boundary of a supervisor — a request handler, a command-line entry point, a worker — which
// must answer any failure of `block` and carry on: every `Survivable` throwable, a Soundness
// error included, is passed to `handler`, whose result stands in for the block's. An interrupt,
// a `Break` and a fatal error are not survivable, and continue on their way.
def insulate[result](block: => result)(handler: Throwable => result): result =
  try block catch case Survivable(error) => handler(error)


def throwErrors[error <: Hazard](using CanThrow[error])[success]
  ( block: Tactic.Throw[error]^ ?=> success )
:   success =

  block(using Tactic.Throw())


// Neither of its own needs has to be imported, so that looking at one error asks nothing for
// another. A block which does not fail is reported through the tactic in scope for
// `Expectation.Error`, and where there is none, that error is thrown; and the errors are made
// with the `Diagnostics` in scope, or else with no stack trace. The tactic is summoned inline
// and is not a parameter with a default, which an exported forwarder cannot carry for a
// capability.
inline def capture[error <: Hazard: ClassTag](using erased void: Void)[success]
  ( block: Tactic[error]^ ?=> success )
  ( using diagnostics: Diagnostics = Diagnostics.omit )
:   error =

  scala.compiletime.summonFrom:
    case tactic: Tactic[Expectation.Error[`success`]] =>
      captured[error, success](block)(using summon[ClassTag[error]], tactic, diagnostics)

    case _ =>
      captured[error, success](block)
        ( using summon[ClassTag[error]],
                Tactic.Unchecked[Expectation.Error[success]](),
                diagnostics )


// What `capture` expands to, once it has found its tactic.
def captured[error <: Hazard, success](block: Tactic[error]^ ?=> success)
  ( using ClassTag[error], Tactic[Expectation.Error[success]]^, Diagnostics )
:   error =

  try
    val value: Either[error, success] =
      boundary: label ?=> Right(block(using Tactic.Either(label)))

    value match
      case Left(error)  => error
      case Right(value) => abort(Expectation.Error(value))

  catch
    case exception: `error`   => exception
    case exception: Throwable => throw exception


def attempt[error <: Hazard](using erased void: Void)[success]
  ( block: Tactic.Attempt[error, success]^ ?=> success )
  ( using Diagnostics )
:   Attempt[success, error] =

  boundary: label ?=> Attempt.Success(block(using Tactic.Attempt(label)))


def amalgamate[error <: Hazard](using erased void: Void)[success]
  ( block: Tactic.Amalgamate[error, success]^ ?=> success )
  ( using Diagnostics )
:   success | error =

  boundary: label ?=> block(using Tactic.Amalgamate(label))


def abortive[error <: Error](using Quotes)[success]
  ( block: Diagnostics ?=> Tactic.Halt[error, success]^ ?=> success )
:   success =

  given haltTactic: Tactic.Halt[error, success]()
  given diagnostics: Diagnostics = Diagnostics.omit
  block


infix type raises [success, error <: Hazard] = Tactic[error]^ ?=> success

// `raising` cannot replace `raises` until a Scala 3 compiler bug is fixed: when this match type
// appears in a method's return type and reduces to a context function, PostTyper attaches
// `@ContextResultCount` (see `ContextFunctionResults.annotateContextResults`), but TASTy stores
// the unreduced `AppliedType`. At a cross-module use site, erasure runs
// `ContextFunctionResults.integrateContextResults` (lines ~70-78) whose `tp.dealias match` has
// no default case. `dealias` does not reduce match types during erasure because
// `TypeApplications.appliedTo` short-circuits with `if (args.nil || ctx.erasedTypes) self`,
// so the unreduced `AppliedType` falls through every case and crashes with a `MatchError`.
// Fix candidates: give the match a default case, or use `tryNormalize`/`superTypeNormalized`
// in place of `dealias`.
infix type raising[success, errors] = errors match
  case scala.EmptyTuple.type => success
  case left *: right   => Tactic[left] ?=> raising[success, right]
  case _               => Tactic[errors] ?=> success

infix type mitigates [error <: Hazard, error2 <: Hazard] =
  error2 is Mitigable to error

infix type tracks [result, focus] = Foci[focus] ?=> result

type Venture[+value] = Venture.Type[value]

// The single capability a `venture` block receives: its delimiting tactic, which is also its own
// skip-scope witness (`Guard`). A named alias rather than an inline intersection because the
// parser cannot parse a parenthesized capturing intersection in context-function position.
type Venturer[error <: Hazard] = Tactic[error] & Guard


inline def focus[focus, result](using foci: Foci[focus])
  ( transform: (Optional[focus] aka "prior") ?=> focus )
  ( block: => result )
:   result =

  val length = foci.length

  try block
  finally foci.supplement(foci.length - length, prior => transform(using prior.aka["prior"]))


inline def accrual[value](using value: value aka "accrual"): value = value()


transparent inline def track[focus](using erased void: Void)[accrual <: Hazard](accrual: accrual)
  ( inline block: (Optional[focus] aka "prior", accrual aka "accrual") ?=> Exception ~> accrual )
:   Tracking[accrual, ?, focus] =

  ${contingency.internal.track[accrual, focus]('accrual, 'block)}


transparent inline def validate[focus](using erased void: Void)[accrual](accrual: accrual)
  ( inline block: (Optional[focus] aka "prior", accrual aka "accrual") ?=> Exception ~> accrual )
:   Any =

  ${contingency.internal.validate[accrual, focus]('accrual, 'block)}


// Over any `Traversable`, the stdlib's collections included: the traversal is materialised and
// the survivors returned as a native list.
extension [self, element](self: self)(using traversable: self is murmuration.Traversable by element)
  transparent inline def survive[result](using erased void: Void)[error <: Hazard]
    ( lambda
    : (Tactic.Optional[error, result], Diagnostics, CanThrow[Exception]) ?=> element => result )
  :   proscenium.List[result] =

    traversable.traverse(self).map { element => safely(lambda(element)) }.compact
    . to[proscenium.List]


extension [value](optional: Optional[value])
  def lest[success, error <: Hazard](error: Diagnostics ?=> error)(using Tactic[error]^): value =
    optional.or(abort(error))


  def dare[error <: Hazard](using erased void: Void)[success]
    ( block
    : (Diagnostics, Tactic.Optional[error, success]^, CanThrow[Exception]) ?=> value => success )
  :   Optional[success] =

    try boundary: label ?=>
      optional.let
        ( block(using Diagnostics.omit, Tactic.Optional(label), summon[CanThrow[Exception]]) )
    catch case error: Exception => Unset


// Eagerly evaluates `block` under a `Tactic.Venture` interposed before the ambient tactic: every
// error recorded in the block accrues into the ambient scope exactly as it would outside (with
// declaration-site foci), but an `abort` — or a completed block that recorded anything — yields
// `Venture.Failed` in place of a value, abandoning only the venture. Sibling ventures therefore
// contribute their full error sets independently, and downstream code that forces the result is
// skipped rather than fed a garbage fallback. Under a fail-fast ambient tactic, the forwarded
// `record` escapes immediately: `venture` degrades to transparent eager evaluation.
// The block receives ONE capability serving two interfaces — the venture's tactic, which is also
// its `Guard` (both escape to the same boundary) — in a single context-function layer (see
// `safely` above for why a second layer cannot be reconciled under capture checking; an
// intersection rather than two parameters because the same capability cannot be passed twice
// under separation checking).
def venture[error <: Hazard](using tactic: Tactic[error]^)[value]
  ( block: Venturer[error] ?=> value )
:   Venture[value] =

  boundary[Venture[value]]: label ?=>
    val inner = Tactic.Venture[error, value](tactic, label)
    val value = block(using inner)

    if inner.failed then Venture.failed else Venture(value)


// Runs `block` only if the ambient tactic is clean: if any error has been recorded in the
// enclosing aggregation scope, the block is skipped by certifying the tactic, which surrenders
// the scope to its accumulated errors. Within the block, forcing a failed `Venture` escapes the
// same way. Under a fail-fast tactic, `tainted` is truthfully always false (an error would
// already have escaped), so `guard` is the identity.
def guard[error <: Hazard](using tactic: Tactic[error]^)[result]
  ( block: Guard^ ?=> result )
:   result =

  def surrender(): Nothing =
    tactic.certify()
    panic(m"a tainted tactic failed to certify")

  if tactic.tainted then surrender()
  else block(using new Guard { def escape(): Nothing = surrender() })


transparent inline def recover(consume inline handler: PartialFunction[Exception, Any]^)
:   Recovery[?]^ =

  ${contingency.internal.recoverBuild('handler)}

// The transparent forms take their error set from the handler's cases, but a transparent call is
// not expanded while an `inline def`'s body is typed, so there `.protect`'s body sees no
// context-function type and resolves its tactics eagerly (#534). The `defer…` forms name the
// error set as a type argument instead: the body's expected type is then known at definition, and
// one tactic of the union serves every raise, since `Tactic` is contravariant. The handler must
// still cover each member of the union, which `.protect` checks when it expands. They are not
// overloads of the transparent forms: with both applicable, `val r = recover { … }` is ambiguous.
inline def deferRecover[errors <: Hazard](consume inline handler: PartialFunction[Exception, Any]^)
:   Recovery[[result] =>> Tactic[errors] ?=> result]^ =

  Recovery(handler)

transparent inline def mitigate(consume inline handler: PartialFunction[Exception, Any]^)
:   Mitigation[?]^ =

  ${contingency.internal.mitigateBuild('handler)}

inline def deferMitigate[errors <: Hazard](consume inline handler: PartialFunction[Exception, Any]^)
:   Mitigation[[result] =>> Tactic[errors] ?=> result]^ =

  Mitigation(handler)


transparent inline def accrue[accrual <: Hazard](initial: accrual)
  ( combine: (accrual, Exception) -> accrual )
  ( consume inline handler: PartialFunction[Exception, Any]^ )
:   Accrual[accrual, ?]^ =

  ${contingency.internal.accrueBuild[accrual]('initial, 'combine, 'handler)}

inline def deferAccrue[accrual <: Hazard, errors <: Hazard](initial: accrual)
  ( combine: (accrual, Exception) -> accrual )
  ( consume inline handler: PartialFunction[Exception, Any]^ )
:   Accrual[accrual, [result] =>> Tactic[errors] ?=> result]^ =

  Accrual(handler, initial, combine)


transparent inline def handle(inline handler: PartialFunction[Exception, Unit]): Handler[?] =
  ${contingency.internal.handleBuild('handler)}

inline def deferHandle[errors <: Hazard](inline handler: PartialFunction[Exception, Unit])
:   Handler[[result] =>> Emit[errors] ?=> result] =

  Handler(handler)
