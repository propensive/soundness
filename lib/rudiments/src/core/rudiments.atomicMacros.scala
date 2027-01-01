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
package rudiments

import java.util.concurrent.atomic as juca

import scala.collection.immutable as sci
import scala.quoted.Quotes

import denominative.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

import rudiments.all

// Shape recognition for `Atomic`'s `ere`/`since` transitions.
//
// A transition is written as a lambda literal at the call site and is never allocated: this
// object either replaces it with the JDK intrinsic that performs it in one instruction, or
// beta-reduces it into the body of a compare-and-set retry loop. Nothing reaches runtime as a
// `java.util.function.UnaryOperator`, which is what the four hand-hoisted operator values in
// `parasite.Promise` exist to avoid.
//
// The retry loop may re-run the transition under contention, so a transition must be pure. That
// requirement cannot be *proved* here — a macro has no purity oracle — but it
// can be narrowed to shapes for which it is evident, and it is: `accepts` admits a closed set,
// and
// everything else is directed to `revise`, whose signature documents the obligation. The
// load-bearing line is that a method call is admitted only when its RECEIVER is derived from the
// transitioned value (`waiting + strand`, where `waiting` was bound out of it), and never when
// it applies a free function to it (`combine(current, error)`, which could do anything). The
// latter is exactly `contingency.Accrual`'s transition, and exactly the case `revise` exists for.
@unexported
object atomicMacros:
  // What the transition does, as far as it can be recognised, with the operand of one which
  // has an intrinsic. `General` is admitted but has none, so it becomes a retry loop.
  private enum Shape:
    case Identity, General
    case Constant(operand: Term)
    case Increase(operand: Term)
    case Decrease(operand: Term)

  private def isParam(term: Term, symbol: Symbol)(using Quotes): Boolean = term match
    case ident: Term.Ident => ident.symbol.lay(false)(_ == symbol)
    case _                 => false

  private def literalOne(term: Term): Boolean = term match
    case Term.Literal(value: Int)  => value == 1
    case Term.Literal(value: Long) => value == 1L
    case _                         => false

  private def strip(term: Term): Term = term match
    case Term.Inlined(_, inner)                                  => strip(inner)
    case Term.Block(statements, inner) if statements.nil         => strip(inner)
    case Term.Typed(inner, _)                                    => strip(inner)
    case other                                                   => other

  // The transition is a term known by a bound in the macros below: its type is a function's,
  // which captures, and so cannot be the exact `Topic` of a `Term`.
  private def analyse(transition: Term, numeric: Boolean)(using Quotes): Shape =
    strip(transition) match
      case Term.Lambda(symbol :: Nil, body) =>
        // Whether a tree mentions any of `roots` — the transitioned value, and anything bound
        // out of it by a pattern.
        def mentions(tree: Tree, roots: sci.Set[Symbol]): Boolean =
          tree.fold(false): (found, next) =>
            found || next.match
              case ident: Term.Ident => ident.symbol.lay(false)(roots.contains(_))
              case _                 => false

        // The symbols a pattern binds, which are derived from whatever it destructures.
        def bindings(pattern: Pattern): sci.Set[Symbol] =
          pattern.fold(sci.Set.empty[Symbol]): (found, next) =>
            next match
              case Pattern.Bind(bound, _) => found + bound
              case _                      => found

        // Whether a tree is one of the shapes for which re-running is evidently harmless.
        // Deliberately closed: anything not listed is refused rather than assumed pure.
        def accepts(term: Term, roots: sci.Set[Symbol]): Boolean = strip(term) match
          case Term.Ident(_)   => true
          case Term.Literal(_) => true

          // `this`, so that a field of the enclosing object may be read — `this.threshold` in
          // `telekinesis.Http2.replenish` is the witness.
          case Term.This(_) => true

          case Term.Select(receiver, _) => accepts(receiver, roots)

          case Term.If(condition, affirmative, negative) =>
            accepts(condition, roots) && accepts(affirmative, roots) && accepts(negative, roots)

          // A bare type application, with no argument list of its own: `asInstanceOf[t]`, and
          // any other polymorphic method referenced without being applied.
          case Term.TypeApply(inner, _*) => accepts(inner, roots)

          // Destructuring the transitioned value makes what the patterns bind derived from it,
          // so `case Incomplete(waiting) => Incomplete(waiting + strand)` may call a method on
          // `waiting`.
          case Term.Match(scrutinee, cases) =>
            accepts(scrutinee, roots) && List.iterator(cases).forall: clause =>
              val inner =
                if mentions(scrutinee, roots) then roots ++ bindings(clause.pattern) else roots

              clause.guard.lay(true)(accepts(_, inner)) && accepts(clause.body, inner)

          // Every application. What is refused is applying a FUNCTION VALUE to the
          // transitioned value: a `Function1` arriving from outside, whose `apply` is virtual
          // and whose behaviour therefore cannot be read at all. That is exactly
          // `contingency.Accrual`'s `combine(current, error)`, and exactly what `revise`
          // exists for.
          //
          // Everything else — construction, methods, extension methods — is admitted. The line
          // is drawn at identifiability, not at purity, and the distinction is worth being
          // plain about: a statically-resolved method CAN still be impure, so this is a
          // hygiene filter and not a proof. What it reliably catches is behaviour smuggled in
          // from outside the expression, which is the case a reader cannot check either.
          //
          // Extension methods must be admitted, not incidentally but centrally: `t.lower` and
          // `waiting + strand` both desugar to a call taking the value as the first argument,
          // indistinguishable in shape from `identity(x)`. Refusing them would refuse most of
          // the idiom this collection is written in.
          case applied@Term.Apply(function, arguments*) =>
            val opaqueFunction = applied.symbol.lay(false): method =>
              method.name == "apply" &&
                method.owner.lay(false): value =>
                  Primitive.startsWith(value.fullName, "scala.Function")

            val receiver: Optional[Term] = function match
              case Term.Select(Term.New(_), _)               => Unset
              case Term.Select(inner, _)                     => inner
              case Term.TypeApply(Term.Select(inner, _), _*) => inner
              case _                                         => Unset

            if opaqueFunction && arguments.exists(mentions(_, roots)) then false
            else receiver.lay(true)(accepts(_, roots)) && arguments.all(accepts(_, roots))

          // An `inline` extension expands BEFORE this macro sees it, so an ordinary transition
          // such as `_.lower` arrives already rewritten into `text.map(x)(closure)` — a block
          // holding a local `def` and a `Closure`. Refusing that shape would refuse most of the
          // collection's own vocabulary, so the residue of inlining is admitted and its bodies
          // are checked instead. A closure LITERAL is not the thing being guarded against; an
          // opaque function VALUE arriving from outside is, and that check is above.
          case Term.Block(statements, result) =>
            val bodies = List.iterator(statements).forall:
              case Definition.Method(_, body) => body.lay(true)(accepts(_, roots))
              case Definition.Val(_, body)    => body.lay(true)(accepts(_, roots))
              case term: Term                 => accepts(term, roots)
              case _                          => false

            bodies && accepts(result, roots)

          case Term.Closure(_) => true

          case _ => false

        val roots = sci.Set[Symbol](symbol)

        if !mentions(body, roots) then Shape.Constant(strip(body)) else strip(body) match
          case ident: Term.Ident if isParam(ident, symbol) => Shape.Identity

          case Term.Apply(Term.Select(left, name), argument)
          if numeric && name == "+" && isParam(left, symbol) && !mentions(argument, roots) =>
            Shape.Increase(argument)

          case Term.Apply(Term.Select(left, name), argument)
          if numeric && name == "-" && isParam(left, symbol) && !mentions(argument, roots) =>
            Shape.Decrease(argument)

          case other =>
            if accepts(other, roots) then Shape.General else halt:
              m"""
                this transition cannot be read here, most often because it applies a function
                value obtained from outside; a transition may be re-run under contention, so it
                has to be pure, and that cannot be taken on trust from an expression whose
                behaviour is not visible. Use `revise`, which takes a function value and states
                the obligation in its signature.
              """

      case _ =>
        halt:
          m"""
            an atomic transition must be written as a lambda literal, so that its shape can be
            recognised and it need never be allocated
          """

  // The operand of a `+` or `-` at the width of an `Atomic.Int`. `_ + 'a'` chooses the `+` which
  // takes a `Char`, so the operand is not always an `Int`, and is widened as the primitive
  // would widen it.
  private def intOperand(operand: Term)(using Quotes): Term of Int =
    val tpe = operand.tpe.widen

    if tpe <:< Type[Int] then operand.narrow[Int]
    else if tpe <:< Type[Short] then
      val value = operand.narrow[Short]
      '{$value.toInt}.term
    else if tpe <:< Type[Byte] then
      val value = operand.narrow[Byte]
      '{$value.toInt}.term
    else if tpe <:< Type[Char] then
      val value = operand.narrow[Char]
      '{$value.toInt}.term
    else operand.narrow[Int]

  // Likewise at the width of an `Atomic.Long`: `_ + 1` chooses `Long`'s `+(Int)`, and its
  // operand is an `Int`.
  private def longOperand(operand: Term)(using Quotes): Term of Long =
    if operand.tpe.widen <:< Type[Long] then operand.narrow[Long] else
      val value = intOperand(operand)
      '{$value.toLong}.term

  def int
    ( atomic:     Term of juca.AtomicInteger,
      transition: Term of (? <: Int => Int),
      prior:      Boolean )
  :   Macro[Int] =

    analyse(transition, numeric = true) match
      case Shape.Identity =>
        '{$atomic.get()}

      case Shape.Constant(operand) =>
        val value = operand.narrow[Int]
        if prior then '{$atomic.getAndSet($value)} else '{$atomic.set($value); $value}

      case Shape.Increase(operand) =>
        val value = intOperand(operand)

        if literalOne(operand)
        then if prior then '{$atomic.getAndIncrement()} else '{$atomic.incrementAndGet()}
        else if prior then '{$atomic.getAndAdd($value)} else '{$atomic.addAndGet($value)}

      case Shape.Decrease(operand) =>
        val value = intOperand(operand)

        if literalOne(operand)
        then if prior then '{$atomic.getAndDecrement()} else '{$atomic.decrementAndGet()}
        else if prior then '{$atomic.getAndAdd(-$value)} else '{$atomic.addAndGet(-$value)}

      case _ =>
        ' {
            val cell = $atomic
            var current: Int = cell.get()
            var settled: Boolean = false
            var answer: Int = current

            while !settled do
              val next: Int = ${'{$transition(current)}.term.betaReduce}

              // A declined transition writes nothing: no compare-and-set, and so no transfer of
              // the cache line. Java's `updateAndGet` issues one even for the identity.
              if next == current then
                answer = current
                settled = true
              else if cell.compareAndSet(current, next) then
                answer = if ${Term(prior)} then current else next
                settled = true
              else
                current = cell.get()

            answer
          }

  def long
    ( atomic:     Term of juca.AtomicLong,
      transition: Term of (? <: Long => Long),
      prior:      Boolean )
  :   Macro[Long] =

    analyse(transition, numeric = true) match
      case Shape.Identity =>
        '{$atomic.get()}

      case Shape.Constant(operand) =>
        val value = operand.narrow[Long]
        if prior then '{$atomic.getAndSet($value)} else '{$atomic.set($value); $value}

      case Shape.Increase(operand) =>
        val value = longOperand(operand)

        if literalOne(operand)
        then if prior then '{$atomic.getAndIncrement()} else '{$atomic.incrementAndGet()}
        else if prior then '{$atomic.getAndAdd($value)} else '{$atomic.addAndGet($value)}

      case Shape.Decrease(operand) =>
        val value = longOperand(operand)

        if literalOne(operand)
        then if prior then '{$atomic.getAndDecrement()} else '{$atomic.decrementAndGet()}
        else if prior then '{$atomic.getAndAdd(-$value)} else '{$atomic.addAndGet(-$value)}

      case _ =>
        ' {
            val cell = $atomic
            var current: Long = cell.get()
            var settled: Boolean = false
            var answer: Long = current

            while !settled do
              val next: Long = ${'{$transition(current)}.term.betaReduce}

              if next == current then
                answer = current
                settled = true
              else if cell.compareAndSet(current, next) then
                answer = if ${Term(prior)} then current else next
                settled = true
              else
                current = cell.get()

            answer
          }

  // A flag has no arithmetic, so only the identity and constant shapes have an intrinsic; `!_`
  // and anything else become the retry loop.
  def bool
    ( atomic:     Term of juca.AtomicBoolean,
      transition: Term of (? <: Boolean => Boolean),
      prior:      Boolean )
  :   Macro[Boolean] =

    analyse(transition, numeric = false) match
      case Shape.Identity =>
        '{$atomic.get()}

      case Shape.Constant(operand) =>
        val value = operand.narrow[Boolean]
        if prior then '{$atomic.getAndSet($value)} else '{$atomic.set($value); $value}

      case _ =>
        ' {
            val cell = $atomic
            var current: Boolean = cell.get()
            var settled: Boolean = false
            var answer: Boolean = current

            while !settled do
              val next: Boolean = ${'{$transition(current)}.term.betaReduce}

              if next == current then
                answer = current
                settled = true
              else if cell.compareAndSet(current, next) then
                answer = if ${Term(prior)} then current else next
                settled = true
              else
                current = cell.get()

            answer
          }

  // A reference cell declines by REFERENCE identity (`eq`), not `==`: a transition returning an
  // equal-but-distinct value is a genuine write, and a value type may define `==` expensively or
  // inconsistently. `Cell` is the one place where the two differ.
  def ref[value: Lucid]
    ( atomic:     Term of juca.AtomicReference[value],
      transition: Term of (? <: value => value),
      prior:      Boolean )
  :   Macro[value] =

    analyse(transition, numeric = false) match
      case Shape.Identity =>
        '{Universal.cast[value]($atomic.get())}

      case Shape.Constant(operand) =>
        val supplied = operand.narrow[value]

        if prior then '{Universal.cast[value]($atomic.getAndSet($supplied))}
        else '{$atomic.set($supplied); $supplied}

      case _ =>
        ' {
            val box = $atomic
            var current: value = Universal.cast[value](box.get())
            var settled: Boolean = false
            var answer: value = current

            while !settled do
              val next: value = ${'{$transition(current)}.term.betaReduce}

              if Universal.eq(Universal.cast[AnyRef](next), Universal.cast[AnyRef](current)) then
                answer = current
                settled = true
              else if box.compareAndSet(current, next) then
                answer = if ${Term(prior)} then current else next
                settled = true
              else
                current = Universal.cast[value](box.get())

            answer
          }
