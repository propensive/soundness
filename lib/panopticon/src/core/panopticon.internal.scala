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
package panopticon

import scala.collection.immutable.Seq
import scala.collection.immutable.{List, Nil, ::}
import scala.quoted.Quotes

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import vacuous.*

// The lists of this file's own model — steps, branches and what they resolve to — are the
// stdlib's, taken apart by position and by `::`; a list which Gigantism gives or takes is
// native, and is converted where the two meet.
object internal:
  def lens[self: Lucid, origin <: Product: Lucid]: Macro[(self is Lens from origin)] =
    val name: String = Type[self] match
      case Type.Constant(name: String) => name
      case _                           => halt(m"cannot derive non-String field names")

    val symbol = Type[origin].classSymbol.or(halt(m"${Type[origin].short} is not a class"))

    val field =
      proscenium.List.iterator(symbol.fields).find(_.name.s == name)
      . getOrElse(missing(symbol, name.tt))

    val companion = symbol.companion.or(halt(m"${symbol.name} has no companion object"))
    val make = companion.method("apply".tt).or(halt(m"${symbol.name} has no apply method"))

    field.info.absolve match
      case '[target] =>
        ' {
            Lens[self, origin, target]
              ( value => ${'value.term.select(field).narrow[target]},
                (origin, value) =>
                  $ {
                      val arguments = symbol.fields.map[Term]: field =>
                        if field.name.s == name then 'value.term else 'origin.term.select(field)

                      Term.Apply(companion.ref.select(make), arguments*).narrow[origin]
                    } )
          }


  private def missing(symbol: Symbol.Class, field: Text)(using Quotes): Nothing =
    val fields: Text = proscenium.List.iterator(symbol.fields).map(_.name.s).mkString(", ").tt
    halt(m"${symbol.name} has no field $field; its fields are $fields")

  // A type written `optic.Target`, the type an earlier step of a lens reaches, as the type which
  // that optic says it is.
  private def reached(tpe: Type)(using Quotes): Type =
    def member(tpe: Type): Optional[Type] = tpe.dealias match
      case Type.Refinement(parent, name, target) =>
        if name.s == "Target" then target else member(parent)

      case Type.Intersection(left, right) =>
        val found = member(left)
        if found.absent then member(right) else found

      case _ =>
        Unset

    tpe.dealias match
      case reference @ Type.Ref(name) if name.s == "Target" => reference.symbol match
        case Symbol.Abstract(_) => reference.prefix.let { prefix => member(prefix.widen) }.or(tpe)
        case _                  => reference

      case other =>
        other

  private def named(tpe: Type)(using Quotes): Text = tpe.widen.short

  // Why there is no lens onto the field `name` of an `origin`. It always aborts: `Optic.absent`
  // is never the lens which is found, only the account of there being none.
  def absent[name: Lucid, origin: Lucid]: Macro[name is Optic from origin] =
    val field: Text = Type[name] match
      case Type.Constant(field: String) => field.tt
      case _                            => "?".tt

    val origin = reached(Type[origin]).widen.dealias
    val symbol = origin.symbol
    val owner: Text = symbol.lay("?".tt)(_.name)

    // The type by itself, without whatever a literal's type says more of it.
    val plain: Type = symbol.let(_.reference).or(origin)

    def lens(origin: Type): Boolean =
      val self = Type.Refinement(Type[Lens], "Self".tt, Type[name])
      Term.summon(Type.Refinement(self, "Origin".tt, origin)).present

    symbol match
      case Symbol.Class(symbol) if symbol.caseClass && !symbol.fields.nil =>
        missing(symbol, field)

      case _ =>
        val permitted = plain.absolve match
          case '[type plain; plain] =>
            Term.summon[plain is Dynamical].present || Term.summon[Any is Dynamical].present

        if !permitted then
          halt:
            m"""
              the field $field of a value of type $owner can be reached only where dynamic access to
              $owner is permitted: import dynamicAccess.dynamic$owner, or write the expression in a
              dynamically[$owner] block
            """
        else if !(origin =:= plain) && lens(plain) then
          halt:
            m"""
              a value of type $owner has a lens onto a field $field, but this value has a narrower
              type, as a literal has; give it the type $owner, as `val value: $owner = …`
            """
        else
          halt(m"there is no lens onto a field $field of a value of type $owner")


  // Why a value of type `origin` cannot be reached into with a `self`. It always aborts.
  def untraversable[self: Lucid, origin: Lucid]: Macro[self is Optical from origin] =
    val traversal: Text = named(Type[self]).s.stripSuffix(".type").nn.tt
    val origin = named(reached(Type[origin]))
    halt(m"a value of type $origin cannot be reached into with $traversal")


  // Why a value of type `value` cannot be assigned where a `target` is wanted. It always aborts.
  def mismatch[value: Lucid, target: Lucid]: Macro[value is Coercible to target] =
    refuse(Type[value], reached(Type[target]))

  private def refuse(source: Type, target: Type)(using Quotes): Nothing =
    halt:
      m"a value of type ${named(source)} was assigned where a value of type ${named(target)} is wanted"


  // The lambdas are functions, whose types capture, so they are a term known by a bound.
  def fuse[value: Lucid]
    ( valueExpr:   Term of value,
      lambdasExpr: Term of (? <: Seq[(Optic from value onto value) => value => value]) )
  :   Macro[value] =

    // Fold the optic-application lambdas inline (rather than calling a capture-polymorphic helper):
    // a `[C^]` helper would put a `CapSet` type into this quoted tree, which `pickleQuotes` cannot
    // pickle. Inlined at the concrete expansion site the lambdas' captures are concrete, so no
    // reach capability leaks.
    def fallback: Term of value =
      ' {
          $lambdasExpr.foldLeft($valueExpr): (accumulator, lambda) =>
            lambda(panopticon.Optic.identity[value])(accumulator)
        }

    sealed trait Step
    case class FieldStep(name: String) extends Step
    case class TraversalStep(operand: Term, operandTpe: Type) extends Step

    def strip(term: Term): Term = term match
      case Term.Inlined(bindings, inner) if bindings.nil  => strip(inner)
      case Term.Block(statements, inner) if statements.nil => strip(inner)
      case Term.Typed(inner, _)                                            => strip(inner)
      case other                                                           => other

    // The application of a function which is held as a term to its arguments.
    def applied(function: Term, arguments: Term*): Term =
      Term.Apply(function.select("apply".tt), arguments*)

    def matchSelectDynamic(term: Term): Option[(Term, String)] = term match
      case Term.Apply
            ( Term.Apply(Term.Select(receiver, method), Term.Literal(name: String)), _* )
      if method.s == "selectDynamic" =>
        Some((receiver, name))

      case Term.Apply(Term.Select(receiver, method), Term.Literal(name: String))
      if method.s == "selectDynamic" =>
        Some((receiver, name))

      case _ => None

    def matchUpdateDynamic(term: Term): Option[(Term, String, Term)] = term match
      case Term.Apply
            ( Term.Apply
               ( Term.Apply(Term.Select(receiver, method), Term.Literal(name: String)), _* ),
              value )
      if method.s == "updateDynamic" =>
        Some((receiver, name, value))

      case Term.Apply
            ( Term.Apply(Term.Select(receiver, method), Term.Literal(name: String)), value )
      if method.s == "updateDynamic" =>
        Some((receiver, name, value))

      case _ => None

    // Each clause is the list its pattern gathered: one of ours, as `Arguments` names it.
    type Arguments = proscenium.List[Term]
    val Arguments: proscenium.List.type = proscenium.List

    def stripApplyLayers(term: Term): (Term, List[Arguments]) =
      var current: Term = term
      val clauses = scala.collection.mutable.ListBuffer.empty[Arguments]
      var done = false

      while !done do
        current match
          // Destructured by its accessors, not as `Term.Apply(inner, arguments*)`: Proscala 1.8.0
          // crashes capture-checking a named rest binder on a tuple-shaped extractor.
          case apply: Term.Apply =>
            clauses.prepend(apply.args)
            current = apply.fun

          case Term.TypeApply(inner, _*)     => current = inner
          case _                             => done = true

      (current, clauses.toList)

    def matchApplyDynamic(term: Term): Option[(Term, String, Term)] =
      val (core, clauses) = stripApplyLayers(term)

      core match
        case Term.Select(receiver, method) if method.s == "applyDynamic" && clauses.length >= 3 =>
          (clauses(0), clauses(2)) match
            case (Arguments(Term.Literal(name: String)), Arguments(traversal)) =>
              Some((receiver, name, traversal))

            case _ => None

        case _ => None

    def matchUpdate(term: Term): Option[(Term, Term, Term)] =
      val (core, clauses) = stripApplyLayers(term)

      core match
        case Term.Select(receiver, method) if method.s == "update" && clauses.nonEmpty =>
          clauses.head match
            case Arguments(traversal, value) => Some((receiver, traversal, value))
            case _                           => None

        case _ => None

    def matchOpticApply(term: Term): Option[(Term, Term)] =
      val (core, clauses) = stripApplyLayers(term)

      core match
        case Term.Select(receiver, method) if method.s == "apply" && clauses.nonEmpty =>
          clauses.head match
            case Arguments(traversal) => Some((receiver, traversal))
            case _                    => None

        case _ => None

    def gatherSteps(body: Term, parameter: Symbol): Option[List[Step]] =
      val stripped = strip(body)

      stripped match
        case Term.Ident(_) if stripped.symbol.lay(false)(_ == parameter) => Some(Nil)

        case _ => matchSelectDynamic(stripped) match
          case Some((receiver, name)) =>
            gatherSteps(receiver, parameter).map(_ :+ FieldStep(name))

          case None => matchApplyDynamic(stripped) match
            case Some((receiver, name, operand)) if operand.tpe.singleton =>
              gatherSteps(receiver, parameter).map: steps =>
                steps :+ FieldStep(name) :+ TraversalStep(operand, operand.tpe)

            case Some(_) =>
              None

            case None =>
              matchOpticApply(stripped) match
                case Some((receiver, operand)) if operand.tpe.singleton =>
                  gatherSteps(receiver, parameter).map: steps =>
                    steps :+ TraversalStep(operand, operand.tpe)

                case Some(_) => None
                case None    => None

    def parseChain(body: Term, parameter: Symbol): Option[(List[Step], Term, Boolean)] =
      matchUpdateDynamic(body) match
        case Some((receiver, name, leaf)) =>
          gatherSteps(receiver, parameter).map: prefix => (prefix :+ FieldStep(name), leaf, true)

        case None => matchUpdate(body) match
          case Some((receiver, operand, leaf)) if operand.tpe.singleton =>
            gatherSteps(receiver, parameter).map: prefix =>
              (prefix :+ TraversalStep(operand, operand.tpe), leaf, false)

          case Some(_) => None
          case None    => None

    def parseLambda(lambda: Term): Option[(List[Step], Term, Boolean)] = strip(lambda) match
      case Term.Lambda(parameters, body) => proscenium.List.iterator(parameters).toList match
        case List(parameter) => parseChain(strip(body), parameter)
        case _               => None

      case _ => None

    sealed trait Branch
    case class StepB(step: Step, children: List[Branch]) extends Branch
    case class LeafB(leaf: Term, isCtxFn: Boolean) extends Branch

    sealed trait Resolved

    case class FieldR(name: String, lens: Term, target: Type, children: List[Resolved])
      extends Resolved

    case class TravR(operand: Term, optical: Term, target: Type, children: List[Resolved])
      extends Resolved

    case class LeafR(leaf: Term, isCtxFn: Boolean) extends Resolved

    def toBranches(parsed: (List[Step], Term, Boolean)): Branch =
      val (steps, leaf, isCtxFn) = parsed

      steps.foldRight[Branch](LeafB(leaf, isCtxFn)): (step, child) => StepB(step, List(child))

    def stepEq(a: Step, b: Step): Boolean = (a, b) match
      case (FieldStep(n1), FieldStep(n2))               => n1 == n2
      case (TraversalStep(_, t1), TraversalStep(_, t2)) => t1 =:= t2
      case _                                            => false

    def mergeAdjacent(branches: List[Branch]): List[Branch] =
      branches.foldRight[List[Branch]](Nil):
        case (StepB(s, cs), StepB(s2, cs2) :: rest) if stepEq(s, s2) =>
          StepB(s, mergeAdjacent(cs ++ cs2)) :: rest

        case (b, rest) =>
          b :: rest

    def summonLens(name: String, origin: Type): Option[Term] =
      val self = Type.Refinement(Type[Lens], "Self".tt, Type.Constant(name))
      Term.summon(Type.Refinement(self, "Origin".tt, origin)).option

    def extractTarget(lens: Term): Option[Type] =
      def walk(tpe: Type): Option[Type] = tpe.dealias match
        case Type.Refinement(parent, name, target) =>
          if name.s == "Target" then Some(target) else walk(parent)

        case _ =>
          None

      walk(lens.tpe)

    def summonOptical(operand: Type, origin: Type): Option[Term] =
      val self = Type.Refinement(Type[Optical], "Self".tt, Type.Bounds(operand, Type[Any]))
      Term.summon(Type.Refinement(self, "Origin".tt, origin)).option

    def resolveAll(branches: List[Branch], origin: Type): Option[List[Resolved]] =
      val opts: List[Option[Resolved]] = branches.map:
        case LeafB(leaf, isCtxFn) => Some(LeafR(leaf, isCtxFn))

        case StepB(FieldStep(name), children) =>
          summonLens(name, origin).flatMap: lens =>
            extractTarget(lens).flatMap: target =>
              resolveAll(children, target).map: resolved =>
                FieldR(name, lens, target, resolved)

        case StepB(TraversalStep(operand, _), children) =>
          summonOptical(operand.tpe, origin).flatMap: optical =>
            extractTarget(optical).flatMap: target =>
              resolveAll(children, target).map: resolved =>
                TravR(operand, optical, target, resolved)

      if opts.forall(_.isDefined) then Some(opts.flatten) else None

    def coerce[subject: Lucid](term: Term): Term of subject =
      val sourceType = term.tpe.widen

      if sourceType <:< Type[subject] then term.narrow[subject]
      else sourceType.absolve match
        case '[source] =>
          val source = term.narrow[source]

          val coercible =
            Term.summon[source is Coercible to subject].or(refuse(sourceType, Type[subject]))

          '{$coercible.coerce($source)}

    def applyLeaf[subject: Lucid](accumulated: Term of subject, leaf: Term, isCtxFn: Boolean)
    :   Term of subject =

      if isCtxFn then
        val prior: Term = '{$accumulated.aka["prior"]}
        coerce[subject](applied(leaf, prior))
      else
        coerce[subject](leaf)

    def emit[subject: Lucid](origin: Term of subject, branches: List[Resolved])
    :   Term of subject =

      if branches.isEmpty then origin else
        var accumulated: Term of subject = origin
        val definitions = scala.collection.mutable.ListBuffer.empty[Statement]
        val last = branches.length - 1

        branches.zipWithIndex.foreach: (branch, index) =>
          val next: Term of subject = branch match
            case LeafR(leaf, isCtxFn) =>
              applyLeaf[subject](accumulated, leaf, isCtxFn)

            case FieldR(name, lens, target, children) =>
              emitFieldUpdate[subject](accumulated, name, lens, target, children)

            case TravR(operand, optical, target, children) =>
              emitTraversalUpdate[subject](accumulated, operand, optical, target, children)

          if index < last then
            val definition = Definition.Val(s"v$$$index".tt, Type[subject], next)
            definitions += definition
            accumulated = definition.ref.narrow[subject]
          else
            accumulated = next

        if definitions.isEmpty then accumulated
        else Term.Block(definitions.toList.to(proscenium.List), accumulated).narrow[subject]

    def lensConstructorLambdas(lens: Term): Option[(Term, Term)] =
      val lensObject: Optional[Symbol] = Symbol.Module.named("panopticon.Lens".tt)

      def constructor(symbol: Symbol): Boolean =
        symbol.name.s == "apply" && symbol.owner.present && symbol.owner == lensObject

      strip(lens) match
        case Term.Apply(function, get, set) if function.symbol.lay(false)(constructor(_)) =>
          Some((get, set))

        case _ =>
          None

    def emitFieldUpdate[source: Lucid]
      ( origin:   Term of source,
        name:     String,
        lens:     Term,
        target:   Type,
        children: List[Resolved] )
    :   Term of source =

      target.absolve match
        case '[target] =>
          val (prelude, get, set) = lensConstructorLambdas(lens) match
            case Some((getLambda, setLambda)) =>
              val get: Term = applied(getLambda, origin).narrow[target].betaReduce

              val set: Term => Term = value =>
                applied(setLambda, origin, value).narrow[source].betaReduce

              (Nil, get, set)

            case None =>
              val definition = Definition.Val(s"l$$$name".tt, lens.tpe, lens)
              val held = definition.ref.narrow[Lens from source onto target]
              val get: Term = '{$held($origin)}
              val set: Term => Term = value => '{$held.update($origin, ${value.narrow[target]})}

              (List(definition), get, set)

          val incoming = Definition.Val(s"v$$$name".tt, target, get)
          val updated = emit[target](incoming.ref.narrow[target], children)
          val outgoing = Definition.Val(s"v$$$name'".tt, target, updated)
          val statements: List[Statement] = prelude ++ List(incoming, outgoing)

          Term.Block(statements.to(proscenium.List), set(outgoing.ref)).narrow[source]

    def emitTraversalUpdate[subject: Lucid]
      ( origin:   Term of subject,
        operand:  Term,
        optical:  Term,
        target:   Type,
        children: List[Resolved] )
    :   Term of subject =

      target.absolve match
        case '[target] =>
          val made = Term.Apply(optical.select("optic".tt), operand)
          val definition = Definition.Val("o$trav".tt, made.tpe, made)
          val optic = definition.ref.narrow[Optic from subject onto target]

          val inner =
            Term.Lambda(proscenium.List("inner".tt -> target), target): arguments =>
              emit[target](proscenium.List.head(arguments).narrow[target], children)

          val modified: Term = '{$optic.modify($origin)(${inner.narrow[target => target]})}

          Term.Block(proscenium.List(definition), modified).narrow[subject]

    def emitTop(branches: List[Resolved]): Term of value =
      val root = Definition.Val("v$root".tt, Type[value], valueExpr)
      val result = emit[value](root.ref.narrow[value], branches)
      Term.Block(proscenium.List(root), result).narrow[value]

    // Extract through a `Seq[Any]` view: under capture checking, matching the varargs at the
    // capturing element type `(Optic …) => value => value` hits a boxed/unboxed mismatch.
    // `parseLambda` takes any term, and the single-lambda branch applies the lambda as it is,
    // so the pure view loses nothing.
    lambdasExpr.narrow[Seq[Any]].repeated match
      case Term.Variadic(terms) =>
        val lambdas: List[Term] = proscenium.List.iterator(terms).toList

        if lambdas.isEmpty then valueExpr else
          val parsed = lambdas.map(parseLambda)

          if parsed.exists(_.nil) then
            if lambdas.length == 1 then
              val identity: Term = '{Optic.identity[value]}
              applied(applied(lambdas.head, identity), valueExpr).narrow[value]
            else
              fallback
          else
            val merged = mergeAdjacent(parsed.flatten.map(toBranches))

            resolveAll(merged, Type[value]) match
              case Some(resolved) => emitTop(resolved)
              case None           => fallback

      case _ =>
        fallback
