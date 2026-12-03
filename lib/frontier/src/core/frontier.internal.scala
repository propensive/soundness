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
package frontier

import scala.collection.immutable.{List, Nil}
import scala.quoted.{Type, *}

import dotty.tools.dotc.*

import anticipation.*
import contingency.*
import gigantism.*
import gossamer.*
import proscenium.*
import spectacular.*
import vacuous.*

object internal:
  // What an expansion of the catch-all found to resolve without it, for each compilation run:
  // the scope it was sought in (the identity of the context's implicits) and the type. The
  // compiler tries the catch-all again for each of a found instance's own requirements, when it
  // makes the search itself; those are known already from the instance found, and are answered
  // from here without a search (#2629). Keyed weakly by the run, so that it is dropped with it.
  private val resolved
  :   java.util.WeakHashMap[AnyRef, scala.collection.mutable.HashSet[(AnyRef, Any)]] =

    java.util.WeakHashMap()

  private def resolutions(run: AnyRef): scala.collection.mutable.HashSet[(AnyRef, Any)] =
    resolved.synchronized:
      Optional(resolved.get(run)).or:
        val fresh = scala.collection.mutable.HashSet[(AnyRef, Any)]()
        resolved.put(run, fresh)
        fresh

  // `transparent` is essential: only transparent inline calls are expanded at
  // typer, so a non-transparent `explanation` would leave the macro splice
  // unexpanded while `explainMissingContext` is tried as a candidate — the
  // search would spuriously succeed and the abort would fire only at the
  // `inlining` phase.
  transparent inline def explanation[target]: target = ${explain[target]}

  private object SafeInlined:
    def unapply(using Quotes)(scrutinee: quotes.reflect.ImplicitSearchFailure)
    :
      Option
        [ (Option[quotes.reflect.Tree], List[quotes.reflect.Definition], quotes.reflect.Term) ] =

      import quotes.reflect.*

      // The unchecked test admits any tree, so selecting from one which is not `Inlined` fails.
      harmlessly:
        scrutinee match
          case inlined: Inlined @unchecked => Some((inlined.call, inlined.bindings, inlined.body))
          case _                           => None

      . or(None)

  object NoCandidates:
    def unapply(using Quotes)(scrutinee: quotes.reflect.ImplicitSearchFailure): Option[Text] =
      scrutinee match
        case _: dotty.tools.dotc.ast.untpd.SearchFailureIdent => Some(scrutinee.explanation.tt)
        case _                                                => None

  def explain[target: Type]: Macro[target] =
    import quotes.reflect.*

    // The catch-all `given`s to exclude from the diagnostic re-search so it
    // doesn't propose (or recurse into) itself. Resolved by name and guarded
    // against absence — the real recursion stop is the name check in `seek`.
    val self: List[Symbol] =
      List("frontier.context.explainMissingContext", "soundness.explainMissingContext")
      . flatMap: path =>
          harmlessly(List(Symbol.requiredMethod(path))).or(Nil)

      . concat:
        // The `soundness` catch-all is a top-level definition, so it may only
        // be reachable as a member of the package's synthetic file object.
        harmlessly(Symbol.requiredPackage("soundness").methodMember("explainMissingContext"))
        . or(Nil)

    sealed trait Result

    given context: core.Contexts.Context = quotes.absolve match
      case quotes: runtime.impl.QuotesImpl => quotes.ctx

    // The catch-all is a candidate in every search, so it is expanded in the searches for the
    // requirements of the candidates which an expansion's own search tries, where `self` is
    // not ignored. Whatever such an expansion says is never shown: the enclosing one aborts
    // with its own account, and descends into the same requirements itself (`seek`), under
    // one budget. So an expansion with another trial of the catch-all open above it stops at
    // once; left to run, each would search again, and the work doubled with every level of a
    // chain (#2629). An expansion in a search the compiler makes for itself is not one of
    // these, at any depth: its account may be the one reported.
    val trials: Int = context.searchHistory.openSearchPairs.count: (candidate, _) =>
      val symbol: Any = candidate.ref.symbol
      self.exists { catchAll => (catchAll: Any) == symbol }

    if trials > 1 then report.errorAndAbort("contextual value not found")

    val scope: AnyRef = context.implicits
    val known = resolutions(context.run.nn)

    // The type the macro is given may be wrapped in an annotation which the type the compiler
    // searches for, as a method's parameter, does not have.
    def bare(repr: TypeRepr): TypeRepr = repr match
      case AnnotatedType(underlying, _) => bare(underlying)
      case _                            => repr

    def remember(repr: TypeRepr): Unit = known.synchronized(known += ((scope, bare(repr))))

    def remembered(repr: TypeRepr): Boolean =
      known.synchronized(known.contains((scope, bare(repr))))

    // The types of the contextual arguments throughout an instance which was found: each is a
    // search the compiler will make again as it resolves the instance itself.
    def rememberAll(tree: Tree): Unit =
      val traverser = new TreeTraverser:
        override def traverseTree(tree: Tree)(owner: Symbol): Unit =
          tree match
            case Apply(function, _) => function.tpe.widenTermRefByName match
              case method: MethodType if method.isImplicit =>
                val MethodType(_, types, _) = method
                types.foreach(remember(_))

              case _ =>
                ()

            case _ =>
              ()

          super.traverseTree(tree)(owner)

      harmlessly(traverser.traverseTree(tree)(Symbol.spliceOwner))

    case class Candidate(name: Text, symbol: Symbol, missing: List[Result]) extends Result
    case class Available(name: Text, requirements: List[Result]) extends Result

    case class Missing(name: Text, available: List[Available], candidates: List[Candidate])
    extends Result

    case class Found(name: Text, expr: Expr[Any]) extends Result

    // A `NotGiven[X]` requirement, unwrapped: `found` is the `X` that violates
    // it, if one is in scope.
    case class Prohibited(name: Text, found: Option[Found]) extends Result

    val initialGas = 3

    // The search is bounded: a chain of candidates deeper than `maxDepth`, or more than
    // `budget` steps in all, is reported as missing rather than followed, since every
    // search ranges over the whole scope and the chains branch at each candidate's
    // parameters — in a scope with every import of a long REPL session, an unbounded
    // explanation ran for hours. The budget is shared: each implicit search in `seek` and
    // each expansion of classpath proposals in `availableFor` is charged to it, so the
    // explanation as a whole is bounded, not just the chain of searches (#2318).
    val maxDepth: Int = 6
    var budget: Int = 256

    // Another diagnostic given's account of why a requirement was not met (`specific`).
    var another: Optional[String] = Unset

    val notGiven = TypeRepr.of[scala.util.NotGiven[?]].typeSymbol

    object Prohibition:
      def unapply(repr: TypeRepr): Option[TypeRepr] = repr.dealias match
        case AppliedType(tycon, List(inner)) if tycon.typeSymbol == notGiven => Some(inner)
        case _                                                               => None

    def resultOf(t: TypeRepr): TypeRepr = t match
      case PolyType(_, _, body)   => resultOf(body)
      case MethodType(_, _, body) => resultOf(body)
      case ByNameType(body)       => resultOf(body)
      case _                      => t

    case class Matched
      ( symbol:     Symbol,
        typeParams: List[Symbol],
        bindings:   scala.collection.immutable.Map[Symbol, TypeRepr] )

    val givensCache = scala.collection.mutable.Map.empty[TypeRepr, List[Symbol]]

    // The same requirement recurs throughout an explanation (several candidates sharing a
    // parameter type, say), so its proposals are computed once for each set of exclusions and
    // depth, and a repeat costs nothing from the budget.
    val availableCache =
      scala.collection.mutable.Map.empty
        [ (TypeRepr, scala.collection.immutable.Set[Symbol], Int), List[Available] ]

    def cachedGivens(repr: TypeRepr): List[Symbol] =
      givensCache.getOrElseUpdate(repr, beneficence.givens(repr))

    val canonicalCache = scala.collection.mutable.Map.empty[Symbol, Symbol]

    def canonical(symbol: Symbol): Symbol =
      canonicalCache.getOrElseUpdate(symbol, computeCanonical(symbol))

    def availableFor(repr: TypeRepr, exclusions: List[Symbol], gas: Int): List[Available] =
      // Compare exclusions by canonical (de-exported) symbol so that excluding
      // `gossamer.verse` also filters out any re-export like `soundness.verse`.
      val excludedCanonicals = exclusions.map(canonical).filterNot(_.isNoSymbol).toSet
      val key = (repr, excludedCanonicals, gas)

      availableCache.get(key).getOrElse:
        budget -= 1

        val result =
          if budget < 0 then Nil else
            val matched =
              cachedGivens(repr)
              . filterNot: s => excludedCanonicals.contains(canonical(s))
              . filter(respectsOpaqueScope(_, repr))
              . flatMap(matchAgainst(_, repr))

            dedupeExportsByCanonical(matched).map: m =>
              val requirements =
                if gas <= 0 then Nil
                else usingTypesInstantiated(m).map:
                  case Prohibition(inner) =>
                    prohibited(inner, m.symbol :: exclusions)

                  case paramType =>
                    val nextAvailable = availableFor(paramType, m.symbol :: exclusions, gas - 1)
                    Missing(stenography.internal.name(paramType), nextAvailable, Nil)

              Available(formatProposal(m), requirements)

        availableCache(key) = result
        result

    // A symbol introduced via `export X.y` carries the `Exported` flag and its
    // tree's body forwards to the original. Walk through forwarders to find
    // the canonical (non-exported) symbol that ultimately backs it.
    def computeCanonical(symbol: Symbol): Symbol =
      if !symbol.flags.is(Flags.Exported) then symbol
      else
        val target = symbol.tree.absolve match
          case d: DefDef => d.rhs.fold(Symbol.noSymbol)(underlyingSymbol)
          case _         => Symbol.noSymbol

        if target.exists && target != symbol then canonical(target) else symbol

    def underlyingSymbol(tree: Term): Symbol = tree match
      case Apply(fun, _)     => underlyingSymbol(fun)
      case TypeApply(fun, _) => underlyingSymbol(fun)
      case Inlined(_, _, b)  => underlyingSymbol(b)
      case Block(_, expr)    => underlyingSymbol(expr)
      case Typed(expr, _)    => underlyingSymbol(expr)
      case _                 => tree.symbol

    // Several classpath givens can be exports/re-exports of the same canonical
    // definition. We can't always trace the export forwarder via `canonical`
    // (binary classes loaded via TASTY expose the symbol's `tree` without its
    // `rhs`), and the forwarder's `info` resolves to the typeclass type while
    // the original's `info` is its synthesised module-class type — so neither
    // canonical-symbol nor result-class matching merges them reliably. Group
    // by simple name instead: within a single typeclass's META-INF file, two
    // givens sharing a name are almost always exports of each other. Within
    // each group, prefer an exported symbol over the original (tie-breaking
    // by shortest stenography rendering).
    def dedupeExportsByCanonical(matched: List[Matched]): List[Matched] =
      matched.groupBy(_.symbol.name.toString.stripSuffix("$")).values.toList.map: group =>
        val exports = group.filter(_.symbol.flags.is(Flags.Exported))
        val candidates = if exports.nonEmpty then exports else group
        candidates.minBy: m => renderSymbol(m.symbol).length

    // Same export-preferring dedupe applied to method-level candidates
    // surfaced by the implicit-search-failure trace.
    def dedupeCandidates(candidates: List[Candidate]): List[Candidate] =
      candidates.groupBy(_.symbol.name.toString.stripSuffix("$")).values.toList.flatMap: group =>
        val exports = group.filter(_.symbol.flags.is(Flags.Exported))
        val pool = if exports.nonEmpty then exports else group
        List(pool.minBy{ c => renderSymbol(c.symbol).length })

    // Render a proposal: the symbol's stenography path, suffixed by an
    // explicit type-parameter substitution `[T = X, U = Y]` whenever the
    // proposal's type parameters were bound from unification against the
    // required type. Lets the user see exactly which choices the search has
    // committed to before recursing.
    def formatProposal(matched: Matched): Text =
      val baseName = renderSymbol(matched.symbol).s

      val pairs = matched.typeParams.collect:
        case tp if matched.bindings.contains(tp) =>
          s"${tp.name.toString} = ${stenography.internal.name(matched.bindings(tp)).s}"

      if pairs.isEmpty then baseName.tt
      else s"$baseName [${pairs.mkString(", ")}]".tt

    // Render a symbol's path via Stenography (so import-scope abbreviations
    // apply). Strip the trailing `.type` that comes from rendering a singleton
    // TermRef, and the synthetic `<filename>$package` segments Scala 3 inserts
    // for top-level definitions.
    def renderSymbol(symbol: Symbol): Text =
      val raw = stenography.internal.name(symbol.termRef).s
      raw.stripSuffix(".type").split('.').iterator
      . filterNot(_.stripSuffix("$").endsWith("$package"))
      . mkString(".").tt

    // Determine whether a given symbol can produce a value conforming to
    // `target`, and if so, what bindings its type parameters must take.
    // Returns None for any candidate that fails to fully match: missing
    // bindings, bounds violations, or a substituted result type that doesn't
    // satisfy `<:< target` after substitution.
    def matchAgainst(symbol: Symbol, target: TypeRepr): Option[Matched] =
      val typeParams =
        symbol.paramSymss.headOption.filter(_.forall(_.isType)).getOrElse(Nil)

      if typeParams.isEmpty then
        val resultRaw = resultOf(symbol.info)

        if resultRaw <:< target
        then Some(Matched(symbol, Nil, scala.collection.immutable.Map.empty))
        else None
      else
        candidateArgLists(symbol, target, typeParams)
        . iterator
        . flatMap: args =>
            val pairs = typeParams.zip(args).toMap

            if !boundsRespected(typeParams, pairs) then None
            else
              val substituted = resultOf(symbol.info.appliedTo(args))

              if substituted <:< target then Some(Matched(symbol, typeParams, pairs)) else None

        . nextOption()

    // Generate candidate type-argument lists to try when matching a polymorphic
    // given against a concrete target. We combine:
    //  1. Bindings recovered by structural unification of the raw result type
    //     (handles plain `F[T]` shapes).
    //  2. The target's `AppliedType` arguments, in order.
    //  3. Type-alias values pulled out of the target's `Refinement` chain
    //     (e.g. the `Char` in `Concatenable { type Self = Char }`, produced by
    //     the modular `T is U` syntax — for which the synth-class result type
    //     doesn't share top-level structure with the target).
    def candidateArgLists
      ( symbol:     Symbol,
        target:     TypeRepr,
        typeParams: List[Symbol] )
    :   List[List[TypeRepr]] =

      val raw = resultOf(symbol.info)
      val bindings = unify(raw, target, typeParams.toSet)

      val unified: List[List[TypeRepr]] =
        if typeParams.forall(bindings.contains) then List(typeParams.map(bindings)) else Nil

      val applied: List[List[TypeRepr]] = target.dealias match
        case AppliedType(_, args) if args.length == typeParams.length => List(args)
        case _                                                        => Nil

      val refinementValues = collectRefinementValues(target.dealias)

      val refinement: List[List[TypeRepr]] =
        if refinementValues.length == typeParams.length then List(refinementValues) else Nil

      (unified ++ applied ++ refinement).distinct

    def collectRefinementValues(t: TypeRepr): List[TypeRepr] =
      t.dealias match
        case Refinement(parent, _, info) =>
          val parentValues = collectRefinementValues(parent)

          val infoValue = info match
            case TypeBounds(lo, hi) if lo =:= hi => List(hi)
            case _                               => Nil

          parentValues ++ infoValue

        case _ =>
          Nil

    def boundsRespected
      ( typeParams: List[Symbol],
        bindings:   scala.collection.immutable.Map[Symbol, TypeRepr] )
    :   Boolean =

      typeParams.forall: tp =>
        bindings.get(tp).fold(true): boundType =>
          tp.info match
            case TypeBounds(lo, hi) => lo <:< boundType && boundType <:< hi
            case _                  => true

    // Compute the using-clause types for a matched candidate, with type
    // variables instantiated according to the bindings recovered during
    // matching. We obtain them from the symbol's type (`info.appliedTo(args)`)
    // rather than from the source AST, so the substitution applies to the
    // bound `TypeParamRef`s that `Symbol.tree` would expose unsubstituted.
    def usingTypesInstantiated(matched: Matched): List[TypeRepr] =
      if matched.typeParams.isEmpty then usingTypes(matched.symbol)
      else
        val args = matched.typeParams.map(matched.bindings)

        matched.symbol.info.appliedTo(args) match
          case mt: MethodType =>
            collectUsingClause(mt)

          case _ =>
            usingTypes(matched.symbol)

    def collectUsingClause(mt: MethodType): List[TypeRepr] =
      val MethodType(paramNames, paramTypes, _) = mt
      // Tell whether this is a using clause by checking if it's a contextual
      // method type. In dotty's quotes.reflect, `MethodType.isImplicit` is
      // exposed for contextual/implicit clauses.
      if mt.isImplicit then paramTypes else Nil

    // Detect when a candidate is a member of an opaque type's companion
    // object. For a `given` declared in such a companion, dotty's `<:<` will
    // (incorrectly, from the call site's perspective) see through the opaque
    // alias when matching it against types based on the opaque's underlying.
    // Scan the owner chain for any module whose enclosing scope contains a
    // sibling opaque type with the same name.
    def opaqueCompanionType(symbol: Symbol): Option[Symbol] =
      def loop(current: Symbol): Option[Symbol] =
        if current.isNoSymbol || current == defn.RootClass then None
        else if current.flags.is(Flags.Module) then
          val moduleName = current.name.toString.stripSuffix("$")

          val sibling = current.owner.declaredTypes.find: t =>
            t.name.toString == moduleName && t.flags.is(Flags.Opaque)

          sibling.orElse(loop(current.owner))
        else
          loop(current.owner)

      loop(symbol.owner)

    // For a candidate from an opaque companion, only accept it if `target`
    // literally mentions the opaque type — otherwise the apparent match is
    // only via the opaque's underlying alias, which isn't supposed to be
    // visible at the call site.
    def respectsOpaqueScope(symbol: Symbol, target: TypeRepr): Boolean =
      opaqueCompanionType(symbol) match
        case Some(opaqueType) => mentions(target, opaqueType)
        case None             => true

    def mentions(t: TypeRepr, sym: Symbol): Boolean =
      if t.typeSymbol == sym then true
      else t.dealias match
        case AppliedType(tycon, args) =>
          mentions(tycon, sym) || args.exists(mentions(_, sym))

        case Refinement(parent, _, info) =>
          mentions(parent, sym) || mentions(info, sym)

        case TypeBounds(lo, hi) =>
          mentions(lo, sym) || mentions(hi, sym)

        case _ =>
          false

    // Walk a `template` type (which may reference type parameters from `params`)
    // alongside a concrete `target` and collect the implied parameter bindings.
    // Used to instantiate type variables in `using` clauses according to the
    // type that the proposed given is being asked to provide.
    def unify(template: TypeRepr, target: TypeRepr, params: scala.collection.immutable.Set[Symbol])
    :   scala.collection.immutable.Map[Symbol, TypeRepr] =

      val templateSymbol = template.typeSymbol

      if params.contains(templateSymbol)
      then scala.collection.immutable.Map(templateSymbol -> target)
      else (template.dealias, target.dealias) match
        case (AppliedType(tTycon, tArgs), AppliedType(rTycon, rArgs))
        if tArgs.length == rArgs.length =>
          val tyconBindings = unify(tTycon, rTycon, params)

          tArgs.zip(rArgs).foldLeft(tyconBindings): (acc, pair) =>
            acc ++ unify(pair(0), pair(1), params)

        case (tRef: Refinement, rRef: Refinement) =>
          val Refinement(tParent, tName, tInfo) = tRef
          val Refinement(rParent, rName, rInfo) = rRef

          if tName != rName then scala.collection.immutable.Map.empty
          else unify(tParent, rParent, params) ++ unifyInfo(tInfo, rInfo, params)

        case _ =>
          scala.collection.immutable.Map.empty

    def unifyInfo
      ( template: TypeRepr,
        target:   TypeRepr,
        params:   scala.collection.immutable.Set[Symbol] )
    :   scala.collection.immutable.Map[Symbol, TypeRepr] =

      (template, target) match
        case (TypeBounds(tLo, tHi), TypeBounds(rLo, rHi)) =>
          unify(tHi, rHi, params) ++ unify(tLo, rLo, params)

        case _ =>
          unify(template, target, params)

    def usingTypes(symbol: Symbol): List[TypeRepr] =
      symbol.tree.absolve match
        case d: DefDef =>
          d.paramss.flatMap:
            case TermParamClause(params) =>
              if params.headOption.exists(_.symbol.flags.is(Flags.Given))
              then params.map(_.tpt.tpe)
              else Nil

            case _ =>
              Nil

        case _ =>
          Nil

    def missing(repr: TypeRepr, candidates: List[Candidate]): Missing =
      // Don't propose any classpath given that the implicit search has already
      // tried as a candidate for this position; doing so would just repeat
      // information already shown under the `▪ candidate` lines.
      val candidateSymbols = candidates.map(_.symbol).filterNot(_.isNoSymbol)

      Missing
        ( stenography.internal.name(repr),
          availableFor(repr, candidateSymbols, initialGas),
          candidates )

    // A `NotGiven[X]` requirement is never searched as such (the catch-all
    // is a candidate for it, and dotty would invert the result); `X` is
    // searched instead, and the requirement holds when that search fails.
    def prohibited(inner: TypeRepr, exclusions: List[Symbol]): Prohibited =
      val name = stenography.internal.name(inner)

      Implicits.searchIgnoring(inner)((self ::: exclusions)*).absolve match
        case success: ImplicitSearchSuccess =>
          Prohibited(name, Some(Found(name, success.tree.asExpr)))

        case _: ImplicitSearchFailure =>
          Prohibited(name, None)

    def seek(repr: TypeRepr, exclusions: List[Symbol], depth: Int): Result =
      budget -= 1

      if depth > maxDepth || budget < 0 then missing(repr, Nil) else repr match
        case Prohibition(inner) => prohibited(inner, exclusions)
        case _                  => search(repr, exclusions, depth)

    // Whether `tpe` is a `scala.ContextFunctionN`, the type of a given written
    // `result prohibits prohibited`.
    def isContextFunction(tpe: TypeRepr): Boolean =
      tpe.widen.dealias.typeSymbol.fullName.matches("scala\\.ContextFunction[0-9]+")

    // The account which another diagnostic given gave of a search's failure, if one did. This
    // catch-all is tried in the searches for a candidate's own requirements too, and its
    // account of one of those is not another's: it is known by its headline.
    def specific(failure: ImplicitSearchFailure): Optional[String] =
      harmlessly:
        failure.asInstanceOf[dotty.tools.dotc.ast.tpd.Tree].tpe match
          case diagnostic: dotty.tools.dotc.typer.Implicits.DiagnosticFailure =>
            val account = diagnostic.msg.message
            if account.contains("contextual value") then Unset else account

          case _ =>
            Unset

    def search(repr: TypeRepr, exclusions: List[Symbol], depth: Int): Result =
      Implicits.searchIgnoring(repr)((self ::: exclusions)*).absolve match
        case success: ImplicitSearchSuccess =>
          if depth == 1 then
            remember(repr)
            rememberAll(success.tree)

          Found(t"${stenography.internal.name(repr)}", success.tree.asExpr)

        case failure: ImplicitSearchFailure =>
          // A library may have a diagnostic given of its own for what was sought, which aborts
          // with an account in the words of its subject: that a case class has no such field,
          // say. The compiler keeps that account, as it keeps this one, and reports whichever
          // was given first; this catch-all is tried first, so it stands aside, and says the
          // same. It does so at every depth: the catch-all is not expanded beneath its own
          // search, so an account given for a requirement is met here first. One met below the
          // first level is kept until the tree is to be reported (`emit`), since the descent
          // is made where an abort would be caught as a tree of a shape which is not known.
          specific(failure).let: account =>
            if depth == 1 then report.errorAndAbort(account)
            else if another.absent then another = account

          failure match
            case _: dotty.tools.dotc.ast.untpd.SearchFailureIdent =>
              missing(repr, Nil)

            case SafeInlined(call, bindings, body) => call match
              case None =>
                missing(repr, Nil)

              case Some(term) => term match
                case TypeApply(left, right) =>
                  if term.symbol.name == "explainMissingContext"
                  then missing(repr, Nil)
                  else
                    Candidate
                      ( "???",
                        term.symbol,
                        List(seek(right.head.tpe, term.symbol :: exclusions, depth + 1)) )

                case _ =>
                  missing(repr, Nil)

            // The `Apply @unchecked` test matches non-`Apply` trees too (the
            // unchecked bind skips the runtime check), so a `TypeApply` — e.g.
            // from a polymorphic given whose using-clause failed — reaches
            // `Apply.unapply`, which throws a `MatchError`. Guard the extractor
            // so Frontier degrades to a plain `missing` rather than crashing
            // expansion on any tree shape it doesn't recognise.
            case apply: Apply @unchecked =>
              harmlessly:
                apply match
                  case Apply(function, arguments) =>
                    // A given of context-function type fails as `name.apply(…)`:
                    // the candidate is the given, and its parameter types come
                    // from the application (where the function's type arguments
                    // are instantiated), not from `ContextFunctionN.apply`.
                    val (symbol, info) = function match
                      case Select(qualifier, "apply") if isContextFunction(qualifier.tpe) =>
                        (underlyingSymbol(qualifier), function.tpe.widen)

                      case _ =>
                        (function.symbol, function.symbol.info)

                    def resolve(methodType: TypeRepr): Missing = methodType match
                      case PolyType(_, _, _) =>
                        resolve(function.tpe.simplified)

                      case MethodType(_, types, more) =>
                        // A given may take its context in several clauses, as one whose
                        // later parameters are captured by its result does: what each
                        // requires is a requirement of the candidate, not the first's alone.
                        def later(tpe: TypeRepr): List[TypeRepr] = tpe match
                          case clause: MethodType =>
                            val MethodType(_, types, more) = clause
                            (if clause.isImplicit then types else Nil) ::: later(more)

                          case _ =>
                            Nil

                        val required: List[TypeRepr] = types ::: later(more)
                        val requirements = required.map(seek(_, Nil, depth + 1))
                        val candidate = Candidate(renderSymbol(symbol), symbol, requirements)

                        val candidates = seek(repr, symbol :: exclusions, depth) match
                          case Missing(_, _, candidates) => candidate :: candidates
                          case _                         => Nil

                        missing(repr, dedupeCandidates(candidates))

                      case _ =>
                        missing(repr, Nil)

                    resolve(info)


              . or(missing(repr, Nil))

            case _ =>
              missing(repr, Nil)

    // Convert the compiler-typed search `Result` into the format-neutral,
    // pre-rendered `Diagnostic` model the shared renderer consumes.
    def toDiagnostic(result: Result): Diagnostic = result match
      case Found(name, _) =>
        Diagnostic.Found(name, Unset, proscenium.Nil)

      case Available(name, requirements) =>
        Diagnostic.Propose(name, Unset, requirements.map(toDiagnostic).to(proscenium.List))

      case Candidate(name, _, missing) =>
        Diagnostic.Candidate(name, Unset, missing.map(toDiagnostic).to(proscenium.List))

      case Missing(name, available, candidates) =>
        val children = available.map(toDiagnostic) ++ candidates.map(toDiagnostic)
        Diagnostic.Requires(name, Unset, children.to(proscenium.List))

      // The violating `Found` is labelled with the given that satisfied it,
      // which is the one the user has to remove (or guard against).
      case Prohibited(name, Some(Found(_, expr))) =>
        val label: Optional[Text] =
          harmlessly:
            val symbol = underlyingSymbol(expr.asTerm)
            if symbol.isNoSymbol || !symbol.isTerm then Unset else renderSymbol(symbol)

        val found = Diagnostic.Found(name, label, proscenium.Nil)
        Diagnostic.Prohibits(name, Unset, proscenium.List(found))

      case Prohibited(name, None) =>
        Diagnostic.Prohibits(name, t"absent", proscenium.Nil)

    // Build the diagnostic tree rooted at the type Frontier was asked to
    // resolve, with its tried candidates and proposed alternatives beneath it.
    // In a using-clause chain the surviving report is the one for the deepest
    // missing implicit (the catch-all expands there first, and its rendered
    // tree is preserved verbatim by the `@internal.diagnostic` machinery), so
    // the user sees the innermost cause.
    def buildDiagnostic(missing: Missing): Diagnostic =
      val children = missing.available.map(toDiagnostic) ++ missing.candidates.map(toDiagnostic)
      Diagnostic.Resolving(missing.name, Unset, children.to(proscenium.List))

    // The catch-all is marked `@internal.diagnostic`, so aborting here makes
    // the candidate fail the search normally (`summonFrom` and default `using`
    // arguments behave; `NotGiven` needs the special case below), while the
    // rendered tree becomes the authoritative message if the overall search
    // fails.
    def emit(missing: Missing): Expr[target] =
      another.let(report.errorAndAbort(_))
      report.errorAndAbort(message(buildDiagnostic(missing), headline(missing)))

    // How many of a result's requirements, however deep, were found.
    def met(result: Result): Int = result match
      case Found(_, _)               => 1
      case Candidate(_, _, missing)  => missing.map(met).sum
      case Missing(_, _, candidates) => candidates.map(met).maxOption.getOrElse(0)
      case _                         => 0

    // What is wanting at the leaves of a result, by the candidate which comes closest: the one
    // with the fewest requirements unmet and, of those, the most met. A requirement which no
    // candidate was tried for is itself what is wanting.
    def unmet(result: Result): List[Text] = result match
      case Candidate(_, _, missing) =>
        missing.flatMap(unmet)

      case Missing(name, _, candidates) =>
        candidates.map { candidate => (unmet(candidate), met(candidate)) }.filter(_(0).nonEmpty)
        . sortBy { (wanting, found) => (wanting.length, -found) }
        . headOption.map(_(0)).getOrElse(List(name))

      case _ =>
        Nil

    // The headline says what was not found: the requirements which the closest candidate
    // lacks, where they are not simply what was sought, so that the cause is said before the
    // tree which shows how it was arrived at.
    def headline(missing: Missing): Text =
      val wanting: List[Text] = unmet(missing).distinct

      if wanting.isEmpty || wanting == List(missing.name) then t"contextual value not found"
      else t"contextual value not found: ${wanting.map(_.s).mkString(", ").tt}"

    // Under `-Zsemantic-diagnostics` the compiler's messages carry markup which says what
    // each part of them is, and whoever compiles is going to parse it; so the tree is written
    // in that markup too, and arrives as a tree. Otherwise it is drawn for a terminal.
    def message(tree: Diagnostic, headline: Text): String =
      if config.Proscala.enabled(config.Proscala.SemanticDiagnostics)
      then Diagnostic.markup(tree, headline).s
      else Diagnostic.render(tree, headline).s

    // `NotGiven[X]` is resolved by inverting every candidate's result
    // (`negateIfNot` in `Implicits.rank`): a failing candidate becomes
    // `NotGiven.value`, a succeeding one a failure. The catch-all is itself a
    // candidate for `NotGiven[X]`, so if it aborted here the compiler would
    // invert the abort into a spurious success and never reach `NotGiven`'s own
    // instances, so `NotGiven[X]` would hold even with an `X` in scope (#2123).
    // It must *succeed* instead: the inversion then fails the candidate
    // (discarding its typer state, so nothing is committed) and the search
    // falls through to `NotGiven.amb1`/`amb2`/`default`, which implement the
    // negation correctly in both directions. So a `NotGiven` at the top level
    // gets no tree; one in requirement position is unwrapped by `seek`.
    TypeRepr.of[target] match
      case Prohibition(_) =>
        '{scala.util.NotGiven.value}.asExprOf[target]

      case repr if remembered(repr) =>
        report.errorAndAbort("contextual value resolves without the catch-all")

      case _ =>
        seek(TypeRepr.of[target], Nil, 1).absolve match
          case Found(name, _) =>
            // The search resolves without the catch-all, so the catch-all must fail
            // rather than return the found term: the inliner instantiated every open
            // type variable of the searched type (to `Any`, via `flipBottom`) before
            // this macro ran, and a successful candidate would commit those
            // instantiations to the caller — which mis-inferred `join`'s `element`
            // as `Any` (#1942). Failing discards the candidate's typer state, and the
            // compiler then finds the same instance itself, in the implicit scope,
            // with inference intact. The catch-all thus never contributes a term; it
            // is purely diagnostic. This message can surface only if the overall
            // search fails for a reason the re-search did not see.
            val found = Diagnostic.Found(name, Unset, proscenium.Nil)
            val tree = Diagnostic.Resolving(name, Unset, proscenium.List(found))
            val headline = t"contextual value resolves without the catch-all"
            report.errorAndAbort(message(tree, headline))

          case m: Missing =>
            emit(m)

          case c: Candidate =>
            emit(Missing(stenography.internal.name[target], Nil, List(c)))

          case a: Available =>
            emit(Missing(stenography.internal.name[target], List(a), Nil))
