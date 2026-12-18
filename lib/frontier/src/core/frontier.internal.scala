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
import scala.io.{Codec, Source}
import scala.jdk.CollectionConverters.*
import scala.quoted.{Quotes, quotes}

import dotty.tools.dotc.{config, core}

import anticipation.*
import contingency.*
import gigantism.*
import gossamer.*
import prepositional.*
import proscenium.*
import rudiments.*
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
    Universal.synchronized(resolved):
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

  // The given definitions which the classpath records as instances of a typeclass: each
  // `META-INF/givens/<typeclass>` resource (Beneficence's compiler plugin writes them) names
  // one to a line, as the object or class which declares it and its own name.
  private def givens(tpe: Type)(using Quotes): List[Symbol] =
    tpe.dealias.classSymbol.lay(Nil): typeclass =>
      val path = "META-INF/givens/"+typeclass.fullName.s
      val resources = Universal.getClass(this).getClassLoader.nn.getResources(path).nn.asScala.toList

      val entries: List[String] = resources.flatMap: url =>
        val source = Source.fromURL(url)(using Codec.UTF8)

        try source.getLines().toList.collect:
          case line if !line.isBlank && !line.startsWith("#") => line.trim.nn
        finally source.close()

      entries.distinct.flatMap(lookup(_))

  private def lookup(entry: String)(using Quotes): List[Symbol] =
    val separator = entry.lastIndexOf('.')

    if separator < 0 then Nil else
      val owner: Text = entry.take(separator).tt
      val name: Text = entry.drop(separator + 1).tt

      val member: Optional[Symbol] = Symbol.Module.named(owner) match
        case Symbol.Module(module) => module.member(name)
        case _                     => Symbol.Class.named(owner).let(_.member(name))

      member.lay[List[Symbol]](Nil)(List(_))

  def explain[target: Lucid]: Macro[target] =
    // The catch-all `given`s to exclude from the diagnostic re-search so it
    // doesn't propose (or recurse into) itself. Resolved by name and guarded
    // against absence — the real recursion stop is the name check in `seek`.
    // (Each is a top-level definition, and is found as a member of its package.)
    val self: List[Symbol] =
      List(t"frontier.context.explainMissingContext", t"soundness.explainMissingContext")
      . flatMap: path =>
          Symbol.Method.named(path).lay[List[Symbol]](Nil)(List(_))

    // The message is a tree which is already drawn, or marked up: it is reported as it is,
    // and not as a `Message`, which would be laid out again.
    def abort(text: Text): Nothing = quotes.reflect.report.errorAndAbort(text.s)

    val compiler: core.Contexts.Context = quotes.absolve match
      case quotes: scala.quoted.runtime.impl.QuotesImpl => quotes.ctx

    // The catch-all is a candidate in every search, so it is expanded in the searches for the
    // requirements of the candidates which an expansion's own search tries, where `self` is
    // not ignored. Whatever such an expansion says is never shown: the enclosing one aborts
    // with its own account, and descends into the same requirements itself (`seek`), under
    // one budget. So an expansion with another trial of the catch-all open above it stops at
    // once; left to run, each would search again, and the work doubled with every level of a
    // chain (#2629). An expansion in a search the compiler makes for itself is not one of
    // these, at any depth: its account may be the one reported.
    val trials: Int = compiler.searchHistory.openSearchPairs.count: (candidate, _) =>
      val symbol: Symbol = Universal.cast[Symbol](candidate.ref.symbol(using compiler))
      self.exists(_ == symbol)

    if trials > 1 then abort(t"contextual value not found")

    val scope: AnyRef = compiler.implicits
    val known = resolutions(compiler.run.nn)

    // The type the macro is given may be wrapped in an annotation which the type the compiler
    // searches for, as a method's parameter, does not have.
    def bare(tpe: Type): Type = tpe match
      case Type.Annotated(underlying) => bare(underlying)
      case _                          => tpe

    def remember(tpe: Type): Unit = Universal.synchronized(known)(known += ((scope, bare(tpe))))
    def remembered(tpe: Type): Boolean =
      Universal.synchronized(known)(known.contains((scope, bare(tpe))))

    // The types of the contextual arguments throughout an instance which was found: each is a
    // search the compiler will make again as it resolves the instance itself.
    def rememberAll(term: Term): Unit =
      harmlessly:
        val functions = term.sweep { case Term.Apply(function, _*) => function }

        functions.each: function =>
          function.tpe.widen match
            case method: Type.Method if method.contextual =>
              method.parameters.each(remember(_))

            case _ =>
              ()

    sealed trait Result

    // A candidate which the compiler tried, by the definition it is, where it is one.
    case class Candidate(name: Text, symbol: Optional[Symbol], missing: List[Result])
    extends Result

    case class Available(name: Text, requirements: List[Result]) extends Result

    case class Missing(name: Text, available: List[Available], candidates: List[Candidate])
    extends Result

    case class Found(name: Text, term: Term) extends Result

    // A `NotGiven[X]` requirement, unwrapped: `found` is the `X` that violates
    // it, if one is in scope.
    case class Prohibited(name: Text, found: Optional[Found]) extends Result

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
    var another: Optional[Text] = Unset

    // The types which were sought and not found, by the names they are reported under.
    val sought = scala.collection.mutable.Map.empty[Text, Type]

    // What a type says of its own absence, where it has a `Solvable` instance: the text of the
    // instance, read from its definition. It is asked for only as the headline is written, of
    // what was sought and of what was left unmet, and never in the search itself.
    def account(tpe: Type): Optional[Text] =
      var text: String = ""

      harmlessly:
        tpe match
          case '[subject] =>
            Term.search(Type[proscenium.Solvable { type Self = subject }], self*) match
              case _: Term.Failure => ()
              case found           =>
                found.sweep { case Term.Literal(part: String) => part }.each: part =>
                  text = text+part

          case _ =>
            ()

      if text == "" then Unset else text.tt

    object Prohibition:
      def unapply(tpe: Type): Option[Type] = tpe.dealias match
        case '[scala.util.NotGiven[inner]] => Some(Type[inner])
        case _                             => None

    def resultOf(tpe: Type): Type = tpe match
      case Type.Polymorphic(body) => resultOf(body)
      case Type.Method(_, body)   => resultOf(body)
      case Type.ByName(body)      => resultOf(body)
      case _                      => tpe

    case class Matched
      ( symbol:     Symbol,
        typeParams: List[Symbol],
        bindings:   scala.collection.immutable.Map[Symbol, Type] )

    val givensCache = scala.collection.mutable.Map.empty[Type, List[Symbol]]

    // The same requirement recurs throughout an explanation (several candidates sharing a
    // parameter type, say), so its proposals are computed once for each set of exclusions and
    // depth, and a repeat costs nothing from the budget.
    val availableCache =
      scala.collection.mutable.Map.empty
        [ (Type, scala.collection.immutable.Set[Symbol], Int), List[Available] ]

    def cachedGivens(tpe: Type): List[Symbol] = givensCache.getOrElseUpdate(tpe, givens(tpe))

    val canonicalCache = scala.collection.mutable.Map.empty[Symbol, Symbol]

    def canonical(symbol: Symbol): Symbol =
      canonicalCache.getOrElseUpdate(symbol, computeCanonical(symbol))

    def availableFor(repr: Type, exclusions: List[Symbol], gas: Int): List[Available] =
      // Compare exclusions by canonical (de-exported) symbol so that excluding
      // `gossamer.verse` also filters out any re-export like `soundness.verse`.
      val excludedCanonicals = exclusions.map(canonical).toSet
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
      if !symbol.exported then symbol else
        val target: Optional[Symbol] = symbol match
          case Symbol.Method(method) => method.body.let(underlyingSymbol(_))
          case _                     => Unset

        target.lay(symbol): target =>
          if target != symbol then canonical(target) else symbol

    def underlyingSymbol(tree: Term): Optional[Symbol] = tree match
      case Term.Apply(function, _*)     => underlyingSymbol(function)
      case Term.TypeApply(function, _*) => underlyingSymbol(function)
      case Term.Inlined(_, body)        => underlyingSymbol(body)
      case Term.Block(_, result)        => underlyingSymbol(result)
      case Term.Typed(body, _)          => underlyingSymbol(body)
      case _                            => tree.symbol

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
      matched.groupBy(_.symbol.name.s.stripSuffix("$")).values.toList.map: group =>
        val exports = group.filter(_.symbol.exported)
        val candidates = if exports.nonEmpty then exports else group
        candidates.minBy: m => renderSymbol(m.symbol).length

    // Same export-preferring dedupe applied to method-level candidates
    // surfaced by the implicit-search-failure trace.
    def dedupeCandidates(candidates: List[Candidate]): List[Candidate] =
      // A candidate which is no definition is not among them: it has no name to group it by.
      val known: List[(Symbol, Candidate)] = candidates.flatMap: candidate =>
        candidate.symbol.lay[List[(Symbol, Candidate)]](Nil): symbol =>
          List(symbol -> candidate)

      known.groupBy(_(0).name.s.stripSuffix("$")).values.toList.flatMap: group =>
        val exports = group.filter(_(0).exported)
        val pool = if exports.nonEmpty then exports else group
        val closest = pool.minBy { (symbol, _) => renderSymbol(symbol).length }
        List(closest(1))

    // Render a proposal: the symbol's stenography path, suffixed by an
    // explicit type-parameter substitution `[T = X, U = Y]` whenever the
    // proposal's type parameters were bound from unification against the
    // required type. Lets the user see exactly which choices the search has
    // committed to before recursing.
    def formatProposal(matched: Matched): Text =
      val baseName = renderSymbol(matched.symbol).s

      val pairs = matched.typeParams.collect:
        case tp if matched.bindings.contains(tp) =>
          s"${tp.name.s} = ${stenography.internal.name(matched.bindings(tp)).s}"

      if pairs.isEmpty then baseName.tt
      else s"$baseName [${pairs.mkString(", ")}]".tt

    // Render a symbol's path via Stenography (so import-scope abbreviations
    // apply). Strip the trailing `.type` that comes from rendering a singleton
    // TermRef, and the synthetic `<filename>$package` segments Scala 3 inserts
    // for top-level definitions.
    def renderSymbol(symbol: Symbol): Text =
      val raw = symbol.singleton.lay(symbol.name.s)(tpe => stenography.internal.name(tpe).s)
      raw.stripSuffix(".type").split('.').iterator
      . filterNot(_.stripSuffix("$").endsWith("$package"))
      . mkString(".").tt

    // Determine whether a given symbol can produce a value conforming to
    // `target`, and if so, what bindings its type parameters must take.
    // Returns None for any candidate that fails to fully match: missing
    // bindings, bounds violations, or a substituted result type that doesn't
    // satisfy `<:< target` after substitution.
    def matchAgainst(symbol: Symbol, target: Type): Option[Matched] =
      val typeParams: List[Symbol] = symbol match
        case Symbol.Method(method) => proscenium.List.iterator(method.typeParameters).toList
        case _                     => Nil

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
              val substituted = resultOf(Type.Applied(symbol.info, args*))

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
        target:     Type,
        typeParams: List[Symbol] )
    :   List[List[Type]] =

      val raw = resultOf(symbol.info)
      val bindings = unify(raw, target, typeParams.toSet)

      val unified: List[List[Type]] =
        if typeParams.forall(bindings.contains) then List(typeParams.map(bindings)) else Nil

      val applied: List[List[Type]] = target.dealias match
        case Type.Applied(_, args*) if args.length == typeParams.length => List(args.toList)
        case _                                                          => Nil

      val refinementValues = collectRefinementValues(target.dealias)

      val refinement: List[List[Type]] =
        if refinementValues.length == typeParams.length then List(refinementValues) else Nil

      (unified ++ applied ++ refinement).distinct

    def collectRefinementValues(tpe: Type): List[Type] =
      tpe.dealias match
        case refinement: Type.Refinement =>
          val parentValues = collectRefinementValues(refinement.parent)

          val infoValue = refinement.info match
            case Type.Bounds(lower, upper) if lower =:= upper => List(upper)
            case _                                            => Nil

          parentValues ++ infoValue

        case _ =>
          Nil

    def boundsRespected
      ( typeParams: List[Symbol],
        bindings:   scala.collection.immutable.Map[Symbol, Type] )
    :   Boolean =

      typeParams.forall: tp =>
        bindings.get(tp).fold(true): boundType =>
          tp.info match
            case Type.Bounds(lower, upper) => lower <:< boundType && boundType <:< upper
            case _                         => true

    // Compute the using-clause types for a matched candidate, with type
    // variables instantiated according to the bindings recovered during
    // matching. We obtain them from the symbol's type (`info.appliedTo(args)`)
    // rather than from the source AST, so the substitution applies to the
    // bound `TypeParamRef`s that `Symbol.tree` would expose unsubstituted.
    def usingTypesInstantiated(matched: Matched): List[Type] =
      if matched.typeParams.isEmpty then usingTypes(matched.symbol)
      else
        val args = matched.typeParams.map(matched.bindings)

        Type.Applied(matched.symbol.info, args*) match
          case method: Type.Method => collectUsingClause(method)
          case _                   => usingTypes(matched.symbol)

    // The parameter types of a clause, if it is a using clause.
    def collectUsingClause(method: Type.Method): List[Type] =
      if method.contextual then proscenium.List.iterator(method.parameters).toList else Nil

    // Detect when a candidate is a member of an opaque type's companion
    // object. For a `given` declared in such a companion, dotty's `<:<` will
    // (incorrectly, from the call site's perspective) see through the opaque
    // alias when matching it against types based on the opaque's underlying.
    // Scan the owner chain for any module whose enclosing scope contains a
    // sibling opaque type with the same name.
    def opaqueCompanionType(symbol: Symbol): Optional[Symbol] =
      def loop(current: Optional[Symbol]): Optional[Symbol] = current match
        case Symbol.Module(module) =>
          val sibling: Optional[Symbol] = module.owner.let(_.typeMember(module.name)) match
            case Symbol.Alias(alias) if alias.opaqueAlias => alias
            case _                                        => Unset

          sibling.lay(loop(module.owner))(sibling => sibling)

        case _ =>
          current.let(current => loop(current.owner))

      loop(symbol.owner)

    // For a candidate from an opaque companion, only accept it if `target`
    // literally mentions the opaque type — otherwise the apparent match is
    // only via the opaque's underlying alias, which isn't supposed to be
    // visible at the call site.
    def respectsOpaqueScope(symbol: Symbol, target: Type): Boolean =
      opaqueCompanionType(symbol).lay(true)(mentions(target, _))

    def mentions(tpe: Type, symbol: Symbol): Boolean =
      if tpe.symbol.lay(false)(_ == symbol) then true
      else tpe.dealias match
        case Type.Applied(tycon, args*) =>
          mentions(tycon, symbol) || args.exists(mentions(_, symbol))

        case refinement: Type.Refinement =>
          mentions(refinement.parent, symbol) || mentions(refinement.info, symbol)

        case Type.Bounds(lower, upper) =>
          mentions(lower, symbol) || mentions(upper, symbol)

        case _ =>
          false

    // Walk a `template` type (which may reference type parameters from `params`)
    // alongside a concrete `target` and collect the implied parameter bindings.
    // Used to instantiate type variables in `using` clauses according to the
    // type that the proposed given is being asked to provide.
    def unify(template: Type, target: Type, params: scala.collection.immutable.Set[Symbol])
    :   scala.collection.immutable.Map[Symbol, Type] =

      val parameter: Optional[Symbol] =
        template.symbol.let(symbol => if params.contains(symbol) then symbol else Unset)

      parameter.lay(unifyParts(template, target, params)): parameter =>
        scala.collection.immutable.Map(parameter -> target)

    def unifyParts
      ( template: Type, target: Type, params: scala.collection.immutable.Set[Symbol] )
    :   scala.collection.immutable.Map[Symbol, Type] =

      (template.dealias, target.dealias) match
        case (Type.Applied(tTycon, tArgs*), Type.Applied(rTycon, rArgs*))
        if tArgs.length == rArgs.length =>
          val tyconBindings = unify(tTycon, rTycon, params)

          tArgs.zip(rArgs).foldLeft(tyconBindings): (acc, pair) =>
            acc ++ unify(pair(0), pair(1), params)

        case (template: Type.Refinement, target: Type.Refinement) =>
          if template.name != target.name then scala.collection.immutable.Map.empty
          else
            unify(template.parent, target.parent, params)
            ++ unifyInfo(template.info, target.info, params)

        case _ =>
          scala.collection.immutable.Map.empty

    def unifyInfo
      ( template: Type,
        target:   Type,
        params:   scala.collection.immutable.Set[Symbol] )
    :   scala.collection.immutable.Map[Symbol, Type] =

      (template, target) match
        case (Type.Bounds(tLo, tHi), Type.Bounds(rLo, rHi)) =>
          unify(tHi, rHi, params) ++ unify(tLo, rLo, params)

        case _ =>
          unify(template, target, params)

    // The types a given's using clauses ask for, as it declares them.
    def usingTypes(symbol: Symbol): List[Type] = symbol match
      case Symbol.Method(method) =>
        proscenium.List.iterator(method.parameters).toList.flatMap: clause =>
          val parameters = proscenium.List.iterator(clause).toList
          if parameters.headOption.exists(_.contextual) then parameters.map(_.info) else Nil

      case _ =>
        Nil

    def missing(repr: Type, candidates: List[Candidate]): Missing =
      // Don't propose any classpath given that the implicit search has already
      // tried as a candidate for this position; doing so would just repeat
      // information already shown under the `▪ candidate` lines.
      val candidateSymbols: List[Symbol] =
        candidates.flatMap(_.symbol.lay[List[Symbol]](Nil)(List(_)))

      val name = stenography.internal.name(repr)
      sought(name) = repr
      Missing(name, availableFor(repr, candidateSymbols, initialGas), candidates)

    // A `NotGiven[X]` requirement is never searched as such (the catch-all
    // is a candidate for it, and dotty would invert the result); `X` is
    // searched instead, and the requirement holds when that search fails.
    def prohibited(inner: Type, exclusions: List[Symbol]): Prohibited =
      val name = stenography.internal.name(inner)

      Term.search(inner, (self ::: exclusions)*) match
        case _: Term.Failure => Prohibited(name, Unset)
        case found           => Prohibited(name, Found(name, found))

    def seek(repr: Type, exclusions: List[Symbol], depth: Int): Result =
      budget -= 1

      if depth > maxDepth || budget < 0 then missing(repr, Nil) else repr match
        case Prohibition(inner) => prohibited(inner, exclusions)
        case _                  => search(repr, exclusions, depth)

    // Whether `tpe` is a `scala.ContextFunctionN`, the type of a given written
    // `result prohibits prohibited`.
    def isContextFunction(tpe: Type): Boolean =
      tpe.widen.dealias.symbol.lay(false)(_.fullName.s.matches("scala\\.ContextFunction[0-9]+"))

    // The account which another diagnostic given gave of a search's failure, if one did. This
    // catch-all is tried in the searches for a candidate's own requirements too, and its
    // account of one of those is not another's: it is known by its headline.
    def specific(failure: Term.Failure): Optional[Text] =
      harmlessly(failure.diagnosis).let: account =>
        if account.s.contains("contextual value") then Unset else account

    def search(repr: Type, exclusions: List[Symbol], depth: Int): Result =
      Term.search(repr, (self ::: exclusions)*) match
        case failure: Term.Failure =>
          // A library may have a diagnostic given of its own for what was sought, which aborts
          // with an account in the words of its subject: that a case class has no such field,
          // say. The compiler keeps that account, as it keeps this one, and reports whichever
          // was given first; this catch-all is tried first, so it stands aside, and says the
          // same. It does so at every depth: the catch-all is not expanded beneath its own
          // search, so an account given for a requirement is met here first. One met below the
          // first level is kept until the tree is to be reported (`emit`), since the descent
          // is made where an abort would be caught as a tree of a shape which is not known.
          specific(failure).let: account =>
            if depth == 1 then abort(account)
            else if another.absent then another = account

          failure match
            // An inline candidate fails as its expansion; what it was is the call expanded.
            case inlined: Term.Inlined => inlined.call match
              case call@Term.TypeApply(_, arguments*) =>
                if call.symbol.lay(false)(_.name == t"explainMissingContext")
                then missing(repr, Nil)
                else
                  val excluded = call.symbol.lay(exclusions)(_ :: exclusions)

                  Candidate
                    ( "???",
                      call.symbol,
                      List(seek(arguments.head, excluded, depth + 1)) )

              case _ =>
                missing(repr, Nil)

            // Frontier degrades to a plain `missing` rather than crashing expansion on any
            // tree shape it doesn't recognise.
            case Term.Apply(function, _*) =>
              harmlessly:
                // A given of context-function type fails as `name.apply(…)`:
                // the candidate is the given, and its parameter types come
                // from the application (where the function's type arguments
                // are instantiated), not from `ContextFunctionN.apply`.
                val candidate: (Optional[Symbol], Optional[Type]) = function match
                  case Term.Select(qualifier, name)
                    if name == t"apply" && isContextFunction(qualifier.tpe) =>

                    (underlyingSymbol(qualifier), function.tpe.widen)

                  case _ =>
                    (function.symbol, function.symbol.let(_.info))

                def resolve(symbol: Symbol, methodType: Type): Missing = methodType match
                  case Type.Polymorphic(_) =>
                    resolve(symbol, function.tpe.simplified)

                  case Type.Method(types, more) =>
                    // A given may take its context in several clauses, as one whose
                    // later parameters are captured by its result does: what each
                    // requires is a requirement of the candidate, not the first's alone.
                    def later(tpe: Type): List[Type] = tpe match
                      case clause: Type.Method =>
                        collectUsingClause(clause) ::: later(clause.result)

                      case _ =>
                        Nil

                    val required: List[Type] =
                      proscenium.List.iterator(types).toList ::: later(more)

                    val requirements = required.map(seek(_, Nil, depth + 1))
                    val candidate = Candidate(renderSymbol(symbol), symbol, requirements)

                    val candidates = seek(repr, symbol :: exclusions, depth) match
                      case Missing(_, _, candidates) => candidate :: candidates
                      case _                         => Nil

                    missing(repr, dedupeCandidates(candidates))

                  case _ =>
                    missing(repr, Nil)

                candidate(0).lay(missing(repr, Nil)): symbol =>
                  candidate(1).lay(missing(repr, Nil))(resolve(symbol, _))

              . or(missing(repr, Nil))

            // A search which found no candidate leaves nothing to say what was tried.
            case _ =>
              missing(repr, Nil)

        case found =>
          if depth == 1 then
            remember(repr)
            rememberAll(found)

          Found(t"${stenography.internal.name(repr)}", found)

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
      case Prohibited(name, found) =>
        found.lay(Diagnostic.Prohibits(name, t"absent", proscenium.Nil)): found =>
          val label: Optional[Text] =
            harmlessly:
              underlyingSymbol(found.term).let: symbol =>
                if symbol.singleton.absent then Unset else renderSymbol(symbol)

          val violation = Diagnostic.Found(name, label, proscenium.Nil)
          Diagnostic.Prohibits(name, Unset, proscenium.List(violation))

    // Build the diagnostic tree rooted at the type Frontier was asked to
    // resolve, with its tried candidates and proposed alternatives beneath it.
    // In a using-clause chain the report is rooted at the type which was asked
    // for (the compiler expands the catch-all once, for the search which
    // failed), and follows the chain down to each missing value.
    def buildDiagnostic(missing: Missing): Diagnostic =
      val children = missing.available.map(toDiagnostic) ++ missing.candidates.map(toDiagnostic)
      Diagnostic.Resolving(missing.name, Unset, children.to(proscenium.List))

    // The catch-all is marked `@internal.explanation`: the compiler expands it
    // only for a search which has failed, and the tree it aborts with becomes
    // the message. It is marked `@internal.diagnostic` too: compiled without
    // `-Zexplanation-givens` it is a candidate in every search, and aborting
    // here makes it fail the search normally (`summonFrom` and default `using`
    // arguments behave; `NotGiven` needs the special case below), while the
    // rendered tree becomes the message if the whole search fails.
    def emit(missing: Missing): Term of target =
      another.let(abort(_))
      abort(message(buildDiagnostic(missing), headline(missing)))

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

      // What was sought may say why it is not there, in its own words; failing that, what
      // was left unmet may. Either is said in place of the names alone.
      def said(tpe: Type): List[Text] = account(tpe).lay[List[Text]](Nil)(List(_))

      val accounts: List[Text] = said(Type[target]) match
        case Nil  => wanting.flatMap { name => sought.get(name).toList.flatMap(said) }.distinct
        case own  => own

      if accounts.nonEmpty then accounts.map(_.s).mkString("\n").tt
      else if wanting.isEmpty || wanting == List(missing.name) then t"contextual value not found"
      else t"contextual value not found: ${wanting.map(_.s).mkString(", ").tt}"

    // Under `-Zsemantic-diagnostics` the compiler's messages carry markup which says what
    // each part of them is, and whoever compiles is going to parse it; so the tree is written
    // in that markup too, and arrives as a tree. Otherwise it is drawn for a terminal.
    def message(tree: Diagnostic, headline: Text): Text =
      given context: core.Contexts.Context = compiler

      if config.Proscala.enabled(config.Proscala.SemanticDiagnostics)
      then Diagnostic.markup(tree, headline)
      else Diagnostic.render(tree, headline)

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
    Type[target] match
      case Prohibition(_) =>
        '{scala.util.NotGiven.value}.term.narrow[target]

      case tpe if remembered(tpe) =>
        abort(t"contextual value resolves without the catch-all")

      case _ =>
        seek(Type[target], Nil, 1).absolve match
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
            abort(message(tree, headline))

          case m: Missing =>
            emit(m)

          case c: Candidate =>
            emit(Missing(stenography.internal.name[target], Nil, List(c)))

          case a: Available =>
            emit(Missing(stenography.internal.name[target], List(a), Nil))
