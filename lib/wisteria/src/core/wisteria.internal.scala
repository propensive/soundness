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
package wisteria

import scala.collection.immutable as sci
import scala.quoted.{Type, *}
import scala.reflect.ClassTag

import anticipation.*
import denominative.*
import gigantism.*
import rudiments.*
import vacuous.*
import denominative.dysasymptotics.linearSize

object internal:
  inline def default[product, field](index: Int): Optional[field] =
    ${getDefault[product, field]('index)}

  // Inline accessors over the symbol-inspection macros, for use outside this object.
  inline def sumName[derivation]: Text = ${typeName[derivation]}
  inline def variantLabelList[derivation]: List[Text] = ${variantLabels[derivation]}
  inline def fieldLabelList[derivation]: List[Text] = ${fieldLabels[derivation]}

  // Resolves a field/variant instance via the real implicit search while *ignoring the typeclass's
  // wrapper givens* (the derivation's own `derived`, which route data types into a fresh graph).
  // This makes a field summon land on a *sibling* synthetic given (a recursive or shared type in
  // the same derivation block), a codec (`List[T]`, …), or a leaf — never re-entering the
  // derivation. Deferred to the splice site (a sibling val's nested `Quotes`) so the siblings
  // emitted alongside it are in scope.
  inline def field[typeclass[_], elem]: typeclass[elem] = ${fieldInstance[typeclass, elem]}

  // Where, in a derivation, an instance is being resolved: the `label` of a field (or a variant)
  // of `owner`. It is constructed only as the pure right-hand side of an erased given, so never
  // at runtime. That given surrounds each resolution, so that an instance which turns out to be
  // underivable — a fallback given's `summonFrom` reaching its catch-all, long after the search
  // which chose that given succeeded — can say which field wanted it. The innermost one in scope
  // is the field being resolved.
  final class Site[owner, label, kind]()

  // A field's (or a variant's) instance, resolved as `field` resolves it, inside its `Site`.
  inline def sited[typeclass[_], elem, owner, label, kind]: typeclass[elem] =
    erased given site: Site[owner, label, kind] = Site[owner, label, kind]()
    field[typeclass, elem]

  // The catch-all of a fallback given's `summonFrom`: stops compilation, naming the type which
  // has no `instance` and cannot be given one by derivation, and the field which needs it. `hint`
  // is whatever else the fallback would have accepted.
  inline def underivable[instance](inline hint: String): Nothing =
    ${underivableMacro[instance]('hint)}

  def underivableMacro[instance: Type](hint: Expr[String]): Macro[Nothing] =
    import quotes.reflect.*

    def code(tpe: TypeRepr): String = "`"+tpe.show(using Printer.TypeReprShortCode)+"`"

    // `Decodable { type Self = value; type Form = Json }` is written `Decodable in Json`, and a
    // typeclass nested in an object, such as `Json.Decodable`, keeps the object's name. The
    // subject is the instance's `Self`, or its only type argument.
    def describe(tpe: TypeRepr, self: Option[TypeRepr], form: Option[TypeRepr])
    :   (String, Option[TypeRepr]) =

      tpe.dealias match
        case Refinement(parent, "Self", TypeBounds(low, _)) => describe(parent, Some(low), form)
        case Refinement(parent, "Form", TypeBounds(low, _)) => describe(parent, self, Some(low))
        case Refinement(parent, _, _)                       => describe(parent, self, form)

        case other =>
          val symbol = other.typeSymbol
          val owner = symbol.maybeOwner

          val name =
            if owner.isNoSymbol || owner.flags.is(Flags.Package) || !owner.flags.is(Flags.Module)
            then symbol.name
            else owner.name.stripSuffix("$")+"."+symbol.name

          val suffix = form match
            case Some(form) => " in "+form.show(using Printer.TypeReprShortCode)
            case None       => ""

          ("`"+name+suffix+"`", self.orElse(other.typeArgs.headOption))

    val (instance, self) = describe(TypeRepr.of[instance], None, None)
    val subject = self.fold("this type")(code)

    val more = hint.value match
      case Some(text) if text.nonEmpty => "; "+text
      case _                           => ""

    val reason = s"$subject is not a case class, an enum or a sealed trait$more"

    Implicits.search(TypeRepr.of[Site[?, ?, ?]]) match
      case success: ImplicitSearchSuccess => success.tree.tpe.widen.dealias.typeArgs match
        case sci.List(owner, ConstantType(StringConstant(label)), ConstantType(kind)) =>
          val noun = kind.value.toString
          val site = s"the $noun `$label` of ${code(owner)}"

          report.errorAndAbort
            ( s"$site needs a $instance instance for $subject, but none could be found " +
              s"or derived: $reason" )

        case _ =>
          ()

      case _ =>
        ()

    report.errorAndAbort
      ( s"no $instance instance for $subject could be found or derived: $reason" )

  // ---- vicarious.Specific integration ----

  // Inline accessor (for tests / tooling): the dotted paths overridden by an in-scope
  // `derivation is Specific over typeclass`, or `Nil` if there is none.
  inline def overridePaths[typeclass[_], derivation]: List[Text] =
    ${overridePathsMacro[typeclass, derivation]}

  def overridePathsMacro[typeclass[_]: Type, derivation: Type]: Macro[List[Text]] =
    import quotes.reflect.*

    val paths = specificOverridesRepr(TypeRepr.of[typeclass], TypeRepr.of[derivation]) match
      case Some((_, Some(keys))) => keys.to[List]
      case _                     => Nil

    // Hoisted from the `map` below: a quote inside a combinator lambda in a macro risks the
    // `wildApprox` crash.
    def liftText(path: String): Expr[Text] = '{${Expr(path)}.tt}

    Lifts.list(paths.map(liftText))

  // The override set for `root` and the typeclass `typeclassConstructor`: a reference to the
  // in-scope `root is Specific over typeclass` given and the dotted paths it overrides — or `None`
  // if no such `Specific` is in scope. A `Specific` whose `Transport` is for a different typeclass
  // (`Transport { type Self = X }` is not `typeclass[X]`) is ignored. Only the override paths
  // (string constants) are read from the given's tree; the override *values* are taken at runtime
  // from the given's `instances` map, never by re-splicing their trees (which would move lambdas
  // across owners and crash the inliner).
  //
  // The paths are `None` where the given's definition cannot be read: the compiler keeps the
  // tree of a local definition, and not that of a member of an object or a package, nor of one
  // compiled earlier. The override is honoured all the same: where the paths are not known as
  // the code compiles, every field asks the given's `instances` for its path as the code runs.
  private def specificOverridesRepr(using Quotes)
    ( typeclassConstructor: quotes.reflect.TypeRepr, root: quotes.reflect.TypeRepr )
  :   Option[(quotes.reflect.Term, Option[Set[String]])] =

    import quotes.reflect.*

    val specificType = Refinement(TypeRepr.of[vicarious.Specific], "Self", TypeBounds(root, root))

    Implicits.search(specificType) match
      case success: ImplicitSearchSuccess =>
        if transportMatches(typeclassConstructor, success.tree.tpe)
        then Some((success.tree, readKeys(success.tree)))
        else None

      case _ =>
        None

  // The value of refinement type member `name` in `repr` (walking refinement layers), if present.
  private def refinementMember(using Quotes)(repr: quotes.reflect.TypeRepr, name: String)
  :   Option[quotes.reflect.TypeRepr] =

    import quotes.reflect.*

    repr match
      case Refinement(_, `name`, TypeBounds(low, _)) =>
        Some(low)

      case Refinement(parent, _, _) =>
        refinementMember(parent, name)

      case AndType(left, right) =>
        refinementMember(left, name).orElse(refinementMember(right, name))

      // Capture checking wraps inferred types in `@scala.caps.internal.inferred` (and `@retains`
      // for captures); these are transparent to structural type inspection, so see through them —
      // otherwise the phantom `VRoot`/`VPath` carrier is invisible and per-path overrides silently
      // fall back to the default derivation.
      case AnnotatedType(underlying, _) =>
        refinementMember(underlying, name)

      case _ =>
        None

  // Whether the `Specific`'s `Transport`, applied at a sample type, yields `typeclass[sample]` — so
  // the override targets this typeclass and not some other.
  private def transportMatches(using Quotes)
    ( typeclassConstructor: quotes.reflect.TypeRepr, specific: quotes.reflect.TypeRepr )
  :   Boolean =

    import quotes.reflect.*
    val sample = TypeRepr.of[Any]

    refinementMember(specific.widen.dealias, "Transport") match
      case Some(transport) =>
        Refinement(transport, "Self", TypeBounds(sample, sample)) =:=
          typeclassConstructor.appliedTo(sample)

      case None =>
        false

  // ---- Path-specialised field resolution (the "spine") ----

  // A path-carrier type `field { type VRoot = root; type VPath = path }` — a phantom refinement
  // threading the override root and dotted path down the derivation so type-keyed field resolution
  // can distinguish, say, the `hero` person from the `villain` person.
  private def carrierType(using Quotes)
    ( field: quotes.reflect.TypeRepr, root: quotes.reflect.TypeRepr, path: String )
  :   quotes.reflect.TypeRepr =

    import quotes.reflect.*
    val pathType = ConstantType(StringConstant(path))

    val withRoot = Refinement(field, "VRoot", TypeBounds(root, root))
    Refinement(withRoot, "VPath", TypeBounds(pathType, pathType))

  // The override context for deriving `derivation`: the root type, the dotted path so far, a
  // reference to the in-scope `Specific` given, and the overridden paths — from a `VRoot`/`VPath`
  // carrier if present (a deeper spine type), else from an in-scope `Specific` for `derivation`
  // itself (root, path ""). `None` when no override applies.
  private def overrideContext(using Quotes)
    ( typeclassConstructor: quotes.reflect.TypeRepr, derivation: quotes.reflect.TypeRepr )
  :   Option[(quotes.reflect.TypeRepr, String, quotes.reflect.Term, Option[Set[String]])] =

    import quotes.reflect.*

    (refinementMember(derivation, "VRoot"), refinementMember(derivation, "VPath")) match
      case (Some(root), Some(ConstantType(StringConstant(path)))) =>
        specificOverridesRepr(typeclassConstructor, root).map: (given_, keys) =>
          (root, path, given_, keys)

      case _ =>
        // `derivation` may be `T & Product` (added by `derivedOne`); strip to the bare type so the
        // `Specific` search keys on `T`.
        val base = productType(derivation)

        specificOverridesRepr(typeclassConstructor, base).map: (given_, keys) =>
          (base, "", given_, keys)

  // Reads the override paths (the string-literal keys) from an in-scope `Specific` given's expanded
  // `instances = Map(("path", instance), …)` body. Available for a given defined in the current
  // compilation run (the usual case: the override is defined where the derivation is requested).
  // Only the keys are read; the values stay in the runtime map.
  private def readKeys(using Quotes)(tree: quotes.reflect.Term): Option[Set[String]] =
    import quotes.reflect.*

    def givenSymbol(term: Term): Symbol = term match
      case Inlined(_, _, body) => givenSymbol(body)
      case Typed(expr, _)      => givenSymbol(expr)
      case Block(_, expr)      => givenSymbol(expr)
      case other               => other.symbol

    // A symbol whose tree was not kept has a definition with no right-hand side, and one from
    // another compilation may have none to give at all.
    val rhs: Option[Term] =
      try
        givenSymbol(tree).tree match
          case valDef: ValDef => valDef.rhs
          case defDef: DefDef => defDef.rhs
          case _              => None
      catch case _: Exception => None

    val keys = scala.collection.mutable.LinkedHashSet[String]()

    // Inline expansion wraps each tuple element in `Inlined`/`Typed`; strip those to reach the
    // string-literal path key.
    def unwrap(tree: Tree): Tree = tree match
      case Inlined(_, _, body) => unwrap(body)
      case Typed(expr, _)      => unwrap(expr)
      case Block(Nil, expr)    => unwrap(expr)
      case other               => other

    val accumulator = new TreeAccumulator[Unit]:
      def foldTree(state: Unit, tree: Tree)(owner: Symbol): Unit =
        tree match
          case Apply(_, sci.List(key, _)) => unwrap(key) match
            case Literal(StringConstant(path)) => keys += path
            case _                             => ()

          case _ =>
            ()

        foldOverTree(state, tree)(owner)

    rhs.map: body =>
      accumulator.foldTree((), body)(Symbol.spliceOwner)
      keys.pipe(_.to(Set))

  // Whether a field at `path`, of type `field`, is derived along the spine — at a carrier type,
  // which takes the path on to its own fields — because an override may lie beneath it. Where
  // the paths are known, that is where one does. Where they are not, it is every field which
  // would be derived anyway: one whose type has an instance of its own keeps that instance, and
  // `beneath` checks, as the code runs, that no override was meant for a field within it.
  private def spinal(using Quotes)
    ( keys:                 Option[Set[String]],
      typeclassConstructor: quotes.reflect.TypeRepr,
      field:                quotes.reflect.TypeRepr,
      path:                 String )
  :   Boolean =

    keys match
      case Some(keys) =>
        keys.exists(_.startsWith(path+"."))

      case None =>
        val product = productType(field)

        isProductType(product) && !product.typeSymbol.caseFields.isEmpty &&
          !resolvableNonStructural(typeclassConstructor, product)

  // The instance for the field at `path`, where the paths a `Specific` overrides were not known
  // as the code compiled: its own instance for that path, if it has one, and otherwise the one
  // the derivation would use.
  def overridden[instance](specific: vicarious.Specific, path: String, default: => instance)
  :   instance =

    if specific.instances.defines(path) then specific.instances(path).asInstanceOf[instance]
    else default

  // As `overridden`, for a field which is not derived along the spine though its type has fields
  // of its own: an override for one of those could not be applied, and is refused, not ignored.
  def beneath[instance](specific: vicarious.Specific, path: String, default: => instance)
  :   instance =

    val prefix = path+"."

    if specific.paths.exists(_.startsWith(prefix)) then
      throw IllegalStateException
        ( "wisteria: the override beneath "+path+" cannot be applied, because the type of "+path+
          " has an instance of its own; define the `Specific` given in the method or block "+
          "which uses it, or override "+path+" itself" )

    overridden(specific, path, default)

  // A marker that `resolvableNonStructural` injects (as a synthetic `given`) into a probe's
  // implicit scope, so the derivation macro can detect that implicit search has re-entered it for
  // this exact instance type. Never instantiated at runtime.
  trait Reentrant[carrier]

  // What `deriveGraph` returns when reached only as a re-entry probe (a `Reentrant` for its own
  // instance is in scope). `resolvableNonStructural` detects this tree; it is never evaluated and
  // never reaches generated code (probe results are discarded).
  def reentrySentinel[instance]: instance = null.asInstanceOf[instance]

  // Whether `derivation` is a sum — for `derivedOne` to pick `disjunction` vs `conjunction`.
  inline def isSum[derivation]: Boolean = ${isSumMacro[derivation]}

  def isSumMacro[derivation: Type]: Macro[Boolean] =
    import quotes.reflect.*
    Expr(isSumType(TypeRepr.of[derivation]))

  def fieldLabels[derivation: Type]: Macro[List[Text]] =
    import quotes.reflect.*

    val labels =
      productType(TypeRepr.of[derivation]).typeSymbol.caseFields.map: field =>
        '{${Expr(field.name)}.tt}

    '{List.from(${Expr.ofList(labels)})}

  // Whether `tpe` is a sum: a sealed trait / enum with `children`. A `Variant & Parent`
  // intersection (a sum's variant) is the variant — a product. A singleton (case object /
  // parameterless enum case) has a *term* symbol whose *type* symbol widens to the sum, so the term
  // test comes first.
  def isSumType(using Quotes)(tpe: quotes.reflect.TypeRepr): Boolean =
    import quotes.reflect.*

    tpe.dealias match
      // A variant which is itself a sealed trait, as `Edit` is a variant of `Change`, is a sum.
      case AndType(left, _)       => isSumType(left)
      case Refinement(base, _, _) => isSumType(base)

      case other =>
        other.termSymbol.isNoSymbol && other.typeSymbol.children.nonEmpty

  // Whether `tpe` is a (non-sum) product wisteria can build structurally.
  def isProductType(using Quotes)(tpe: quotes.reflect.TypeRepr): Boolean =
    import quotes.reflect.*

    !isSumType(tpe) &&
      (tpe <:< TypeRepr.of[Product] || tpe <:< TypeRepr.of[scala.Singleton] ||
        tpe.typeSymbol.caseFields.nonEmpty)

  // The type of a variant: a `TypeRef` for a case-class variant, a `TermRef` for a singleton.
  private def variantType(using Quotes)(child: quotes.reflect.Symbol): quotes.reflect.TypeRepr =
    if child.isType then child.typeRef else child.termRef

  // Whether every variant of the sum is a singleton (case object / parameterless enum case) — i.e.
  // it is a "choice". Computed here, at macro time, by symbol inspection rather than via an inline
  // `<:< Singleton` fold over `MirroredElemTypes`: that fold mis-reduces deep inside
  // `deriveGraph`'s nested inlining (a non-singleton variant is wrongly accepted), so a typeclass
  // that rejects non-choice sums would not surface its `compiletime.error`.
  def isChoice[derivation: Type]: Macro[Boolean] =
    import quotes.reflect.*
    val children = TypeRepr.of[derivation].typeSymbol.children
    val singleton = children.all(variantType(_) <:< TypeRepr.of[scala.Singleton])
    Expr(children.nonEmpty && singleton)

  // The variant type intersected with the sum parent (`variant & derivation`): keeps a
  // parameterless enum case distinct (its bare type widens to the sum) while conforming to
  // `variant <: derivation`.
  private def variantWith(using Quotes)
    ( child: quotes.reflect.Symbol, parent: quotes.reflect.TypeRepr )
  :   quotes.reflect.TypeRepr =

    import quotes.reflect.*
    AndType(instantiated(child, parent), parent)

  // A generic case-class variant applied to the type arguments its parent implies: `Del[Char]`
  // for `case class Del[+element](…) extends Edit[element]` under `Edit[Char]`, where the bare
  // `Del` would leave its parameter unknown (#2446). A parameter the parent does not fix keeps
  // the bare constructor.
  private def instantiated(using Quotes)
    ( child: quotes.reflect.Symbol, parent: quotes.reflect.TypeRepr )
  :   quotes.reflect.TypeRepr =

    if !child.isType || child.typeMembers.forall(!_.isTypeParam) then variantType(child)
    else typeArguments(child, parent).fold(variantType(child))(child.typeRef.appliedTo(_))

  // The type arguments of the generic class `symbol` which `tpe` fixes, read from every part of
  // `tpe` which is an applied type: `Del[?] & Edit[Char]`, from a sum's variant, fixes `Del`'s
  // parameter through `Edit[Char]`, as `Del[element]` extends `Edit[element]`. `None` if some
  // parameter is not fixed.
  private def typeArguments(using Quotes)
    ( symbol: quotes.reflect.Symbol, tpe: quotes.reflect.TypeRepr )
  :   Option[sci.List[quotes.reflect.TypeRepr]] =

    import quotes.reflect.*

    def parts(repr: TypeRepr): sci.List[TypeRepr] = repr.dealias match
      case AndType(left, right)         => parts(left) ++ parts(right)
      case AnnotatedType(underlying, _) => parts(underlying)
      case Refinement(base, _, _)       => parts(base)
      case other                        => sci.List(other)

    val parameters = symbol.typeMembers.filter(_.isTypeParam)
    val generic = symbol.typeRef.appliedTo(parameters.map(_.typeRef))

    val fixed: sci.List[(Symbol, TypeRepr)] =
      parts(tpe).filter(_.typeArgs.nonEmpty).flatMap: part =>
        val base = generic.baseType(part.typeSymbol).typeArgs

        // A wildcard, `?` in `Del[?]`, fixes nothing; it is matched by pattern, as `TypeBounds`
        // is abstract and an `isInstanceOf` test would be unchecked.
        base.zip(part.typeArgs).flatMap: (argument, actual) =>
          actual match
            case TypeBounds(_, _) => sci.Nil

            case _ =>
              if parameters.contains(argument.typeSymbol)
              then sci.List(argument.typeSymbol -> actual)
              else sci.Nil

    val arguments = parameters.map: parameter => fixed.find(_(0) == parameter).map(_(1))

    if arguments.forall(_.isDefined) then Some(arguments.map(_.get)) else None

  // A "wrapper" given supplies `typeclass[T]` at a bare type parameter `T` — the derivation's own
  // `derived`, or a `summonFrom` catch-all routing data types in — unlike a structural codec like
  // `List[T] is Encodable` whose argument is an applied type. These are ignored during
  // field/variant resolution and reachability probing so neither re-enters the in-progress
  // derivation.
  private def isWrapper(using Quotes)
    ( typeclassConstructor: quotes.reflect.TypeRepr, method: quotes.reflect.Symbol )
  :   Boolean =

    import quotes.reflect.*

    method.info match
      case poly: PolyType if poly.paramNames.size == 1 =>
        def strip(tpe: TypeRepr): TypeRepr = tpe match
          case method: MethodType => strip(method.resType)
          case other              => other

        strip(poly.resType) =:= typeclassConstructor.appliedTo(poly.param(0))

      case _ => false

  // Cache for `wrappersOf`. Enumerating and `isWrapper`-filtering the companion's members is
  // repeated identically for every field resolution (`fieldInstance` runs once per field, in its
  // own expansion) and every `deriveGraph` of the same typeclass, so the result is cached across
  // expansions. Symbols are only valid within a compiler run, so entries are keyed *weakly* by the
  // dotc `Run` (a resident compiler drops each run's entries with the run itself, and stale
  // symbols can never leak into a later run), then by the typeclass constructor's type (dotc types
  // hash and compare structurally). Keys and values are stored as `AnyRef` because the reflection
  // types are path-dependent on each expansion's `Quotes`; all quotes within one run share the
  // same underlying dotc structures, so the casts are sound.
  private val wrapperCache =
    new java.util.WeakHashMap[AnyRef, scala.collection.mutable.HashMap[AnyRef, AnyRef]]()

  // The typeclass's wrapper givens (its `derived` etc.), to be ignored during resolution/probing.
  private def wrappersOf[typeclass[_]: Type](using Quotes): List[quotes.reflect.Symbol] =
    import quotes.reflect.*
    val typeclassConstructor = TypeRepr.of[typeclass]

    def compute(): List[Symbol] =
      val owner = typeclassConstructor.appliedTo(TypeRepr.of[Any]).typeSymbol.maybeOwner

      if owner.isNoSymbol then Nil
      else

        (owner.methodMembers ++ owner.fieldMembers)
          . filter(isWrapper(typeclassConstructor, _)).distinct

        . to(List)

    val run = quotes.asInstanceOf[runtime.impl.QuotesImpl].ctx.run

    if run == null then compute()
    else
      val perRun = wrapperCache.synchronized:
        var cached = wrapperCache.get(run)

        if cached == null then
          cached = scala.collection.mutable.HashMap()
          wrapperCache.put(run, cached)

        cached

      perRun.synchronized:
        perRun
        . getOrElseUpdate(typeclassConstructor.asInstanceOf[AnyRef], compute().asInstanceOf[AnyRef])
        . asInstanceOf[List[Symbol]]

  // Resolves a field/variant instance via the real implicit search, ignoring the typeclass's
  // wrapper givens so it lands on a sibling synthetic given (a recursive/shared type), a codec, or
  // a leaf — never re-entering the in-progress derivation. Deferred to the use site (a sibling
  // val's nested `Quotes`) so the siblings generated alongside it are in scope.
  def fieldInstance[typeclass[_]: Type, elem: Type]: Macro[typeclass[elem]] =
    import quotes.reflect.*

    val wrappers = wrappersOf[typeclass]
    val instance = TypeRepr.of[typeclass[elem]]

    // Prefer a resolution that avoids the wrappers — a sibling, a codec, or a concrete leaf. Only
    // if none exists is `elem` something a wrapper handles specially, so fall back to the ordinary
    // search.
    val result = Implicits.searchIgnoring(instance)(wrappers*) match
      case success: ImplicitSearchSuccess => success
      case _                              => Implicits.search(instance)

    // The found instance crosses the derivation boundary through a single erasing
    // cast: resolution readily finds honest capability-typed codecs (every given
    // that includes a tactic is a capability), but their `^{tactic, …}` types do
    // not conform to the bare expected form. The derived instance consuming the
    // field codec is itself honestly typed at its own given, so the engine narrows
    // here, once, rather than requiring a seal at every derivation site.
    result.absolve match
      case success: ImplicitSearchSuccess =>
        success.tree.asExpr.absolve match
          case '{$found: any} => '{$found.asInstanceOf[typeclass[elem]]}

      case failure: ImplicitSearchFailure => report.errorAndAbort(failure.explanation)

  // `self.derivedOne[elem]`, built in the given nested `Quotes` (a sibling val's scope).
  private def derivedOneInstance(using nested: Quotes)(self: Expr[Any], elem: Type[?]): Expr[Any] =
    import nested.reflect.*
    val selfTerm = self.asTerm
    val method = selfTerm.tpe.typeSymbol.methodMember("derivedOne").head

    Select(selfTerm, method).appliedToType(TypeRepr.of(using elem)).asExpr

  // The symbol the resolved given ultimately refers to — the head of the application/inlining the
  // implicit search produced. Unwraps the layers an implicit resolution may add.
  private def rootSymbol(using Quotes)(tree: quotes.reflect.Term): quotes.reflect.Symbol =
    import quotes.reflect.*

    def loop(term: Term): Symbol = term match
      case Inlined(_, _, body) => loop(body)
      case TypeApply(fun, _)   => loop(fun)
      case Apply(fun, _)       => loop(fun)
      case Typed(expr, _)      => loop(expr)
      case Block(_, expr)      => loop(expr)
      case other               => other.symbol

    loop(tree)

  // Whether `tree` (the result of an implicit search) is the re-entry sentinel — i.e. the search
  // fell through to the derivation macro, which bailed.
  private def isSentinel(using Quotes)(tree: quotes.reflect.Term): Boolean =
    import quotes.reflect.*
    rootSymbol(tree) == Symbol.requiredMethod("wisteria.internal.reentrySentinel")

  // Does `typeclass[tpe]` resolve to a *non-derivation* instance — a handwritten codec, a leaf, or
  // a bridge resolution such as `Encodable in Text` → JSON? We run the compiler's own implicit
  // search in a context augmented with a synthetic `given Reentrant[typeclass[tpe]]`. If nothing
  // better matches, search falls through to the derivation macro (`deriveGraph`), which finds that
  // marker and returns `reentrySentinel` rather than recursing — so a sentinel result means
  // "structural, derive it" and any other success means "already resolvable elsewhere, don't make
  // it a sibling". This is the one place wisteria reaches into `dotty.tools.dotc`: there is no
  // public API to search with an extra given injected (a context-function search target is *not*
  // synthesised by `Implicits.search`).
  private def resolvableNonStructural(using Quotes)
    ( typeclassConstructor: quotes.reflect.TypeRepr, tpe: quotes.reflect.TypeRepr )
  :   Boolean =

    inferWith(typeclassConstructor.appliedTo(tpe), Nil).let(!isSentinel(_)).or(false)

  // Runs the compiler's implicit search for `instance` in a context augmented with synthetic
  // `given`s: always a `Reentrant[instance]` (so the derivation macro, reached only as a last
  // resort, self-bails to `reentrySentinel` rather than recursing), plus one `given` for each type
  // in `extraGivens`. Returns the resolved tree on success (including a sentinel tree), `Unset`
  // otherwise (no match, or an ambiguity, which `inferImplicit` reports as a non-success result).
  // This is the one place wisteria reaches into `dotty.tools.dotc`: there is no public API to
  // search with extra givens injected.
  private def inferWith(using Quotes)
    ( instance: quotes.reflect.TypeRepr, extraGivens: List[quotes.reflect.TypeRepr] )
  :   Optional[quotes.reflect.Term] =

    import quotes.reflect.*
    import dotty.tools.dotc as dotc

    given context: dotc.core.Contexts.Context =
      quotes.asInstanceOf[runtime.impl.QuotesImpl].ctx

    def syntheticGiven(name: String, info: TypeRepr): dotc.core.Symbols.Symbol =
      dotc.core.Symbols.newSymbol
        ( context.owner,
          dotc.core.Names.termName(name),
          dotc.core.Flags.Given,
          info.asInstanceOf[dotc.core.Types.Type],
          dotc.core.Symbols.NoSymbol,
          dotc.util.Spans.NoCoord )

    val reentrant = TypeRepr.of[Reentrant].appliedTo(instance)

    val elementGivens =
      extraGivens.indexed.map: (tpe, ordinal) => syntheticGiven("$wisteriaGiven$"+ordinal.n0, tpe)

    val markers =
      syntheticGiven("$wisteriaReentrant", reentrant) ::
        (elementGivens: List[dotc.core.Symbols.Symbol])

    val augmented = context.fresh.setScope(dotc.core.Scopes.newScopeWith(markers*))

    val result =
      new dotc.typer.Typer(0).inferImplicit
        ( instance.asInstanceOf[dotc.core.Types.Type],
          dotc.ast.tpd.EmptyTree,
          context.owner.span )
        ( using augmented )

    result match
      case success: dotc.typer.Implicits.SearchSuccess => success.tree.asInstanceOf[Term]
      case _                                           => Unset

  // Derives `typeclass[derivation]` by emitting a block of mutually-recursive synthetic
  // `given lazy val`s — one per distinct product/sum type reachable from `derivation` that a
  // structural derivation would otherwise build. Each instance is built once via `self.derivedOne`,
  // its fields/variants resolving through `field` (a real `searchIgnoring`) onto a sibling given, a
  // codec, or a leaf. Sharing deduplicates repeated subtrees (so a large graph stays within JVM
  // class limits) and ties recursive types safely (a lazy val may reference itself by name). The
  // lazy vals sit in this block at the use site, so a `summonInline[Mirror]` in a body captures the
  // surrounding frame — letting method-local and object-nested types construct via `fromProduct`.
  def deriveGraph[typeclass[_]: Type, derivation: Type](self: Expr[Any])
  :   Macro[typeclass[derivation]] =

    import quotes.reflect.*

    if self.asTerm.tpe.typeSymbol.methodMember("derivedOne").isEmpty then
      report.errorAndAbort("the derivation defines no `derivedOne`")

    val typeclassConstructor = TypeRepr.of[typeclass]
    val wrappers = wrappersOf[typeclass]
    val instanceTpe = typeclassConstructor.appliedTo(TypeRepr.of[derivation])

    def instanceOf(tpe: TypeRepr): TypeRepr = typeclassConstructor.appliedTo(tpe)

    def codecFunction(tpe: TypeRepr, args: List[TypeRepr]): TypeRepr =
      defn.FunctionClass(args.size, isContextual = true).typeRef
        . appliedTo(args.stdlib.map(instanceOf) :+ instanceOf(tpe))

    def isCodec(tpe: TypeRepr, args: List[TypeRepr]): Boolean =
      !args.nil &&
        (Implicits.searchIgnoring(codecFunction(tpe, args))(wrappers*) match
              case _: ImplicitSearchSuccess => true
              case _                        => false)

    // A fallback for codecs whose given carries capability parameters beyond the element instances
    // (a decoder's `Factory`/`Tactic`/`Foci`, …), which `isCodec`'s single-shape `codecFunction`
    // search cannot express. We resolve the *applied* instance (`typeclass[F[args]]`) with a
    // synthetic `given typeclass[arg]` injected per type-arg — so the codec's (by-name) element
    // parameter is satisfiable without deriving the element (re-entering this very type would
    // diverge) — while its other capabilities resolve from the ambient scope. A `Reentrant` marker
    // makes the catch-all derivation self-bail to the sentinel; a genuine codec resolves to a more
    // specific given. It is a codec iff the search lands on a non-sentinel given that is not one of
    // the derivation's own wrappers. Used only in `visit` (never the root `.apply` branch, which
    // needs the contextual-function shape).
    def codecProbe(tpe: TypeRepr, args: List[TypeRepr]): Boolean =
      !args.nil && inferWith(instanceOf(tpe), args.map(instanceOf)).let: tree =>

        !isSentinel(tree) && !wrappers.has(rootSymbol(tree))

      . or(false)

    def fullGraph: Expr[typeclass[derivation]] =
      // Keyed on `tpe.show`, not on the `TypeRepr` itself. Dotc types are NOT reliably
      // hash-consed, so two handles for the same type can miss each other in a hash lookup — and
      // here that is not benign: `visit` would emit a sibling lazy val for each, and two givens
      // of the same type in the block's scope are an ambiguous implicit, not a harmless
      // duplicate. (`locomotion`'s optic tests hit exactly this: `wisteria$1` and `wisteria$10`
      // both matching `Encodable in Protobuf`.) The pretty-print is the price of a canonical key;
      // the `=:=` fallback below covers lookups, but dedup has to be right at insertion.
      val reachable = scala.collection.mutable.LinkedHashMap[String, TypeRepr]()
      val seen = scala.collection.mutable.HashSet[String]()

      // A codec (`List[T]`, …) is matched first and its element types followed, so a structural
      // element wrapped in a codec still becomes a shared sibling. Only then do we ask whether a
      // non-codec type already resolves elsewhere (skip it) or must be derived structurally (a
      // sibling). The root is always derived structurally — never probed (it would otherwise find
      // its own `derives` companion given and make the block self-reference, a lazy-val cycle).
      def visit(raw: TypeRepr, isRoot: Boolean): Unit =
        val tpe = raw.dealias
        val key = tpe.show

        if !seen.has(key) then
          seen += key
          val args = tpe.typeArgs.to(List)

          // A codec is recognised by the fast `isCodec` (single contextual-function shape) or, for
          // codecs with extra capability parameters (decoders' `Factory`/`Tactic`/`Foci`), the
          // `codecProbe` fallback; either way its element types are followed so a structural
          // element wrapped in a collection still becomes a shared sibling (the recursion-through-
          // a-collection case). Only a non-codec product/sum reaches `resolvableNonStructural`,
          // which bails at the type's own `deriveGraph` (its `Reentrant` marker is injected) so it
          // never recurses into fields. A codec the probe still cannot recognise (e.g. `Map[K, V]`
          // whose key uses a different typeclass) is simply not made a sibling here; it resolves at
          // the field site.
          if isCodec(tpe, args) || codecProbe(tpe, args) then args.each(visit(_, false))
          else if isSumType(tpe) then
            if isRoot || !resolvableNonStructural(typeclassConstructor, tpe) then
              reachable(key) = tpe

              tpe.typeSymbol.children.each: child => visit(variantWith(child, tpe), false)
          else if isProductType(tpe) then
            // A path-carrier (a specialised spine type) is always derived; else probe as before.
            val carrier = refinementMember(tpe, "VRoot").isDefined

            if isRoot || carrier || !resolvableNonStructural(typeclassConstructor, tpe) then
              reachable(key) = tpe
              val product = productType(tpe)

              // Detection is per-type: any in-scope `Specific` for this exact type specialises its
              // spine, whether `tpe` is the root or a component reached deeper in the graph.
              overrideContext(typeclassConstructor, tpe) match
                case Some((root, parentPath, _, keys)) =>
                  // Spine field → specialised carrier sibling; overridden leaf → no sibling (the
                  // value comes from the given's runtime map); else a shared default sibling.
                  product.typeSymbol.caseFields.each: field =>
                    val fieldType = product.memberType(field)

                    val childPath =
                      if parentPath.isEmpty then field.name else parentPath+"."+field.name

                    // With the paths not known, an overridden leaf cannot be told from any
                    // other, so each has its default sibling, which the override displaces as
                    // the code runs.
                    if keys.exists(_.has(childPath)) then
                      ()
                    else if spinal(keys, typeclassConstructor, fieldType, childPath) then
                      visit(carrierType(fieldType, root, childPath), false)
                    else
                      visit(fieldType, false)

                case None =>
                  product.typeSymbol.caseFields.each: field =>
                    visit(product.memberType(field), false)
          else
            tpe match
              // An alias like `Optional[P]` dealiases to a union (`Unset | P`) with no type
              // arguments, so the codec probes above cannot follow its elements, and a union is
              // neither a sum nor a product. Visit each branch so a structural element inside a
              // union field (`Optional`-of-product, #1600) still becomes a shared sibling: the
              // element codec then resolves to the sibling's lazy val — never a fresh capturing
              // expansion inside `optional`'s by-name slot, which capture checking rejects.
              // Singleton members (`Unset`, `None.type`) are sentinels handled by the union-level
              // codec itself: they can never need a sibling, and probing their resolvability
              // expands capability givens at macro time, which perturbs capture-checking state.
              case OrType(left, right) =>
                def branch(part: TypeRepr): Unit =
                  if !(part.dealias <:< TypeRepr.of[scala.Singleton]) then visit(part, false)

                branch(left)
                branch(right)

              case _ =>
                ()

      val rootType = TypeRepr.of[derivation].dealias
      visit(rootType, isRoot = true)

      val owner = Symbol.spliceOwner

      val bindings0 =
        reachable.toList.zipWithIndex.map: (entry, index) =>
          val (key, tpe) = entry
          val flags = Flags.Given | Flags.Lazy

          val symbol =
            Symbol.newVal(owner, "wisteria$"+index, instanceOf(tpe), flags, Symbol.noSymbol)

          (key, tpe, symbol)

      val bindings: List[(String, TypeRepr, Symbol)] = bindings0.to(List)

      val symbolByKey = bindings.map { (key, _, symbol) => key -> symbol }.to[Map]

      // Each body is built in the val's *own* nested `Quotes` (`symbol.asQuotes`), so the `field`
      // resolutions inside `derivedOne` resolve in that val's scope — where the sibling givens are.
      val definitions: List[ValDef] = bindings.map: (_, tpe, symbol) =>
        ValDef(symbol, Some(derivedOneInstance(using symbol.asQuotes)(self, tpe.asType).asTerm))

      def resolveDirect(tpe: TypeRepr): Term =
        Implicits.searchIgnoring(instanceOf(tpe))(wrappers*).absolve match
          case success: ImplicitSearchSuccess => success.tree
          case failure: ImplicitSearchFailure => report.errorAndAbort(failure.explanation)

      // The sibling for `tpe`, if one was emitted: a hash lookup on the dealiased type, falling
      // back to an `=:=` scan of the (small) binding list, so a hash-consing miss can never
      // silently change which instance a lookup resolves to.
      def siblingSymbol(tpe: TypeRepr): Option[Symbol] =
        val dealiased = tpe.dealias

        symbolByKey.stdlib.get(dealiased.show).orElse:
          bindings.reap { case (_, tpe0, symbol) if tpe0 =:= dealiased => symbol }.option

      def elementInstance(tpe: TypeRepr): Term = siblingSymbol(tpe) match
        case Some(symbol) => Ref(symbol)
        case None         => resolveDirect(tpe)

      val rootArgs = rootType.typeArgs.to(List)

      val root: Term = siblingSymbol(rootType) match
        case Some(symbol) => Ref(symbol)

        case None =>
          if !isCodec(rootType, rootArgs) then resolveDirect(rootType)
          else Implicits.searchIgnoring(codecFunction(rootType, rootArgs))(wrappers*).absolve.match
            case success: ImplicitSearchSuccess =>
              Select.unique(success.tree, "apply")
              . appliedToArgs(rootArgs.stdlib.map(elementInstance))

            case failure: ImplicitSearchFailure => report.errorAndAbort(failure.explanation)

      Block(definitions.stdlib, root.changeOwner(owner)).asExprOf[typeclass[derivation]]

    // If reached only as a re-entry probe (a `Reentrant` marker for this instance is in scope),
    // bail with the sentinel the prober detects — do not build the graph.
    Implicits.search(TypeRepr.of[Reentrant].appliedTo(instanceTpe)) match
      case _: ImplicitSearchSuccess =>
        Ref(Symbol.requiredMethod("wisteria.internal.reentrySentinel")).appliedToType(instanceTpe)
        . asExprOf[typeclass[derivation]]

      case _ =>
        fullGraph


  // Wraps a homogeneous list of field results into a frozen array, summoning the `ClassTag` at
  // the expansion site (where `result` is concrete). The array is fresh and never written after
  // construction, so the `unsafeFrozen` boundary cast is sound.
  private def immutableArray[result: Type](results: sci.List[Expr[result]])(using Quotes)
  :   Expr[Array[result]^{}] =

    import quotes.reflect.*

    val classTag = Expr.summon[ClassTag[result]].getOrElse:
      report.errorAndAbort("no ClassTag available for the result type")

    // Two casts: the in-quote `asInstanceOf` types the expanded TREE at the frozen form
    // (transparent inline callers see the tree's type), while the outer `Expr` cast erases
    // the fresh `any.rd` the checker puts on any frozen-array-typed quote. The array is
    // fresh and never written after construction, so asserting the frozen form is sound.
    '{scala.Array[result](${Varargs(results)}*)(using $classTag).asInstanceOf[Array[result]^{}]}
    . asInstanceOf[Expr[Array[result]^{}]]

  // The derivation type may be an intersection `Variant & Parent` (when deriving a sum's
  // variant); resolve to the variant side. The parent of `Variant & Parent` is the sum, which has
  // no term symbol and does have `children`; everything else is the variant. (A parameterless enum
  // case is a `TermRef` whose *type* symbol widens to the sum, so the term test comes first.)
  private def productType(using Quotes)(repr: quotes.reflect.TypeRepr): quotes.reflect.TypeRepr =
    import quotes.reflect.*

    def parent(repr: TypeRepr): Boolean =
      repr.termSymbol.isNoSymbol && repr.typeSymbol.children.nonEmpty

    repr.dealias match
      case AndType(left, right) =>
        if parent(left) then productType(right) else productType(left)

      case Refinement(base, _, _)   => productType(base)
      case AnnotatedType(under, _)  => productType(under)
      case other                    => other

  // Binds a field's type for `lambda`. A quote type pattern (`case '[field]`) rebuilds the type
  // it binds without its annotations, so a frozen-array field, `Array[Long]^{}`, would bind as
  // the bare `Array[Long]`, which the capture checker reads as mutable (#2249). This binds the
  // member type itself, dealiased beneath its annotations as the pattern dealiases it.
  private def bindField[result](using Quotes)
    ( product: quotes.reflect.TypeRepr, field: quotes.reflect.Symbol )
    ( lambda: [field] => Type[field] => result )
  :   result =

    import quotes.reflect.*

    def canonical(repr: TypeRepr): TypeRepr = repr match
      case AnnotatedType(underlying, annotation) => AnnotatedType(canonical(underlying), annotation)
      case other                                 => other.dealias

    // The member type of a term field is a value type, so it is a `Type[Any]`.
    lambda[Any](canonical(product.memberType(field)).asType.asInstanceOf[Type[Any]])

  // Construct a product value from its field-value terms via the primary constructor — no
  // `Mirror`, no `fromProduct`. The constructed type is `productType(derivation)` (stripping any
  // `over` carrier refinement). For an inner class the type carries its prefix (`Outer.Inner` /
  // `outer.Inner`), so `New` of that type tree resolves the outer pointer automatically; type
  // arguments (generic case classes) are reapplied to the constructor. A singleton (case object /
  // parameterless enum case) is referenced directly.
  private def constructProduct[derivation: Type](using Quotes)
    ( arguments: List[quotes.reflect.Term] )
  :   quotes.reflect.Term =

    import quotes.reflect.*
    val tpe = productType(TypeRepr.of[derivation])
    val symbol = tpe.typeSymbol

    if !tpe.termSymbol.isNoSymbol then Ref(tpe.termSymbol)
    else
      // `TypeTree.ref(symbol)` carries the class's *defining* prefix (e.g. the enclosing object for
      // an inner class), giving a stable outer reference that resolves even within a nested
      // context-bound implicit search — unlike `tpe.asType`, whose prefix can be the
      // context-relative `this`.
      val typeTree = tpe.typeArgs match
        case Nil  => TypeTree.ref(symbol)

        case args =>
          Applied(TypeTree.ref(symbol), args.map { arg => TypeTree.of(using arg.asType) })

      Select(New(typeTree), symbol.primaryConstructor).appliedToArgs(arguments.stdlib)


  // Retypes the constructed plain product `Term` to `derivation`. When `derivation` is a carrier
  // refinement (`Product over Format` = `Product { type Transport = Format }`) the plain product is
  // a *supertype*, so a runtime `asInstanceOf` downcast is needed (sound: `Transport` is phantom).
  // When `derivation` is the plain product, `asExprOf` suffices and — crucially — avoids wrapping
  // the `New` in a cast node, which makes erasure crash with "missing outer accessor" for a class
  // nested in an object/method (the `New` carries an outer pointer the cast node mishandles).
  private def castConstructed[derivation: Type](using Quotes)(constructed: quotes.reflect.Term)
  :   Expr[derivation] =

    import quotes.reflect.*
    val derivationType = TypeRepr.of[derivation]

    if productType(derivationType) =:= derivationType then constructed.asExprOf[derivation]
    else
      TypeApply(Select.unique(constructed, "asInstanceOf"), sci.List(TypeTree.of[derivation]))
      . asExprOf[derivation]


  // The declared name of the resolved variant/product — the term symbol for a singleton case
  // object or parameterless enum case, otherwise the type symbol.
  private def caseName(using Quotes)(repr: quotes.reflect.TypeRepr): String =
    val resolved = productType(repr)
    if resolved.termSymbol.isNoSymbol then resolved.typeSymbol.name else resolved.termSymbol.name

  // `function.apply[types]`, ready to be applied to the term arguments. Up to Scala 3.10.1 the
  // `apply` of a polymorphic function type is a polymorphic *method* taking the term parameters;
  // from 3.10.2 it is a polymorphic method returning a function value, whose own `apply` takes
  // them. Either way the result of this method takes the term arguments directly.
  private def polyApply(using Quotes)
    ( function: quotes.reflect.Term, types: sci.List[quotes.reflect.TypeTree] )
  :   quotes.reflect.Term =

    import quotes.reflect.*

    val typeApplied = TypeApply(Select.unique(function, "apply"), types)

    typeApplied.tpe.widenTermRefByName match
      case _: MethodType => typeApplied
      case _             => Select.unique(typeApplied, "apply")

  // Applies the polymorphic-function `lambda` at type `field`, passing `value` as the value
  // argument and `contextArgs` as the trailing context-function arguments. The applications are
  // beta-reduced — substituting `field` and inlining the body with concrete types, exactly as the
  // inliner does for an `inline` lambda parameter — so no residual abstract `apply` call survives
  // (whose path-dependent `#Self` parameter types would otherwise fail to reduce).
  private def applyLambda[field: Type]
    ( using Quotes )
    ( lambda: quotes.reflect.Term, value: Expr[Any], contextArgs: List[Expr[Any]] )
  :   quotes.reflect.Term =

    import quotes.reflect.*

    def reduce(term: Term): Term = Term.betaReduce(term).getOrElse(term)

    val typeApplied = polyApply(lambda, sci.List(TypeTree.of[field]))
    val applied = reduce(Apply(typeApplied, sci.List(value.asTerm)))

    reduce(Apply(Select.unique(applied, "apply"), contextArgs.stdlib.map(_.asTerm)))

  // Produces the tuple of field values (each = `lambda` applied to that field with its instance,
  // default, label and index). This macro is mirror-free and does NOT construct — `build` does the
  // construction *inline* via `reflection.fromProduct(…)` using the `Mirror` threaded from the
  // caller's `summonFrom`. Keeping construction inline (and out of macro output) is what lets a
  // method-local / object-nested case class derive: `fromProduct` captures the outer pointer from
  // the surrounding frame, which a macro-emitted `New` cannot reach (erasure "missing outer
  // accessor"); and because the macro never embeds the `Mirror`, it never escapes its scope.
  def buildProduct[typeclass[_]: Type, derivation <: Product: Type]
    ( lambda: Expr[Any] )
  :   Macro[Tuple] =

    import quotes.reflect.*

    val tpe = productType(TypeRepr.of[derivation])
    val symbol = tpe.typeSymbol
    val lambdaTerm = lambda.asTerm
    val context = overrideContext(TypeRepr.of[typeclass], TypeRepr.of[derivation])

    val arguments = symbol.caseFields.zipWithIndex.map: (field, index) =>
      val fieldName = field.name

      bindField(tpe, field): [field] => binding =>
        given Type[field] = binding
        val indexExpr = Expr(index)
        val nameExpr = Expr(fieldName)
        val default = '{Default(wisteria.internal.default[derivation, field]($indexExpr))}
        val label = '{$nameExpr.tt.aka["label"]}
        val fieldIndex = '{$indexExpr.asInstanceOf[Int & FieldIndex[field]].aka["index"]}
        val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)

        sharedInstance[typeclass, field](index, instance): (reference, contextual) =>
          applyLambda[field](lambdaTerm, reference, List(contextual, default, label, fieldIndex))

        . asExpr

    Expr.ofTupleFromSeq(arguments)

  def contextsProduct[typeclass[_]: Type, derivation: Type, result: Type]
    ( lambda: Expr[Any] )
  :   Macro[Array[result]^{}] =

    import quotes.reflect.*

    val tpe = productType(TypeRepr.of[derivation])
    val lambdaTerm = lambda.asTerm
    val context = overrideContext(TypeRepr.of[typeclass], TypeRepr.of[derivation])

    val results = tpe.typeSymbol.caseFields.zipWithIndex.map: (field, index) =>
      val fieldName = field.name

      bindField(tpe, field): [field] => binding =>
        given Type[field] = binding
        val indexExpr = Expr(index)
        val nameExpr = Expr(fieldName)
        val default = '{Default(wisteria.internal.default[derivation, field]($indexExpr))}
        val label = '{$nameExpr.tt.aka["label"]}

        val accessor: Expr[derivation -> field] =
          '{value => value.asInstanceOf[Product].productElement($indexExpr).asInstanceOf[field]}

        val dereference = '{$accessor.aka["dereference"]}
        val fieldIndex = '{$indexExpr.asInstanceOf[Int & FieldIndex[field]].aka["index"]}
        val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)

        sharedInstance[typeclass, field](index, instance): (reference, contextual) =>
          val arguments = List(contextual, default, label, dereference, fieldIndex)
          applyLambda[field](lambdaTerm, reference, arguments)

        . asExprOf[result]

    immutableArray[result](results)

  def fieldsProduct[typeclass[_]: Type, derivation: Type, result: Type]
    ( product: Expr[derivation], lambda: Expr[Any] )
  :   Macro[Array[result]^{}] =

    import quotes.reflect.*

    val tpe = productType(TypeRepr.of[derivation])
    val lambdaTerm = lambda.asTerm
    val context = overrideContext(TypeRepr.of[typeclass], TypeRepr.of[derivation])

    val results = tpe.typeSymbol.caseFields.zipWithIndex.map: (field, index) =>
      val fieldName = field.name

      bindField(tpe, field): [field] => binding =>
        given Type[field] = binding
        val indexExpr = Expr(index)
        val nameExpr = Expr(fieldName)

        val fieldValue: Expr[Any] =
          '{$product.asInstanceOf[Product].productElement($indexExpr).asInstanceOf[field]}

        val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)
        val contextual = '{$instance.aka["contextual"]}
        val default = '{Default(wisteria.internal.default[derivation, field]($indexExpr))}
        val label = '{$nameExpr.tt.aka["label"]}
        val fieldIndex = '{$indexExpr.asInstanceOf[Int & FieldIndex[field]].aka["index"]}
        val arguments = List(contextual, default, label, fieldIndex)

        applyLambda[field](lambdaTerm, fieldValue, arguments).asExprOf[result]

    immutableArray[result](results)

  def constructMonadic[typeclass[_]: Type, constructor[_]: Type, derivation <: Product: Type]
    ( bind: Expr[Any], pure: Expr[Any], lambda: Expr[Any] )
  :   Macro[constructor[derivation]] =

    import quotes.reflect.*

    val tpe = productType(TypeRepr.of[derivation])
    val symbol = tpe.typeSymbol
    val bindTerm = bind.asTerm
    val pureTerm = pure.asTerm
    val lambdaTerm = lambda.asTerm
    val tupleType = TypeRepr.of[Tuple]
    val constructorTuple = TypeRepr.of[constructor[Tuple]]
    val derivationType = TypeRepr.of[derivation]
    val context = overrideContext(TypeRepr.of[typeclass], derivationType)

    // `pure.apply[monadic](value)`
    def applyPure(monadic: TypeRepr, value: Term): Term =
      Apply(polyApply(pureTerm, sci.List(TypeTree.of(using monadic.asType))), sci.List(value))

    // `bind.apply[input, output](monad)(function)` — the poly `apply` is curried, so the function
    // argument is applied to the returned `Function1` via its own `apply`.
    def applyBind(input: TypeRepr, output: TypeRepr, monad: Term, function: Term): Term =
      val typed =
        polyApply
          ( bindTerm,
            sci.List(TypeTree.of(using input.asType), TypeTree.of(using output.asType)) )

      Apply(Select.unique(Apply(typed, sci.List(monad)), "apply"), sci.List(function))

    // Accumulate each field monadically into a (reversed) tuple, threading through `bind`:
    //   bind(acc) { tuple => bind(lambda[field](ctx)) { value => pure(value *: tuple) } }
    var accumulator: Term = applyPure(tupleType, '{EmptyTuple}.asTerm)

    val tupleFunction =
      MethodType(sci.List("tuple"))(_ => sci.List(tupleType), _ => constructorTuple)

    symbol.caseFields.zipWithIndex.each: (field, index) =>
      val fieldName = field.name

      bindField(tpe, field): [field] => binding =>
        given Type[field] = binding
        val indexExpr = Expr(index)
        val nameExpr = Expr(fieldName)
        val fieldType = TypeRepr.of[field]

        val valueFunction =
          MethodType(sci.List("value"))(_ => sci.List(fieldType), _ => constructorTuple)

        val outer = Lambda(Symbol.spliceOwner, tupleFunction, { (owner, parameters) =>
          val tupleRef = parameters.head.asInstanceOf[Term]
          val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)
          val contextValue: Expr[Any] = instance
          val contextual = '{$instance.aka["contextual"]}
          val default = '{Default(wisteria.internal.default[derivation, field]($indexExpr))}
          val label = '{$nameExpr.tt.aka["label"]}
          val fieldIndex = '{$indexExpr.asInstanceOf[Int & FieldIndex[field]].aka["index"]}
          val arguments = List(contextual, default, label, fieldIndex)
          val monad = applyLambda[field](lambdaTerm, contextValue, arguments)

          val inner = Lambda(owner, valueFunction, { (innerOwner, innerParameters) =>
            val valueRef = innerParameters.head.asInstanceOf[Term]
            val prepended = '{${valueRef.asExprOf[field]} *: ${tupleRef.asExprOf[Tuple]}}.asTerm
            applyPure(tupleType, prepended).changeOwner(innerOwner)
          })

          applyBind(fieldType, tupleType, monad, inner).changeOwner(owner)
        })

        accumulator = applyBind(tupleType, tupleType, accumulator, outer)

    // Finally reverse the accumulated tuple and construct the product from its elements.
    val derivationFunction =
      val paramNames = sci.List("tuple")
      MethodType(paramNames)(_ => sci.List(tupleType), _ => TypeRepr.of[constructor[derivation]])

    val product = productType(derivationType)

    val finalize = Lambda(Symbol.spliceOwner, derivationFunction, { (finalOwner, parameters) =>
      val reversed = '{${parameters.head.asInstanceOf[Term].asExprOf[Tuple]}.reverse}

      // Extract each field from the (reversed) accumulated tuple and pass it to the constructor.
      val arguments = product.typeSymbol.caseFields.zipWithIndex.map: (field, index) =>
        bindField(product, field): [field] => binding =>
          given Type[field] = binding
          '{$reversed.productElement(${Expr(index)}).asInstanceOf[field]}.asTerm

      // Cast to `derivation` (possibly a carrier refinement) — see `castConstructed`.
      val constructed0 = constructProduct[derivation](arguments.to(List))
      val constructed = castConstructed[derivation](constructed0).asTerm
      applyPure(derivationType, constructed).changeOwner(finalOwner)
    })

    applyBind(tupleType, derivationType, accumulator, finalize).asExprOf[constructor[derivation]]

  def typeName[derivation: Type]: Macro[Text] =
    import quotes.reflect.*
    val name: String = caseName(TypeRepr.of[derivation])
    '{${Expr(name)}.tt}

  def variantLabels[derivation: Type]: Macro[List[Text]] =
    import quotes.reflect.*

    val labels = TypeRepr.of[derivation].typeSymbol.children.map: child => '{${Expr(child.name)}.tt}

    '{List.from(${Expr.ofList(labels)})}

  // Resolves a field's typeclass instance via an inline `summonInline` at the use site. Deferring
  // resolution to the splice site (rather than `Expr.summon` here) is what lets a recursive or
  // repeated field find a sibling synthetic given generated alongside it, instead of re-deriving.
  private def resolveField[typeclass[_]: Type, field: Type](using Quotes)
    ( owner: quotes.reflect.TypeRepr, fieldName: String )
  :   Expr[typeclass[field]] =

    import quotes.reflect.*

    (owner.asType, ConstantType(StringConstant(fieldName)).asType).absolve match
      case ('[owner], '[label]) =>
        '{wisteria.internal.sited[typeclass, field, owner, label, "field"]}

  // The typeclass instance for a field, honoring `context` (the product's override context — read
  // once per product: root type, dotted path so far, the in-scope `Specific` given reference, and
  // its keys): an override value (from the given's runtime `instances` map), a path-specialised
  // sibling (resolved at a carrier type), or — with no `Specific` — exactly `resolveField`, so the
  // common path is unchanged.
  private def specificFieldInstance[typeclass[_]: Type, field: Type](using Quotes)
    ( context:
        Option[(quotes.reflect.TypeRepr, String, quotes.reflect.Term, Option[Set[String]])],
      owner: quotes.reflect.TypeRepr,
      fieldName: String )
  :   Expr[typeclass[field]] =

    import quotes.reflect.*

    context match
      case None =>
        resolveField[typeclass, field](owner, fieldName)

      case Some((root, parentPath, given_, keys)) =>
        val childPath = if parentPath.isEmpty then fieldName else parentPath+"."+fieldName

        val specific = given_.asExprOf[vicarious.Specific]
        val typeclassConstructor = TypeRepr.of[typeclass]
        val spine = spinal(keys, typeclassConstructor, TypeRepr.of[field], childPath)

        // What the derivation uses where the path has no override: a path-specialised sibling
        // along the spine, and otherwise exactly `resolveField`.
        val derived: Expr[typeclass[field]] =
          if spine then
            carrierType(TypeRepr.of[field], root, childPath).asType.absolve match
              case '[carrier] =>
                '{wisteria.internal.field[typeclass, carrier].asInstanceOf[typeclass[field]]}
          else
            resolveField[typeclass, field](owner, fieldName)

        keys match
          case Some(keys) =>
            // Take the override's value from the given's runtime `instances` map (cast to the
            // field's type) — never re-splice its tree.
            if keys.has(childPath)
            then '{$specific.instances(${Expr(childPath)}).asInstanceOf[typeclass[field]]}
            else derived

          // The paths were not readable, so the map is asked as the code runs.
          case None =>
            val path = Expr(childPath)
            val product = productType(TypeRepr.of[field])
            val nested = isProductType(product) && !product.typeSymbol.caseFields.isEmpty

            if nested && !spine
            then '{wisteria.internal.beneath[typeclass[field]]($specific, $path, $derived)}
            else '{wisteria.internal.overridden[typeclass[field]]($specific, $path, $derived)}

  // Binds a field/variant's resolved instance to a single val, so the lambda's value argument and
  // its `"contextual"` context argument share one instance instead of resolving it twice. Without
  // that sharing each use re-emits — and, absent dedup, re-derives — the whole sub-instance,
  // doubling the generated code (and anonymous classes) for every decoder- or `contexts`-style
  // derivation. `build(ref, contextual)` produces the applied term given the shared ref and its
  // `"contextual"`-tagged view; the result is wrapped in a block that introduces the val.
  private def sharedInstance[typeclass[_]: Type, field: Type](using Quotes)
    ( index: Int, instance: Expr[typeclass[field]] )
    ( build: (Expr[typeclass[field]], Expr[Any]) => quotes.reflect.Term )
  :   quotes.reflect.Term =

    import quotes.reflect.*

    val symbol =
      Symbol.newVal
        ( Symbol.spliceOwner,
          "wisteria$field$"+index,
          TypeRepr.of[typeclass[field]],
          Flags.EmptyFlags,
          Symbol.noSymbol )

    val reference = Ref(symbol).asExprOf[typeclass[field]]
    val applied = build(reference, '{$reference.aka["contextual"]})

    Block(sci.List(ValDef(symbol, Some(instance.asTerm))), applied)

  def getDefault[product: Type, field: Type](index: Expr[Int]): Macro[Optional[field]] =
    import quotes.reflect.*

    val methodName: String = "$lessinit$greater$default$"+(index.valueOrAbort + 1)
    val productSymbol = TypeRepr.of[product].classSymbol

    // A generic product is applied to the type arguments its type fixes; one whose type leaves
    // a parameter unknown, as a sum's variant `Del[?] & Edit[Char]` might, would be a
    // partially-applied getter, so it is treated as having no default.
    productSymbol.flatMap: symbol =>
      symbol.companionClass.declaredMethod(methodName).headOption.flatMap: method =>
        val selection = Ref(symbol.companionModule).select(method)

        if symbol.typeMembers.forall(!_.isTypeParam) then Some(selection)
        else typeArguments(symbol, TypeRepr.of[product]).map(selection.appliedToTypes(_))

    // Both branches are ascribed, not bare: the macro's declared result is `Optional[field]`,
    // and the conformance check on a macro expansion dealiases opaque types on both sides,
    // but only reaches them through a `TypeRef`. A bare `'{Unset}` expands with the singleton
    // type `Unset.type`, and a bare reference to a `<init>$default$n` getter expands with its
    // term-reference type (a nullary-method `ExprType`, `@uncheckedVariance` included); either
    // hides `Optional`'s underlying type, so the expansion no longer conformed to the
    // dealiased `Optional[field]`.

    . map: selection => '{${selection.asExprOf[field]}: Optional[field]}
    . getOrElse('{Unset: Optional[field]})
