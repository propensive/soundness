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

import scala.quoted.{Expr, Quotes, quotes}
import scala.reflect.ClassTag

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import vacuous.*
import murmuration.to
import proscenium.dysasymptotics.linearSize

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

  def underivableMacro[instance: Lucid](hint: Term of String): Macro[Nothing] =
    def code(tpe: Type): String = "`"+tpe.short.s+"`"

    // `Decodable { type Self = value; type Form = Json }` is written `Decodable in Json`, and a
    // typeclass nested in an object, such as `Json.Decodable`, keeps the object's name. The
    // subject is the instance's `Self`, or its only type argument.
    def describe(tpe: Type, self: Optional[Type], form: Optional[Type])
    :   (String, Optional[Type]) =

      tpe.dealias match
        case Type.Refinement(parent, name, member) => name.s match
          case "Self" => describe(parent, member, form)
          case "Form" => describe(parent, self, member)
          case _      => describe(parent, self, form)

        case other =>
          val name: String = other.symbol.lay("<none>"): symbol =>
            symbol.owner match
              case Symbol.Module(owner) => owner.name.s+"."+symbol.name.s
              case _                    => symbol.name.s

          val suffix: String = form.lay("")(" in "+_.short.s)

          val argument: Optional[Type] = other.arguments match
            case head :: _ => head
            case _         => Unset

          ("`"+name+suffix+"`", self.or(argument))

    val (instance, self) = describe(Type[instance], Unset, Unset)
    val subject: String = self.lay("this type")(code)
    val more: String = hint.value.lay(""): text => if text.nonEmpty then "; "+text else ""
    val reason = s"$subject is not a case class, an enum or a sealed trait$more"

    // Each message is a single line whose words are already chosen: it is reported as it is.
    Term.summon(Type[Site[?, ?, ?]]).let: site =>
      site.tpe.widen.dealias.arguments match
        case owner :: Type.Constant(label: String) :: Type.Constant(kind) :: _ =>
          val site = s"the $kind `$label` of ${code(owner)}"

          halt:
            Message:
              ( s"$site needs a $instance instance for $subject, but none could be found " +
                s"or derived: $reason" ).tt

        case _ =>
          ()

    halt(Message(s"no $instance instance for $subject could be found or derived: $reason".tt))

  // ---- vicarious.Specific integration ----

  // Inline accessor (for tests / tooling): the dotted paths overridden by an in-scope
  // `derivation is Specific over typeclass`, or `Nil` if there is none.
  inline def overridePaths[typeclass[_], derivation]: List[Text] =
    ${overridePathsMacro[typeclass, derivation]}

  def overridePathsMacro[typeclass[_]: Lucid, derivation: Lucid]: Macro[List[Text]] =
    val paths: List[String] =
      specificOverrides(Type[typeclass], Type[derivation]).let(_(1)).let(_.to[List]).or(Nil)

    Term.list[Text](paths.map { path => text(path.tt) })

  // The term for a name, as a `Text`. It is a method, and not a quote in the lambda of a `map`,
  // which risks the `wildApprox` crash.
  private def text(name: Text): Macro[Text] =
    val string: Term of String = Term(name.s)
    '{$string.tt}

  // The compiler's own account of a search which found nothing is reported as it is: a
  // `Message` would lay it out again.
  private def abort(explanation: Text)(using Quotes): Nothing =
    quotes.reflect.report.errorAndAbort(explanation.s)

  // What an in-scope `Specific` overrides, for one type being derived: the `root` type the
  // `Specific` is of, the dotted `path` from it to the type being derived, the `specific` given,
  // and the paths it overrides, where they could be read.
  private case class Override
    ( root: Type, path: String, specific: Term, keys: Optional[Set[String]] ):

    def child(name: String): String = if path.isEmpty then name else path+"."+name

  // The override set for `root` and the typeclass `typeclassConstructor`: a reference to the
  // in-scope `root is Specific over typeclass` given and the dotted paths it overrides — or
  // nothing if no such `Specific` is in scope. A `Specific` whose `Transport` is for a different
  // typeclass (`Transport { type Self = X }` is not `typeclass[X]`) is ignored. Only the override
  // paths (string constants) are read from the given's tree; the override *values* are taken at
  // runtime from the given's `instances` map, never by re-splicing their trees (which would move
  // lambdas across owners and crash the inliner).
  //
  // The paths are absent where the given's definition cannot be read: the compiler keeps the
  // tree of a local definition, and not that of a member of an object or a package, nor of one
  // compiled earlier. The override is honoured all the same: where the paths are not known as
  // the code compiles, every field asks the given's `instances` for its path as the code runs.
  private def specificOverrides(typeclassConstructor: Type, root: Type)(using Quotes)
  :   Optional[(Term, Optional[Set[String]])] =

    Term.summon(Type.Refinement(Type[vicarious.Specific], "Self".tt, root)).let: specific =>
      if transportMatches(typeclassConstructor, specific.tpe) then (specific, readKeys(specific))
      else Unset

  // The value of refinement type member `name` in `tpe` (walking refinement layers), if present.
  private def refinementMember(tpe: Type, name: String)(using Quotes): Optional[Type] =
    tpe match
      case Type.Refinement(parent, member, value) =>
        if member.s == name then value else refinementMember(parent, name)

      case Type.Intersection(left, right) =>
        refinementMember(left, name).or(refinementMember(right, name))

      // Capture checking wraps inferred types in `@scala.caps.internal.inferred` (and `@retains`
      // for captures); these are transparent to structural type inspection, so see through them —
      // otherwise the phantom `VRoot`/`VPath` carrier is invisible and per-path overrides silently
      // fall back to the default derivation.
      case Type.Annotated(underlying) =>
        refinementMember(underlying, name)

      case _ =>
        Unset

  // Whether the `Specific`'s `Transport`, applied at a sample type, yields `typeclass[sample]` — so
  // the override targets this typeclass and not some other.
  private def transportMatches(typeclassConstructor: Type, specific: Type)(using Quotes)
  :   Boolean =

    val sample = Type[Any]

    refinementMember(specific.widen.dealias, "Transport").lay(false): transport =>
      Type.Refinement(transport, "Self".tt, sample) =:= Type.Applied(typeclassConstructor, sample)

  // ---- Path-specialised field resolution (the "spine") ----

  // A path-carrier type `field { type VRoot = root; type VPath = path }` — a phantom refinement
  // threading the override root and dotted path down the derivation so type-keyed field resolution
  // can distinguish, say, the `hero` person from the `villain` person.
  private def carrierType(field: Type, root: Type, path: String)(using Quotes): Type =
    Type.Refinement(Type.Refinement(field, "VRoot".tt, root), "VPath".tt, Type.Constant(path))

  // The override context for deriving `derivation`: the root type, the dotted path so far, a
  // reference to the in-scope `Specific` given, and the overridden paths — from a `VRoot`/`VPath`
  // carrier if present (a deeper spine type), else from an in-scope `Specific` for `derivation`
  // itself (root, path ""). Nothing when no override applies.
  private def overrideContext(typeclassConstructor: Type, derivation: Type)(using Quotes)
  :   Optional[Override] =

    val path: Optional[String] = refinementMember(derivation, "VPath").let:
      case Type.Constant(path: String) => path
      case _                           => Unset

    val carrier: Optional[(Type, String)] =
      refinementMember(derivation, "VRoot").let: root => path.let((root, _))

    // `derivation` may be `T & Product` (added by `derivedOne`); strip to the bare type so the
    // `Specific` search keys on `T`.
    val (root, parentPath) = carrier.or((productType(derivation), ""))

    specificOverrides(typeclassConstructor, root).let: (specific, keys) =>
      Override(root, parentPath, specific, keys)

  // Reads the override paths (the string-literal keys) from an in-scope `Specific` given's expanded
  // `instances = Map(("path", instance), …)` body. Available for a given defined in the current
  // compilation run (the usual case: the override is defined where the derivation is requested).
  // Only the keys are read; the values stay in the runtime map.
  private def readKeys(specific: Term)(using Quotes): Optional[Set[String]] =
    def definition(term: Term): Optional[Symbol] = term match
      case Term.Inlined(_, body) => definition(body)
      case Term.Typed(body, _)   => definition(body)
      case Term.Block(_, body)   => definition(body)
      case other                 => other.symbol

    // A symbol whose tree was not kept has a definition with no right-hand side, and one from
    // another compilation may have none to give at all.
    val body: Optional[Term] = definition(specific) match
      case Symbol.Field(field)   => field.body
      case Symbol.Method(method) => method.body
      case _                     => Unset

    // Inline expansion wraps each tuple element in `Inlined`/`Typed`; strip those to reach the
    // string-literal path key.
    def unwrap(term: Term): Term = term match
      case Term.Inlined(_, body)                          => unwrap(body)
      case Term.Typed(body, _)                            => unwrap(body)
      case Term.Block(statements, body) if statements.nil => unwrap(body)
      case other                                          => other

    body.let: body =>
      val keys: List[Term] = body.sweep { case Term.Apply(_, key, _) => unwrap(key) }
      keys.sweep { case Term.Literal(path: String) => path }.to[Set]

  // The fields of a case class, in the order of its parameters, and the cases of a sealed type
  // or an enumeration, in the order they are declared; a type which is neither has none.
  private def fields(tpe: Type)(using Quotes): List[Symbol.Field] = tpe.symbol match
    case Symbol.Class(symbol) => symbol.fields
    case _                    => Nil

  private def variants(tpe: Type)(using Quotes): List[Symbol] = tpe.symbol match
    case Symbol.Class(symbol) => symbol.children
    case _                    => Nil

  // Whether a field at `path`, of type `field`, is derived along the spine — at a carrier type,
  // which takes the path on to its own fields — because an override may lie beneath it. Where
  // the paths are known, that is where one does. Where they are not, it is every field which
  // would be derived anyway: one whose type has an instance of its own keeps that instance, and
  // `beneath` checks, as the code runs, that no override was meant for a field within it.
  private def spinal
    ( keys: Optional[Set[String]], typeclassConstructor: Type, field: Type, path: String )
    ( using Quotes )
  :   Boolean =

    def derived: Boolean =
      val product = productType(field)

      isProductType(product) && !fields(product).nil &&
        !resolvableNonStructural(typeclassConstructor, product)

    keys.lay(derived)(_.exists(_.startsWith(path+".")))

  // The instance for the field at `path`, where the paths a `Specific` overrides were not known
  // as the code compiled: its own instance for that path, if it has one, and otherwise the one
  // the derivation would use.
  def overridden[instance](specific: vicarious.Specific, path: String, default: => instance)
  :   instance =

    if specific.instances.defines(path) then Universal.cast[instance](specific.instances(path))
    else default

  // As `overridden`, for a field which is not derived along the spine though its type has fields
  // of its own: an override for one of those could not be applied, and is refused, not ignored.
  def beneath[instance](specific: vicarious.Specific, path: String, default: => instance)
  :   instance =

    val prefix = path+"."

    if specific.paths.exists(_.startsWith(prefix)) then
      throw IllegalStateException
        ( "wisteria: the override beneath "+path+" cannot be applied, because the type of "+path +
          " has an instance of its own; define the `Specific` given in the method or block " +
          "which uses it, or override "+path+" itself" )

    overridden(specific, path, default)

  // A marker which a re-entry probe assumes a given of (see `probe`), so the derivation macro can
  // detect that implicit search has re-entered it for this exact instance type. Never
  // instantiated at runtime.
  trait Reentrant[carrier]

  // What `deriveGraph` returns when reached only as a re-entry probe (a `Reentrant` for its own
  // instance is in scope). `resolvableNonStructural` detects this tree; it is never evaluated and
  // never reaches generated code (probe results are discarded).
  def reentrySentinel[instance]: instance = Universal.cast[instance](null)

  // Whether `derivation` is a sum — for `derivedOne` to pick `disjunction` vs `conjunction`.
  inline def isSum[derivation]: Boolean = ${isSumMacro[derivation]}

  def isSumMacro[derivation: Lucid]: Macro[Boolean] =
    Term(isSumType(Type[derivation]))

  def fieldLabels[derivation: Lucid]: Macro[List[Text]] =
    Term.list[Text](fields(productType(Type[derivation])).map { field => text(field.name) })

  // Whether `tpe` is itself a sealed trait or an enum, with `children`. A singleton (case
  // object / parameterless enum case) is the type of a *term* whose *type* symbol widens to the
  // sum, so the term test comes first.
  private def sealedType(tpe: Type)(using Quotes): Boolean =
    tpe.termSymbol.absent && !variants(tpe).nil

  // Whether `tpe` is a sum: a sealed trait / enum with `children`. A `Variant & Parent`
  // intersection (a sum's variant) is the variant — a product.
  def isSumType(tpe: Type)(using Quotes): Boolean = tpe.dealias match
    // A variant which is itself a sealed trait, as `Edit` is a variant of `Change`, is a sum.
    case Type.Intersection(left, _)  => isSumType(left)
    case Type.Refinement(base, _, _) => isSumType(base)
    case other                       => sealedType(other)

  // Whether `tpe` is a (non-sum) product wisteria can build structurally.
  def isProductType(tpe: Type)(using Quotes): Boolean =
    !isSumType(tpe) && (tpe <:< Type[Product] || tpe <:< Type[scala.Singleton] || !fields(tpe).nil)

  // The type of a variant: the class's own for a case-class variant, the value's for a
  // singleton.
  private def variantType(child: Symbol)(using Quotes): Type =
    child.reference.or(child.singleton).or(halt(m"${child.name} is neither a type nor a value"))

  // Whether every variant of the sum is a singleton (case object / parameterless enum case) — i.e.
  // it is a "choice". Computed here, at macro time, by symbol inspection rather than via an inline
  // `<:< Singleton` fold over `MirroredElemTypes`: that fold mis-reduces deep inside
  // `deriveGraph`'s nested inlining (a non-singleton variant is wrongly accepted), so a typeclass
  // that rejects non-choice sums would not surface its `compiletime.error`.
  def isChoice[derivation: Lucid]: Macro[Boolean] =
    val children = variants(Type[derivation])
    Term(!children.nil && children.all(variantType(_) <:< Type[scala.Singleton]))

  // The variant type intersected with the sum parent (`variant & derivation`): keeps a
  // parameterless enum case distinct (its bare type widens to the sum) while conforming to
  // `variant <: derivation`.
  private def variantWith(child: Symbol, parent: Type)(using Quotes): Type =
    Type.Intersection(instantiated(child, parent), parent)

  // A generic case-class variant applied to the type arguments its parent implies: `Del[Char]`
  // for `case class Del[+element](…) extends Edit[element]` under `Edit[Char]`, where the bare
  // `Del` would leave its parameter unknown (#2446). A parameter the parent does not fix keeps
  // the bare constructor.
  private def instantiated(child: Symbol, parent: Type)(using Quotes): Type = child match
    case Symbol.Class(generic) if !generic.typeParameters.nil =>
      typeArguments(generic, parent).lay(variantType(child)): arguments =>
        Type.Applied(generic.tpe, arguments*)

    case _ =>
      variantType(child)

  // The type arguments of the generic class `symbol` which `tpe` fixes, read from every part of
  // `tpe` which is an applied type: `Del[?] & Edit[Char]`, from a sum's variant, fixes `Del`'s
  // parameter through `Edit[Char]`, as `Del[element]` extends `Edit[element]`. `Unset` if some
  // parameter is not fixed.
  private def typeArguments(symbol: Symbol.Class, tpe: Type)(using Quotes)
  :   Optional[List[Type]] =

    def parts(tpe: Type): List[Type] = tpe.dealias match
      case Type.Intersection(left, right) => List(left, right).bind(parts(_))
      case Type.Annotated(underlying)     => parts(underlying)
      case Type.Refinement(base, _, _)    => parts(base)
      case other                          => List(other)

    val parameters: List[Symbol.Abstract] = symbol.typeParameters
    val generic: Type = Type.Applied(symbol.tpe, parameters.map(_.tpe)*)

    val fixed: List[(Symbol, Type)] =
      parts(tpe).filter(!_.arguments.nil).bind: part =>
        val base: List[Type] =
          part.symbol.let(generic.baseType(_)).lay(List[Type]())(_.arguments)

        // A wildcard, `?` in `Del[?]`, fixes nothing.
        base.zip(part.arguments).bind: (argument, actual) =>
          actual match
            case _: Type.Bounds =>
              List[(Symbol, Type)]()

            case _ =>
              argument.symbol.lay(List[(Symbol, Type)]()): parameter =>
                if parameters.exists(_ == parameter) then List((parameter, actual))
                else List[(Symbol, Type)]()

    val arguments: List[Type] = parameters.bind: parameter =>
      fixed.seek(_(0) == parameter).lay(List[Type]()): pair => List(pair(1))

    // A type has a handful of parameters, counted once to see that each was given.
    import dysasymptotics.linearSize
    if arguments.size == parameters.size then arguments else Unset

  // A type without the `@uncheckedVariance` which a declaration puts on a use of its own type
  // parameter, at any depth in its type arguments. The annotation means nothing outside the
  // declaration, but it is carried into every type made from one: the standard library's `::`
  // has the field `next: List[A @uncheckedVariance]`, so the `next` of a `::[Int]` is a
  // `List[Int @uncheckedVariance]`, whose own `::` has a `next` which is annotated twice, and
  // so on without end, each a type which is shown differently and so never one already seen.
  // Any other annotation stays: a capture set is one (see `bindField`).
  private def unvarying(tpe: Type)(using Quotes): Type = tpe match
    case annotated @ Type.Annotated(underlying) =>
      if annotated.annotation.tpe <:< Type[scala.annotation.unchecked.uncheckedVariance]
      then unvarying(underlying)
      else annotated.annotating(unvarying(underlying))

    case Type.Applied(constructor, arguments*) =>
      if arguments.exists(varying(_))
      then Type.Applied(constructor, arguments.map(unvarying(_))*)
      else tpe

    case Type.Union(left, right) =>
      if varying(left) || varying(right) then Type.Union(unvarying(left), unvarying(right)) else tpe

    case Type.Intersection(left, right) =>
      if varying(left) || varying(right)
      then Type.Intersection(unvarying(left), unvarying(right))
      else tpe

    case other =>
      other

  // Whether `unvarying` would change a type.
  private def varying(tpe: Type)(using Quotes): Boolean = tpe match
    case annotated @ Type.Annotated(underlying) =>
      annotated.annotation.tpe <:< Type[scala.annotation.unchecked.uncheckedVariance] ||
        varying(underlying)

    case Type.Applied(_, arguments*)    => arguments.exists(varying(_))
    case Type.Union(left, right)        => varying(left) || varying(right)
    case Type.Intersection(left, right) => varying(left) || varying(right)
    case _                              => false

  // A "wrapper" given supplies `typeclass[T]` at a bare type parameter `T` — the derivation's own
  // `derived`, or a `summonFrom` catch-all routing data types in — unlike a structural codec like
  // `List[T] is Encodable` whose argument is an applied type. These are ignored during
  // field/variant resolution and reachability probing so neither re-enters the in-progress
  // derivation.
  private def isWrapper(typeclassConstructor: Type, method: Symbol)(using Quotes): Boolean =
    def strip(tpe: Type): Type = tpe match
      case Type.Method(_, result) => strip(result)
      case other                  => other

    method.info match
      case polymorphic @ Type.Polymorphic(result) if polymorphic.names.size == 1 =>
        polymorphic.parameters.all: parameter =>
          strip(result) =:= Type.Applied(typeclassConstructor, parameter)

      case _ =>
        false

  // Cache for `wrappersOf`. Enumerating and `isWrapper`-filtering the companion's members is
  // repeated identically for every field resolution (`fieldInstance` runs once per field, in its
  // own expansion) and every `deriveGraph` of the same typeclass, so the result is cached across
  // expansions. Symbols are only valid within a compiler run, so entries are keyed *weakly* by the
  // dotc `Run` (a resident compiler drops each run's entries with the run itself, and stale
  // symbols can never leak into a later run), then by the typeclass constructor's type (the
  // compiler's types hash and compare structurally).
  private val wrapperCache =
    new java.util.WeakHashMap[AnyRef, scala.collection.mutable.HashMap[Type, List[Symbol]]]()

  private val wrapperCacheMutex: Mutex = Mutex()

  // The typeclass's wrapper givens (its `derived` etc.), to be ignored during resolution/probing.
  // A wrapper takes a type parameter, so it is a method, and never a value.
  private def wrappersOf(typeclassConstructor: Type)(using Quotes): List[Symbol] =
    def compute(): List[Symbol] =
      Type.Applied(typeclassConstructor, Type[Any]).symbol.let(_.owner) match
        case Symbol.Module(owner) => owner.methods.filter(isWrapper(typeclassConstructor, _))
        case Symbol.Class(owner)  => owner.methods.filter(isWrapper(typeclassConstructor, _))
        case _                    => Nil

    // The compiler's run is not something Gigantism has: it is asked of the compiler itself.
    val run = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx.run

    if run == null then compute()
    else
      val perRun = wrapperCacheMutex:
        var cached = wrapperCache.get(run)

        if cached == null then
          cached = scala.collection.mutable.HashMap()
          wrapperCache.put(run, cached)

        cached

      Universal.synchronized(perRun):
        perRun.getOrElseUpdate(typeclassConstructor, compute())

  // Resolves a field/variant instance via the real implicit search, ignoring the typeclass's
  // wrapper givens so it lands on a sibling synthetic given (a recursive/shared type), a codec, or
  // a leaf — never re-entering the in-progress derivation. Deferred to the use site (a sibling
  // val's nested `Quotes`) so the siblings generated alongside it are in scope.
  def fieldInstance[typeclass[_]: Lucid, elem: Lucid]: Macro[typeclass[elem]] =
    val wrappers = wrappersOf(Type[typeclass])
    val instance = Type[typeclass[elem]]

    // Prefer a resolution that avoids the wrappers — a sibling, a codec, or a concrete leaf. Only
    // if none exists is `elem` something a wrapper handles specially, so fall back to the ordinary
    // search.
    val result: Term = Term.summon(instance, wrappers*).or(Term.search(instance))

    // The found instance crosses the derivation boundary through a single erasing
    // cast: resolution readily finds honest capability-typed codecs (every given
    // that includes a tactic is a capability), but their `^{tactic, …}` types do
    // not conform to the bare expected form. The derived instance consuming the
    // field codec is itself honestly typed at its own given, so the engine narrows
    // here, once, rather than requiring a seal at every derivation site.
    result.absolve match
      case Term.Failure(explanation) => abort(explanation)
      case '{$found: any}            => '{Universal.cast[typeclass[elem]]($found)}

  // The symbol the resolved given ultimately refers to — the head of the application/inlining the
  // implicit search produced. Unwraps the layers an implicit resolution may add.
  private def rootSymbol(term: Term)(using Quotes): Optional[Symbol] = term match
    case Term.Inlined(_, body)        => rootSymbol(body)
    case Term.TypeApply(function, _*) => rootSymbol(function)
    case Term.Apply(function, _*)     => rootSymbol(function)
    case Term.Typed(body, _)          => rootSymbol(body)
    case Term.Block(_, body)          => rootSymbol(body)
    case other                        => other.symbol

  private def sentinel(using Quotes): Symbol.Method =
    Symbol.Method.named("wisteria.internal.reentrySentinel".tt)
    . or(halt(m"wisteria.internal.reentrySentinel is not defined"))

  // Whether `term` (the result of an implicit search) is the re-entry sentinel — i.e. the search
  // fell through to the derivation macro, which bailed.
  private def isSentinel(term: Term)(using Quotes): Boolean =
    val method: Symbol = sentinel
    rootSymbol(term).lay(false)(_ == method)

  // Does `typeclass[tpe]` resolve to a *non-derivation* instance — a handwritten codec, a leaf, or
  // a bridge resolution such as `Encodable in Text` → JSON? We run the compiler's own implicit
  // search with a `Reentrant[typeclass[tpe]]` assumed. If nothing better matches, search falls
  // through to the derivation macro (`deriveGraph`), which finds that marker and returns
  // `reentrySentinel` rather than recursing — so a sentinel result means "structural, derive it"
  // and any other success means "already resolvable elsewhere, don't make it a sibling".
  private def resolvableNonStructural(typeclassConstructor: Type, tpe: Type)(using Quotes)
  :   Boolean =

    probe(Type.Applied(typeclassConstructor, tpe), Nil).lay(false)(!isSentinel(_))

  // Runs the compiler's implicit search for `instance` with givens assumed: always a
  // `Reentrant[instance]` (so the derivation macro, reached only as a last resort, self-bails to
  // `reentrySentinel` rather than recursing), plus one for each type in `assumptions`. It finds
  // the resolved term on success (including a sentinel), and nothing otherwise (no match, or an
  // ambiguity).
  private def probe(instance: Type, assumptions: List[Type])(using Quotes): Optional[Term] =
    Term.assuming((Type.Applied(Type[Reentrant], instance) :: assumptions)*)(instance)

  // Derives `typeclass[derivation]` by emitting a block of mutually-recursive synthetic
  // `given lazy val`s — one per distinct product/sum type reachable from `derivation` that a
  // structural derivation would otherwise build. Each instance is built once via `self.derivedOne`,
  // its fields/variants resolving through `field` (a search which ignores the wrappers) onto a
  // sibling given, a codec, or a leaf. Sharing deduplicates repeated subtrees (so a large graph
  // stays within JVM class limits) and ties recursive types safely (a lazy val may reference
  // itself by name). The lazy vals sit in this block at the use site, so a `summonInline[Mirror]`
  // in a body captures the surrounding frame — letting method-local and object-nested types
  // construct via `fromProduct`.
  def deriveGraph[typeclass[_]: Lucid, derivation: Lucid](self: Term)
  :   Macro[typeclass[derivation]] =

    val derivedOne: Symbol.Method =
      self.tpe.methods.find(_.name.s == "derivedOne")
      . or(halt(m"the derivation defines no `derivedOne`"))

    val typeclassConstructor = Type[typeclass]
    val wrappers = wrappersOf(typeclassConstructor)
    val instanceType = Type.Applied(typeclassConstructor, Type[derivation])

    def instanceOf(tpe: Type): Type = Type.Applied(typeclassConstructor, tpe)

    def codecFunction(tpe: Type, arguments: List[Type]): Type =
      Type.contextual(arguments.map(instanceOf), instanceOf(tpe))

    def isCodec(tpe: Type, arguments: List[Type]): Boolean =
      !arguments.nil && Term.summon(codecFunction(tpe, arguments), wrappers*).present

    // A fallback for codecs whose given carries capability parameters beyond the element instances
    // (a decoder's `Factory`/`Tactic`/`Foci`, …), which `isCodec`'s single-shape `codecFunction`
    // search cannot express. We resolve the *applied* instance (`typeclass[F[args]]`) with a
    // `typeclass[arg]` assumed per type-arg — so the codec's (by-name) element parameter is
    // satisfiable without deriving the element (re-entering this very type would diverge) — while
    // its other capabilities resolve from the ambient scope. A `Reentrant` marker makes the
    // catch-all derivation self-bail to the sentinel; a genuine codec resolves to a more specific
    // given. It is a codec iff the search lands on a non-sentinel given that is not one of the
    // derivation's own wrappers. Used only in `visit` (never the root `.apply` branch, which
    // needs the contextual-function shape).
    def codecProbe(tpe: Type, arguments: List[Type]): Boolean =
      !arguments.nil && probe(instanceOf(tpe), arguments.map(instanceOf)).lay(false): term =>
        !isSentinel(term) && rootSymbol(term).lay(true)(!wrappers.has(_))

    def fullGraph: Term of typeclass[derivation] =
      // Keyed on `tpe.show`, not on the type itself. The compiler's types are NOT reliably
      // hash-consed, so two handles for the same type can miss each other in a hash lookup — and
      // here that is not benign: `visit` would emit a sibling lazy val for each, and two givens
      // of the same type in the block's scope are an ambiguous implicit, not a harmless
      // duplicate. (`locomotion`'s optic tests hit exactly this: `wisteria$1` and `wisteria$10`
      // both matching `Encodable in Protobuf`.) The pretty-print is the price of a canonical key;
      // the `=:=` fallback below covers lookups, but dedup has to be right at insertion.
      val reachable = Register[Text, Type]()
      val seen = Pool[Text]()

      // A codec (`List[T]`, …) is matched first and its element types followed, so a structural
      // element wrapped in a codec still becomes a shared sibling. Only then do we ask whether a
      // non-codec type already resolves elsewhere (skip it) or must be derived structurally (a
      // sibling). The root is always derived structurally — never probed (it would otherwise find
      // its own `derives` companion given and make the block self-reference, a lazy-val cycle).
      def visit
        ( raw: Type, isRoot: Boolean, seen: Pool[Text]^, reachable: Register[Text, Type]^ )
      :   Unit =

        val tpe = unvarying(raw.dealias)
        val key = tpe.show

        // A variant is visited as `variant & parent`, which is shown differently from the bare
        // `variant` though it may be the same type: a `::[Int]` is derived, its field `next` is
        // a `List[Int]`, and that has the variant `::[Int] & List[Int]`. Two givens for it
        // would be ambiguous, so one which is already to be derived is not derived again.
        val derived: Boolean = tpe match
          case Type.Intersection(_, _) =>
            var found = false
            reachable.each: (name, kept) => if kept =:= tpe then found = true
            found

          case _ =>
            false

        if !seen.has(key) && !derived then
          seen.add(key)
          val arguments = tpe.arguments

          // A codec is recognised by the fast `isCodec` (single contextual-function shape) or, for
          // codecs with extra capability parameters (decoders' `Factory`/`Tactic`/`Foci`), the
          // `codecProbe` fallback; either way its element types are followed so a structural
          // element wrapped in a collection still becomes a shared sibling (the recursion-through-
          // a-collection case). Only a non-codec product/sum reaches `resolvableNonStructural`,
          // which bails at the type's own `deriveGraph` (its `Reentrant` marker is assumed) so it
          // never recurses into fields. A codec the probe still cannot recognise (e.g. `Map[K, V]`
          // whose key uses a different typeclass) is simply not made a sibling here; it resolves at
          // the field site.
          if isCodec(tpe, arguments) || codecProbe(tpe, arguments)
          then arguments.each(visit(_, false, seen, reachable))
          else if isSumType(tpe) then
            if isRoot || !resolvableNonStructural(typeclassConstructor, tpe) then
              reachable(key) = tpe

              variants(tpe).each: child => visit(variantWith(child, tpe), false, seen, reachable)
          else if isProductType(tpe) then
            // A path-carrier (a specialised spine type) is always derived; else probe as before.
            val carrier = refinementMember(tpe, "VRoot").present

            if isRoot || carrier || !resolvableNonStructural(typeclassConstructor, tpe) then
              reachable(key) = tpe
              val product = productType(tpe)

              // Detection is per-type: any in-scope `Specific` for this exact type specialises its
              // spine, whether `tpe` is the root or a component reached deeper in the graph.
              val context = overrideContext(typeclassConstructor, tpe)

              fields(product).each: field =>
                val fieldType = product.memberType(field)

                context.let: context =>
                  // Spine field → specialised carrier sibling; overridden leaf → no sibling (the
                  // value comes from the given's runtime map); else a shared default sibling.
                  val childPath = context.child(field.name.s)

                  // With the paths not known, an overridden leaf cannot be told from any
                  // other, so each has its default sibling, which the override displaces as
                  // the code runs.
                  if context.keys.lay(false)(_.has(childPath)) then
                    ()
                  else if spinal(context.keys, typeclassConstructor, fieldType, childPath) then
                    visit(carrierType(fieldType, context.root, childPath), false, seen, reachable)
                  else
                    visit(fieldType, false, seen, reachable)

                . or(visit(fieldType, false, seen, reachable))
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
              case Type.Union(left, right) =>
                def branch(part: Type): Unit =
                  if !(part.dealias <:< Type[scala.Singleton])
                  then visit(part, false, seen, reachable)

                branch(left)
                branch(right)

              case _ =>
                ()

      val rootType = Type[derivation].dealias
      visit(rootType, isRoot = true, seen, reachable)

      // One given for each type reached, whose body is `self.derivedOne[tpe]`. The `field`
      // resolutions inside `derivedOne` are made when that is expanded, in the given's own scope —
      // where the sibling givens are.
      val siblings: List[(Text, Type, Definition.Val)] =
        val builder = scala.List.newBuilder[(Text, Type, Definition.Val)]
        var index = 0

        reachable.each: (key, tpe) =>
          val body = Term.TypeApply(self.select(derivedOne), tpe)
          builder += ((key, tpe, Definition.Given(("wisteria$"+index).tt, instanceOf(tpe), body)))
          index += 1

        builder.result().to(List)

      val siblingByKey: Map[Text, Definition.Val] =
        siblings.map { (key, _, definition) => key -> definition }.to[Map]

      def resolveDirect(tpe: Type): Term = Term.search(instanceOf(tpe), wrappers*) match
        case Term.Failure(explanation) => abort(explanation)
        case found                     => found

      // The sibling for `tpe`, if one was emitted: a hash lookup on the dealiased type, falling
      // back to an `=:=` scan of the (small) binding list, so a hash-consing miss can never
      // silently change which instance a lookup resolves to.
      def sibling(tpe: Type): Optional[Definition.Val] =
        val dealiased = tpe.dealias

        siblingByKey.at(dealiased.show).or:
          siblings.reap { case (_, tpe0, definition) if tpe0 =:= dealiased => definition }

      def elementInstance(tpe: Type): Term = sibling(tpe).lay(resolveDirect(tpe))(_.ref)

      val rootArguments = rootType.arguments

      def unshared: Term =
        if !isCodec(rootType, rootArguments) then resolveDirect(rootType)
        else Term.search(codecFunction(rootType, rootArguments), wrappers*) match
          case Term.Failure(explanation) =>
            abort(explanation)

          case codec =>
            Term.Apply(codec.select("apply".tt), rootArguments.map(elementInstance)*)

      val root: Term = sibling(rootType).lay(unshared)(_.ref)

      Term.Block(siblings.map[Statement](_(2)), root).narrow[typeclass[derivation]]

    // If reached only as a re-entry probe (a `Reentrant` marker for this instance is in scope),
    // bail with the sentinel the prober detects — do not build the graph.
    if Term.summon(Type.Applied(Type[Reentrant], instanceType)).present
    then Term.TypeApply(sentinel.ref, instanceType).narrow[typeclass[derivation]]
    else fullGraph


  // Wraps a homogeneous list of field results into a frozen array, summoning the `ClassTag` at
  // the expansion site (where `result` is concrete). The array is fresh and never written after
  // construction, so the `unsafeFrozen` boundary cast is sound. A frozen array's type has a
  // capture set, so it is an `Expr`, and not a `Term`.
  private def immutableArray[result: Lucid](results: List[Term of result])(using Quotes)
  :   Expr[Array[result]^{}] =

    val classTag =
      Term.summon[ClassTag[result]].or(halt(m"no ClassTag available for the result type"))

    // Two casts: the in-quote `asInstanceOf` types the expanded TREE at the frozen form
    // (transparent inline callers see the tree's type), while the outer `Expr` cast erases
    // the fresh `any.rd` the checker puts on any frozen-array-typed quote. The array is
    // fresh and never written after construction, so asserting the frozen form is sound.
    Universal.cast[Expr[Array[result]^{}]]:
      ' {
          Universal.cast[Array[result]^{}]:
            scala.Array[result](${Term.variadic[result](results)}*)(using $classTag)
        }

  // The derivation type may be an intersection `Variant & Parent` (when deriving a sum's
  // variant); resolve to the variant side. The parent of `Variant & Parent` is the sum, which has
  // no term symbol and does have `children`; everything else is the variant. (A parameterless enum
  // case is the type of a term whose *type* symbol widens to the sum, so the term test comes
  // first.)
  private def productType(tpe: Type)(using Quotes): Type = tpe.dealias match
    case Type.Intersection(left, right) =>
      if sealedType(left) then productType(right) else productType(left)

    case Type.Refinement(base, _, _) => productType(base)
    case Type.Annotated(underlying)  => productType(underlying)
    case other                       => other

  // Binds a field's type for `lambda`. A quote type pattern (`case '[field]`) rebuilds the type
  // it binds without its annotations, so a frozen-array field, `Array[Long]^{}`, would bind as
  // the bare `Array[Long]`, which the capture checker reads as mutable (#2249). This binds the
  // member type itself, dealiased beneath its annotations as the pattern dealiases it.
  private def bindField[result](product: Type, field: Symbol.Field)
    ( lambda: ([field] => Lucid[field] => result)^ )
    ( using Quotes )
  :   result =

    def canonical(tpe: Type): Type = tpe match
      case annotated @ Type.Annotated(underlying) => annotated.annotating(canonical(underlying))
      case other                                  => other.dealias

    // The member type of a term field is a value type, so it is a `Type of Any`.
    lambda[Any](Universal.cast[Type of Any](canonical(product.memberType(field))).quoted)

  // Construct a product value from its field-value terms via the primary constructor — no
  // `Mirror`, no `fromProduct`. The constructed type is `productType(derivation)` (stripping any
  // `over` carrier refinement). The class is named by its own reference, which carries its
  // *defining* prefix (e.g. the enclosing object for an inner class), giving a stable outer
  // reference that resolves even within a nested context-bound implicit search — unlike the
  // derivation's type, whose prefix can be the context-relative `this`; type arguments (generic
  // case classes) are reapplied to it. A singleton (case object / parameterless enum case) is
  // referenced directly.
  private def constructProduct[derivation: Lucid](arguments: List[Term])(using Quotes): Term =
    val tpe = productType(Type[derivation])

    tpe.termSymbol match
      case Symbol.Module(singleton) => singleton.ref
      case Symbol.Field(singleton)  => singleton.ref

      case _ => tpe.symbol match
        case Symbol.Class(symbol) =>
          Term.construct(Type.Applied(symbol.tpe, tpe.arguments*), arguments*)

        case _ =>
          halt(m"${tpe.short} is not a class")

  // Retypes the constructed plain product to `derivation`. When `derivation` is a carrier
  // refinement (`Product over Format` = `Product { type Transport = Format }`) the plain product is
  // a *supertype*, so a runtime `asInstanceOf` downcast is needed (sound: `Transport` is phantom).
  // When `derivation` is the plain product, narrowing suffices and — crucially — avoids wrapping
  // the `New` in a cast node, which makes erasure crash with "missing outer accessor" for a class
  // nested in an object/method (the `New` carries an outer pointer the cast node mishandles).
  private def castConstructed[derivation: Lucid](constructed: Term): Macro[derivation] =
    if productType(Type[derivation]) =:= Type[derivation] then constructed.narrow[derivation]
    else
      Term.TypeApply(constructed.select("asInstanceOf".tt), Type[derivation]).narrow[derivation]

  // The declared name of the resolved variant/product — the term symbol for a singleton case
  // object or parameterless enum case, otherwise the type symbol.
  private def caseName(tpe: Type)(using Quotes): Text =
    val resolved = productType(tpe)
    resolved.termSymbol.or(resolved.symbol).lay("<none>".tt)(_.name)

  private def fullCaseName(tpe: Type)(using Quotes): Text =
    val resolved = productType(tpe)
    resolved.termSymbol.or(resolved.symbol).lay("<none>".tt)(_.fullName)

  // `function.apply[types]`, ready to be applied to the term arguments. Up to Scala 3.10.1 the
  // `apply` of a polymorphic function type is a polymorphic *method* taking the term parameters;
  // from 3.10.2 it is a polymorphic method returning a function value, whose own `apply` takes
  // them. Either way the result of this method takes the term arguments directly.
  private def polyApply(function: Term, types: Type*)(using Quotes): Term =
    val typeApplied = Term.TypeApply(function.select("apply".tt), types*)

    typeApplied.tpe.widen match
      case Type.Method(_, _) => typeApplied
      case _                 => typeApplied.select("apply".tt)

  // Applies the polymorphic-function `lambda` at type `field`, passing `value` as the value
  // argument and `contextArguments` as the trailing context-function arguments. The applications
  // are beta-reduced — substituting `field` and inlining the body with concrete types, exactly as
  // the inliner does for an `inline` lambda parameter — so no residual abstract `apply` call
  // survives (whose path-dependent `#Self` parameter types would otherwise fail to reduce).
  private def applyLambda(field: Type, lambda: Term, value: Term, contextArguments: List[Term])
    ( using Quotes )
  :   Term =

    val applied = Term.Apply(polyApply(lambda, field), value).betaReduce
    Term.Apply(applied.select("apply".tt), contextArguments*).betaReduce

  // Produces the tuple of field values (each = `lambda` applied to that field with its instance,
  // default, label and index). This macro is mirror-free and does NOT construct — `build` does the
  // construction *inline* via `reflection.fromProduct(…)` using the `Mirror` threaded from the
  // caller's `summonFrom`. Keeping construction inline (and out of macro output) is what lets a
  // method-local / object-nested case class derive: `fromProduct` captures the outer pointer from
  // the surrounding frame, which a macro-emitted `New` cannot reach (erasure "missing outer
  // accessor"); and because the macro never embeds the `Mirror`, it never escapes its scope.
  def buildProduct[typeclass[_]: Lucid, derivation <: Product: Lucid](lambda: Term): Macro[Tuple] =
    val tpe = productType(Type[derivation])
    val context = overrideContext(Type[typeclass], Type[derivation])

    val arguments = fields(tpe).indexed.map[Term]: (field, ordinal) =>
      val fieldName = field.name.s

      bindField[Term](tpe, field): [field] => binding =>
        given Lucid[field] = binding
        val index: Term of Int = Term(ordinal.n0)
        val name: Term of String = Term(fieldName)
        val default: Term = '{Default(wisteria.internal.default[derivation, field]($index))}
        val label: Term = '{$name.tt.aka["label"]}
        val fieldIndex: Term = '{Universal.cast[Int & FieldIndex[field]]($index).aka["index"]}
        val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)

        sharedInstance[typeclass, field](ordinal.n0, instance): (reference, contextual) =>
          applyLambda(Type[field], lambda, reference, List(contextual, default, label, fieldIndex))

    Term.tuple(arguments)

  def contextsProduct[typeclass[_]: Lucid, derivation: Lucid, result: Lucid](lambda: Term)
    ( using Quotes )
  :   Expr[Array[result]^{}] =

    val tpe = productType(Type[derivation])
    val context = overrideContext(Type[typeclass], Type[derivation])

    val results = fields(tpe).indexed.map[Term of result]: (field, ordinal) =>
      val fieldName = field.name.s

      bindField[Term of result](tpe, field): [field] => binding =>
        given Lucid[field] = binding
        val index: Term of Int = Term(ordinal.n0)
        val name: Term of String = Term(fieldName)
        val default: Term = '{Default(wisteria.internal.default[derivation, field]($index))}
        val label: Term = '{$name.tt.aka["label"]}

        val accessor: Term of (? <: derivation -> field) =
          ' {
              (value: derivation) =>
                Universal.cast[field](Universal.cast[Product](value).productElement($index))
            }

        val dereference: Term = '{$accessor.aka["dereference"]}
        val fieldIndex: Term = '{Universal.cast[Int & FieldIndex[field]]($index).aka["index"]}
        val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)

        sharedInstance[typeclass, field](ordinal.n0, instance): (reference, contextual) =>
          val arguments = List(contextual, default, label, dereference, fieldIndex)
          applyLambda(Type[field], lambda, reference, arguments)

        . narrow[result]

    immutableArray[result](results)

  def fieldsProduct[typeclass[_]: Lucid, derivation: Lucid, result: Lucid]
    ( product: Term of derivation, lambda: Term )
    ( using Quotes )
  :   Expr[Array[result]^{}] =

    val tpe = productType(Type[derivation])
    val context = overrideContext(Type[typeclass], Type[derivation])

    val results = fields(tpe).indexed.map[Term of result]: (field, ordinal) =>
      val fieldName = field.name.s

      bindField[Term of result](tpe, field): [field] => binding =>
        given Lucid[field] = binding
        val index: Term of Int = Term(ordinal.n0)
        val name: Term of String = Term(fieldName)

        val fieldValue: Term =
          '{Universal.cast[field](Universal.cast[Product]($product).productElement($index))}

        val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)
        val contextual: Term = '{$instance.aka["contextual"]}
        val default: Term = '{Default(wisteria.internal.default[derivation, field]($index))}
        val label: Term = '{$name.tt.aka["label"]}
        val fieldIndex: Term = '{Universal.cast[Int & FieldIndex[field]]($index).aka["index"]}
        val arguments = List(contextual, default, label, fieldIndex)

        applyLambda(Type[field], lambda, fieldValue, arguments).narrow[result]

    immutableArray[result](results)

  def constructMonadic[typeclass[_]: Lucid, constructor[_]: Lucid, derivation <: Product: Lucid]
    ( bind: Term, pure: Term, lambda: Term )
  :   Macro[constructor[derivation]] =

    val tpe = productType(Type[derivation])
    val tupleType = Type[Tuple]
    val constructorTuple = Type[constructor[Tuple]]
    val derivationType = Type[derivation]
    val context = overrideContext(Type[typeclass], derivationType)

    // `pure.apply[monadic](value)`
    def applyPure(monadic: Type, value: Term): Term =
      Term.Apply(polyApply(pure, monadic), value)

    // `bind.apply[input, output](monad)(function)` — the poly `apply` is curried, so the function
    // argument is applied to the returned `Function1` via its own `apply`.
    def applyBind(input: Type, output: Type, monad: Term, function: Term): Term =
      Term.Apply(Term.Apply(polyApply(bind, input, output), monad).select("apply".tt), function)

    // Accumulate each field monadically into a (reversed) tuple, threading through `bind`:
    //   bind(acc) { tuple => bind(lambda[field](ctx)) { value => pure(value *: tuple) } }
    var accumulator: Term = applyPure(tupleType, '{EmptyTuple})

    fields(tpe).indexed.each: (field, ordinal) =>
      val fieldName = field.name.s

      bindField[Unit](tpe, field): [field] => binding =>
        given Lucid[field] = binding
        val index: Term of Int = Term(ordinal.n0)
        val name: Term of String = Term(fieldName)
        val fieldType = Type[field]

        val outer = Term.lambda(("tuple".tt, tupleType))(constructorTuple): tuple =>
          val instance = specificFieldInstance[typeclass, field](context, tpe, fieldName)
          val contextual: Term = '{$instance.aka["contextual"]}
          val default: Term = '{Default(wisteria.internal.default[derivation, field]($index))}
          val label: Term = '{$name.tt.aka["label"]}
          val fieldIndex: Term = '{Universal.cast[Int & FieldIndex[field]]($index).aka["index"]}
          val arguments = List(contextual, default, label, fieldIndex)
          val monad = applyLambda(fieldType, lambda, instance, arguments)

          val inner = Term.lambda(("value".tt, fieldType))(constructorTuple): value =>
            applyPure(tupleType, '{${value.narrow[field]} *: ${tuple.narrow[Tuple]}})

          applyBind(fieldType, tupleType, monad, inner)

        accumulator = applyBind(tupleType, tupleType, accumulator, outer)

    // Finally reverse the accumulated tuple and construct the product from its elements.
    val product = productType(derivationType)

    val finalize = Term.lambda(("tuple".tt, tupleType))(Type[constructor[derivation]]): tuple =>
      val reversed = '{${tuple.narrow[Tuple]}.reverse}

      // Extract each field from the (reversed) accumulated tuple and pass it to the constructor.
      val arguments = fields(product).indexed.map[Term]: (field, ordinal) =>
        bindField[Term](product, field): [field] => binding =>
          given Lucid[field] = binding
          val index: Term of Int = Term(ordinal.n0)
          '{Universal.cast[field]($reversed.productElement($index))}

      // Cast to `derivation` (possibly a carrier refinement) — see `castConstructed`.
      val constructed = castConstructed[derivation](constructProduct[derivation](arguments))
      applyPure(derivationType, constructed)

    applyBind(tupleType, derivationType, accumulator, finalize).narrow[constructor[derivation]]

  def typeName[derivation: Lucid]: Macro[Text] = text(caseName(Type[derivation]))
  def fullTypeName[derivation: Lucid]: Macro[Text] = text(fullCaseName(Type[derivation]))

  def variantLabels[derivation: Lucid]: Macro[List[Text]] =
    Term.list[Text](variants(Type[derivation]).map { child => text(child.name) })

  // Resolves a field's typeclass instance via an inline `summonInline` at the use site. Deferring
  // resolution to the splice site (rather than summoning it here) is what lets a recursive or
  // repeated field find a sibling synthetic given generated alongside it, instead of re-deriving.
  private def resolveField[typeclass[_]: Lucid, field: Lucid](owner: Type, fieldName: String)
    ( using Quotes )
  :   Term of typeclass[field] =

    owner.absolve match
      case '[owner] => Type.Constant(fieldName).absolve match
        case '[label] => '{wisteria.internal.sited[typeclass, field, owner, label, "field"]}

  // The typeclass instance for a field, honoring `context` (the product's override context — read
  // once per product: root type, dotted path so far, the in-scope `Specific` given reference, and
  // its keys): an override value (from the given's runtime `instances` map), a path-specialised
  // sibling (resolved at a carrier type), or — with no `Specific` — exactly `resolveField`, so the
  // common path is unchanged.
  private def specificFieldInstance[typeclass[_]: Lucid, field: Lucid]
    ( context: Optional[Override], owner: Type, fieldName: String )
  :   Macro[typeclass[field]] =

    context.lay(resolveField[typeclass, field](owner, fieldName)): context =>
      val childPath = context.child(fieldName)
      val path: Term of String = Term(childPath)
      val specific = context.specific.narrow[vicarious.Specific]
      val spine = spinal(context.keys, Type[typeclass], Type[field], childPath)

      // What the derivation uses where the path has no override: a path-specialised sibling
      // along the spine, and otherwise exactly `resolveField`.
      val derived: Term of typeclass[field] =
        if spine then
          carrierType(Type[field], context.root, childPath).absolve match
            case '[carrier] =>
              '{Universal.cast[typeclass[field]](wisteria.internal.field[typeclass, carrier])}
        else
          resolveField[typeclass, field](owner, fieldName)

      // The paths were not readable, so the map is asked as the code runs.
      def unread: Term of typeclass[field] =
        val product = productType(Type[field])
        val nested = isProductType(product) && !fields(product).nil

        if nested && !spine
        then '{wisteria.internal.beneath[typeclass[field]]($specific, $path, $derived)}
        else '{wisteria.internal.overridden[typeclass[field]]($specific, $path, $derived)}

      // Take the override's value from the given's runtime `instances` map (cast to the
      // field's type) — never re-splice its tree.
      def taken: Term of typeclass[field] =
        '{Universal.cast[typeclass[field]]($specific.instances($path))}

      context.keys.lay(unread): keys => if keys.has(childPath) then taken else derived

  // Binds a field/variant's resolved instance to a single val, so the lambda's value argument and
  // its `"contextual"` context argument share one instance instead of resolving it twice. Without
  // that sharing each use re-emits — and, absent dedup, re-derives — the whole sub-instance,
  // doubling the generated code (and anonymous classes) for every decoder- or `contexts`-style
  // derivation. `build(ref, contextual)` produces the applied term given the shared ref and its
  // `"contextual"`-tagged view; the result is wrapped in a block that introduces the val.
  private def sharedInstance[typeclass[_]: Lucid, field: Lucid]
    ( index: Int, instance: Term of (? <: typeclass[field]) )
    ( build: (Term of typeclass[field], Term) => Term )
    ( using Quotes )
  :   Term =

    val definition =
      Definition.Val(("wisteria$field$"+index).tt, Type[typeclass[field]], instance)

    val reference = definition.ref.narrow[typeclass[field]]

    Term.Block(List(definition), build(reference, '{$reference.aka["contextual"]}))

  def getDefault[product: Lucid, field: Lucid](index: Term of Int): Macro[Optional[field]] =
    val ordinal: Int = index.value.or(halt(m"the index of a field must be a constant"))
    val methodName = "$lessinit$greater$default$"+(ordinal + 1)

    // A generic product is applied to the type arguments its type fixes; one whose type leaves
    // a parameter unknown, as a sum's variant `Del[?] & Edit[Char]` might, would be a
    // partially-applied getter, so it is treated as having no default.
    val getter: Optional[Term] = Type[product].classSymbol.let: symbol =>
      symbol.companion.let: companion =>
        companion.method(methodName.tt).let: method =>
          val selection = companion.ref.select(method)

          if symbol.typeParameters.nil then selection
          else typeArguments(symbol, Type[product]).let(Term.TypeApply(selection, _*))

    // Both branches are ascribed, not bare: the macro's declared result is `Optional[field]`,
    // and the conformance check on a macro expansion dealiases opaque types on both sides,
    // but only reaches them through a `TypeRef`. A bare `'{Unset}` expands with the singleton
    // type `Unset.type`, and a bare reference to a `<init>$default$n` getter expands with its
    // term-reference type (a nullary-method `ExprType`, `@uncheckedVariance` included); either
    // hides `Optional`'s underlying type, so the expansion no longer conformed to the
    // dealiased `Optional[field]`.
    def absent: Term of Optional[field] = '{Unset: Optional[field]}

    getter.lay(absent): selection => '{${selection.narrow[field]}: Optional[field]}
