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
package locomotion

import scala.caps
import scala.collection.immutable.{List, Nil, ::}
import scala.collection.mutable as scm
import scala.quoted.{Expr, Quotes}

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

// The machinery behind `Inlinable`: expansion-time instance resolution, the
// structural generators for messages, repeated fields and oneof sums, and the
// entry macros behind `Inlinable.parsable`, `Inlinable.printable` and the
// `Protobuf.Parsable`/`Protobuf.Printable` generators. A user-written
// `Inlinable` can only be evaluated at expansion time by an in-macro staging
// compiler, which `locomotion.staged` contributes as an `Inlinable.Stager`;
// without it, such a field takes the runtime seam.
//
// `Inlinable`'s methods take and return `Term`s. Its reader and its tactic are capabilities,
// which are no `Term`'s exact topic, so each is a term known by a bound,
// `Term of (? <: ProtobufReader)`: in a quote it is a value of that bound, whose methods are
// called. What looks into types and symbols, and what builds trees, is written with Gigantism
// too. The lists of this file's own model are the stdlib's, indexed by position; a
// list which Gigantism gives or takes is native, and is converted where the two meet.
object inlining:

  // The runtime seam for a field type without an `Inlinable`: its
  // occurrences are gathered as wire values through the record loop and
  // decoded once through the field's `Decodable in Protobuf`, exactly as
  // the AST path decodes `Repeated(values)`. (A custom *nominal*
  // `Protobuf.Parsable` is a whole-message parser; field positions route
  // through `Decodable` — `Parsable.fromDecodable` bridges the other way.)
  // The seam resolves its `Decodable` with a reflection-level implicit
  // search at expansion time, crossing the capability boundary through a
  // single erasing cast — the same maneuver as wisteria's field-instance
  // engine: resolution readily finds honest capability-typed codecs, but
  // their `^{tactic, …}` types do not conform to a bare (or even `^`-typed)
  // evidence query from inside the generated parser's inline context, and a
  // `summonInline` there additionally fails to expand the blanket
  // `summonFrom` given for recursively-derived instances.
  private def seamDecode[fieldType: Lucid](wire: Term of Protobuf)(using Quotes)
  :   Term of fieldType =

    Term.search(Type[fieldType is Decodable in Protobuf]) match
      case Term.Failure(explanation) =>
        unresolved(s"no Decodable in Protobuf for ${Type[fieldType].show}: $explanation")

      case found =>
        '{$found.asInstanceOf[fieldType is Decodable in Protobuf].decoded($wire)}

  // The compiler's own account of a failed search is laid out already, and is reported as it
  // is: a `Message` would lay it out again.
  private def unresolved(explanation: String)(using quotes: Quotes): Nothing =
    quotes.reflect.report.errorAndAbort(explanation)

  // A nominal `Protobuf.Parsable` for a field type, resolved at expansion
  // time — the recursion tie: a recursive message's own alias given (a lazy
  // val) is found from inside its own definition, so nested occurrences
  // parse through the very instance being generated. Also the composition
  // point for hand-written `Parsable`s in field positions.
  private def parsableFor[fieldType: Lucid](using Quotes): Option[Term] =
    rootFor[fieldType].orElse:
      Term.summon(Type[fieldType is Protobuf.Parsable]).option.filter(!blanket(_))

  // ── The resolution ladder and field plans ──────────────────────────────
  // Every field of a message compiles to one of four plans: a builtin
  // scalar `Leaf` (read in place, last occurrence wins); a `Nested`
  // instance (a message, sum or custom leaf, parsed within its field
  // window); a `Gather` (a repeated field, appending per occurrence —
  // packed or not — into a builder); or the runtime `Seam` (occurrences
  // gathered as wire values and decoded once through the field's
  // `Decodable in Protobuf`).

  // The per-entry expansion cache: memoized staging summons, the set of
  // types whose generators are currently on the expansion stack — a
  // recursive occurrence (`Tree` with `children: List[Tree]`) must not
  // expand forever — and the instance being generated, named by its root
  // type, which a recursive occurrence of that type reads through.
  private final class Cache:
    val instances: scm.HashMap[String, Option[Inlinable]] = scm.HashMap()
    val active: scm.Set[String] = scm.Set()
    val roots: scm.HashMap[String, Term] = scm.HashMap()

  // The cache of the expansion in progress. A structural instance reached
  // through `Inlinable.parse` (or `measure`, `write`) carries no cache, so it
  // continues this one rather than starting afresh: the active set then spans
  // the whole expansion, and a mutually recursive message ties back to a
  // generator already on the stack instead of expanding forever.
  private val ongoing: scala.util.DynamicVariable[Option[Cache]] =
    scala.util.DynamicVariable(None)

  private def continued(): Cache = ongoing.value.getOrElse(Cache())

  private def within[result](cache: Cache)(generate: => result): result =
    ongoing.withValue(Some(cache))(generate)

  // A recursive occurrence of the root type reads through the instance being generated.
  private def rootFor[fieldType: Lucid](using Quotes): Option[Term] =
    val name = Type[fieldType].dealias.show.s

    ongoing.value.flatMap(_.roots.get(name))

  // Whether two types refer to the same definition.
  private def alike(left: Type, right: Type)(using Quotes): Boolean =
    left.symbol.lay(false)(symbol => right.symbol.lay(false)(_ == symbol))

  // Whether an implicit-search result is the `import codecs.direct` blanket given, which a
  // nominal lookup must not take: it would expand this very generator again for the field.
  private def blanket(term: Term)(using Quotes): Boolean = term match
    case Term.Inlined(_, body)        => blanket(body)
    case Term.Apply(function, _*)     => blanket(function)
    case Term.TypeApply(function, _*) => blanket(function)
    case Term.Block(_, result)        => blanket(result)

    case other =>
      other.symbol.lay(false): symbol =>
        symbol.name.s == "generated" && symbol.owner.let(_.reference).lay(false): owner =>
          alike(owner, Type[Protobuf.Parsable2]) || alike(owner, Type[Protobuf.Printable2])

  // Builtin scalar kinds; the natural wire code of each is `naturalCode`.
  private inline val KInt = 0
  private inline val KLong = 1
  private inline val KBoolean = 2
  private inline val KDouble = 3
  private inline val KFloat = 4
  private inline val KText = 5
  private inline val KData = 6

  private def naturalCode(kind: Int): Int = kind match
    case KDouble => 1
    case KFloat  => 5
    case KText   => 2
    case KData   => 2
    case _       => 0

  // `Data`, read off the result of `ProtobufReader.data` rather than quoted as `Type[Data]`:
  // under capture checking, a quoted `Array[Byte]^{}` unpickles as `Array[Byte]^{any.rd}`,
  // which no longer conforms to the type it was quoted from.
  private def dataType(using Quotes): Type =
    Symbol.Class.named("locomotion.ProtobufReader".tt).let(_.method("data".tt))
    . or(halt(m"ProtobufReader has no data method"))
    . result

  private def builtinKind(tpe: Type)(using Quotes): Option[Int] =
    if tpe =:= Type[Int] then Some(KInt)
    else if tpe =:= Type[Long] then Some(KLong)
    else if tpe =:= Type[Boolean] then Some(KBoolean)
    else if tpe =:= Type[Double] then Some(KDouble)
    else if tpe =:= Type[Float] then Some(KFloat)
    else if tpe =:= Type[Text] then Some(KText)
    else if tpe =:= dataType then Some(KData)
    else None

  private enum Elem:
    case Scalar(kind: Int)
    case Chunk(kind: Int)
    case Nested(instance: Inlinable, tpe: Type)
    case Runtime(parsable: Term)
    case Seam

  private enum Plan:
    case Leaf(kind: Int)
    case Nested(instance: Inlinable)
    case NestedRuntime(parsable: Term)
    case OptionalLeaf(kind: Int)
    case OptionalNested(instance: Inlinable, innerType: Type)
    case Gather(element: Elem, elementType: Type)
    // A map: each occurrence an entry message `{ key = 1; value = 2 }`, gathered into the
    // map's builder — the key a scalar, the value a scalar or a printing/parsing message.
    case MapGather(key: Elem, keyType: Type, value: Elem, valueType: Type)
    case Seam

  private def resolve[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    if builtinKind(tpe).isDefined then None else
      cache.instances.getOrElseUpdate(tpe.show.s, Inlinable.Stager.summon[field].map(unwrap))
      . orElse(structuralFor[field](cache))

  private def structuralFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    if productSupported(tpe) then Some(Inlinable.ProductInlinable[field]())
    else sumFor[field](cache)

  // A `derives`-clause carrier delegates to a structural instance; the
  // ladder works with the delegate so generator identities stay
  // recognizable.
  private def unwrap(instance: Inlinable): Inlinable = instance match
    case derived: Inlinable.ForProtobuf[?] => derived.delegate.asInstanceOf[Inlinable]
    case other                             => other

  // An `Optional[inner]` field: `inner | Unset.type`. Handled by the
  // generator itself (an absent field reads as `Unset`; a present one as
  // its inner value), so the seam's open implicit search — which cannot
  // resolve the optional instance from inside a nested inline context — is
  // never consulted.
  private def optionalInner(tpe: Type)(using Quotes): Option[Type] =
    val unset = Type[vacuous.Optional.Unset]

    tpe.dealias match
      case Type.Union(left, right) if right =:= unset => Some(left.dealias)
      case Type.Union(left, right) if left =:= unset  => Some(right.dealias)
      case _                                          => None

  // The opaque prelude `List`/`Set`/`Sequence` do not conform to `Iterable`
  // (so the `Iterable` test misses them) and their companions expose no
  // `Factory`, only a `Conversion`: each maps to its underlying stdlib
  // collection, at which a builder is summoned and whose result is cast back
  // — a no-op at erasure — mirroring breviloquence's generator.
  // A type with its capture annotations stripped: a frozen array field is `Array[T]^{}`,
  // which reflection presents as the applied type under an annotation.
  private def unannotated(tpe: Type)(using Quotes): Type = tpe.dealias match
    case Type.Annotated(inner) => unannotated(inner)
    case other                 => other

  // Whether a field is a frozen array, `Array[T]^{}`: a repeated field in the representation
  // with no cell per element — gathered into the stdlib's array builder for its element, and
  // walked by index when printed. (`Array[Byte]^{}` is `Data`, a scalar, and never reaches
  // here.)
  private def isFrozenArray(tpe: Type)(using Quotes): Boolean = unannotated(tpe) match
    case Type.Applied(constructor, element) =>
      alike(constructor, Type.untyped[proscenium.Array[Any]]) && !(element.dealias =:= Type[Byte])

    case _ =>
      false

  // A frozen array of packable scalars, whose builder is the unboxed one.
  private def isArrayType(tpe: Type)(using Quotes): Boolean =
    isFrozenArray(tpe) && (unannotated(tpe) match
      case Type.Applied(_, element) => builtinKind(element.dealias).exists(_ <= KFloat)
      case _                        => false)

  private def aliasCollectionUnderlying(tpe: Type)(using Quotes): Option[Type] =
    unannotated(tpe) match
      case Type.Applied(constructor, element) =>
        if isFrozenArray(tpe) then Some(Type.Applied(Type[scala.Array], element))
        else if alike(constructor, Type[proscenium.List[Any]])
        then Some(Type.Applied(Type[scala.collection.immutable.List], element))
        else if alike(constructor, Type[proscenium.Set[Any]])
        then Some(Type.Applied(Type[scala.collection.immutable.Set], element))
        else if alike(constructor, Type[proscenium.Sequence[Any]])
        then Some(Type.Applied(Type[scala.collection.immutable.Vector], element))
        else None

      case Type.Applied(constructor, key, value)
        if alike(constructor, Type[proscenium.Map[Any, Any]]) =>
        Some(Type.Applied(Type[scala.collection.immutable.Map], key, value))

      case _ =>
        None

  // A fresh builder for a gathered field, typed at the field's own type so
  // the per-occurrence appends and the finalizer need no cast: summoned at
  // the field type, or — for an opaque prelude alias, which has no
  // `Factory` — at its underlying stdlib collection and cast once here.
  private def newBuilder[element: Lucid, fieldType: Lucid](using Quotes)
  :   Term of scm.Builder[element, fieldType] =

    aliasCollectionUnderlying(Type[fieldType]) match
      // A map's own builder stages up through the small maps before a hash map; the hash
      // map's builder, taken directly, measured faster for a map of any size a message
      // carries. The result is a `Map`.
      case Some(Type.Applied(constructor, key, value))
        if alike(constructor, Type[scala.collection.immutable.Map[Any, Any]]) =>
        key.absolve match
          case '[k] => value.absolve match
            case '[v] =>
              ' {
                  scala.collection.immutable.HashMap.newBuilder[k, v]
                  . asInstanceOf[scm.Builder[element, fieldType]]
                }

      case Some(underlying) =>
        underlying.absolve match
          case '[stdlib] =>
            ' {
                infer[scala.collection.Factory[element, stdlib]].newBuilder
                . asInstanceOf[scm.Builder[element, fieldType]]
              }

      case None =>
        '{infer[scala.collection.Factory[element, fieldType]].newBuilder}

  private def planFor(tpe0: Type, cache: Cache)(using Quotes): Plan =
    val tpe = tpe0.dealias

    builtinKind(tpe) match
      case Some(kind) =>
        Plan.Leaf(kind)

      case None if optionalInner(tpe).isDefined =>
        val inner = optionalInner(tpe).get

        builtinKind(inner) match
          case Some(kind) =>
            Plan.OptionalLeaf(kind)

          case None =>
            // An optional collection has no inlined form on either path:
            // it stays on the seam, prelude alias or not.
            val innerIterable =
              inner <:< Type[Iterable[Any]] || aliasCollectionUnderlying(inner).isDefined

            if innerIterable then Plan.Seam else inner.absolve match
              case '[innerType] =>
                resolve[innerType](cache) match
                  case Some(instance)
                    if !instance.isInstanceOf[Inlinable.IterableInlinable[?]] &&
                      !cache.active.contains(inner.show.s) =>
                      Plan.OptionalNested(instance, inner)

                  case _ =>
                    Plan.Seam

      case None =>
        // A `Map` — stdlib or the opaque prelude alias — is an `Iterable` of
        // pairs, but its wire form is a repeated entry message: it stays on
        // the seam (`mapDecodable`). The opaque prelude `List`/`Set`/`Sequence`
        // do not conform to `Iterable`, so they are recognised by their
        // constructor.
        val isMap =
          tpe <:< Type[scala.collection.Map[?, ?]] || alike(tpe, Type[proscenium.Map[Any, Any]])

        val isAliasCollection = aliasCollectionUnderlying(tpe).isDefined

        // A map entry's key is a scalar; its value a scalar or a message with an instance.
        def entryElem(entryType: Type, message: Boolean): Option[Elem] =
          builtinKind(entryType) match
            case Some(kind) if kind <= KFloat => Some(Elem.Scalar(kind))
            case Some(kind)                   => Some(Elem.Chunk(kind))

            case None if message =>
              entryType.absolve match
                case '[entry] =>
                  resolve[entry](cache) match
                    case Some(instance)
                      if !instance.isInstanceOf[Inlinable.IterableInlinable[?]] &&
                        !cache.active.contains(entryType.show.s) =>
                        Some(Elem.Nested(instance, entryType))

                    case _ =>
                      None

            case None =>
              None

        if isMap then unannotated(tpe) match
          case Type.Applied(_, keyType0, valueType0) =>
            val keyType = keyType0.dealias
            val valueType = valueType0.dealias

            (entryElem(keyType, false), entryElem(valueType, true)) match
              case (Some(key), Some(value)) => Plan.MapGather(key, keyType, value, valueType)
              case _                        => Plan.Seam

          case _ =>
            Plan.Seam

        else if tpe <:< Type[Iterable[Any]] || isAliasCollection
        then unannotated(tpe) match
          case Type.Applied(_, arguments*) =>
            val elementType = arguments.last.dealias

            builtinKind(elementType) match
              case Some(kind) if kind <= KFloat =>
                Plan.Gather(Elem.Scalar(kind), elementType)

              case Some(kind) =>
                Plan.Gather(Elem.Chunk(kind), elementType)

              case None =>
                elementType.absolve match
                  case '[element] =>
                    resolve[element](cache) match
                      case Some(instance)
                        if !instance.isInstanceOf[Inlinable.IterableInlinable[?]] &&
                          !cache.active.contains(elementType.show.s) =>
                          Plan.Gather(Elem.Nested(instance, elementType), elementType)

                      // A recursive element would expand forever, and other
                      // shapes have no generator: each occurrence decodes
                      // through the *element's* `Decodable`, exactly the AST
                      // `listDecodable`'s per-occurrence semantics. (A
                      // custom `Packable` element would diverge here; only
                      // builtin scalars are packable today.)
                      case _ =>
                        parsableFor[element] match
                          case Some(parsable) =>
                            Plan.Gather(Elem.Runtime(parsable), elementType)

                          case None =>
                            Plan.Gather(Elem.Seam, elementType)

          case _ =>
            Plan.Seam
        else tpe.absolve match
          case '[field] =>
            resolve[field](cache) match
              case Some(instance: Inlinable.IterableInlinable[?]) => Plan.Seam

              case Some(instance) if !cache.active.contains(tpe.show.s) =>
                Plan.Nested(instance)

              // A recursive message field would expand forever, and an
              // unresolvable one has no generator: a nominal `Parsable`
              // (the recursion tie, or a hand-written instance) parses the
              // field's window in place; otherwise the seam.
              case _ =>
                parsableFor[field] match
                  case Some(parsable) => Plan.NestedRuntime(parsable)
                  case None           => Plan.Seam

  // A sealed sum qualifies when every variant is itself an inlinable case
  // class (resolved through the ladder, so custom variant instances
  // compose). Variants are numbered by declaration order, exactly as the
  // derivations encode them. Anything else — singleton variants, generic
  // sums, an unresolvable variant — degrades to the runtime seam,
  // preserving the derived semantics exactly.
  private def sumFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    sumVariants(Type[field].dealias).flatMap: variants =>
      val resolvable = variants.forall: (_, variantType) =>
        variantType.absolve match
          case '[variantType] => resolve[variantType](cache).isDefined

      if resolvable then Some(Inlinable.SumInlinable[field]()) else None

  // Whether a type is an application of a type constructor to arguments.
  private def applied(tpe: Type): Boolean = tpe match
    case Type.Applied(_, _*) => true
    case _                   => false

  // The fields of a case class, in the order of its parameters.
  private def caseFields(classSymbol: Symbol.Class)(using Quotes): List[Symbol.Field] =
    proscenium.List.iterator(classSymbol.fields).toList

  // The parameters of a class's constructor, of every clause.
  private def parameters(classSymbol: Symbol.Class)(using Quotes): List[Symbol.Field] =
    proscenium.List.iterator(classSymbol.constructor.parameters)
    . flatMap(proscenium.List.iterator(_)).toList

  // The variants of a stageable sealed sum: `(label, type)` per variant, or
  // `None` when the shape is unsupported.
  private def sumVariants(tpe: Type)(using Quotes): Option[List[(String, Type)]] =
    tpe.classSymbol.option.flatMap: classSymbol =>
      val children = proscenium.List.iterator(classSymbol.children).toList

      val variants = children.collect:
        case Symbol.Class(child) if child.caseClass => (child.name.s, child.tpe)

      val supported =
        !applied(tpe) && classSymbol.sealedClass && children.nonEmpty &&
          variants.length == children.length

      if supported then Some(variants) else None

  // The field numbers of a product's fields: an `@field(n)` annotation with
  // a literal argument, or 1-based declaration order. `None` when any
  // annotation cannot be read statically.
  private def fieldNumbersOf(classSymbol: Symbol.Class)(using Quotes): Option[List[Int]] =
    val params = parameters(classSymbol)
    val fields = caseFields(classSymbol)

    def annotationNumber(annotations: List[Term]): Option[Option[Int]] =
      annotations.filter(_.tpe <:< Type[locomotion.field]) match
        case Nil =>
          Some(None)

        case annotation :: Nil => annotation match
          case Term.Apply(_, Term.Literal(number: Int)) => Some(Some(number))
          case _                                        => None

        case _ =>
          None

    def annotations(symbol: Symbol): List[Term] =
      proscenium.List.iterator(symbol.annotations).toList

    val numbers = List.range(0, fields.length).map: index =>
      annotationNumber
        ( annotations(fields(index)) ++ params.lift(index).map(annotations(_)).getOrElse(Nil) )
      . map(_.getOrElse(index + 1))

    if numbers.exists(_.isEmpty) then None else
      val resolved = numbers.map(_.get)
      if resolved.distinct.length == resolved.length then Some(resolved) else None

  private def productSupported(tpe: Type)(using Quotes): Boolean =
    productShaped(tpe) && tpe.classSymbol.lay(false)(fieldNumbersOf(_).isDefined)

  // The shape of an inlinable message, short of its field numbers: a `@field` annotation is
  // not yet a literal application while the caller is still being typed, as it is when a
  // `Generates` is searched for, so only the generator itself reads the numbers.
  private def productShaped(tpe: Type)(using Quotes): Boolean =
    tpe.classSymbol.lay(false): classSymbol =>
      // A class which a method or a value owns is local to it.
      val local = classSymbol.owner match
        case Symbol.Method(_) | Symbol.Field(_) => true
        case _                                  => false

      classSymbol.caseClass && !local && !applied(tpe) &&
        proscenium.List.iterator(classSymbol.constructor.parameters).length == 1

  // ── The product generator ──────────────────────────────────────────────
  // Self-contained monomorphic message parsing, mirroring the AST record
  // decoder's semantics: typed local slots and seen flags, a literal
  // field-number dispatch, last-occurrence-wins scalars, per-occurrence
  // gathering (packed or unpacked) for repeated fields, declared defaults
  // then proto3 absent semantics for missing fields, direct construction.
  private[locomotion] def productBody[product: Lucid](reader: Term of (? <: ProtobufReader))
    ( using Quotes )
  :   Term of product =

    productBody[product](reader, continued())

  private def productBody[product: Lucid](reader: Term of (? <: ProtobufReader), cache: Cache)
    ( using Quotes )
  :   Term of product =

    val name = Type[product].dealias.show.s
    cache.active += name

    try productBody0[product](reader, cache) finally cache.active -= name

  // The proto3 zero value of a builtin scalar — what an absent field
  // decodes to on the AST path (`decoded(Protobuf.Absent)`). A frozen array is no `Term`'s
  // topic, so the empty `Data` is a term of no stated type.
  private def zeroValue(kind: Int)(using Quotes): Term = kind.absolve match
    case KInt     => Term(0)
    case KLong    => Term(0L)
    case KBoolean => Term(false)
    case KDouble  => Term(0.0)
    case KFloat   => Term(0.0f)
    case KText    => '{Text("")}
    case KData    => '{Array.empty[Byte]}.untyped

  private def productBody0[product: Lucid](reader: Term of (? <: ProtobufReader), cache: Cache)
    ( using Quotes )
  :   Term of product =

    val tpe = Type[product].dealias

    if !productSupported(tpe) then
      halt:
        m"""
          ${tpe.show} is not an inlinable message (a non-generic, top-level or object-nested
          case class with a single parameter list and distinct, statically readable field
          numbers); use a `Decodable in Protobuf`
        """

    val classSymbol = tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))
    val fields = caseFields(classSymbol)
    val arity = fields.length
    val fieldTypes: List[Type] = fields.map: field => tpe.memberType(field).dealias
    val numbers: List[Int] = fieldNumbersOf(classSymbol).get
    val plans: List[Plan] = fieldTypes.map(planFor(_, cache))
    val declared: List[Symbol.Field] = parameters(classSymbol)

    def body
      ( tactic: Term of (? <: Tactic[Protobuf.Error]),
        parser: Term of (? <: ProtobufParser) )
    :   Term of product =

      // A numeric leaf with no declared default needs no `seen` flag: its slot starts at the
      // proto3 zero an absent field decodes to, so the record loop can skip the store and
      // the finalizer the test.
      def declaresDefault(index: Int): Boolean = declared.lift(index).exists(_.defaulted)

      def needsSeen(index: Int): Boolean = plans(index) match
        case Plan.Leaf(kind) => kind > KFloat || declaresDefault(index)
        case _               => true

      def zero(fieldType: Type): Term =
        if fieldType =:= Type[Int] then Term(0)
        else if fieldType =:= Type[Long] then Term(0L)
        else if fieldType =:= Type[Double] then Term(0.0)
        else if fieldType =:= Type[Float] then Term(0.0f)
        else if fieldType =:= Type[Boolean] then Term(false)
        else fieldType.absolve match
          case '[fieldType] => '{null.asInstanceOf[fieldType]}

      // A slot, its definition and its reference are one value.
      val slots: List[Definition.Val] = List.range(0, arity).map: index =>
        Definition.Var(("slot"+index).tt, fieldTypes(index), zero(fieldTypes(index)))

      val seens: List[Definition.Val] = List.range(0, arity).map: index =>
        Definition.Var(("seen"+index).tt, Type[Boolean], Term(false))

      val unit: Term = '{()}

      // One scalar field read, dispatching on the tag's wire code — the
      // parser handles the natural fast path and payload-window fallback.
      def scalarRead(kind: Int, code: Term of Int): Term = kind.absolve match
        case KInt     => '{$parser.directLong($code)(using $tactic).toInt}
        case KLong    => '{$parser.directLong($code)(using $tactic)}
        case KBoolean => '{$parser.directLong($code)(using $tactic) != 0L}
        case KDouble  => '{$parser.directDouble($code)(using $tactic)}
        case KFloat   => '{$parser.directFloat($code)(using $tactic)}
        case KText    => '{Text($parser.directString($code)(using $tactic))}
        case KData    => '{$parser.directData($code)(using $tactic)}.untyped

      // One packed element read, in place within the packed run's window.
      def packedRead(kind: Int): Term = kind.absolve match
        case KInt     => '{$parser.directVarint()(using $tactic).toInt}
        case KLong    => '{$parser.directVarint()(using $tactic)}
        case KBoolean => '{$parser.directVarint()(using $tactic) != 0L}

        case KDouble =>
          '{java.lang.Double.longBitsToDouble($parser.directFixed64()(using $tactic))}

        case KFloat =>
          '{java.lang.Float.intBitsToFloat($parser.directFixed32()(using $tactic))}

      // Per-field gathering state: a typed builder for `Gather` fields, a
      // wire-value buffer for `Seam` fields.
      // The element a gathered field's builder takes: the element, or a map's entry pair.
      def gatheredType(index: Int): Option[Type] = plans(index) match
        case Plan.Gather(_, elementType) =>
          Some(elementType)

        case Plan.MapGather(_, keyType, _, valueType) =>
          Some(Type.Applied(Type[Tuple2], keyType, valueType))

        case _ =>
          None

      val builders: scala.collection.immutable.Map[Int, Definition.Val] =
        List.range(0, arity).flatMap: index =>
          gatheredType(index).map: elementType =>
            elementType.absolve match
              case '[element] => fieldTypes(index).absolve match
                case '[fieldType] =>
                  index ->
                    Definition.Val
                      ( ("builder"+index).tt,
                        Type.Applied(Type[scm.Builder], elementType, fieldTypes(index)),
                        newBuilder[element, fieldType] )

        . toMap

      val buffers: scala.collection.immutable.Map[Int, Definition.Val] =
        List.range(0, arity).flatMap: index =>
          plans(index) match
            case Plan.Seam =>
              Some:
                index ->
                  Definition.Val
                    ( ("buffer"+index).tt,
                      Type[scm.ListBuffer[Protobuf]],
                      '{scm.ListBuffer[Protobuf]()} )

            case _ =>
              None

        . toMap

      // What a field's local def does with one occurrence, read with a given wire code.
      def occurrence(index: Int, code: Term of Int): Term = plans(index) match
        case Plan.Leaf(kind) =>
          scalarRead(kind, code)

        case Plan.OptionalLeaf(kind) =>
          scalarRead(kind, code)

        case Plan.Nested(instance) =>
          fieldTypes(index).absolve match
            case '[fieldType] =>
              ' {
                  val saved = $parser.directEnterField($code)(using $tactic)

                  val result: fieldType =
                    ${ instance.asInstanceOf[Inlinable { type Self = fieldType }]
                         . parse(reader) }

                  $parser.directLeaveField(saved)(using $tactic)
                  result
                }

        case Plan.NestedRuntime(instance) =>
          fieldTypes(index).absolve match
            case '[fieldType] =>
              ' {
                  val saved = $parser.directEnterField($code)(using $tactic)

                  val result: fieldType =
                    Protobuf.Parsable.parseField[fieldType]
                      ( $instance.asInstanceOf[AnyRef], $reader.asInstanceOf[AnyRef] )

                  $parser.directLeaveField(saved)(using $tactic)
                  result
                }

        case Plan.OptionalNested(instance, innerType) =>
          innerType.absolve match
            case '[innerType] =>
              ' {
                  val saved = $parser.directEnterField($code)(using $tactic)

                  val result: innerType =
                    ${ instance.asInstanceOf[Inlinable { type Self = innerType }]
                         . parse(reader) }

                  $parser.directLeaveField(saved)(using $tactic)
                  result
                }

        case Plan.Gather(element, elementType) =>
          elementType.absolve match
            case '[element] => fieldTypes(index).absolve match
              case '[fieldType] =>
                val builder = builders(index).ref.narrow[scm.Builder[element, fieldType]]

                element match
                  case Elem.Scalar(kind) =>
                    // An array field's builder is the stdlib's unboxed one for the
                    // element: appended through its own class, not the `Builder`
                    // interface, so no element is boxed on the way in.
                    def append(item: Term): Term =
                      if isArrayType(fieldTypes(index)) then kind match
                        case KInt =>
                          ' {
                              $builder.asInstanceOf[scm.ArrayBuilder.ofInt]
                              . addOne(${item.narrow[Int]})
                            }

                        case KLong =>
                          ' {
                              $builder.asInstanceOf[scm.ArrayBuilder.ofLong]
                              . addOne(${item.narrow[Long]})
                            }

                        case KBoolean =>
                          ' {
                              $builder.asInstanceOf[scm.ArrayBuilder.ofBoolean]
                              . addOne(${item.narrow[Boolean]})
                            }

                        case KDouble =>
                          ' {
                              $builder.asInstanceOf[scm.ArrayBuilder.ofDouble]
                              . addOne(${item.narrow[Double]})
                            }

                        case _ =>
                          ' {
                              $builder.asInstanceOf[scm.ArrayBuilder.ofFloat]
                              . addOne(${item.narrow[Float]})
                            }
                      else '{$builder += ${item.narrow[element]}}

                    ' {
                        if $code == 2 && ${Term(naturalCode(kind))} != 2 then
                          val saved = $parser.directEnterField(2)(using $tactic)

                          while !$parser.directAtLimit do
                            ${append(packedRead(kind))}

                          $parser.directLeaveField(saved)(using $tactic)
                        else
                          ${append(scalarRead(kind, code))}
                      }

                  case Elem.Chunk(kind) =>
                    '{$builder += ${scalarRead(kind, code).narrow[element]}}

                  case Elem.Nested(instance0, _) =>
                    val instance =
                      instance0.asInstanceOf[Inlinable { type Self = element }]

                    ' {
                        val saved = $parser.directEnterField($code)(using $tactic)
                        val result: element = ${instance.parse(reader)}
                        $parser.directLeaveField(saved)(using $tactic)
                        $builder += result
                      }

                  case Elem.Runtime(instance) =>
                    ' {
                        val saved = $parser.directEnterField($code)(using $tactic)

                        val result: element =
                          Protobuf.Parsable.parseField[element]
                            ( $instance.asInstanceOf[AnyRef], $reader.asInstanceOf[AnyRef] )

                        $parser.directLeaveField(saved)(using $tactic)
                        $builder += result
                      }

                  case Elem.Seam =>
                    val decoded =
                      seamDecode[element]('{$parser.directWire($code)(using $tactic)})

                    '{$builder += $decoded}

        case Plan.MapGather(key, keyType, value, valueType) =>
          // One entry's field as its decoder receives it, and the value it takes when
          // the entry omits it — the zero of a scalar, the empty message of a nested.
          def entryRead(elem: Elem, tpe: Type, code: Term of Int): Term =
            elem match
              case Elem.Scalar(kind) => scalarRead(kind, code)
              case Elem.Chunk(kind)  => scalarRead(kind, code)

              case Elem.Nested(instance0, _) =>
                tpe.absolve match
                  case '[entry] =>
                    val instance = instance0.asInstanceOf[Inlinable { type Self = entry }]

                    ' {
                        val saved = $parser.directEnterField($code)(using $tactic)
                        val result: entry = ${instance.parse(reader)}
                        $parser.directLeaveField(saved)(using $tactic)
                        result
                      }

              case _ =>
                halt(m"an unreadable map entry")

          def entryAbsent(elem: Elem, tpe: Type): Term = elem match
            case Elem.Scalar(kind) => zeroValue(kind)
            case Elem.Chunk(kind)  => zeroValue(kind)

            case Elem.Nested(instance0, _) =>
              tpe.absolve match
                case '[entry] =>
                  instance0.asInstanceOf[Inlinable { type Self = entry }].absent(tactic)

            case _ =>
              halt(m"an unreadable map entry")

          keyType.absolve match
            case '[keyT] => valueType.absolve match
              case '[valueT] => fieldTypes(index).absolve match
                case '[fieldType] =>
                  val builder =
                    builders(index).ref.narrow[scm.Builder[(keyT, valueT), fieldType]]

                  ' {
                      val saved = $parser.directEnterField($code)(using $tactic)
                      var entryKey: keyT = ${entryAbsent(key, keyType).narrow[keyT]}
                      var entryValue: valueT = ${entryAbsent(value, valueType).narrow[valueT]}

                      // The entry's fields, last occurrence winning, as `mapDecodable` reads
                      // them from its field table.
                      while !$parser.directAtLimit do
                        val tag = $parser.directTag()(using $tactic)
                        val entryCode = tag & 7

                        (tag >>> 3) match
                          case 1 =>
                            entryKey = ${entryRead(key, keyType, 'entryCode).narrow[keyT]}

                          case 2 =>
                            entryValue =
                              ${entryRead(value, valueType, 'entryCode).narrow[valueT]}

                          case _ => $parser.directSkipField(entryCode)(using $tactic)

                      $parser.directLeaveField(saved)(using $tactic)
                      $builder += ((entryKey, entryValue))
                    }

        case Plan.Seam =>
          unit

      // Per-field local defs, shaped for the JIT: each field's read (or
      // per-occurrence append) is emitted once and *called* from its
      // dispatch arm.
      val readDefs: scala.collection.immutable.Map[Int, Definition.Method] =
        List.range(0, arity).flatMap: index =>
          def method(name: String, result: Type): (Int, Definition.Method) =
            index ->
              Definition.Method
                ( (name+index).tt,
                  List(("code".tt, Type[Int])).to(proscenium.List),
                  result )
                ( arguments =>
                    occurrence(index, proscenium.List.iterator(arguments).next().narrow[Int]) )

          plans(index) match
            case Plan.Leaf(_) | Plan.Nested(_) | Plan.NestedRuntime(_) | Plan.OptionalLeaf(_)
              | Plan.OptionalNested(_, _) =>
              Some(method("readField", fieldTypes(index)))

            case Plan.Gather(_, _) | Plan.MapGather(_, _, _, _) =>
              Some(method("readOccurrence", Type[Unit]))

            case Plan.Seam =>
              None

        . toMap

      // A field's dispatch arm, for an occurrence read with a given wire code. Scalars and
      // nested values overwrite their slot (last occurrence wins, as the AST accessors'
      // `single`); gathered fields append.
      def arm(index: Int, code: Term of Int): Term =
        val seen: Statement = Term.Assign(seens(index).ref, Term(true))

        val statements: List[Statement] = plans(index) match
          case Plan.Leaf(_) | Plan.Nested(_) | Plan.NestedRuntime(_) | Plan.OptionalLeaf(_)
            | Plan.OptionalNested(_, _) =>
            Term.Assign(slots(index).ref, Term.Apply(readDefs(index).ref, code)) ::
              (if needsSeen(index) then List(seen) else Nil)

          case Plan.Gather(_, _) | Plan.MapGather(_, _, _, _) =>
            List(Term.Apply(readDefs(index).ref, code), seen)

          case Plan.Seam =>
            val buffer = buffers(index).ref.narrow[scm.ListBuffer[Protobuf]]
            val gathered: Term = '{$buffer += $parser.directWire($code)(using $tactic)}
            List(gathered, seen)

        Term.Block(statements.to(proscenium.List), unit)

      // The wire codes a field is expected with: its natural encoding, and for a packable
      // scalar both the packed run and the bare value. A field read with another code, a
      // seam field, and an unknown number all take the general dispatch.
      def naturalCodes(index: Int): List[Int] = plans(index) match
        case Plan.Leaf(kind)                          => List(naturalCode(kind))
        case Plan.OptionalLeaf(kind)                  => List(naturalCode(kind))
        case Plan.Gather(Elem.Scalar(kind), _)        => List(2, naturalCode(kind)).distinct
        case Plan.Gather(Elem.Chunk(kind), _)         => List(naturalCode(kind))
        case Plan.Gather(_, _)                        => List(2)
        case Plan.Nested(_) | Plan.NestedRuntime(_)   => List(2)
        case Plan.OptionalNested(_, _)                => List(2)
        case Plan.MapGather(_, _, _, _)               => List(2)
        case Plan.Seam                                => Nil

      // The record loop: one tag per iteration. The whole tag is matched first — one dense
      // switch over the constants a well-formed message carries, each arm handing its field
      // reader the wire code it was declared with — and only another code, a seam field or
      // an unknown number reaches the dispatch on the field number.
      val step: Term =
        val tag = Definition.Val("tag".tt, Type[Int], '{$parser.directTag()(using $tactic)})
        val tagRef = tag.ref.narrow[Int]
        val code = Definition.Val("code".tt, Type[Int], '{$tagRef & 7})
        val codeRef = code.ref.narrow[Int]

        val numbered: List[Term.Case] = List.range(0, arity).map: index =>
          Term.Case(Pattern.Value(Term(numbers(index))), arm(index, codeRef))

        val skipped =
          Term.Case(Pattern.Wildcard(), '{$parser.directSkipField($codeRef)(using $tactic)})

        val general: Term =
          Term.Block
            ( List[Statement](code).to(proscenium.List),
              Term.Match('{$tagRef >>> 3}, (numbered ::: List(skipped)).to(proscenium.List)) )

        val expected: List[Term.Case] = List.range(0, arity).flatMap: index =>
          naturalCodes(index).map: wireCode =>
            // A seam field has no natural code, so none reaches here.
            Term.Case
              ( Pattern.Value(Term((numbers(index) << 3) | wireCode)),
                arm(index, Term(wireCode)) )

        val otherwise = Term.Case(Pattern.Wildcard(), general)

        Term.Block
          ( List[Statement](tag).to(proscenium.List),
            Term.Match(tagRef, (expected ::: List(otherwise)).to(proscenium.List)) )

      val loop: Term = Term.While('{!$parser.directAtLimit}, step)

      // The declared-default-then-absent expression per field. A frozen array field takes
      // its absent value directly: the default probe cannot be typed over `Array[T]^{}`
      // under capture checking (its `Optionality` loses the capture set), and the ADT path
      // decodes an absent packed field as empty regardless.
      def defaultOr(index: Int, absent: Term): Term =
        fieldTypes(index).absolve match
          case '[fieldType] =>
            val otherwise = absent.narrow[fieldType]

            if isFrozenArray(fieldTypes(index)) then otherwise else
              ' {
                  val declared = wisteria.internal.default[product, fieldType](${Term(index)})

                  if !declared.absent then declared.asInstanceOf[fieldType] else $otherwise
                }

      // What a gathered field's builder has collected.
      def collected[fieldType: Lucid](index: Int): Term of fieldType =
        '{${builders(index).ref}.asInstanceOf[scm.Builder[?, fieldType]].result()}

      def planAbsent(index: Int): Term =
        plans(index) match
          case Plan.Leaf(kind) =>
            zeroValue(kind)

          case Plan.OptionalLeaf(_) | Plan.OptionalNested(_, _) =>
            '{vacuous.Unset}

          case Plan.Nested(instance) =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                instance.asInstanceOf[Inlinable { type Self = fieldType }].absent(tactic)

          // An absent runtime-parsed message reads as an empty message —
          // `decoded(Absent)`'s all-fields-absent record.
          case Plan.NestedRuntime(instance) =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                ' {
                    val window = $parser.directEmptyWindow()

                    val result: fieldType =
                      Protobuf.Parsable.parseField[fieldType]
                        ( $instance.asInstanceOf[AnyRef], $reader.asInstanceOf[AnyRef] )

                    $parser.directRestore(window)
                    result
                  }

          case Plan.Gather(_, _) | Plan.MapGather(_, _, _, _) =>
            fieldTypes(index).absolve match
              case '[fieldType] => collected[fieldType](index)

          case Plan.Seam =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                seamDecode[fieldType]('{Protobuf.Absent})

      // Finalize each slot: missing fields take their declared default or
      // proto3 absent value; gathered fields collect their builder; seam
      // fields decode their gathered occurrences exactly as the AST path
      // decodes `Repeated(values)`.
      val finalizers: List[Term] = List.range(0, arity).map[Term]: index =>
        val seen = seens(index).ref.narrow[Boolean]

        plans(index) match
          case Plan.Leaf(_) if !needsSeen(index) =>
            unit

          case Plan.Leaf(_) | Plan.Nested(_) | Plan.NestedRuntime(_) | Plan.OptionalLeaf(_)
            | Plan.OptionalNested(_, _) =>
            Term.If
              ( '{!$seen},
                Term.Assign(slots(index).ref, defaultOr(index, planAbsent(index))),
                unit )

          case Plan.Gather(_, _) | Plan.MapGather(_, _, _, _) =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                val gathered = collected[fieldType](index)
                val otherwise = defaultOr(index, gathered).narrow[fieldType]
                Term.Assign(slots(index).ref, '{if $seen then $gathered else $otherwise})

          case Plan.Seam =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                val buffer = buffers(index).ref.narrow[scm.ListBuffer[Protobuf]]

                val absent =
                  defaultOr(index, seamDecode[fieldType]('{Protobuf.Absent})).narrow[fieldType]

                val decoded =
                  seamDecode[fieldType]
                    ( '{Protobuf.Repeated(($buffer.toList).to(proscenium.List))} )

                Term.Assign(slots(index).ref, '{if $seen then $decoded else $absent})

      // A frozen array slot reads back without its capture set, so it is reasserted at the
      // one place it leaves the parser: the record's constructor.
      val arguments: List[Term] = List.range(0, arity).map[Term]: index =>
        if isFrozenArray(fieldTypes(index)) then fieldTypes(index).absolve match
          case '[fieldType] => '{${slots(index).ref}.asInstanceOf[fieldType]}
        else slots(index).ref

      val statements: List[Statement] =
        slots ::: seens ::: List.range(0, arity).flatMap(builders.get(_)) :::
          List.range(0, arity).flatMap(buffers.get(_)) :::
          List.range(0, arity).flatMap(readDefs.get(_)) ::: loop :: finalizers

      Term.Block
        ( statements.to(proscenium.List),
          Term.construct(tpe, arguments.to(proscenium.List)*) )
      . narrow[product]

    // The parser is not bound to a local: a `val` holding the exclusive parser is an alias of
    // the reader it came from, which the separation checker then holds read-only wherever the
    // reader is used again (a nested or runtime-parsed field), and a capture-checked-only
    // module admits no `update` call through such a binding at all. Each rim call reaches the
    // parser through the reader's accessor instead — a field read the JIT hoists.
    ' {
        val tactic = infer[Tactic[Protobuf.Error]]
        ${body('tactic, '{ProtobufParser.of($reader.rawParser)})}
      }

  // A wholly-absent message — what `decoded(Protobuf.Absent)` produces on
  // the AST path: every field takes its declared default or proto3 absent
  // value.
  private[locomotion] def productAbsent[product: Lucid]
    ( tactic: Term of (? <: Tactic[Protobuf.Error]) )
    ( using Quotes )
  :   Term of product =

    val cache: Cache = Cache()
    val tpe = Type[product].dealias
    cache.active += tpe.show.s
    val classSymbol = tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))
    val fields = caseFields(classSymbol)
    val fieldTypes: List[Type] = fields.map: field => tpe.memberType(field).dealias
    val plans: List[Plan] = fieldTypes.map(planFor(_, cache))

    val values: List[Term] = List.range(0, fields.length).map[Term]: index =>
      fieldTypes(index).absolve match
        case '[fieldType] =>
          val absent: Term = plans(index).absolve match
            case Plan.Leaf(kind) =>
              zeroValue(kind)

            case Plan.Nested(instance) =>
              instance.asInstanceOf[Inlinable { type Self = fieldType }].absent(tactic)

            case Plan.OptionalLeaf(_) | Plan.OptionalNested(_, _) =>
              '{vacuous.Unset}

            case Plan.Gather(_, elementType) =>
              elementType.absolve match
                case '[element] => '{${newBuilder[element, fieldType]}.result()}

            case Plan.MapGather(_, keyType, _, valueType) =>
              keyType.absolve match
                case '[keyT] => valueType.absolve match
                  case '[valueT] => '{${newBuilder[(keyT, valueT), fieldType]}.result()}

            case Plan.Seam =>
              seamDecode[fieldType]('{Protobuf.Absent})

          val otherwise = absent.narrow[fieldType]

          ' {
              val declared = wisteria.internal.default[product, fieldType](${Term(index)})

              if !declared.absent then declared.asInstanceOf[fieldType] else $otherwise
            }

    Term.construct(tpe, values.to(proscenium.List)*).narrow[product]

  // ── The sum generator ──────────────────────────────────────────────────
  // A oneof: the whole window is scanned once — recording, for the lowest
  // variant number present, the extent of its last occurrence — then the
  // chosen occurrence is re-entered and parsed as its variant message,
  // exactly the AST disjunction's `map.contains(index + 1)` scan and
  // `Repeated(...)`'s last-occurrence payload.
  private[locomotion] def sumBody[sum: Lucid](reader: Term of (? <: ProtobufReader))(using Quotes)
  :   Term of sum =

    sumBody[sum](reader, continued())

  private def sumBody[sum: Lucid](reader: Term of (? <: ProtobufReader), cache: Cache)(using Quotes)
  :   Term of sum =

    val name = Type[sum].dealias.show.s
    cache.active += name

    try sumBody0[sum](reader, cache) finally cache.active -= name

  // The variants of an inlinable oneof.
  private def oneof[sum: Lucid](using Quotes): List[(String, Type)] =
    sumVariants(Type[sum].dealias).getOrElse:
      halt:
        m"""
          ${Type[sum].show} is not an inlinable oneof (a non-generic sealed type whose variants
          are all case classes)
        """

  private def sumBody0[sum: Lucid]
    ( reader: Term of (? <: ProtobufReader), cache: Cache )
    ( using Quotes )
  :   Term of sum =

    val variants = oneof[sum]
    val arity = variants.length

    // The chain ends in an abort: a quote of `Nothing`, which is a term of any type wanted.
    def dispatch(index: Int, chosen: Term of Int, tactic: Term of (? <: Tactic[Protobuf.Error]))
    :   Term of sum =

      if index == arity then
        '{abort(Protobuf.Error(Protobuf.Error.Reason.MissingField(0)))(using $tactic)}
      else
        variants(index)(1).absolve match
          case '[type variantType <: sum; variantType] =>
            val instance = resolve[variantType](cache).getOrElse:
              halt(m"no Inlinable for variant ${variants(index)(0)}")

            . asInstanceOf[Inlinable { type Self = variantType }]

            ' {
                if $chosen == ${Term(index + 1)} then
                  val parsed: variantType = ${instance.parse(reader)}
                  parsed
                else
                  ${dispatch(index + 1, chosen, tactic)}
              }

    ' {
        val tactic = infer[Tactic[Protobuf.Error]]
        var chosen = Int.MaxValue
        var chosenStart = 0
        var chosenEnd = 0

        // The message is buffered whole before the scan, so the chosen extent is still in
        // the buffer when the scan returns to it.
        ProtobufParser.of($reader.rawParser).directBufferWindow()(using tactic)

        while !ProtobufParser.of($reader.rawParser).directAtLimit do
          val tag = ProtobufParser.of($reader.rawParser).directTag()(using tactic)
          val number = tag >>> 3
          val saved = ProtobufParser.of($reader.rawParser).directEnterField(tag & 7)(using tactic)

          if number >= 1 && number <= ${Term(arity)} && number <= chosen then
            chosen = number
            chosenStart = ProtobufParser.of($reader.rawParser).directMark
            chosenEnd = ProtobufParser.of($reader.rawParser).directBoundary

          ProtobufParser.of($reader.rawParser).directLeaveField(saved)(using tactic)

        if chosen == Int.MaxValue
        then abort(Protobuf.Error(Protobuf.Error.Reason.MissingField(0)))(using tactic)
        else
          val outer = ProtobufParser.of($reader.rawParser).directWindow(chosenStart, chosenEnd)
          val result: sum = ${dispatch(0, 'chosen, 'tactic)}
          ProtobufParser.of($reader.rawParser).directRestore(outer)
          result
      }

  // ── The printing generators ────────────────────────────────────────────
  // The product printer follows the product parser's plans, so a message
  // prints exactly the fields it parses: a builtin scalar `Leaf` is sized
  // and written in place; a `Nested` instance that prints is measured into
  // a slot of the size table reserved before its children and written after
  // its length prefix; a `Gather` is a packed run (numeric scalars, one
  // `Len` field whose size is recorded even when empty, so the write pass
  // needs no second emptiness test), one field per element (strings, bytes,
  // printing messages), or the whole-field seam; and the `Seam` encodes the
  // field once, through its `Encodable in Protobuf`, stashing the wire value
  // between the passes. Both passes visit the fields in declaration order,
  // which is the order the derived `Encodable` writes them, so the bytes are
  // the derivation's.
  //
  // The printer and the size table are neutral carriers, reasserted at every
  // use (`ProtobufPrinter.of`, `ProtobufSizes.of`) and never bound to a
  // local, for the reason `productBody` gives for the parser.

  private def seamEncode[fieldType: Lucid](value: Term of fieldType)(using Quotes)
  :   Term of Protobuf =

    Term.search(Type[fieldType is Encodable in Protobuf]) match
      case Term.Failure(explanation) =>
        unresolved(s"no Encodable in Protobuf for ${Type[fieldType].show}: $explanation")

      case found =>
        '{$found.asInstanceOf[fieldType is Encodable in Protobuf].encoded($value)}

  // A nominal `Protobuf.Printable` for a field type — the recursion tie and
  // the composition point for hand-written printers, as `parsableFor`.
  private def printableFor[fieldType: Lucid](using Quotes): Option[Term] =
    rootFor[fieldType].orElse:
      Term.summon(Type[fieldType is Protobuf.Printable]).option.filter(!blanket(_))

  // A field's tag, known at expansion: a single literal byte for a field number up to 15 —
  // nearly every field — and a varint beyond.
  private def tagWrite(number: Int, code: Int, printer: Term of AnyRef)(using Quotes)
  :   Term of Unit =

    val tag = (number << 3) | code

    if tag < 0x80 then '{ProtobufPrinter.of($printer).byte(${Term(tag)})}
    else '{ProtobufPrinter.of($printer).varint(${Term(tag.toLong)})}

  private def wireCode(kind: Int): Int = kind match
    case KDouble        => 1
    case KFloat         => 5
    case KText | KData  => 2
    case _              => 0

  // The encoded length of a builtin scalar's payload, recording a string's.
  private def scalarSize(kind: Int, value: Term, sizes: Term of AnyRef)(using Quotes)
  :   Term of Int =

    kind.absolve match
      case KInt     => '{ProtobufPrinter.varintSize(${value.narrow[Int]}.toLong)}
      case KLong    => '{ProtobufPrinter.varintSize(${value.narrow[Long]})}
      case KBoolean => Term(1)
      case KDouble  => Term(8)
      case KFloat   => Term(4)

      case KText =>
        ' {
            val length = ProtobufSizes.of($sizes).stashText(${value.narrow[Text]}.s)
            ProtobufPrinter.varintSize(length.toLong) + length
          }

      case KData =>
        ' {
            val length = ${value.expr.asInstanceOf[Expr[Data]]}.length
            ProtobufPrinter.varintSize(length.toLong) + length
          }

  // The payload of a builtin scalar, after its tag.
  private def scalarWrite
    ( kind: Int, value: Term, printer: Term of AnyRef, sizes: Term of AnyRef )
    ( using Quotes )
  :   Term of Unit =

    kind.absolve match
      case KInt  => '{ProtobufPrinter.of($printer).varint(${value.narrow[Int]}.toLong)}
      case KLong => '{ProtobufPrinter.of($printer).varint(${value.narrow[Long]})}

      case KBoolean =>
        '{ProtobufPrinter.of($printer).varint(if ${value.narrow[Boolean]} then 1L else 0L)}

      case KDouble =>
        ' {
            ProtobufPrinter.of($printer).fixed64
              ( java.lang.Double.doubleToLongBits(${value.narrow[Double]}) )
          }

      case KFloat =>
        ' {
            ProtobufPrinter.of($printer).fixed32
              ( java.lang.Float.floatToIntBits(${value.narrow[Float]}) )
          }

      case KText =>
        '{ProtobufPrinter.of($printer).stashedText(ProtobufSizes.of($sizes))}

      case KData =>
        '{ProtobufPrinter.of($printer).chunk(${value.expr.asInstanceOf[Expr[Data]]})}

  // The elements of a gathered field, visited through an iterator by a local recursive
  // function: no lambda, so nothing is boxed and no `var` is captured.
  private def summed[element: Lucid](iterable: Term of Iterable[element])
    ( size: Term of element => Term of Int )
    ( using Quotes )
  :   Term of Int =

    ' {
        val iterator = $iterable.iterator

        def recur(total: Int): Int =
          if iterator.hasNext then
            val item = iterator.next()
            recur(total + ${size('item)})
          else
            total

        recur(0)
      }

  private def visited[element: Lucid](iterable: Term of Iterable[element])
    ( write: Term of element => Term of Unit )
    ( using Quotes )
  :   Term of Unit =

    ' {
        val iterator = $iterable.iterator

        def recur(): Unit =
          if iterator.hasNext then
            val item = iterator.next()
            ${write('item)}
            recur()

        recur()
      }

  // The same two walks over a frozen array, by index: a `readUnchecked` on a concrete element
  // type is an unboxed array load.
  private def summedArray[element: Lucid](array: Expr[Array[element]])
    ( size: Term of element => Term of Int )
    ( using Quotes )
  :   Term of Int =

    ' {
        def recur(index: Int, total: Int): Int =
          if index < $array.length
          then recur(index + 1, total + ${size('{$array.readUnchecked(index)})})
          else total

        recur(0, 0)
      }

  private def visitedArray[element: Lucid](array: Expr[Array[element]])
    ( write: Term of element => Term of Unit )
    ( using Quotes )
  :   Term of Unit =

    ' {
        def recur(index: Int): Unit =
          if index < $array.length then
            ${write('{$array.readUnchecked(index)})}
            recur(index + 1)

        recur(0)
      }

  // Whether a map entry's side has a generated printer: a scalar always, a message when its
  // instance prints.
  private def entryPrints(elem: Elem): Boolean = elem match
    case Elem.Scalar(_)           => true
    case Elem.Chunk(_)            => true
    case Elem.Nested(instance, _) => instance.prints
    case _                        => false

  // A message in a field position: its size goes into a slot reserved before its children
  // are measured, and the field is its tag, the length prefix and the body.
  private def framedSize(number: Int, body: Term of Int, sizes: Term of AnyRef)(using Quotes)
  :   Term of Int =

    ' {
        val slot = ProtobufSizes.of($sizes).reserve()
        val size = $body
        ProtobufSizes.of($sizes).set(slot, size)
        ${Term(ProtobufPrinter.tagSize(number))} + ProtobufPrinter.varintSize(size.toLong) + size
      }

  private def framedWrite
    ( number: Int, body: Term of Unit, printer: Term of AnyRef, sizes: Term of AnyRef )
    ( using Quotes )
  :   Term of Unit =

    ' {
        ${tagWrite(number, 2, printer)}
        ProtobufPrinter.of($printer).varint(ProtobufSizes.of($sizes).next().toLong)
        $body
      }

  // The product's reflected shape, shared by both passes: its fields, their types and
  // numbers, and their plans.
  private def productShape[product: Lucid](cache: Cache)(using Quotes)
  :   (List[Symbol.Field], List[Type], List[Int], List[Plan]) =

    val tpe = Type[product].dealias

    if !productSupported(tpe) then
      halt:
        m"""
          ${tpe.show} is not an inlinable message (a non-generic, top-level or object-nested
          case class with a single parameter list and distinct, statically readable field
          numbers); use an `Encodable in Protobuf`
        """

    val classSymbol = tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))
    val fields = caseFields(classSymbol)
    val fieldTypes = fields.map: field => tpe.memberType(field).dealias

    (fields, fieldTypes, fieldNumbersOf(classSymbol).get, fieldTypes.map(planFor(_, cache)))

  // Runs a generator with the product on the expansion stack, as `productBody` does.
  private def active[product: Lucid, result](cache: Cache)(generate: => result)(using Quotes)
  :   result =

    val name = Type[product].dealias.show.s
    cache.active += name
    try generate finally cache.active -= name

  private[locomotion] def productMeasure[product: Lucid]
    ( value: Term of product, sizes: Term of AnyRef )
    ( using Quotes )
  :   Term of Int =

    productMeasure[product](value, sizes, continued())

  private def productMeasure[product: Lucid]
    ( value: Term of product, sizes: Term of AnyRef, cache: Cache )
    ( using Quotes )
  :   Term of Int =

    active[product, Term of Int](cache):
      val (fields, fieldTypes, numbers, plans) = productShape[product](cache)

      val sizesOf: List[Term of Int] = List.range(0, fields.length).map: index =>
        val number = numbers(index)
        val tag = ProtobufPrinter.tagSize(number)
        val field = value.untyped.select(fields(index))

        fieldTypes(index).absolve match
          case '[fieldType] =>
            val typed = field.narrow[fieldType]

            def seam: Term of Int =
              ' {
                  val wire = ${seamEncode[fieldType](typed)}
                  ProtobufSizes.of($sizes).stash(wire)
                  ProtobufPrinter.fieldSize(${Term(number)}, wire)
                }

            def nominal: Term of Int = printableFor[fieldType] match
              case Some(printable) =>
                val body: Term of Int =
                  ' {
                      Protobuf.Printable.measureField[fieldType]
                        ( $printable.asInstanceOf[AnyRef], $typed, $sizes )
                    }

                framedSize(number, body, sizes)

              case None =>
                seam

            plans(index) match
              case Plan.Leaf(kind) =>
                '{${Term(tag)} + ${scalarSize(kind, typed, sizes)}}

              case Plan.OptionalLeaf(kind) =>
                optionalInner(fieldTypes(index)).get.absolve match
                  case '[inner] =>
                    ' {
                        if ${typed.narrow[Optional[inner]]}.absent then 0
                        else
                          ${Term(tag)} + ${scalarSize(kind, '{$typed.asInstanceOf[inner]}, sizes)}
                      }

              case Plan.Nested(instance) if instance.prints =>
                framedSize
                  ( number,
                    instance.asInstanceOf[Inlinable { type Self = fieldType }]
                    . measure(typed, sizes),
                    sizes )

              case Plan.Nested(_) | Plan.NestedRuntime(_) =>
                nominal

              case Plan.OptionalNested(instance, innerType0) if instance.prints =>
                innerType0.absolve match
                  case '[inner] =>
                    val present: Term of inner = '{$typed.asInstanceOf[inner]}

                    val framed =
                      framedSize
                        ( number,
                          instance.asInstanceOf[Inlinable { type Self = inner }]
                          . measure(present, sizes),
                          sizes )

                    '{if ${typed.narrow[Optional[inner]]}.absent then 0 else $framed}

              case Plan.Gather(element, elementType0) =>
                elementType0.absolve match
                  case '[element] =>
                    val iterable = '{$typed.asInstanceOf[Iterable[element]]}

                    // The walk over the field's elements: by index for a frozen array,
                    // through an iterator otherwise.
                    val sumOver: (Term of element => Term of Int) => Term of Int =
                      if isFrozenArray(fieldTypes(index))
                      then summedArray('{$typed.asInstanceOf[Array[element]]})
                      else summed(iterable)

                    element match
                      case Elem.Scalar(kind) =>
                        def each(item: Term of element): Term of Int = scalarSize(kind, item, sizes)
                        val runSize: Term of Int = sumOver(each)

                        ' {
                            val run = $runSize
                            ProtobufSizes.of($sizes).record(run)

                            if run == 0 then 0
                            else ${Term(tag)} + ProtobufPrinter.varintSize(run.toLong) + run
                          }

                      case Elem.Chunk(kind) =>
                        def each(item: Term of element): Term of Int =
                          '{${Term(tag)} + ${scalarSize(kind, item, sizes)}}

                        sumOver(each)

                      case Elem.Nested(instance0, _) if instance0.prints =>
                        val instance = instance0.asInstanceOf[Inlinable { type Self = element }]

                        def framed(item: Term of element): Term of Int =
                          framedSize(number, instance.measure(item, sizes), sizes)

                        sumOver(framed)

                      case Elem.Nested(_, _) | Elem.Runtime(_) | Elem.Seam =>
                        printableFor[element] match
                          case Some(printable) =>
                            def framed(item: Term of element): Term of Int =
                              val body: Term of Int =
                                ' {
                                    Protobuf.Printable.measureField[element]
                                      ( $printable.asInstanceOf[AnyRef], $item, $sizes )
                                  }

                              framedSize(number, body, sizes)

                            sumOver(framed)

                          case None =>
                            seam

              case Plan.MapGather(key, keyType, value, valueType) =>

                // One entry field's size with its tag: a scalar in place, a message framed.
                def entrySize(elem: Elem, tpe: Type, number: Int, item: Term)
                :   Option[Term of Int] =

                  elem match
                    case Elem.Scalar(kind) =>
                      Some
                        ( ' {
                              ${Term(ProtobufPrinter.tagSize(number))} +
                                ${scalarSize(kind, item, sizes)}
                            } )

                    case Elem.Chunk(kind) =>
                      Some
                        ( ' {
                              ${Term(ProtobufPrinter.tagSize(number))} +
                                ${scalarSize(kind, item, sizes)}
                            } )

                    case Elem.Nested(instance0, _) if instance0.prints =>
                      tpe.absolve match
                        case '[entry] =>
                          val instance = instance0.asInstanceOf[Inlinable { type Self = entry }]

                          Some
                            ( framedSize
                                ( number, instance.measure(item.narrow[entry], sizes), sizes ) )

                    case _ =>
                      None

                keyType.absolve match
                  case '[keyT] => valueType.absolve match
                   case '[valueT] =>
                    val entries = '{$typed.asInstanceOf[Iterable[(keyT, valueT)]]}

                    def entry(item: Term of (keyT, valueT)): Option[Term of Int] =
                      for
                        keySize   <- entrySize(key, keyType, 1, '{$item._1})
                        valueSize <- entrySize(value, valueType, 2, '{$item._2})
                      yield framedSize(number, '{$keySize + $valueSize}, sizes)

                    // Both sides print, or the whole map takes the seam.
                    if entryPrints(key) && entryPrints(value)
                    then summed(entries): item => entry(item).get
                    else seam

              // A recursive message field (`Plan.Seam` here, its parser being on the
              // stack) prints through its own nominal instance; the rest of the seam —
              // maps, typed integers, optional collections, custom types — through their
              // `Encodable`.
              case _ =>
                nominal

      sizesOf.foldLeft[Term of Int](Term(0)): (total, size) => '{$total + $size}

  private[locomotion] def productWrite[product: Lucid]
    ( value: Term of product, printer: Term of AnyRef, sizes: Term of AnyRef )
    ( using Quotes )
  :   Term of Unit =

    productWrite[product](value, printer, sizes, continued())

  private def productWrite[product: Lucid]
    ( value: Term of product, printer: Term of AnyRef, sizes: Term of AnyRef, cache: Cache )
    ( using Quotes )
  :   Term of Unit =

    active[product, Term of Unit](cache):
      val (fields, fieldTypes, numbers, plans) = productShape[product](cache)

      val writes: List[Term of Unit] = List.range(0, fields.length).map: index =>
        val number = numbers(index)
        val field = value.untyped.select(fields(index))

        fieldTypes(index).absolve match
          case '[fieldType] =>
            val typed = field.narrow[fieldType]

            def seam: Term of Unit =
              ' {
                  ProtobufPrinter.of($printer).field
                    ( ${Term(number)}, ProtobufSizes.of($sizes).unstash().asInstanceOf[Protobuf] )
                }

            def tagged(kind: Int, item: Term): Term of Unit =
              ' {
                  ${tagWrite(number, wireCode(kind), printer)}
                  ${scalarWrite(kind, item, printer, sizes)}
                }

            def nominal: Term of Unit = printableFor[fieldType] match
              case Some(printable) =>
                val body: Term of Unit =
                  ' {
                      Protobuf.Printable.writeField[fieldType]
                        ( $printable.asInstanceOf[AnyRef], $typed, $printer, $sizes )
                    }

                framedWrite(number, body, printer, sizes)

              case None =>
                seam

            plans(index) match
              case Plan.Leaf(kind) =>
                tagged(kind, typed)

              case Plan.OptionalLeaf(kind) =>
                optionalInner(fieldTypes(index)).get.absolve match
                  case '[inner] =>
                    ' {
                        if !${typed.narrow[Optional[inner]]}.absent
                        then ${tagged(kind, '{$typed.asInstanceOf[inner]})}
                      }

              case Plan.Nested(instance) if instance.prints =>
                framedWrite
                  ( number,
                    instance.asInstanceOf[Inlinable { type Self = fieldType }]
                    . write(typed, printer, sizes),
                    printer, sizes )

              case Plan.Nested(_) | Plan.NestedRuntime(_) =>
                nominal

              case Plan.OptionalNested(instance, innerType0) if instance.prints =>
                innerType0.absolve match
                  case '[inner] =>
                    val present: Term of inner = '{$typed.asInstanceOf[inner]}

                    val framed =
                      framedWrite
                        ( number,
                          instance.asInstanceOf[Inlinable { type Self = inner }]
                          . write(present, printer, sizes),
                          printer, sizes )

                    '{if !${typed.narrow[Optional[inner]]}.absent then $framed}

              case Plan.Gather(element, elementType0) =>
                elementType0.absolve match
                  case '[element] =>
                    val iterable = '{$typed.asInstanceOf[Iterable[element]]}

                    val eachOver: (Term of element => Term of Unit) => Term of Unit =
                      if isFrozenArray(fieldTypes(index))
                      then visitedArray('{$typed.asInstanceOf[Array[element]]})
                      else visited(iterable)

                    element match
                      case Elem.Scalar(kind) =>
                        def each(item: Term of element): Term of Unit =
                          scalarWrite(kind, item, printer, sizes)

                        val walk: Term of Unit = eachOver(each)

                        ' {
                            val run = ProtobufSizes.of($sizes).next()

                            if run > 0 then
                              ${tagWrite(number, 2, printer)}
                              ProtobufPrinter.of($printer).varint(run.toLong)
                              $walk
                          }

                      case Elem.Chunk(kind) =>
                        eachOver: item => tagged(kind, item)

                      case Elem.Nested(instance0, _) if instance0.prints =>
                        val instance = instance0.asInstanceOf[Inlinable { type Self = element }]

                        def framed(item: Term of element): Term of Unit =
                          framedWrite(number, instance.write(item, printer, sizes), printer, sizes)

                        eachOver(framed)

                      case Elem.Nested(_, _) | Elem.Runtime(_) | Elem.Seam =>
                        printableFor[element] match
                          case Some(printable) =>
                            def framed(item: Term of element): Term of Unit =
                              val body: Term of Unit =
                                ' {
                                    Protobuf.Printable.writeField[element]
                                      ( $printable.asInstanceOf[AnyRef], $item, $printer, $sizes )
                                  }

                              framedWrite(number, body, printer, sizes)

                            eachOver(framed)

                          case None =>
                            seam

              case Plan.MapGather(key, keyType, value, valueType) =>

                def entryWrite(elem: Elem, tpe: Type, number: Int, item: Term)
                :   Option[Term of Unit] =

                  elem match
                    case Elem.Scalar(kind) =>
                      Some
                        ( ' {
                              ${tagWrite(number, wireCode(kind), printer)}
                              ${scalarWrite(kind, item, printer, sizes)}
                            } )

                    case Elem.Chunk(kind) =>
                      Some
                        ( ' {
                              ${tagWrite(number, wireCode(kind), printer)}
                              ${scalarWrite(kind, item, printer, sizes)}
                            } )

                    case Elem.Nested(instance0, _) if instance0.prints =>
                      tpe.absolve match
                        case '[entry] =>
                          val instance = instance0.asInstanceOf[Inlinable { type Self = entry }]

                          Some
                            ( framedWrite
                                ( number, instance.write(item.narrow[entry], printer, sizes),
                                  printer, sizes ) )

                    case _ =>
                      None

                keyType.absolve match
                  case '[keyT] => valueType.absolve match
                   case '[valueT] =>
                    val entries = '{$typed.asInstanceOf[Iterable[(keyT, valueT)]]}

                    def entry(item: Term of (keyT, valueT)): Option[Term of Unit] =
                      for
                        keyWrite   <- entryWrite(key, keyType, 1, '{$item._1})
                        valueWrite <- entryWrite(value, valueType, 2, '{$item._2})
                      yield framedWrite(number, '{$keyWrite; $valueWrite}, printer, sizes)

                    if entryPrints(key) && entryPrints(value)
                    then visited(entries): item => entry(item).get
                    else seam

              // A recursive message field (`Plan.Seam` here, its parser being on the
              // stack) prints through its own nominal instance; the rest of the seam —
              // maps, typed integers, optional collections, custom types — through their
              // `Encodable`.
              case _ =>
                nominal

      Term.Block(writes.to(proscenium.List), '{()}).narrow[Unit]

  // A oneof is a message holding one field, numbered by the variant's
  // declaration order — `EncodableDerivation.disjunction`'s bytes. The
  // variants are tried in order; the last needs no test, the sum being
  // sealed.
  private[locomotion] def sumMeasure[sum: Lucid](value: Term of sum, sizes: Term of AnyRef)
    ( using Quotes )
  :   Term of Int =

    sumDispatch[sum, Int](value, continued()):
      [variant] =>
        (index: Int, instance: Inlinable { type Self = variant }, item: Term of variant) =>
          (tpe: Lucid[variant]) ?=> framedSize(index + 1, instance.measure(item, sizes), sizes)

  private[locomotion] def sumWrite[sum: Lucid]
    ( value: Term of sum, printer: Term of AnyRef, sizes: Term of AnyRef )
    ( using Quotes )
  :   Term of Unit =

    sumDispatch[sum, Unit](value, continued()):
      [variant] =>
        (index: Int, instance: Inlinable { type Self = variant }, item: Term of variant) =>
          (tpe: Lucid[variant]) ?=>
            framedWrite(index + 1, instance.write(item, printer, sizes), printer, sizes)

  private def sumDispatch[sum: Lucid, result: Lucid](value: Term of sum, cache: Cache)
    ( body: [variant] => (Int, Inlinable { type Self = variant }, Term of variant)
                         -> Lucid[variant] ?-> Term of result )
    ( using Quotes )
  :   Term of result =

    active[sum, Term of result](cache):
      val variants = oneof[sum]

      def dispatch(index: Int): Term of result =
        variants(index)(1).absolve match
          case '[type variantType <: sum; variantType] =>
            val instance = resolve[variantType](cache).getOrElse:
              halt(m"no Inlinable for variant ${variants(index)(0)}")

            if !instance.prints then
              halt(m"the Inlinable for variant ${variants(index)(0)} generates no printer")

            val typed = instance.asInstanceOf[Inlinable { type Self = variantType }]

            if index == variants.length - 1 then
              ' {
                  val variant = $value.asInstanceOf[variantType]
                  ${body[variantType](index, typed, 'variant)}
                }
            else
              ' {
                  if $value.isInstanceOf[variantType] then
                    val variant = $value.asInstanceOf[variantType]
                    ${body[variantType](index, typed, 'variant)}
                  else
                    ${dispatch(index + 1)}
                }

      dispatch(0)

  // Whether the generator builds a type's parser and printer structurally — a message or a
  // oneof of messages — which is what `import codecs.direct` offers a generated codec for. A
  // cheap shape test, so that a search under the mode stays cheap; anything else fails the
  // search, and the type takes the derived path. (A type with a user-written `Inlinable` is
  // reached through `Inlinable.parsable` and `Inlinable.printable`, as before.)
  def generates[value: Lucid](using Quotes): Term of Inlinable.Generates[value] =
    val tpe = formless(Type[value])

    val structural =
      productShaped(tpe) || sumVariants(tpe).exists: variants =>
        variants.map(_(1)).forall(productShaped(_))

    if structural then '{Inlinable.Generates[value]()}
    else halt(m"${tpe.show} has no generated codec")

  // A type with any `Form` refinement removed: a read of `Play in Protobuf` infers the
  // instance's type as `Play { type Form = Protobuf }`, whose codec is `Play`'s.
  private def formless(tpe: Type)(using Quotes): Type = tpe.dealias match
    case Type.Refinement(parent, name, _) if name.s == "Form" => formless(parent)
    case other                                                => other

  // ── The entry macros ───────────────────────────────────────────────────
  // Each generated instance is bound to a lazy `self`, so that a recursive
  // occurrence of its own type reads through it, in place.
  // The generated instance is of a class of its own, so its term is known by a bound.
  def inlinablePrintable[value: Lucid](using Quotes)
  :   Term of (? <: (value is Protobuf.Printable)) =

    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedPrintable[value]
    else tpe.absolve match
      case '[formless] =>
        '{${generatedPrintable[formless]}.asInstanceOf[value is Protobuf.Printable]}

  private def generatedPrintable[value: Lucid](using Quotes)
  :   Term of (? <: (value is Protobuf.Printable)) =

    val cache: Cache = Cache()

    val root: Inlinable = resolve[value](cache).getOrElse:
      halt:
        m"""
          no Inlinable instance for ${Type[value].show}, and it is not an inlinable message or
          oneof; use an `Encodable in Protobuf`
        """

    if root.isInstanceOf[Inlinable.IterableInlinable[?]] || !root.prints then
      halt:
        m"""
          ${Type[value].show} has no generated printer; a Protobuf message is the unit of direct
          printing
        """

    val instance = root.asInstanceOf[Inlinable { type Self = value }]
    val name = Type[value].dealias.show.s

    ' {
        lazy val self: Protobuf.Printable.Direct[value] =
          new Protobuf.Printable.Direct[value]:
            protected def measureCarrier(value0: value, sizes0: AnyRef): Int =
              $ {
                  cache.roots(name) = 'self.untyped
                  within(cache)(instance.measure('value0, 'sizes0))
                }

            protected def writeCarrier(value0: value, printer0: AnyRef, sizes0: AnyRef): Unit =
              $ {
                  cache.roots(name) = 'self.untyped
                  within(cache)(instance.write('value0, 'printer0, 'sizes0))
                }

        // Sealed per the codec-thunk pattern, as `inlinableParsable`.
        // [quote-wall] staged Printable generated inside quote
        caps.unsafe.unsafeAssumePure(self)
      }

  def inlinableParsable[value: Lucid](using Quotes)
  :   Term of (? <: (value is Protobuf.Parsable)) =

    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedParsable[value]
    else tpe.absolve match
      case '[formless] =>
        '{${generatedParsable[formless]}.asInstanceOf[value is Protobuf.Parsable]}

  private def generatedParsable[value: Lucid](using Quotes)
  :   Term of (? <: (value is Protobuf.Parsable)) =

    val cache: Cache = Cache()

    val root: Inlinable = resolve[value](cache).getOrElse:
      halt:
        m"""
          no Inlinable instance for ${Type[value].show}, and it is not an inlinable message or
          oneof; use a `Decodable in Protobuf`
        """

    if root.isInstanceOf[Inlinable.IterableInlinable[?]] then
      halt:
        m"""
          ${Type[value].show} is a collection; a Protobuf message is the unit of direct parsing
        """

    val instance = root.asInstanceOf[Inlinable { type Self = value }]
    val name = Type[value].dealias.show.s

    ' {
        lazy val self: Protobuf.Parsable.Direct[value] =
          new Protobuf.Parsable.Direct[value]:
            protected def parseCarrier(reader0: AnyRef): value =
              // The reader is never bound as a typed local: a capability
              // class cannot be quoted into a pure hole, so every use casts
              // from the neutral carrier afresh — the rim-reassertion
              // pattern, at each use.
              $ {
                  cache.roots(name) = 'self.untyped
                  within(cache)(instance.parse('{reader0.asInstanceOf[ProtobufReader]}))
                }

        // Sealed per the codec-thunk pattern: the generated body resolves its
        // capabilities where it is spliced.
        // [quote-wall] staged Parsable generated inside quote
        caps.unsafe.unsafeAssumePure(self)
      }
