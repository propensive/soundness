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
package breviloquence

import scala.caps
import scala.collection.immutable.{List, Nil}
import scala.collection.mutable as scm
import scala.quoted.Quotes

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

// The machinery behind `Inlinable`: expansion-time instance resolution, the
// structural generators for products, collections and sums, and the entry
// macros. A user-written `Inlinable`, and a sum's `Discriminable in Cbor`, can
// only be evaluated at expansion time by an in-macro staging compiler, which
// `breviloquence.staged` contributes as an `Inlinable.Stager`; without it, such
// a field takes the runtime seam, and a sum is not generated.
//
// `Inlinable`'s methods take and return `Term`s. Its reader and its tactic are capabilities,
// which are no `Term`'s exact topic, so each is a term known by a bound,
// `Term of (? <: Cbor.Reader)`: in a quote it is a value of that bound, whose methods are called.
// What looks into types and symbols, and what builds trees, is written with Gigantism too. The
// lists of this file's own model
// are the stdlib's, indexed by position; a list which Gigantism gives or takes is native, and is
// converted where the two meet.
@unexported
object inlining:

  // The runtime seam for a field type without an `Inlinable`: a nominal
  // `Parsable` (a custom instance) is called directly; anything else bridges
  // through its `Decodable in Cbor`, materializing just that field's
  // subtree. An inline method because `summonFrom` may only live in one; it
  // expands where the generated parser is spliced.
  // The reader travels as a neutral carrier and is reasserted here, at the audited point.
  inline def fieldSeam[fieldType](reader: AnyRef): fieldType =
    scala.compiletime.summonFrom:
      case parsable: (`fieldType` is Cbor.Parsable) => parsable.parse(Cbor.Reader.of(reader))

      case _ =>
        Cbor.Parsable
        . fromDecodable(scala.compiletime.summonInline[fieldType is Decodable in Cbor])
        . parse(Cbor.Reader.of(reader))

  // The seam's absent counterpart, preserving the AST path's semantics for
  // a missing key: `decoded(Cbor(Ast(Unset)))` through the bridge.
  inline def fieldSeamAbsent[fieldType](tactic: Tactic[Cbor.Error]): fieldType =
    scala.compiletime.summonFrom:
      case parsable: (`fieldType` is Cbor.Parsable) => parsable.absent()(using tactic)

      case _ =>
        Cbor.Parsable
        . fromDecodable(scala.compiletime.summonInline[fieldType is Decodable in Cbor])
        . absent()(using tactic)

  // ── The resolution ladder ──────────────────────────────────────────────
  // builtin → staged summon → structural collection/product/sum →
  // (caller's) runtime seam. The cache spans one entry expansion, so a
  // type's staging summon runs at most once however often it recurs in the
  // graph.

  // The per-entry expansion cache: memoized staging summons, and the set of
  // types whose generators are currently on the expansion stack — a
  // recursive occurrence (`Tree` with `children: List[Tree]`) must degrade
  // to the runtime seam rather than expand forever.
  private class Cache:
    val instances: scm.HashMap[String, Option[Inlinable]] = scm.HashMap()
    val active: scm.Set[String] = scm.Set()
    val roots: scm.HashMap[String, Term] = scm.HashMap()

  // A cache for generating a printer: its runtime tier resolves printers, not parsers.
  private final class PrintingCache extends Cache

  // The cache of the expansion in progress. A structural instance reached through
  // `Inlinable.parse` (or `write`) carries no cache, so it continues this one rather than
  // starting afresh: the active set then spans the whole expansion, and a mutually recursive
  // record ties back to a generator already on the stack instead of expanding forever.
  private val ongoing: scala.util.DynamicVariable[Option[Cache]] =
    scala.util.DynamicVariable(None)

  private def continued(): Cache = ongoing.value.getOrElse(Cache())

  private def within[result](cache: Cache)(generate: => result): result =
    ongoing.withValue(Some(cache))(generate)

  // A recursive occurrence of the root type reads (or writes) through the instance being
  // generated.
  private def rootFor[fieldType: Lucid](using Quotes): Option[Term] =
    val name = Type[fieldType].dealias.show.s

    ongoing.value.flatMap(_.roots.get(name))

  // Whether two types refer to the same definition.
  private def alike(left: Type, right: Type)(using Quotes): Boolean =
    left.symbol.lay(false): symbol => right.symbol.lay(false)(_ == symbol)

  // Whether an implicit-search result is the `import codecs.direct` fallback given, which a
  // nominal lookup must not take: it would expand this very generator again for the field.
  private def blanket(term: Term)(using Quotes): Boolean = term match
    case Term.Inlined(_, body)        => blanket(body)
    case Term.Apply(function, _*)     => blanket(function)
    case Term.TypeApply(function, _*) => blanket(function)
    case Term.Block(_, result)        => blanket(result)

    case other =>
      other.symbol.lay(false): symbol =>
        symbol.name.s == "generated" && symbol.owner.let(_.reference).lay(false): owner =>
          alike(owner, Type[Cbor.Parsable2]) || alike(owner, Type[Cbor.Printable2])

  // A type with any `Form` refinement removed: a read of `Play in Cbor` infers the instance's
  // type as `Play { type Form = Cbor }`, whose codec is `Play`'s.
  private def formless(tpe: Type)(using Quotes): Type = tpe.dealias match
    case Type.Refinement(parent, name, _) if name.s == "Form" => formless(parent)
    case other                                                => other

  private def resolve[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    builtinFor(tpe).orElse:
      cache.instances.getOrElseUpdate(tpe.show.s, Inlinable.Stager.summon[field].map(unwrap))
      . orElse(structuralFor[field](cache))
      . orElse(runtimeFor[field])

  // A `derives`-clause carrier delegates to a structural instance; the
  // ladder works with the delegate so generator identities stay
  // recognizable.
  private def unwrap(instance: Inlinable): Inlinable = instance match
    case derived: Inlinable.ForCbor[?] => Universal.cast[Inlinable](derived.delegate)
    case other                         => other

  // The runtime tiers, resolved with a reflection-level implicit search at
  // expansion time and called through neutral-carrier helpers (the erasing
  // cast crosses the capability boundary, as wisteria's field-instance
  // engine does): a nominal `Parsable` — the recursion tie, since a
  // recursive record's own alias given (a lazy val) is found from inside
  // its own definition — then the `Decodable` bridge. Neither
  // `summonInline` nor a `using` parameter works here: inside the generated
  // parser's inline context, the former fails to expand the blanket
  // `summonFrom` given for recursively-derived instances, and honest
  // capability-typed codecs fail to conform to the evidence query.
  private def runtimeFor[field: Lucid](using Quotes): Option[Inlinable] =
    def searched(target: Type): Option[Term] = Term.summon(target).option.filter(!blanket(_))

    ongoing.value match
      case Some(_: PrintingCache) =>
        rootFor[field].orElse(searched(Type[field is Cbor.Printable]))
        . map(NominalPrinter[field](_))
        . orElse(searched(Type[field is Encodable in Cbor]).map(EncodedPrinter[field](_)))

      case _ =>
        rootFor[field].orElse(searched(Type[field is Cbor.Parsable]))
        . map(RuntimeInlinable[field](_))
        . orElse(searched(Type[field is Decodable in Cbor]).map(DecodedInlinable[field](_)))

  // The printing counterparts of the runtime tiers: a nominal `Printable` (the recursion tie,
  // or a hand-written one), called in place, and the `Encodable` seam, whose tree is written
  // in place (an element encoding to `Unset` is written as `undefined`, as the derivation
  // writes it; a record field is handled by `productWrite`, which leaves it out).
  private final class NominalPrinter[value](printable: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[value]): Term of value =
      halt(m"a printer cannot parse")

    override def prints: Boolean = true

    override def write(value: Term of value, out: Term of AnyRef)(using Quotes, Lucid[value])
    :   Term of Unit =

      '{Cbor.Printable.writeField[value](Universal.cast[AnyRef]($printable), $value, $out)}

  private final class EncodedPrinter[value](val encodable: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[value]): Term of value =
      halt(m"a printer cannot parse")

    override def prints: Boolean = true

    override def write(value: Term of value, out: Term of AnyRef)(using Quotes, Lucid[value])
    :   Term of Unit =

      ' {
          val typed = Universal.cast[value is Encodable in Cbor]($encodable)
          Cbor.Printable.writeAst($out, Cbor.unseal(typed.encoded($value)))
        }

  private final class RuntimeInlinable[value](parsable: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[value]): Term of value =
      ' {
          Cbor.Parsable.parseField[value]
            ( Universal.cast[AnyRef]($parsable), Universal.cast[AnyRef]($reader) )
        }

    override def absent(tactic: Term of (? <: Tactic[Cbor.Error]))(using Quotes, Lucid[value])
    :   Term of value =

      '{Cbor.Parsable.absentField[value](Universal.cast[AnyRef]($parsable))(using $tactic)}

  private final class DecodedInlinable[value](decodable: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Cbor.Reader))(using Quotes, Lucid[value]): Term of value =
      '{Universal.cast[value is Decodable in Cbor]($decodable).decoded($reader.value())}

    override def absent(tactic: Term of (? <: Tactic[Cbor.Error]))(using Quotes, Lucid[value])
    :   Term of value =

      ' {
          Universal.cast[value is Decodable in Cbor]($decodable)
          . decoded(Cbor.ast(Cbor.Ast(vacuous.Unset)))
        }

  // Composition points become local defs rather than textual inlining: a
  // fully-flattened parser exceeds HotSpot's huge-method bytecode limit and
  // runs interpreted. A local def keeps each generated method
  // JIT-compilable while the call stays monomorphic and direct. Leaf
  // generators stay inline.
  private def nested[fieldType: Lucid]
    ( instance: Inlinable { type Self = fieldType }, reader: Term of (? <: Cbor.Reader) )
    ( using Quotes )
  :   Term of fieldType =

    instance match
      case _: Inlinable.ProductInlinable[?] | _: Inlinable.IterableInlinable[?]
        | _: Inlinable.SumInlinable[?] =>
        ' {
            def parseNested(): fieldType = ${instance.parse(reader)}
            parseNested()
          }

      case _ =>
        instance.parse(reader)

  // `Data`, read off the result of `Cbor.Reader.byteString` rather than quoted as
  // `Type.of[Data]`: under capture checking, a quoted `Array[Byte]^{}` unpickles as
  // `Array[Byte]^{any.rd}`, which no longer conforms to the type it was quoted from.
  private def dataType(using Quotes): Type =
    Symbol.Class.named("breviloquence.Cbor.Reader".tt).let(_.method("byteString".tt))
    . or(halt(m"Cbor.Reader has no byteString method"))
    . result

  private def builtinFor(tpe: Type)(using Quotes): Option[Inlinable] =
    if tpe =:= Type[Int] then Some(Inlinable.int)
    else if tpe =:= Type[Long] then Some(Inlinable.long)
    else if tpe =:= Type[Double] then Some(Inlinable.double)
    else if tpe =:= Type[Float] then Some(Inlinable.float)
    else if tpe =:= Type[Boolean] then Some(Inlinable.boolean)
    else if tpe =:= Type[Text] then Some(Inlinable.text)
    else if tpe =:= Type[String] then Some(Inlinable.string)
    else if tpe =:= dataType then Some(Inlinable.byteString)
    else if tpe =:= Type[Cbor] then Some(Inlinable.cbor)
    else None

  // The opaque prelude `List`/`Set`/`Sequence` map to their underlying stdlib
  // collection (used to summon a `Factory`, since the opaque companion exposes
  // only a `Conversion`, not a direct instance).
  private def aliasCollectionUnderlying(tpe: Type)(using Quotes): Option[Type] =
    tpe.dealias match
      case Type.Applied(constructor, element) =>
        if alike(constructor, Type[proscenium.List[Any]])
        // A `List` is made of cells of its own, with a `Factory` of its own, as a `Set` is.
        then Some(Type.Applied(constructor, element))
        // A `Set` is a table of its own, with a `Factory` of its own: it stands for itself.
        else if alike(constructor, Type[proscenium.Set[Any]])
        then Some(Type.Applied(constructor, element))
        // A `Sequence` is a tree of its own, with a `Factory` of its own, as the other two are.
        else if alike(constructor, Type[proscenium.Sequence[Any]])
        then Some(Type.Applied(constructor, element))
        else None

      case _ =>
        None

  private def structuralFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    // A `Map` is an `Iterable` of pairs, but its wire form is a CBOR map,
    // not an array — it stays on the seam (the AST `mapDecodable`).
    val isMap = tpe <:< Type[scala.collection.Map[?, ?]]

    // The opaque prelude `List`/`Set`/`Sequence` don't conform to `Iterable`, so
    // recognize their type constructors by symbol; each stages as an array
    // exactly like a stdlib collection (the element becomes the recursion
    // point, so `List[Tree]` inside `Tree` degrades `Tree`, not the whole list).
    val isAliasCollection = tpe match
      case Type.Applied(constructor, _*) =>
        alike(constructor, Type[proscenium.List[Any]]) ||
          alike(constructor, Type[proscenium.Set[Any]]) ||
          alike(constructor, Type[proscenium.Sequence[Any]])

      case _ =>
        false

    if !isMap && (tpe <:< Type[Iterable[Any]] || isAliasCollection) then tpe match
      case applied: Type.Applied =>
        applied.lastArgument.absolve match
          case '[element] =>
            resolve[element](cache).map: instance =>
              Inlinable.IterableInlinable[element]
                ( Universal.cast[element is Inlinable](instance) )

      case _ =>
        None
    // A recursive occurrence degrades to the runtime seam, whose
    // derivation is lazy.
    else if cache.active.contains(tpe.show.s) then None
    else if productSupported(tpe) then Some(Inlinable.ProductInlinable[field]())
    else sumFor[field](cache)

  // A sealed sum qualifies when every variant is itself an inlinable case
  // class (resolved through the ladder, so custom variant instances
  // compose) and its `Discriminable in Cbor` — obtained live through the
  // staging summon — is a `Cbor.DiscriminantKey`, whose dispatch is a
  // scan-ahead of one map entry. Anything else — singleton variants,
  // `@name` renames, an unresolvable variant, a custom discriminator —
  // degrades to the runtime seam, preserving the derived semantics exactly.
  private def sumFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    sumVariants(Type[field].dealias).flatMap: variants =>
      val resolvable = variants.forall: (_, variantType) =>
        variantType.absolve match
          case '[variantType] => resolve[variantType](cache).isDefined

      if !resolvable then None
      else Inlinable.Stager.discriminantKey[field].map: key =>
        Inlinable.SumInlinable[field](key, sumPrints(Type[field], key))

  // Whether a type is an application of a type constructor to arguments.
  private def applied(tpe: Type): Boolean = tpe match
    case Type.Applied(_, _*) => true
    case _                   => false

  // The fields of a case class, in the order of its parameters.
  private def caseFields(classSymbol: Symbol.Class)(using Quotes): List[Symbol.Field] =
    proscenium.List.iterator(classSymbol.fields).toList

  // The variants of a stageable sealed sum: `(label, type)` per variant, or
  // `None` when the shape is unsupported.
  private def sumVariants(tpe: Type)(using Quotes): Option[List[(String, Type)]] =
    tpe.classSymbol.option.flatMap: classSymbol =>
      val children = proscenium.List.iterator(classSymbol.children).toList

      val variants = children.collect:
        case Symbol.Class(child) if child.caseClass && !hasRenames(child) =>
          (child.name.s, child.tpe)

      val supported =
        !applied(tpe) && classSymbol.sealedClass && children.nonEmpty &&
          variants.length == children.length

      if supported then Some(variants) else None

  private def productSupported(tpe: Type)(using Quotes): Boolean =
    tpe.classSymbol.lay(false): classSymbol =>
      // A class which a method or a value owns is local to it.
      val local = classSymbol.owner match
        case Symbol.Method(_) | Symbol.Field(_) => true
        case _                                  => false

      classSymbol.caseClass && !local && !applied(tpe) &&
        proscenium.List.iterator(classSymbol.constructor.parameters).length == 1 &&
        !hasRenames(classSymbol)

  // `@name` renames resolve through inline machinery the structural
  // generator does not replicate; annotated records stay on the AST path.
  private def hasRenames(classSymbol: Symbol.Class)(using Quotes): Boolean =
    val parameters: List[Symbol] =
      proscenium.List.iterator(classSymbol.constructor.parameters)
      . flatMap(proscenium.List.iterator(_)).toList

    val annotated = (parameters ++ caseFields(classSymbol)).flatMap: symbol =>
      proscenium.List.iterator(symbol.annotations)

    annotated.exists: annotation => annotation.tpe <:< Type[adversaria.name[?]]

  // ── The collection generator ───────────────────────────────────────────
  // Mirrors the AST `collectionDecodable` exactly: a definite array is
  // count-driven, an indefinite one Break-terminated — with the element's
  // generated code inlined into the loop.
  private[breviloquence] def iterableBody[collection: Lucid]
    ( reader: Term of (? <: Cbor.Reader), element0: Inlinable )
    ( using Quotes )
  :   Term of collection =

    Type[collection].dealias match
      case applied: Type.Applied =>
        // The opaque prelude collections have no direct `Factory`, so build at
        // the underlying stdlib type and cast the result (a no-op at erasure).
        val factoryType: Type =
          aliasCollectionUnderlying(Type[collection]).getOrElse(Type[collection])

        applied.lastArgument.absolve match
          case '[element] => factoryType.absolve match
            case '[stdlib] =>
              val instance = Universal.cast[Inlinable { type Self = element }](element0)

              ' {
                  def parseElement(): element = ${instance.parse(reader)}
                  val factory = infer[scala.collection.Factory[element, stdlib]]
                  val builder = factory.newBuilder
                  val tactic = infer[Tactic[Cbor.Error]]
                  var remaining = CborParser.of($reader.rawParser).directOpenArray()(using tactic)
                  var run = remaining != 0

                  while run do
                    if remaining < 0 && CborParser.of($reader.rawParser).directBreak()(using tactic)
                    then run = false
                    else
                      builder += parseElement()
                      remaining -= 1
                      if remaining == 0 then run = false

                  Universal.cast[collection](builder.result())
                }

      case _ =>
        halt(m"an inlinable collection requires an applied collection type")

  // ── The product generator ──────────────────────────────────────────────
  // Self-contained monomorphic record parsing, mirroring the AST record
  // decoder's semantics: typed local slots and seen flags, literal
  // packed-word key dispatch (an opaque key resolves through the generally
  // consumed name against literal strings; unknown keys and non-text-keyed
  // entries are skipped), first occurrence read per key, declared defaults
  // then absent semantics for missing fields, direct construction.
  private[breviloquence] def productBody[product: Lucid]
    ( reader: Term of (? <: Cbor.Reader) )
    ( using Quotes )
  :   Term of product =

    productBody[product](reader, continued())

  private def productBody[product: Lucid]
    ( reader: Term of (? <: Cbor.Reader), cache: Cache )
    ( using Quotes )
  :   Term of product =

    val name = Type[product].dealias.show.s
    cache.active += name

    try productBody0[product](reader, cache) finally cache.active -= name

  private def productBody0[product: Lucid]
    ( reader: Term of (? <: Cbor.Reader), cache: Cache )
    ( using Quotes )
  :   Term of product =

    val tpe = Type[product].dealias

    if !productSupported(tpe) then
      halt:
        m"""
          ${tpe.show} is not an inlinable product (a non-generic, top-level or object-nested
          case class with a single parameter list and no `@name` renames); use a
          `Decodable in Cbor`
        """

    val classSymbol = tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))
    val fields = caseFields(classSymbol)
    val arity = fields.length
    val fieldNames: List[String] = fields.map(_.name.s)
    val fieldTypes: List[Type] = fields.map: field => tpe.memberType(field).dealias

    // Field names pack exactly as `directKeyWord` packs wire keys: 1-16
    // bytes, all 7-bit ASCII, little-endian into a low and high word.
    def packedName(index: Int): Option[(Long, Long)] =
      val name = fieldNames(index)
      val length = name.length

      val packs = length > 0 && length <= 16 && name.forall: char => char >= ' ' && char < 127

      if !packs then None else
        var low = 0L
        var high = 0L
        var position = 0

        while position < length do
          val byte = name.charAt(position).toLong & 0xFF
          if position < 8 then low |= byte << (position*8) else high |= byte << ((position - 8)*8)
          position += 1

        Some((low, high))

    val packedNames: List[Option[(Long, Long)]] = List.range(0, arity).map(packedName)

    def body
      ( tactic: Term of (? <: Tactic[Cbor.Error]),
        parser: Term of (? <: CborParser) )
    :   Term of product =

      def zero(fieldType: Type): Term =
        if fieldType =:= Type[Int] then Term(0)
        else if fieldType =:= Type[Long] then Term(0L)
        else if fieldType =:= Type[Double] then Term(0.0)
        else if fieldType =:= Type[Float] then Term(0.0f)
        else if fieldType =:= Type[Boolean] then Term(false)
        else fieldType.absolve match
          case '[fieldType] => '{Universal.cast[fieldType](null)}

      val slots: List[Definition.Val] = List.range(0, arity).map: index =>
        Definition.Var(("slot"+index).tt, fieldTypes(index), zero(fieldTypes(index)))

      val seens: List[Definition.Val] = List.range(0, arity).map: index =>
        Definition.Var(("seen"+index).tt, Type[Boolean], Term(false))

      val unit: Term = '{()}

      // Builtins read straight off the parser bound once per record,
      // skipping the Cbor.Reader rim entirely.
      def builtinDirect(tpe: Type): Option[Term] =
        if tpe =:= Type[Int] then Some('{$parser.directLong()(using $tactic).toInt})
        else if tpe =:= Type[Long] then Some('{$parser.directLong()(using $tactic)})
        else if tpe =:= Type[Double] then
          Some('{$parser.directDouble()(using $tactic)})
        else if tpe =:= Type[Float] then
          Some('{$parser.directDouble()(using $tactic).toFloat})
        else if tpe =:= Type[Boolean] then
          Some('{$parser.directBoolean()(using $tactic)})
        else if tpe =:= Type[Text] then
          Some('{$parser.directString()(using $tactic).tt})
        else if tpe =:= Type[String] then
          Some('{$parser.directString()(using $tactic)})
        else if tpe =:= dataType then
          Some('{$parser.directBytes()(using $tactic)}.untyped)
        else if tpe =:= Type[Cbor] then
          Some('{Cbor.ast($parser.value()(using $tactic))})
        else
          None

      // The absent expression per field, through the ladder.
      def fieldAbsent(index: Int): Term =
        fieldTypes(index).absolve match
          case '[fieldType] =>
            if builtinDirect(fieldTypes(index)).isDefined then
              '{Cbor.Parsable.missing[fieldType]()(using $tactic)}
            else
              resolve[fieldType](cache) match
                case Some(instance0) =>
                  Universal.cast[Inlinable { type Self = fieldType }](instance0).absent(tactic)

                case None =>
                  '{inlining.fieldSeamAbsent[fieldType]($tactic)}

      // One local def per field, shaped for the JIT: non-builtin bodies are
      // potentially large, so each is emitted once and *called* from its
      // dispatch arm.
      val readDefs: List[Definition.Method] = List.range(0, arity).map: index =>
        fieldTypes(index).absolve match
          case '[fieldType] =>
            val rhs: Term of fieldType =
              builtinDirect(fieldTypes(index)) match
                case Some(direct) =>
                  direct.narrow[fieldType]

                case None =>
                  resolve[fieldType](cache) match
                    case Some(instance0) =>
                      nested[fieldType]
                        ( Universal.cast[Inlinable { type Self = fieldType }](instance0),
                          reader )

                    case None =>
                      '{inlining.fieldSeam[fieldType](Universal.cast[AnyRef]($reader))}

            Definition.Method(("readField"+index).tt, Nil.to(proscenium.List), fieldTypes(index)):
              _ => rhs

      def arms: List[Term.Case] = List.range(0, arity).map: index =>
        val readAndMark =
          Term.Block
            ( List[Statement]
                ( Term.Assign(slots(index).ref, Term.Apply(readDefs(index).ref)),
                  Term.Assign(seens(index).ref, Term(true)) )

              . to(proscenium.List),
              unit )

        val seen = seens(index).ref.narrow[Boolean]

        // First occurrence wins, as the AST path's immutable map builder: a
        // repeat key's value is skipped.
        val rhs = Term.If('{!$seen}, readAndMark, '{$parser.directSkipValue()(using $tactic)})

        Term.Case(Pattern.Value(Term(index)), rhs)

      def fallthrough: Term.Case =
        Term.Case(Pattern.Wildcard(), '{$parser.directSkipValue()(using $tactic)})

      val remaining =
        Definition.Var("remaining".tt, Type[Int], '{$parser.directOpenMap()(using $tactic)})

      val remainingRef = remaining.ref.narrow[Int]
      val run = Definition.Var("run".tt, Type[Boolean], '{$remainingRef != 0})
      val runRef = run.ref.narrow[Boolean]
      val miss: Term of Int = Term(-1)

      def packedChainOver(wordRef: Term of Long, highRef: Term of Long)(index: Int): Term =
        if index == arity then miss
        else packedNames(index) match
          case None => packedChainOver(wordRef, highRef)(index + 1)

          case Some((lowWord, highWord)) =>
            val low: Term of Long = Term(lowWord)
            val high: Term of Long = Term(highWord)

            Term.If
              ( '{$wordRef == $low && $highRef == $high},
                Term(index),
                packedChainOver(wordRef, highRef)(index + 1) )

      // With enough fields, a perfect hash of their packed names in place of the chain.
      // `PerfectHash` takes and gives `Expr`s.
      def packedDispatch(wordRef: Term of Long, highRef: Term of Long): Term =
        val entries = scala.collection.Iterator.range(0, arity).flatMap: index =>
          packedNames(index).iterator.map { case (low, highWord) => (index, low, highWord) }

        val hashed = PerfectHash.dispatch(entries, wordRef.expr, highRef.expr, miss.expr)
        if hashed == null then packedChainOver(wordRef, highRef)(0) else hashed.nn.term

      def namedChain(name: Term of String, index: Int): Term of Int =
        if index == arity then miss
        else
          val field: Term of String = Term(fieldNames(index))
          val position: Term of Int = Term(index)
          '{if $field == $name then $position else ${namedChain(name, index + 1)}}

      // One entry step: read the key (packed fast path, general otherwise),
      // dispatch, then count the entry off. A non-text key arrives as a
      // `null` name: its entry is ignored, exactly as the AST record
      // decoder — the key is already consumed, and the unknown arm skips
      // the value.
      def step: Term =
        val word = Definition.Val("word".tt, Type[Long], '{$parser.directKeyWord()})
        val high = Definition.Val("high".tt, Type[Long], '{$parser.directKeyHigh})
        val wordRef = word.ref.narrow[Long]
        val highRef = high.ref.narrow[Long]

        val opaque: Term of Int =
          ' {
              val name = $parser.directKeyName()(using $tactic)
              if name == null then -1 else ${namedChain('{name.nn}, 0)}
            }

        val resolveStep: Term =
          Term.If
            ( '{$wordRef == Cbor.Reader.KeyOpaque},
              opaque,
              Term.Block
                ( List[Statement](high).to(proscenium.List), packedDispatch(wordRef, highRef) ) )

        val found = Definition.Val("found".tt, Type[Int], resolveStep)
        val cases = (arms ::: List(fallthrough)).to(proscenium.List)

        val entry: Term =
          Term.Block
            ( List[Statement]
                ( word,
                  Term.Block
                    ( List[Statement](found).to(proscenium.List), Term.Match(found.ref, cases) ),
                  Term.Assign(remaining.ref, '{$remainingRef - 1}) )

              . to(proscenium.List),
              Term.If('{$remainingRef == 0}, Term.Assign(run.ref, Term(false)), unit) )

        Term.If
          ( '{$remainingRef < 0 && $parser.directBreak()(using $tactic)},
            Term.Assign(run.ref, Term(false)),
            entry )

      val loop: List[Statement] =
        readDefs ::: List[Statement](remaining, run, Term.While(runRef, step))

      val absents: List[Term] = List.range(0, arity).map: index =>
        fieldTypes(index).absolve match
          case '[fieldType] =>
            val position: Term of Int = Term(index)
            val absent = fieldAbsent(index).narrow[fieldType]

            val resolveAbsent: Term =
              Term.Assign
                ( slots(index).ref,
                  ' {
                      val declared = wisteria.internal.default[product, fieldType]($position)
                      if !declared.absent then Universal.cast[fieldType](declared) else $absent
                    } )

            val seen = seens(index).ref.narrow[Boolean]
            Term.If('{!$seen}, resolveAbsent, unit)

      val construct: Term = Term.construct(tpe, slots.map(_.ref).to(proscenium.List)*)

      Term.Block((slots ::: seens ::: loop ::: absents).to(proscenium.List), construct)
      . narrow[product]

    // The parser is not bound to a local: every rim call reaches it through the reader's
    // carrier and an inline cast, the one form that is exclusive in every checking mode
    // (see `CborParser.of`).
    ' {
        val tactic = infer[Tactic[Cbor.Error]]
        ${body('tactic, '{CborParser.of($reader.rawParser)})}
      }

  // ── The sum generator ──────────────────────────────────────────────────
  // The variant is chosen by a scan-ahead of the discriminant entry (the
  // parser is left where it started), then parsed from the start of the
  // map as its product — the discriminant entry skips as an unknown key —
  // exactly the AST disjunction's `discriminate` + `delegate` semantics.
  private[breviloquence] def sumBody[sum: Lucid](reader: Term of (? <: Cbor.Reader), key: String)
    ( using Quotes )
  :   Term of sum =

    sumBody[sum](reader, key, continued())

  private def sumBody[sum: Lucid](reader: Term of (? <: Cbor.Reader), key: String, cache: Cache)
    ( using Quotes )
  :   Term of sum =

    val name = Type[sum].dealias.show.s
    cache.active += name

    try sumBody0[sum](reader, key, cache) finally cache.active -= name

  private def sumBody0[sum: Lucid](reader: Term of (? <: Cbor.Reader), key: String, cache: Cache)
    ( using Quotes )
  :   Term of sum =

    val variants = sumVariants(Type[sum].dealias).getOrElse:
      halt:
        m"""
          ${Type[sum].show} is not an inlinable sum (a non-generic sealed type whose variants
          are all case classes without `@name` renames)
        """

    val arity = variants.length

    def dispatch(index: Int, tag: Term of String): Term of sum =
      if index == arity then
        ' {
            provide[Tactic[wisteria.Variant.Error]]:
              abort(wisteria.Variant.Error[sum]($tag.tt))
          }
      else
        variants(index)(1).absolve match
          case '[type variantType <: sum; variantType] =>
            val instance = Universal.cast[Inlinable { type Self = variantType }]:
              resolve[variantType](cache).getOrElse:
                halt(m"no Inlinable for variant ${variants(index)(0)}")

            ' {
                if $tag == ${Term(variants(index)(0))} then
                  def parseVariant(): variantType = ${instance.parse(reader)}
                  parseVariant()
                else
                  ${dispatch(index + 1, tag)}
              }

    ' {
        val tactic = infer[Tactic[Cbor.Error]]
        val tag = CborParser.of($reader.rawParser).directDiscriminant(${Term(key)})(using tactic)

        if tag == null then abort(Cbor.Error(Cbor.Error.Reason.Absent))(using tactic)
        else
          val tagValue: String = tag.nn
          ${dispatch(0, 'tagValue)}
      }

  // ── The printing side ──────────────────────────────────────────────────
  // A generated printer writes into a `Producer.Bytes` exactly the bytes the derived encoding
  // writes: a record is a definite-length map with text keys in field order, leaving out a
  // field whose encoding is `Unset`; a collection a definite-length array; a sum its variant's
  // map with the discriminant entry added at the end. A field with no printer of its own is
  // encoded through its `Encodable in Cbor` and its tree written in place.

  // How a record field is printed: through an instance that writes it in place, or through its
  // `Encodable`, encoded ahead of the map's head so that a field encoding to `Unset` can be
  // left out of the count.
  private enum Printing:
    case Generated(instance: Inlinable)
    case Seam(encodable: Term)

  private def printingFor[fieldType: Lucid](cache: Cache)(using Quotes): Printing =
    resolve[fieldType](cache) match
      case Some(seam: EncodedPrinter[?])     => Printing.Seam(seam.encodable)
      case Some(instance) if instance.prints => Printing.Generated(instance)

      case _ =>
        halt(m"no Printable or Encodable in Cbor for ${Type[fieldType].show}")

  // Writes one value through its printing instance.
  private def printed[fieldType: Lucid]
    ( printing: Printing, value: Term of fieldType, out: Term of AnyRef )
  :   Macro[Unit] =

    printing match
      case Printing.Generated(instance) =>
        Universal.cast[Inlinable { type Self = fieldType }](instance).write(value, out)

      // A seam field's tree is encoded ahead of the map's head, and written by the caller.
      case Printing.Seam(encodable) =>
        ' {
            val typed = Universal.cast[fieldType is Encodable in Cbor]($encodable)
            Cbor.Printable.writeAst($out, Cbor.unseal(typed.encoded($value)))
          }

  private[breviloquence] def productWrite[product: Lucid]
    ( value: Term of product, out: Term of AnyRef )
    ( using Quotes )
  :   Term of Unit =

    productWrite[product](value, out, None, continued())

  // `discriminant`: a sum variant's key and tag, written as the map's last entry.
  private def productWrite[product: Lucid]
    ( value:        Term of product,
      out:          Term of AnyRef,
      discriminant: Option[(String, String)],
      cache:        Cache )
    ( using Quotes )
  :   Term of Unit =

    val tpe = Type[product].dealias
    val name = tpe.show.s
    cache.active += name

    try
      val classSymbol = tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))
      val fields = caseFields(classSymbol)
      val fieldTypes = fields.map(tpe.memberType(_).dealias)

      val printings: List[Printing] = fieldTypes.map: fieldType =>
        fieldType.absolve match
          case '[fieldType] => printingFor[fieldType](cache)

      def field(index: Int): Term = value.untyped.select(fields(index))

      // Each seam field's tree, encoded before the map's head so that its count is known.
      def withSeams(index: Int, encoded: List[Option[Term of Cbor.Ast]]): Term of Unit =
        if index == fields.length then writeMap(encoded.reverse)
        else fieldTypes(index).absolve match
          case '[fieldType] => printings(index) match
            case Printing.Seam(encodable) =>
              val typed = field(index).narrow[fieldType]

              ' {
                  val tree: Cbor.Ast =
                    Cbor.unseal
                      ( Universal.cast[fieldType is Encodable in Cbor]($encodable).encoded($typed) )

                  ${withSeams(index + 1, Some('tree) :: encoded)}
                }

            case _ =>
              withSeams(index + 1, None :: encoded)

      def writeMap(encoded: List[Option[Term of Cbor.Ast]]): Term of Unit =
        val fixed = encoded.count(_.isEmpty) + (if discriminant.isDefined then 1 else 0)

        val count: Term of Int = encoded.flatten.foldLeft(Term(fixed)): (total, tree) =>
          '{$total + (if Cbor.Printable.present($tree) then 1 else 0)}

        val entries: List[Term of Unit] = List.range(0, fields.length).map: index =>
          fieldTypes(index).absolve match
            case '[fieldType] =>
              val key = Term(fields(index).name.s)
              val typed = field(index).narrow[fieldType]

              encoded(index) match
                case Some(tree) =>
                  ' {
                      if Cbor.Printable.present($tree) then
                        Cbor.Printable.writeText($out, $key)
                        Cbor.Printable.writeAst($out, $tree)
                    }

                case None =>
                  ' {
                      Cbor.Printable.writeText($out, $key)
                      ${printed[fieldType](printings(index), typed, out)}
                    }

        val tail: List[Term of Unit] = discriminant.toList.map: (key, tag) =>
          ' {
              Cbor.Printable.writeText($out, ${Term(key)})
              Cbor.Printable.writeText($out, ${Term(tag)})
            }

        val head: Term of Unit = '{Cbor.Printable.writeHead($out, 5, $count)}
        Term.Block((head :: entries ++ tail).to(proscenium.List), '{()}).narrow[Unit]

      withSeams(0, Nil)

    finally cache.active -= name

  private[breviloquence] def iterableWrite[collection: Lucid]
    ( value: Term of collection, out: Term of AnyRef, element0: Inlinable )
    ( using Quotes )
  :   Term of Unit =

    Type[collection].dealias match
      case applied: Type.Applied =>
        applied.lastArgument.absolve match
          case '[element] =>
            val instance = Universal.cast[Inlinable { type Self = element }](element0)

            ' {
                // The opaque prelude collections erase to their stdlib counterparts.
                val elements = proscenium.Traversal.iterable[element]($value)
                Cbor.Printable.writeHead($out, 4, elements.size)
                def write(element: element): Unit = ${instance.write('element, out)}
                elements.foreach(write)
              }

      case _ =>
        halt(m"an inlinable collection requires an applied collection type")

  private[breviloquence] def sumWrite[sum: Lucid]
    ( value: Term of sum, out: Term of AnyRef, key: String )
    ( using Quotes )
  :   Term of Unit =

    val cache = continued()
    val variants = sumVariants(Type[sum].dealias).get

    def dispatch(index: Int): Term of Unit =
      if index == variants.length then '{()}
      else
        variants(index)(1).absolve match
          case '[type variantType <: sum; variantType] =>
            val (tag, _) = variants(index)
            val variant = '{Universal.cast[variantType]($value)}
            val written = productWrite[variantType](variant, out, Some((key, tag)), cache)

            '{if $value.isInstanceOf[variantType] then $written else ${dispatch(index + 1)}}

    dispatch(0)

  // Whether a sum's variants can all be printed with its discriminant appended: each a record,
  // none with a field of the discriminant's name, which the derived encoding would overwrite in
  // place rather than append.
  private[breviloquence] def sumPrints(tpe: Type, key: String)(using Quotes): Boolean =
    sumVariants(tpe.dealias).exists: variants =>
      variants.forall: (_, variant) =>
        productSupported(variant) && variant.classSymbol.lay(true): classSymbol =>
          !caseFields(classSymbol).exists(_.name.s == key)

  // Whether the generator builds a type's codec structurally, as a record: the condition on
  // `import codecs.direct`'s generated instances. A cheap shape test, so a search under the mode
  // stays cheap; a sum's discriminant is only known to the staging compiler, so a sum keeps the
  // derived path unless it has an instance of its own.
  def generates[value: Lucid]: Macro[Inlinable.Generates[value]] =
    val tpe = formless(Type[value])

    if productSupported(tpe) then '{Inlinable.Generates[value]()}
    else halt(m"${tpe.show} has no generated codec")

  // The generated instance is of a class of its own, so its term is known by a bound.
  def inlinablePrintable[value: Lucid]: Macro[(value is Cbor.Printable)] =
    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedPrintable[value]
    else tpe.absolve match
      case '[formless] =>
        '{Universal.cast[value is Cbor.Printable](${generatedPrintable[formless]})}

  private def generatedPrintable[value: Lucid]: Macro[(value is Cbor.Printable)] =
    val cache: Cache = PrintingCache()

    val root: Inlinable = within(cache)(resolve[value](cache)).getOrElse:
      halt:
        m"""
          no Inlinable instance for ${Type[value].show}, and it is not an inlinable product,
          collection or key-discriminated sum; use an `Encodable in Cbor`
        """

    val runtime = root.isInstanceOf[NominalPrinter[?]] || root.isInstanceOf[EncodedPrinter[?]]

    if !root.prints || runtime then
      halt(m"${Type[value].show} has no generated printer; use its `Encodable in Cbor`")

    val instance = Universal.cast[Inlinable { type Self = value }](root)
    val name = Type[value].dealias.show.s

    ' {
        lazy val self: Cbor.Printable.Direct[value] =
          new Cbor.Printable.Direct[value]:
            protected def writeCarrier(value0: value, out0: AnyRef): Unit =
              $ {
                  cache.roots(name) = 'self.untyped
                  within(cache)(instance.write('value0, 'out0))
                }

        // Sealed per the codec-thunk pattern, as `inlinableParsable`.
        // [quote-wall] generated Printable sealed inside quote
        caps.unsafe.unsafeAssumePure(self)
      }

  // ── The entry macro ────────────────────────────────────────────────────
  def inlinableParsable[value: Lucid]: Macro[(value is Cbor.Parsable)] =
    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedParsable[value]
    else tpe.absolve match
      case '[formless] =>
        '{Universal.cast[value is Cbor.Parsable](${generatedParsable[formless]})}

  private def generatedParsable[value: Lucid]: Macro[(value is Cbor.Parsable)] =
    val cache: Cache = Cache()

    val root: Inlinable = resolve[value](cache).getOrElse:
      halt:
        m"""
          no Inlinable instance for ${Type[value].show}, and it is not an inlinable product,
          collection or key-discriminated sum; use a `Decodable in Cbor`
        """

    // A runtime-tier root would find the very given under definition — an
    // infinite self-call — or add nothing over the instance it wraps.
    if root.isInstanceOf[RuntimeInlinable[?]] || root.isInstanceOf[DecodedInlinable[?]] then
      halt:
        m"""
          ${Type[value].show} has no generator of its own; use its existing instance directly
          rather than `Inlinable.parsable`
        """

    val instance = Universal.cast[Inlinable { type Self = value }](root)
    val name = Type[value].dealias.show.s

    ' {
        lazy val self: Cbor.Parsable.Direct[value] =
          new Cbor.Parsable.Direct[value]:
            protected def parseCarrier(reader0: AnyRef): value =
              // A capability class cannot be quoted into a pure hole, so
              // every use casts from the neutral carrier afresh.
              $ {
                  cache.roots(name) = 'self.untyped
                  within(cache)(instance.parse('{Universal.cast[Cbor.Reader](reader0)}))
                }

        // Sealed per the codec-thunk pattern: the generated body resolves its
        // capabilities where it is spliced.
        // [quote-wall] generated Parsable sealed inside quote
        caps.unsafe.unsafeAssumePure(self)
      }
