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
package xylophone

import scala.caps
import scala.collection.immutable.{List, Nil}
import scala.collection.mutable as scm
import scala.quoted.Quotes

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

// The machinery behind `Inlinable`: expansion-time instance resolution, the
// structural generators for products, collections and sums, and the entry
// macros. A user-written `Inlinable` can only be evaluated at expansion time by
// an in-macro staging compiler, which `xylophone.staged` contributes as an
// `Inlinable.Stager`; without it, such a field takes the runtime seam.
//
// `Inlinable`'s methods take and return `Term`s. Its reader, its tactic and its foci are
// capabilities, which are no `Term`'s exact topic, so each is a term known by a bound,
// `Term of (? <: Xml.Reader)`: in a quote it is a value of that bound, whose methods are called.
// What looks into types and symbols, and what builds trees, is written with Gigantism too, as
// is the whole of the printing side, which `Inlinable` has no part in. The lists of this
// file's own model are the
// stdlib's, indexed by position; a list which Gigantism gives or takes is native, and is
// converted where the two meet.
@unexported
object inlining:

  // The runtime seam for a field type without an `Inlinable`: the field's
  // `Xml.Parsing` instance, preferring a nominal `Parsable` in scope (a
  // custom instance, a staged sibling) over the `Xml.Field` fallback chain.
  // The generated record body binds it once per parse, so occurrence reads,
  // repeatability dispatch and absence all consult one instance — exactly
  // the derived engine's per-field instance. An inline method because
  // `summonFrom` may only live in one; it expands where the generated
  // parser is spliced.
  inline def fieldInstance[fieldType]: fieldType is Xml.Parsing =
    scala.compiletime.summonFrom:
      case parsable: (`fieldType` is Xml.Parsable) => parsable

      case _ =>
        scala.compiletime.summonInline[fieldType is Xml.Field]

  // ── The resolution ladder ──────────────────────────────────────────────
  // builtin → staged summon → structural collection/product → (caller's)
  // runtime seam. The cache spans one entry expansion, so a type's staging
  // summon runs at most once however often it recurs in the graph.

  // The per-entry expansion cache: memoized staging summons, and the set of
  // types whose generators are currently on the expansion stack — a
  // recursive occurrence (`Tree` with `children: List[Tree]`) must degrade
  // to the runtime seam rather than expand forever.
  private[xylophone] final class Cache:
    val instances: scm.HashMap[String, Option[Inlinable]] = scm.HashMap()
    val active: scm.Set[String] = scm.Set()
    val roots: scm.HashMap[String, Term] = scm.HashMap()

  // The cache of the expansion in progress. A structural instance reached through
  // `Inlinable.parse` carries no cache, so it continues this one rather than starting afresh:
  // the active set then spans the whole expansion, and a mutually recursive record ties back
  // to a generator already on the stack instead of expanding forever.
  private val ongoing: scala.util.DynamicVariable[Option[Cache]] =
    scala.util.DynamicVariable(None)

  private def continued(): Cache = ongoing.value.getOrElse(Cache())

  private def within[result](cache: Cache)(generate: => result): result =
    ongoing.withValue(Some(cache))(generate)

  // A recursive occurrence of the root type reads (or writes) through the instance being
  // generated.
  private def rootFor[fieldType: Lucid](roots: scm.HashMap[String, Term])(using Quotes)
  :   Option[Term] =

    roots.get(Type[fieldType].dealias.show.s)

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
          alike(owner, Type[Xml.Parsable2]) || alike(owner, Type[Xml.Printable2])

  // A given which is in scope, unless it is the blanket one.
  private def searched(target: Type)(using Quotes): Option[Term] =
    Term.summon(target).option.filter(!blanket(_))

  // A type with any `Form` refinement removed: a read of `Play in Xml` infers the instance's
  // type as `Play { type Form = Xml }`, whose codec is `Play`'s.
  private def formless(tpe: Type)(using Quotes): Type = tpe.dealias match
    case Type.Refinement(parent, name, _) if name.s == "Form" => formless(parent)
    case other                                                => other

  // A record that encodes as text, which the derived encoding writes as a leaf, ahead of its
  // structure; or one in a namespace, whose scopes the generator does not write.
  private def special(tpe: Type)(using Quotes): Boolean =
    val annotated = tpe.classSymbol.lay(false): classSymbol =>
      proscenium.List.iterator(classSymbol.annotations).exists(_.tpe <:< Type[Xml.xmlns])

    annotated || (tpe.absolve match
      case '[value] =>
        Term.summon(Type[value is anticipation.Encodable in Text]).present ||
          Term.summon(Type[value is Xml.Namespaced]).present)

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
    case derived: Inlinable.ForXml[?]  => Universal.cast[Inlinable](derived.delegate)
    case other                         => other

  // The runtime tiers, resolved with a reflection-level implicit search at
  // expansion time and called through neutral-carrier helpers (the erasing
  // cast crosses the capability boundary, as wisteria's field-instance
  // engine does): a nominal `Parsable` — the recursion tie, since a
  // recursive record's own alias given (a lazy val) is found from inside
  // its own definition — then the `Xml.Field` fallback chain. Neither
  // `summonInline` nor a `using` parameter works for these from inside the
  // generated parser's inline context.
  private def runtimeFor[field: Lucid](using Quotes): Option[Inlinable] =
    val root = ongoing.value.flatMap(_.roots.get(Type[field].dealias.show.s))

    root.orElse(searched(Type[field is Xml.Parsable]))
    . map(RuntimeInlinable[field](_))
    . orElse(searched(Type[field is Xml.Field]).map(RuntimeInlinable[field](_)))

  private[xylophone] final class RuntimeInlinable[value](parsing: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Xml.Reader))(using Quotes, Lucid[value]): Term of value =
      ' {
          Xml.Parsable.parseField[value]
            ( Universal.cast[AnyRef]($parsing), Universal.cast[AnyRef]($reader) )
        }

    override def absent
      ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
      ( using Quotes, Lucid[value] )
    :   Term of value =

      '{Xml.Parsable.absentField[value](Universal.cast[AnyRef]($parsing))(using $tactic, $foci)}

  private def builtinFor(tpe: Type)(using Quotes): Option[Inlinable] =
    if tpe =:= Type[Int] then Some(Inlinable.int)
    else if tpe =:= Type[Long] then Some(Inlinable.long)
    else if tpe =:= Type[Double] then Some(Inlinable.double)
    else if tpe =:= Type[Float] then Some(Inlinable.float)
    else if tpe =:= Type[Boolean] then Some(Inlinable.boolean)
    else if tpe =:= Type[Text] then Some(Inlinable.text)
    else if tpe =:= Type[String] then Some(Inlinable.string)
    else None

  // The opaque prelude `List`/`Set`/`Sequence` map to their underlying stdlib
  // collection (used to summon a `Factory`, since the opaque companion exposes
  // only a `Conversion`, not a direct instance).
  private[xylophone] def aliasCollectionUnderlying(tpe: Type)(using Quotes): Option[Type] =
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

  // Whether a type is an application of a type constructor to arguments.
  private def applied(tpe: Type): Boolean = tpe match
    case Type.Applied(_, _*) => true
    case _                   => false

  // The fields of a case class, in the order of its parameters.
  private def caseFields(classSymbol: Symbol.Class)(using Quotes): List[Symbol.Field] =
    proscenium.List.iterator(classSymbol.fields).toList

  // A `Map` is an `Iterable` of pairs, but its wire form is not repeated
  // elements of tuples — it stays on the runtime seam.
  private def dictionary(tpe: Type)(using Quotes): Boolean =
    tpe <:< Type[scala.collection.Map[?, ?]]

  private def structuralFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    if !dictionary(tpe) && (tpe <:< Type[Iterable[Any]] || aliasCollectionUnderlying(tpe).isDefined)
    then tpe match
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
  // compose) and its `Discriminable in Xml` — obtained live through the
  // staging summon — is an `Xml.DiscriminantAttribute`, whose dispatch can
  // be read straight off the open tag. Anything else — singleton variants,
  // `@name` renames, an unresolvable variant, a label-based or custom
  // discriminator — degrades to the runtime seam, preserving the derived
  // semantics exactly.
  private def sumFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    sumVariants(Type[field].dealias).flatMap: variants =>
      val resolvable = variants.forall: (_, variantType) =>
        variantType.absolve match
          case '[variantType] => resolve[variantType](cache).isDefined

      if !resolvable then None
      else
        Inlinable.Stager.discriminantAttribute[field].map: attribute =>
          Inlinable.SumInlinable[field](attribute)

  // The variants of a stageable sealed sum: `(label, type)` per variant, or
  // `None` when the shape is unsupported.
  private def sumVariants(tpe: Type)(using Quotes): Option[List[(String, Type)]] =
    tpe.classSymbol.option.flatMap: classSymbol =>
      val children = proscenium.List.iterator(classSymbol.children).toList

      val variants = children.collect:
        case Symbol.Class(child) if child.caseClass && !hasAnnotations(child) =>
          (child.name.s, child.tpe)

      val supported =
        !applied(tpe) && classSymbol.sealedClass && children.nonEmpty &&
          variants.length == children.length

      if supported then Some(variants) else None

  private[xylophone] def productSupported(tpe: Type)(using Quotes): Boolean =
    tpe.classSymbol.lay(false): classSymbol =>
      // A class which a method or a value owns is local to it.
      val local = classSymbol.owner match
        case Symbol.Method(_) | Symbol.Field(_) => true
        case _                                  => false

      classSymbol.caseClass && !local && !applied(tpe) &&
        proscenium.List.iterator(classSymbol.constructor.parameters).length == 1 &&
        !hasAnnotations(classSymbol)

  // `@name` renames resolve through inline machinery the structural
  // generator does not replicate, and `@attribute` fields fill from the
  // open tag rather than a child element; annotated records stay on
  // `staged`.
  private def hasAnnotations(classSymbol: Symbol.Class)(using Quotes): Boolean =
    val parameters: List[Symbol] =
      proscenium.List.iterator(classSymbol.constructor.parameters)
      . flatMap(proscenium.List.iterator(_)).toList

    val annotated = (parameters ++ caseFields(classSymbol)).flatMap: symbol =>
      proscenium.List.iterator(symbol.annotations)

    annotated.exists: annotation =>
      annotation.tpe <:< Type[adversaria.name[?]] || annotation.tpe <:< Type[Xml.attribute]

  // The element type of an applied collection type, and the type at which its `Factory` is
  // summoned: the opaque prelude collections have none, so they are built at the underlying
  // stdlib type and the result cast (a no-op at erasure).
  private def collectionOf(tpe: Type)(using Quotes): (Type, Type) = tpe.dealias match
    case applied: Type.Applied =>
      (applied.lastArgument, aliasCollectionUnderlying(tpe).getOrElse(tpe))

    case _ =>
      halt(m"an inlinable collection requires an applied collection type")

  // ── The collection generator ───────────────────────────────────────────
  // A single element read as a collection: one element — the runtime
  // `Xml.Parsable.iterable`'s single-element behavior. In field position the
  // product generator never calls this: it gathers each same-name
  // occurrence directly (see `fieldLoop`), exactly as the derived engine
  // routes repeatable fields through `parseElement`.
  private[xylophone] def iterableBody[collection: Lucid]
    ( reader: Term of (? <: Xml.Reader), element0: Inlinable )
    ( using Quotes )
  :   Term of collection =

    val (elementType, factoryType) = collectionOf(Type[collection])

    elementType.absolve match
      case '[element] => factoryType.absolve match
        case '[stdlib] =>
          val instance = Universal.cast[Inlinable { type Self = element }](element0)

          ' {
              def parseElement(): element = ${instance.parse(reader)}
              val factory = infer[scala.collection.Factory[element, stdlib]]
              val builder = factory.newBuilder
              builder += parseElement()
              Universal.cast[collection](builder.result())
            }

  private[xylophone] def iterableAbsent[collection: Lucid](element0: Inlinable)(using Quotes)
  :   Term of collection =

    val (elementType, factoryType) = collectionOf(Type[collection])

    elementType.absolve match
      case '[element] => factoryType.absolve match
        case '[stdlib] =>
          ' {
              Universal.cast[collection]:
                infer[scala.collection.Factory[element, stdlib]].newBuilder.result()
            }

  // ── The product generator ──────────────────────────────────────────────
  // Self-contained monomorphic element parsing, mirroring the staged
  // parser's semantics: typed local slots and seen flags, literal
  // packed-word child-name dispatch (an opaque name resolves through the
  // child's label against literal strings; unknown children are skipped),
  // first occurrence read per name with focus bookkeeping, declared
  // defaults then absent semantics for missing fields, direct construction.
  // A collection field gathers every same-name occurrence into a typed
  // builder — the derived engine's repeatable semantics, with the element's
  // generated code inlined at the occurrence site. A field with no
  // `Inlinable` binds its runtime `Xml.Parsing` instance once per record
  // and keeps the engine's dynamic repeatability dispatch. Like the staged
  // parser (and unlike jacinta's), the capabilities come from the reader at
  // the read site.
  private[xylophone] def productFields[product: Lucid]
    ( reader: Term of (? <: Xml.Reader) )
    ( using Quotes )
  :   Term of product =

    productFields[product](reader, continued())

  private[xylophone] def productFields[product: Lucid]
    ( reader: Term of (? <: Xml.Reader), cache: Cache )
    ( using Quotes )
  :   Term of product =

    val name = Type[product].dealias.show.s
    cache.active += name

    try productFields0[product](reader, cache) finally cache.active -= name

  private def productFields0[product: Lucid]
    ( reader: Term of (? <: Xml.Reader), cache: Cache )
    ( using Quotes )
  :   Term of product =

    ' {
        val foci = $reader.foci
        val focused = foci.active
        val tactic = $reader.errorTactic
        ${fieldLoop[product](reader, 'foci, 'tactic, cache)}
      }

  // How one field reads, established at expansion: a builtin leaf, a
  // gathered collection (with its element's generator), any other resolved
  // instance (a nested record, a custom leaf), or the runtime seam.
  private enum Plan:
    case Leaf(instance: Inlinable)
    case Gather(element: Inlinable)
    case Nested(instance: Inlinable)
    case Seam

  // A record's class, which a type that is an inlinable product has.
  private def recordClass(tpe: Type)(using Quotes): Symbol.Class =
    tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))

  private def plansFor[product: Lucid](cache: Cache)(using Quotes): (List[Type], List[Plan]) =
    val tpe = Type[product].dealias
    val fields = caseFields(recordClass(tpe))
    val fieldTypes: List[Type] = fields.map: field => tpe.memberType(field).dealias

    val plans: List[Plan] = fieldTypes.map: fieldType =>
      builtinFor(fieldType) match
        case Some(leaf) =>
          Plan.Leaf(leaf)

        case None =>
          fieldType.absolve match
            case '[fieldType] =>
              resolve[fieldType](cache) match
                case Some(iterable: Inlinable.IterableInlinable[?]) =>
                  Plan.Gather(iterable.element0)

                case Some(instance) => Plan.Nested(instance)
                case None           => Plan.Seam

    (fieldTypes, plans)

  private def fieldLoop[product: Lucid]
    ( reader:  Term of (? <: Xml.Reader),
      foci:    Term of (? <: Foci[Xml.Focus]),
      tactic:  Term of (? <: Tactic[Xml.Error]),
      cache:   Cache )
  :   Macro[product] =

    val tpe = Type[product].dealias

    if !productSupported(tpe) then
      halt:
        m"""
          ${tpe.show} is not an inlinable product (a non-generic, top-level or object-nested
          case class with a single parameter list and no `@name` or `@attribute` annotations);
          use `Xml.Parsable.staged` or `derived`
        """

    val fields = caseFields(recordClass(tpe))
    val arity = fields.length
    val fieldNames: List[String] = fields.map(_.name.s)
    val (fieldTypes, plans) = plansFor[product](cache)

    // Names compile to literal packed-word comparisons using the same
    // two-word packing as the staged parser; a field name that cannot pack
    // always arrives as `NameOpaque` and resolves through the literal text
    // step, which matches all fields by string.
    def packedName(index: Int): Option[(Long, Long)] =
      val name = fieldNames(index)
      val length = name.length

      val packs = length > 0 && length <= 16 && name.forall: char => char >= '!' && char < 127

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

    val unit: Term = '{()}
    val miss: Term of Int = Term(-1)

    def zero(fieldType: Type): Term =
      if fieldType =:= Type[Int] then Term(0)
      else if fieldType =:= Type[Long] then Term(0L)
      else if fieldType =:= Type[Double] then Term(0.0)
      else if fieldType =:= Type[Float] then Term(0.0f)
      else if fieldType =:= Type[Boolean] then Term(false)
      else fieldType.absolve match
        case '[fieldType] => '{Universal.cast[fieldType](null)}

    // A slot, its definition and its reference are one value.
    val slots: List[Definition.Val] = List.range(0, arity).map: index =>
      Definition.Var(("slot"+index).tt, fieldTypes(index), zero(fieldTypes(index)))

    val seens: List[Definition.Val] = List.range(0, arity).map: index =>
      Definition.Var(("seen"+index).tt, Type[Boolean], Term(false))

    def keyText(index: Int): Term of Text =
      val key: Term of String = Term(fieldNames(index))
      '{$key.tt}

    def block(statements: Statement*)(result: Term): Term =
      Term.Block(statements, result)

    def method(name: String, result: Type)(body: Term): Definition.Method =
      Definition.Method(name.tt, Nil.to(proscenium.List), result)(_ => body)

    // The element type of a gathered field.
    def elementOf(index: Int): Type = fieldTypes(index) match
      case applied: Type.Applied => applied.lastArgument
      case _                     => halt(m"unreachable gather shape")

    // ── Gathered collection fields: a typed builder per field, an element
    // def emitted once (composition points become local defs — a fully
    // flattened parser exceeds HotSpot's huge-method limit and runs
    // interpreted), each occurrence appended with focus bookkeeping. ──

    case class GatherState(builder: Definition.Val, element: Definition.Method)

    val gathers: List[Option[GatherState]] = List.range(0, arity).map: index =>
      plans(index) match
        case Plan.Gather(element0) if applied(fieldTypes(index)) =>
          fieldTypes(index).absolve match
            case '[fieldType] => elementOf(index).absolve match
              case '[element] =>
                val instance = Universal.cast[Inlinable { type Self = element }](element0)

                // Opaque alias fields have no direct `Factory`: summon at the
                // underlying stdlib type and cast (a no-op at erasure).
                val made: Term =
                  aliasCollectionUnderlying(fieldTypes(index)) match
                    case Some(underlying) => underlying.absolve match
                      case '[stdlib] =>
                        ' {
                            Universal.cast[scm.Builder[element, fieldType]]:
                              infer[scala.collection.Factory[element, stdlib]].newBuilder
                          }

                    case None =>
                      '{infer[scala.collection.Factory[element, fieldType]].newBuilder}

                val builder =
                  Definition.Val
                    ( ("gather"+index).tt, Type[scm.Builder[element, fieldType]], made )

                val parseElement =
                  method("parseElement"+index, Type[element])(instance.parse(reader))

                Some(GatherState(builder, parseElement))

        case _ =>
          None

    // ── Seam fields: the runtime instance, bound once per record, with the
    // engine's dynamic repeatability dispatch and occurrence buffer. ──

    case class SeamState(instance: Definition.Val, repeats: Definition.Val, buffer: Definition.Val)

    val seams: List[Option[SeamState]] = List.range(0, arity).map: index =>
      plans(index) match
        case Plan.Seam =>
          fieldTypes(index).absolve match
            case '[fieldType] =>
              val instance =
                Definition.Val
                  ( ("instance"+index).tt,
                    Type[fieldType is Xml.Parsing],
                    '{inlining.fieldInstance[fieldType]} )

              val instanceRef = instance.ref.narrow[fieldType is Xml.Parsing]

              val repeats =
                Definition.Val
                  ( ("repeats"+index).tt, Type[Boolean], '{Xml.Parsable.repeats($instanceRef)} )

              val buffer =
                Definition.Var(("buffer"+index).tt, Type[scm.ListBuffer[Any] | Null], '{null})

              Some(SeamState(instance, repeats, buffer))

        case _ =>
          None

    // Nested records (and custom non-leaf instances): the body is emitted
    // once as a local def and called from the dispatch arm, keeping each
    // generated method JIT-compilable.
    val nesteds: List[Option[Definition.Method]] = List.range(0, arity).map: index =>
      plans(index) match
        case Plan.Nested(instance0) =>
          fieldTypes(index).absolve match
            case '[fieldType] =>
              val instance = Universal.cast[Inlinable { type Self = fieldType }](instance0)
              Some(method("parseNested"+index, fieldTypes(index))(instance.parse(reader)))

        case _ =>
          None

    // ── Dispatch arms ──────────────────────────────────────────────────────

    def firstWins(index: Int, read: Term): Term =
      Term.If
        ( seens(index).ref,
          '{$reader.skipElement()},
          block
            ( Term.Assign(slots(index).ref, read), Term.Assign(seens(index).ref, Term(true)) )
            ( unit ) )

    val arms: List[Term.Case] = List.range(0, arity).map: index =>
      val rhs: Term = fieldTypes(index).absolve match
        case '[fieldType] =>
          plans(index) match
            case Plan.Leaf(instance0) =>
              val instance = Universal.cast[Inlinable { type Self = fieldType }](instance0)

              firstWins
                ( index,
                  ' {
                      Xml.Parsable.focusing($foci, ${keyText(index)})
                        ( ${instance.parse(reader)} )
                    } )

            case Plan.Nested(_) =>
              val call = Term.Apply(nesteds(index).get.ref).narrow[fieldType]
              firstWins(index, '{Xml.Parsable.focusing($foci, ${keyText(index)})($call)})

            case Plan.Gather(_) =>
              val gather = gathers(index).get

              elementOf(index).absolve match
                case '[element] =>
                  val builderRef = gather.builder.ref.narrow[scm.Builder[element, fieldType]]
                  val call = Term.Apply(gather.element.ref).narrow[element]

                  ' {
                      $builderRef.addOne
                        ( Xml.Parsable.focusing($foci, ${keyText(index)})($call) )
                    }

            case Plan.Seam =>
              val seam = seams(index).get
              val instanceRef = seam.instance.ref.narrow[fieldType is Xml.Parsing]
              val bufferRef = seam.buffer.ref.narrow[scm.ListBuffer[Any] | Null]

              val ensure: Term =
                Term.If
                  ( '{$bufferRef == null},
                    Term.Assign(seam.buffer.ref, '{scm.ListBuffer.empty[Any]}),
                    unit )

              val append: Term =
                ' {
                    Universal.cast[scm.ListBuffer[Any]]($bufferRef).addOne
                      ( Xml.Parsable.focusing($foci, ${keyText(index)}):
                          Xml.Parsable.parseElement($instanceRef, $reader) )
                  }

              val read: Term =
                ' {
                    Xml.Parsable.focusing($foci, ${keyText(index)})
                      ( $instanceRef.parse($reader) )
                  }

              Term.If(seam.repeats.ref, block(ensure, append)(unit), firstWins(index, read))

      Term.Case(Pattern.Value(Term(index)), rhs)

    val fallthrough = Term.Case(Pattern.Wildcard(), '{$reader.skipElement()})

    // ── The child loop: packed two-word dispatch with a literal text step
    // for opaque names, mirroring the staged parser's step protocol. ──

    val run = Definition.Var("run".tt, Type[Boolean], Term(true))
    val word = Definition.Val("word".tt, Type[Long], '{$reader.childWord()})
    val high = Definition.Val("high".tt, Type[Long], '{$reader.childWordHigh})
    val wordRef = word.ref.narrow[Long]
    val highRef = high.ref.narrow[Long]

    def packedChain(index: Int): Term =
      if index == arity then miss
      else packedNames(index) match
        case None => packedChain(index + 1)

        case Some((lowWord, highWord)) =>
          val low: Term of Long = Term(lowWord)
          val high: Term of Long = Term(highWord)

          Term.If
            ( '{$wordRef == $low && $highRef == $high}, Term(index), packedChain(index + 1) )

    // With enough fields, a perfect hash of their packed names in place of the chain.
    // `PerfectHash` takes and gives `Expr`s.
    val packedDispatch: Term =
      val entries = scala.collection.Iterator.range(0, arity).flatMap: index =>
        packedNames(index).iterator.map { case (low, highWord) => (index, low, highWord) }

      val hashed = PerfectHash.dispatch(entries, wordRef.expr, highRef.expr, miss.expr)
      if hashed == null then packedChain(0) else hashed.nn.term

    val textStep: Term =
      val name = Definition.Val("name".tt, Type[String], '{$reader.childLabel.s})
      val nameRef = name.ref.narrow[String]

      def stringChain(index: Int): Term =
        if index == arity then miss
        else
          val field: Term of String = Term(fieldNames(index))
          Term.If('{$nameRef == $field}, Term(index), stringChain(index + 1))

      block(name)(stringChain(0))

    val resolveStep: Term =
      Term.If('{$wordRef == Xml.Reader.NameOpaque}, textStep, block(high)(packedDispatch))

    val found = Definition.Val("found".tt, Type[Int], resolveStep)

    val step: Term =
      block(word):
        Term.If
          ( '{$wordRef == Xml.Reader.NameEnd},
            Term.Assign(run.ref, Term(false)),
            block(found)(Term.Match(found.ref, (arms :+ fallthrough).to(proscenium.List))) )

    val loop: List[Statement] = List(run, Term.While(run.ref, step))

    // ── Fields whose names never arrived — and gathered fields, whose
    // collection is always built from the occurrences (zero occurrences
    // build the empty collection; a repeatable field never consults the
    // declared default), exactly as the derived engine does. ──

    val absents: List[Term] = List.range(0, arity).map: index =>
      fieldTypes(index).absolve match
        case '[fieldType] =>
          val position: Term of Int = Term(index)

          def resolveAbsent(onAbsent: Term of fieldType): Term =
            Term.Assign
              ( slots(index).ref,
                ' {
                    val declared = wisteria.internal.default[product, fieldType]($position)

                    if !declared.absent then Universal.cast[fieldType](declared)
                    else Xml.Parsable.focusing($foci, ${keyText(index)})($onAbsent)
                  } )

          def whenUnseen(onAbsent: Term of fieldType): Term =
            val seen = seens(index).ref.narrow[Boolean]
            Term.If('{!$seen}, resolveAbsent(onAbsent), unit)

          plans(index) match
            case Plan.Leaf(instance0) =>
              val instance = Universal.cast[Inlinable { type Self = fieldType }](instance0)
              whenUnseen(instance.absent(tactic, foci))

            case Plan.Nested(instance0) =>
              val instance = Universal.cast[Inlinable { type Self = fieldType }](instance0)
              whenUnseen(instance.absent(tactic, foci))

            case Plan.Gather(_) =>
              val gather = gathers(index).get

              elementOf(index).absolve match
                case '[element] =>
                  val builderRef = gather.builder.ref.narrow[scm.Builder[element, fieldType]]
                  Term.Assign(slots(index).ref, '{$builderRef.result()})

            case Plan.Seam =>
              val seam = seams(index).get
              val instanceRef = seam.instance.ref.narrow[fieldType is Xml.Parsing]
              val bufferRef = seam.buffer.ref.narrow[scm.ListBuffer[Any] | Null]

              val gatherFinish: Term =
                Term.Assign
                  ( slots(index).ref,
                    ' {
                        Xml.Parsable.focusing($foci, ${keyText(index)}):
                          Xml.Parsable.gathered[fieldType]
                            ( $instanceRef,
                              $bufferRef match
                                case null   => proscenium.Nil
                                case buffer => buffer.toList.to(proscenium.List) )
                      } )

              Term.If
                ( seam.repeats.ref,
                  gatherFinish,
                  whenUnseen('{$instanceRef.absent()(using $tactic, $foci)}) )

    val construct: Term = Term.construct(tpe, slots.map(_.ref).to(proscenium.List)*)

    val gatherDefs: List[Statement] =
      gathers.flatMap(_.toList).flatMap: gather => List(gather.builder, gather.element)

    val seamDefs: List[Statement] =
      seams.flatMap(_.toList).flatMap: seam => List(seam.instance, seam.repeats, seam.buffer)

    val nestedDefs: List[Statement] = nesteds.flatMap(_.toList)

    Term.Block
      ( (slots ::: seens ::: gatherDefs ::: seamDefs ::: nestedDefs ::: loop ::: absents)
        . to(proscenium.List),
        construct )

    . narrow[product]

  // ── The absent build ───────────────────────────────────────────────────
  // A missing (or wrong-shape) record: one raise at the current focus, then
  // a user-supplied `Default` sentinel or an absent build in which every
  // sub-field takes its declared default or raises at its own focus —
  // exactly the derived engine's `absent()`.
  private[xylophone] def productAbsent[product: Lucid]
    ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]) )
    ( using Quotes )
  :   Term of product =

    productAbsent[product](tactic, foci, Cache())

  private[xylophone] def productAbsent[product: Lucid]
    ( tactic: Term of (? <: Tactic[Xml.Error]), foci: Term of (? <: Foci[Xml.Focus]), cache: Cache )
    ( using Quotes )
  :   Term of product =

    val tpe = Type[product].dealias
    val fields = caseFields(recordClass(tpe))
    val arity = fields.length
    val fieldNames: List[String] = fields.map(_.name.s)
    val (fieldTypes, plans) = plansFor[product](cache)

    def build(): Term of product =
      val arguments: List[Term] = List.range(0, arity).map: index =>
        fieldTypes(index).absolve match
          case '[fieldType] =>
            val key: Term of String = Term(fieldNames(index))
            val keyText: Term of Text = '{$key.tt}
            val position: Term of Int = Term(index)

            def declared(onAbsent: Term of fieldType): Term of fieldType =
              ' {
                  val declared = wisteria.internal.default[product, fieldType]($position)

                  if !declared.absent then Universal.cast[fieldType](declared)
                  else Xml.Parsable.focusing($foci, $keyText)($onAbsent)
                }

            val argument: Term of fieldType = plans(index) match
              case Plan.Leaf(instance0) =>
                declared(Universal.cast[Inlinable { type Self = fieldType }](instance0)
                  . absent(tactic, foci))

              case Plan.Nested(instance0) =>
                declared(Universal.cast[Inlinable { type Self = fieldType }](instance0)
                  . absent(tactic, foci))

              case Plan.Gather(element0) =>
                ' {
                    Xml.Parsable.focusing($foci, $keyText)
                      ( ${iterableAbsent[fieldType](element0)} )
                  }

              case Plan.Seam =>
                ' {
                    val instance = inlining.fieldInstance[fieldType]

                    if Xml.Parsable.repeats(instance) then
                      Xml.Parsable.focusing($foci, $keyText)
                        ( Xml.Parsable.gathered[fieldType](instance, proscenium.Nil) )
                    else
                      ${declared('{instance.absent()(using $tactic, $foci)})}
                  }

            argument

      Term.construct(tpe, arguments.to(proscenium.List)*).narrow[product]

    // A user-supplied `Default[product]` collapses a missing nested value
    // to a single error, exactly as the derived engine's `fallback` does.
    val name: Term of String = Term(Type[product].show.s)
    val productName: Term of Text = '{$name.tt}

    def built: Term of product =
      ' {
          raise(Xml.Error(Xml.Error.Reason.AbsentProduct($productName)))(using $tactic)
          ${build()}
        }

    Term.summon[Default[product]].lay(built): default =>
      ' {
          raise(Xml.Error(Xml.Error.Reason.AbsentProduct($productName)))(using $tactic)
          $default()
        }

  // ── The sum generator ──────────────────────────────────────────────────
  // The variant rides in an attribute of the just-opened element — the
  // `Xml.DiscriminantAttribute` shape — so dispatch reads it straight off
  // the open tag and the chosen variant's fields parse as the element's
  // children, in place. A missing or unrecognised discriminator skips the
  // element and takes the AST disjunction's fallback: a raise-plus-`Default`
  // when the user supplied one, an abort otherwise.
  private[xylophone] def sumBody[sum: Lucid](reader: Term of (? <: Xml.Reader), attribute: String)
    ( using Quotes )
  :   Term of sum =

    sumBody[sum](reader, attribute, continued())

  private def sumBody[sum: Lucid]
    ( reader: Term of (? <: Xml.Reader), attribute: String, cache: Cache )
    ( using Quotes )
  :   Term of sum =

    val name = Type[sum].dealias.show.s
    cache.active += name

    try sumBody0[sum](reader, attribute, cache) finally cache.active -= name

  private def sumBody0[sum: Lucid]
    ( reader: Term of (? <: Xml.Reader), attribute: String, cache: Cache )
    ( using Quotes )
  :   Term of sum =

    val variants = sumVariants(Type[sum].dealias).getOrElse:
      halt:
        m"""
          ${Type[sum].show} is not an inlinable sum (a non-generic sealed type whose variants
          are all case classes without annotations)
        """

    val arity = variants.length
    val name: Term of String = Term(Type[sum].show.s)
    val sumName: Term of Text = '{$name.tt}
    val attributeName: Term of String = Term(attribute)

    // `wire` is threaded in so the failure can name the discriminant it did not recognise. A
    // sum with no `Default` aborts: a quote of `Nothing`, which is a term of any type wanted.
    def fallback(wire: Term of String, tactic: Term of (? <: Tactic[Xml.Error])): Term of sum =
      val reason: Term of Xml.Error.Reason =
        '{Xml.Error.Reason.UnknownVariant($wire.tt, $sumName)}

      Term.summon[Default[sum]].lay[Term of sum]('{abort(Xml.Error($reason))(using $tactic)}):
        default =>
          ' {
              $reader.skipElement()
              raise(Xml.Error($reason))(using $tactic)
              $default()
            }

    def dispatch(index: Int, wire: Term of String, tactic: Term of (? <: Tactic[Xml.Error]))
    :   Term of sum =

      if index == arity then fallback(wire, tactic)
      else variants(index)(1).absolve match
        case '[type variantType <: sum; variantType] =>
          val label = variants(index)(0)

          val instance =
            Universal.cast[Inlinable { type Self = variantType }]:
              resolve[variantType](cache).getOrElse(halt(m"no Inlinable for variant $label"))

          ' {
              if $wire == ${Term(label)} then
                def parseVariant(): variantType = ${instance.parse(reader)}
                parseVariant()
              else
                ${dispatch(index + 1, wire, tactic)}
            }

    ' {
        val tactic = $reader.errorTactic

        val wire: String =
          Attributes.fetch($reader.attributes())($attributeName.tt).let(_.s).or("")

        ${dispatch(0, 'wire, 'tactic)}
      }

  // A missing sum field: no discriminator, so the AST disjunction's
  // fallback — a raise-plus-`Default` or an abort.
  private[xylophone] def sumAbsent[sum: Lucid]
    ( tactic: Term of (? <: Tactic[Xml.Error]) )
    ( using Quotes )
  :   Term of sum =

    val name: Term of String = Term(Type[sum].show.s)
    val sumName: Term of Text = '{$name.tt}

    Term.summon[Default[sum]].lay[Term of sum]
      ( '{abort(Xml.Error(Xml.Error.Reason.AbsentVariant($sumName)))(using $tactic)} ): default =>
      ' {
          raise(Xml.Error(Xml.Error.Reason.AbsentVariant($sumName)))(using $tactic)
          $default()
        }

  // ── The printing side ──────────────────────────────────────────────────
  // A generated printer writes XML text exactly as the derived encoding renders it under
  // compact formatting: a record is an element labelled by its field (by its type, at the
  // root), its fields child elements in order; a leaf an element holding its text; an absent
  // `Optional` field nothing; a collection field one element per item, each labelled by the
  // field. A record that writes no children closes as an empty-element tag, which is only known
  // as it is written, so each child first completes its parent's start tag. A field of any
  // other shape is encoded through its `Encodable in Xml`, and the nodes the derivation would
  // make of it are written in place.

  // The text of a leaf, written as its element's content.
  private def leafText[value: Lucid](value: Term of value)(using Quotes)
  :   Option[Term of String] =

    val tpe = Type[value].dealias

    if tpe =:= Type[Int] then Some('{anticipation.Text(Universal.cast[Int]($value)).s})
    else if tpe =:= Type[Long] then Some('{anticipation.Text(Universal.cast[Long]($value)).s})
    else if tpe =:= Type[Double] then
      Some('{anticipation.Text(Universal.cast[Double]($value)).s})
    else if tpe =:= Type[Text] then
      Some('{Universal.cast[Text]($value).s})
    else if tpe =:= Type[String] then
      Some('{Universal.cast[String]($value)})
    else if tpe =:= Type[Boolean] then
      Some('{if Universal.cast[Boolean]($value) then "true" else "false"})
    else
      None

  // Whether a type is a record the printer writes structurally.
  private def printsRecord(tpe: Type)(using Quotes): Boolean =
    productSupported(tpe) && !special(tpe)

  private def optionalOf(tpe: Type)(using Quotes): Option[Type] =
    val unset = Type[vacuous.Optional.Unset]

    tpe.dealias match
      case Type.Union(left, right) if right =:= unset => Some(left.dealias)
      case Type.Union(left, right) if left =:= unset  => Some(right.dealias)
      case _                                          => None

  // The element type of a collection field: a stdlib `Iterable` or an opaque prelude alias.
  private def elementOf(tpe: Type)(using Quotes): Option[Type] =
    val aliases =
      List(Type[proscenium.List[Any]], Type[proscenium.Set[Any]], Type[proscenium.Sequence[Any]])

    tpe.dealias match
      case Type.Applied(constructor, element)
        if !dictionary(tpe) &&
          (tpe <:< Type[Iterable[Any]] || aliases.exists(alike(constructor, _))) =>
        Some(element.dealias)

      case _ =>
        None

  private final class PrintState
    ( val roots: scm.HashMap[String, Term], val active: scm.Set[String] )

  // Writes `value` as an element labelled `label`, first running `opening`, which completes its
  // parent's start tag.
  private def element[value: Lucid]
    ( value:   Term of value,
      label:   Term of String,
      out:     Term of AnyRef,
      opening: Term of Unit,
      state:   PrintState )
  :   Macro[Unit] =

    val tpe = Type[value].dealias
    val name = tpe.show.s

    // An item of a collection or an `Optional` the printer writes as an element of its own: a
    // leaf or a record. Anything else — a nested collection — leaves the field to its seam.
    val leaves =
      List(Type[Int], Type[Long], Type[Double], Type[Boolean], Type[Text], Type[String])

    def item(itemType: Type): Boolean =
      leaves.exists(itemType =:= _) || printsRecord(itemType)

    def seam: Term of Unit =
      val encodable: Term =
        Term.summon(Type[value is Encodable in Xml]).or:
          halt(m"no Encodable in Xml for ${tpe.show}")

      ' {
          val nodes = Xml.Printable.nodes($label, Universal.cast[AnyRef]($encodable), $value)

          if Xml.Printable.some(nodes) then
            $opening
            Xml.Printable.writeNodes($out, nodes)
        }

    leafText[value](value) match
      case Some(text) =>
        '{$opening; Xml.Printable.writeLeaf($out, $label, $text)}

      case None => optionalOf(tpe) match
        case Some(inner) if item(inner) =>
          inner.absolve match
            case '[inner] =>
              val inner: Term of inner = '{Universal.cast[inner]($value)}
              val present = element[inner](inner, label, out, opening, state)
              '{if !Xml.Printable.absent($value) then $present}

        case _ => elementOf(tpe) match
          case Some(itemType) if item(itemType) =>
            itemType.absolve match
              case '[item] =>
                ' {
                    def write(item: item): Unit =
                      ${element[item]('item, label, out, opening, state)}

                    proscenium.Traversal.iterable[item]($value).foreach(write)
                  }

          case _ =>
            if printsRecord(tpe) && !state.active.contains(name) then
              record[value](value, label, out, opening, state)
            else
              val nominal =
                rootFor[value](state.roots).orElse(searched(Type[value is Xml.Printable]))

              nominal match
                case Some(printable) =>
                  ' {
                      $opening
                      val carrier = Universal.cast[AnyRef]($printable)
                      Xml.Printable.writeField(carrier, $value, $label, $out)
                    }

                case None =>
                  seam

  private def record[product: Lucid]
    ( value:   Term of product,
      label:   Term of String,
      out:     Term of AnyRef,
      opening: Term of Unit,
      state:   PrintState )
  :   Macro[Unit] =

    val tpe = Type[product].dealias
    val name = tpe.show.s
    state.active += name

    try
      val fields = caseFields(recordClass(tpe))

      ' {
          $opening
          Xml.Printable.writeAscii($out, "<")
          Xml.Printable.writeName($out, $label)
          var opened = false

          $ {
              val open: Term of Unit =
                ' {
                    if !opened then
                      Xml.Printable.writeAscii($out, ">")
                      opened = true
                  }

              val children: List[Statement] = fields.map: field =>
                tpe.memberType(field).dealias.absolve match
                  case '[fieldType] =>
                    val fieldValue = value.select(field).narrow[fieldType]
                    element[fieldType](fieldValue, Term(field.name.s), out, open, state)

              Term.Block(children.to(proscenium.List), '{()}).narrow[Unit]
            }

          if opened then
            Xml.Printable.writeAscii($out, "</")
            Xml.Printable.writeName($out, $label)
            Xml.Printable.writeAscii($out, ">")
          else
            Xml.Printable.writeAscii($out, "/>")
        }

    finally state.active -= name

  // Whether the generator builds a type's codec structurally, as a record: the condition on
  // `import codecs.direct`'s generated instances. A cheap shape test, so a search under the mode
  // stays cheap; anything else keeps the derived path.
  def generates[value: Lucid]: Macro[Inlinable.Generates[value]] =
    val tpe = formless(Type[value])

    if printsRecord(tpe) then '{Inlinable.Generates[value]()}
    else halt(m"${tpe.show} has no generated codec")

  // The generated instance is of a class of its own, so its term is known by a bound.
  def inlinablePrintable[value: Lucid]: Macro[(value is Xml.Printable)] =
    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedPrintable[value]
    else tpe.absolve match
      case '[formless] =>
        '{Universal.cast[value is Xml.Printable](${generatedPrintable[formless]})}

  private def generatedPrintable[value: Lucid]: Macro[(value is Xml.Printable)] =
    val tpe = Type[value].dealias

    if !printsRecord(tpe) then
      halt:
        m"""
          ${tpe.show} is not a printable record (a non-generic case class with no `@name` or
          `@attribute` annotations, no namespace and no `Encodable in Text`); use its
          `Encodable in Xml`
        """

    val state = PrintState(scm.HashMap(), scm.Set())
    val name = tpe.show.s
    val root: Term of String = Term(recordClass(tpe).name.s)

    ' {
        lazy val self: Xml.Printable.Direct[value] =
          new Xml.Printable.Direct[value]:
            protected def rootLabel: String = $root

            protected def writeCarrier(value0: value, label0: String, out0: AnyRef): Unit =
              $ {
                  state.roots(name) = 'self.untyped
                  record[value]('value0, 'label0, 'out0, '{()}, state)
                }

        // Sealed per the codec-thunk pattern, as `inlinableParsable`.
        // [quote-wall] generated Printable sealed inside quote
        caps.unsafe.unsafeAssumePure(self)
      }

  // ── The entry macro ────────────────────────────────────────────────────
  def inlinableParsable[value: Lucid]: Macro[(value is Xml.Parsable)] =
    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedParsable[value]
    else tpe.absolve match
      case '[formless] =>
        '{Universal.cast[value is Xml.Parsable](${generatedParsable[formless]})}

  private def generatedParsable[value: Lucid]: Macro[(value is Xml.Parsable)] =
    val cache: Cache = Cache()

    if !productSupported(Type[value].dealias) then
      halt:
        m"""
          ${Type[value].show} is not an inlinable product (a non-generic, top-level or
          object-nested case class with a single parameter list and no `@name` or `@attribute`
          annotations); use `Xml.Parsable.staged` or `derived`
        """

    val name = Type[value].dealias.show.s

    ' {
        lazy val self: Xml.Parsable.Direct[value] =
          new Xml.Parsable.Direct[value]:
            protected def parseCarrier(reader0: AnyRef): value =
              // A capability class cannot be quoted into a pure hole, so
              // every use casts from the neutral carrier afresh.
              $ {
                  cache.roots(name) = 'self.untyped
                  within(cache)(productFields[value]('{Universal.cast[Xml.Reader](reader0)}, cache))
                }

            override def absent()(using tactic: Tactic[Xml.Error], foci: Foci[Xml.Focus]): value =
              ${productAbsent[value]('tactic, 'foci, cache)}

        // Sealed per the codec-thunk pattern, like the staged instances: the
        // generated body resolves its capabilities at the read site, through
        // the reader.
        // [quote-wall] staged Parsable generated inside quote
        caps.unsafe.unsafeAssumePure(self)
      }
