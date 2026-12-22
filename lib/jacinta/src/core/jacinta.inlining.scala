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
package jacinta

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
import zephyrine.*

// The machinery behind `Inlinable`: expansion-time instance resolution, the
// structural generators for products and collections, and the entry macros. A
// user-written `Inlinable` can only be evaluated at expansion time by an in-macro
// staging compiler, which `jacinta.staged` contributes as an `Inlinable.Stager`;
// without it, such a field takes the runtime seam.
//
// `Inlinable`'s methods take and return `Term`s. Its reader and its tactic are capabilities,
// which are no `Term`'s exact topic, so each is a term known by a bound,
// `Term of (? <: Json.Reader)`: in a quote it is a value of that bound, whose methods are called.
// What looks into types and symbols, and what builds trees, is written with Gigantism too. The
// lists of this file's own model are the stdlib's, indexed by position; a list which Gigantism
// gives or takes is native, and is converted where the two meet.
@unexported
object inlining:

  // The runtime seam for a field type without an `Inlinable`: a nominal
  // `Parsable` (a staged sum, a custom instance) is called directly,
  // skipping the `Field.Adapter` the fallback chain would otherwise
  // construct per occurrence. An inline method because `summonFrom` may
  // only live in one; it expands where the generated parser is spliced.
  inline def fieldSeam[fieldType](reader: Json.Reader^): fieldType =
    scala.compiletime.summonFrom:
      case parsable: (`fieldType` is Json.Parsable) => parsable.parse(reader)

      case _ =>
        scala.compiletime.summonInline[fieldType is Json.Field].parse(reader)

  // ── The resolution ladder ──────────────────────────────────────────────
  // builtin → staged summon → structural collection/product → (caller's)
  // runtime seam. The cache spans one entry expansion, so a type's staging
  // summon runs at most once however often it recurs in the graph.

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
          alike(owner, Type[Json.Parsable2]) || alike(owner, Type[Json.Printable2])

  // A type with any `Form` refinement removed: a read of `Play in Json` infers the instance's
  // type as `Play { type Form = Json }`, whose codec is `Play`'s.
  private def formless(tpe: Type)(using Quotes): Type = tpe.dealias match
    case Type.Refinement(parent, name, _) if name.s == "Form" => formless(parent)
    case other                                                => other

  // A record that encodes as text: the derived encoding writes it as a JSON string, ahead of
  // its structure, so it is never printed structurally.
  private def textual(tpe: Type)(using Quotes): Boolean =
    tpe.absolve match
      case '[value] => Term.summon(Type[value is anticipation.Encodable in Text]).present

  private def resolve[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    builtinFor(tpe).orElse:
      cache.instances.getOrElseUpdate(tpe.show.s, Inlinable.Stager.summon[field].map(unwrap))
      . orElse(structuralFor[field](cache))
      . orElse(runtimeFor[field])

  // A `derives`-clause carrier delegates to a structural instance; the
  // ladder works with the delegate so generator identities (product,
  // collection) stay recognizable.
  private def unwrap(instance: Inlinable): Inlinable = instance match
    case derived: Inlinable.ForJson[?] => Universal.cast[Inlinable](derived.delegate)
    case other                         => other

  // The runtime tiers, resolved with a reflection-level implicit search at
  // expansion time and called through neutral-carrier helpers (the erasing
  // cast crosses the capability boundary, as wisteria's field-instance
  // engine does): a nominal `Parsable` — the recursion tie, since a
  // recursive record's own alias given (a lazy val) is found from inside
  // its own definition — then the `Json.Field` fallback chain. Neither
  // `summonInline` nor a `using` parameter works for these from inside the
  // generated parser's inline context.
  private def runtimeFor[field: Lucid](using Quotes): Option[Inlinable] =
    def searched(target: Type): Option[Term] = Term.summon(target).option.filter(!blanket(_))

    ongoing.value match
      case Some(_: PrintingCache) =>
        rootFor[field].orElse(searched(Type[field is Json.Printable]))
        . map(NominalPrinter[field](_))
        . orElse:
            searched(Type[field is anticipation.Encodable in Json])
            . map(EncodedPrinter[field](_))

      case _ =>
        rootFor[field].orElse(searched(Type[field is Json.Parsable]))
        . map(RuntimeInlinable[field](_))
        . orElse(searched(Type[field is Json.Field]).map(RuntimeInlinable[field](_)))

  // The printing counterparts of the runtime tiers: a nominal `Printable` (the recursion tie,
  // or a hand-written one), called in place, and the `Encodable` seam, whose tree is written
  // in place (an element encoding to an absent value is written as the derivation writes it;
  // a record field is handled by `productWrite`, which leaves it out).
  private final class NominalPrinter[value](printable: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Json.Reader))(using Quotes, Lucid[value]): Term of value =
      halt(m"a printer cannot parse")

    override def prints: Boolean = true

    override def write(value: Term of value, out: Term of AnyRef)(using Quotes, Lucid[value])
    :   Term of Unit =

      '{Json.Printable.writeField[value](Universal.cast[AnyRef]($printable), $value, $out)}

  private final class EncodedPrinter[value](val encodable: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Json.Reader))(using Quotes, Lucid[value]): Term of value =
      halt(m"a printer cannot parse")

    override def prints: Boolean = true

    override def write(value: Term of value, out: Term of AnyRef)(using Quotes, Lucid[value])
    :   Term of Unit =

      ' {
          val typed = Universal.cast[value is anticipation.Encodable in Json]($encodable)
          Json.Printable.writeAst($out, Json.unseal(typed.encoded($value)))
        }

  private final class RuntimeInlinable[value](parsing: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Json.Reader))(using Quotes, Lucid[value]): Term of value =
      ' {
          Json.Parsable.parseField[value]
            ( Universal.cast[AnyRef]($parsing), Universal.cast[AnyRef]($reader) )
        }

    override def absent(tactic: Term of (? <: Tactic[Json.Error]))(using Quotes, Lucid[value])
    :   Term of value =

      '{Json.Parsable.absentField[value](Universal.cast[AnyRef]($parsing))(using $tactic)}

  // Composition points become local defs rather than textual inlining: a
  // fully-flattened parser exceeds HotSpot's huge-method bytecode limit and
  // runs interpreted (measured: ~6x slower than the staged parser). A local
  // def keeps each generated method JIT-compilable while the call stays
  // monomorphic and direct. Leaf generators stay inline.
  private def nested[fieldType: Lucid]
    ( instance: Inlinable { type Self = fieldType }, reader: Term of (? <: Json.Reader) )
  :   Macro[fieldType] =

    instance match
      case _: Inlinable.ProductInlinable[?] | _: Inlinable.IterableInlinable[?] =>
        ' {
            def parseNested(): fieldType = ${instance.parse(reader)}
            parseNested()
          }

      case _ =>
        instance.parse(reader)

  private def builtinFor(tpe: Type)(using Quotes): Option[Inlinable] =
    if tpe =:= Type[Int] then Some(Inlinable.int)
    else if tpe =:= Type[Long] then Some(Inlinable.long)
    else if tpe =:= Type[Double] then Some(Inlinable.double)
    else if tpe =:= Type[Float] then Some(Inlinable.float)
    else if tpe =:= Type[Boolean] then Some(Inlinable.boolean)
    else if tpe =:= Type[Text] then Some(Inlinable.text)
    else if tpe =:= Type[String] then Some(Inlinable.string)
    else None

  private def structuralFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    // A `Map` is an `Iterable` of pairs, but its wire form is a JSON
    // object, not an array — it stays on the runtime seam
    // (`Json.Parsable.dictionary` through the `Field` chain).
    val isMap = tpe <:< Type[scala.collection.Map[?, ?]]

    // The opaque prelude `List`/`Set`/`Sequence` don't conform to `Iterable`, so recognize
    // them by their type constructors; each is an array exactly like a stdlib collection (the
    // element becomes the recursion point, so `List[Tree]` inside `Tree` degrades `Tree`, not
    // the whole list).
    val isAliasCollection = aliasCollectionUnderlying(tpe).isDefined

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
    else None

  // The opaque prelude `List`/`Set`/`Sequence` map to their underlying stdlib collection, at
  // which a `Factory` is summoned (their companions expose only a `Conversion`); the result is
  // cast back, a no-op at erasure.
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

  // Whether a type is an application of a type constructor to arguments.
  private def applied(tpe: Type): Boolean = tpe match
    case Type.Applied(_, _*) => true
    case _                   => false

  // The fields of a case class, in the order of its parameters.
  private def caseFields(classSymbol: Symbol.Class)(using Quotes): List[Symbol.Field] =
    proscenium.List.iterator(classSymbol.fields).toList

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
  // generator does not replicate; annotated records stay on `staged`.
  private def hasRenames(classSymbol: Symbol.Class)(using Quotes): Boolean =
    val parameters: List[Symbol] =
      proscenium.List.iterator(classSymbol.constructor.parameters)
      . flatMap(proscenium.List.iterator(_)).toList

    val annotated = (parameters ++ caseFields(classSymbol)).flatMap: symbol =>
      proscenium.List.iterator(symbol.annotations)

    annotated.exists: annotation => annotation.tpe <:< Type[adversaria.name[?]]

  // ── The collection generator ───────────────────────────────────────────
  // Mirrors `Json.Parsable.iterable` exactly: openArray, per-element loop,
  // per-index focusing when the read site's `Foci` is active — with the
  // element's generated code inlined into the loop.
  private[jacinta] def iterableBody[collection: Lucid]
    ( reader: Term of (? <: Json.Reader), element0: Inlinable )
    ( using Quotes )
  :   Term of collection =

    Type[collection].dealias match
      case applied: Type.Applied =>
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
                  val foci = infer[Foci[Json.Focus]]
                  val focused = foci.active
                  val parser = Universal.cast[Parser]($reader.rawParser)
                  val ptactic = Universal.cast[Tactic[Parse.Error]]($reader.rawTactic)
                  parser.directOpenArray()(using ptactic)
                  var index = 0
                  var continue = parser.directElementFirst()(using ptactic)

                  while continue do
                    builder +=
                      ( if focused then
                          Json.Parsable.focusing(foci, index.tt)(parseElement())
                        else
                          parseElement() )

                    index += 1
                    continue = parser.directElementNext()(using ptactic)

                  Universal.cast[collection](builder.result())
                }

      case _ =>
        halt(m"an inlinable collection requires an applied collection type")

  // ── The product generator ──────────────────────────────────────────────
  // Self-contained monomorphic product parsing, mirroring the staged
  // parser's semantics: typed local slots and seen flags, literal
  // packed-word key dispatch (an opaque key resolves through the interned
  // name against literal strings; unknown keys are skipped), first
  // occurrence read per key with focus bookkeeping, declared defaults then
  // absent semantics for missing fields, direct construction. Unlike the
  // staged parser there is no KeyTable and no instances array: every field
  // is either inlined through its `Inlinable` code or spliced as a
  // `summonInline`d `Json.Field` runtime call.
  private[jacinta] def productBody[product: Lucid](reader: Term of (? <: Json.Reader))
    ( using Quotes )
  :   Term of product =

    productBody[product](reader, continued())

  private def productBody[product: Lucid](reader: Term of (? <: Json.Reader), cache: Cache)
    ( using Quotes )
  :   Term of product =

    val name = Type[product].dealias.show.s
    cache.active += name

    try productBody0[product](reader, cache) finally cache.active -= name

  private def productBody0[product: Lucid](reader: Term of (? <: Json.Reader), cache: Cache)
    ( using Quotes )
  :   Term of product =

    val tpe = Type[product].dealias

    if !productSupported(tpe) then
      halt:
        m"""
          ${tpe.show} is not an inlinable product (a non-generic, top-level or object-nested
          case class with a single parameter list and no `@name` renames); use
          `Json.Parsable.staged` or `derived`
        """

    val classSymbol = tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))
    val fields = caseFields(classSymbol)
    val arity = fields.length
    val fieldNames: List[String] = fields.map(_.name.s)
    val fieldTypes: List[Type] = fields.map: field => tpe.memberType(field).dealias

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
      ( foci:    Term of (? <: Foci[Json.Focus]),
        focused: Term of Boolean,
        tactic:  Term of (? <: Tactic[Json.Error]),
        parser:  Term of (? <: Parser),
        ptactic: Term of (? <: Tactic[Parse.Error]) )
    :   Term of product =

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

      val unit: Term = '{()}

      // EXPERIMENT(cc-bypass): builtins read straight off the parser bound
      // once per record, skipping the Json.Reader rim entirely.
      def builtinDirect(tpe: Type): Option[Term] =
        if tpe =:= Type[Int] then Some('{$parser.directLong()(using $ptactic).toInt})
        else if tpe =:= Type[Long] then Some('{$parser.directLong()(using $ptactic)})
        else if tpe =:= Type[Double] then
          Some('{$parser.directDouble()(using $ptactic)})
        else if tpe =:= Type[Boolean] then
          Some('{$parser.directBoolean()(using $ptactic)})
        else if tpe =:= Type[Text] then
          Some('{$parser.directString()(using $ptactic).tt})
        else if tpe =:= Type[String] then
          Some('{$parser.directString()(using $ptactic)})
        else
          None

      // The absent expression per field, through the ladder.
      def fieldAbsent(index: Int): Term =
        fieldTypes(index).absolve match
          case '[fieldType] =>
            if builtinDirect(fieldTypes(index)).isDefined then
              '{Json.Parsable.missing[fieldType]()(using $tactic)}
            else
              resolve[fieldType](cache) match
                case Some(instance0) =>
                  Universal.cast[Inlinable { type Self = fieldType }](instance0).absent(tactic)

                case None =>
                  ' {
                      scala.compiletime.summonInline[fieldType is Json.Field]
                      . absent()(using $tactic)
                    }

      val absentCode: List[Term] = List.range(0, arity).map(fieldAbsent)

      // Per field, up to three local defs, shaped for the JIT: a nested
      // body (generated exactly once and *called* from both branches), a
      // cold def holding the focusing machinery, and the hot `readField`,
      // which shrinks to a flag test and a call — small enough that the
      // key-step arms always inline it. Each field gives its definitions, in
      // order, and the last of them, which the dispatch calls.
      val readers: List[(List[Definition.Method], Definition.Method)] =
        List.range(0, arity).map: index =>
          fieldTypes(index).absolve match
            case '[fieldType] =>
              def rawParse(): Term of fieldType =
                builtinDirect(fieldTypes(index)) match
                  case Some(direct) =>
                    direct.narrow[fieldType]

                  case None =>
                    resolve[fieldType](cache) match
                      case Some(instance0) =>
                        Universal.cast[Inlinable { type Self = fieldType }](instance0)
                        . parse(reader)

                      case None =>
                        '{inlining.fieldSeam[fieldType]($reader)}

              val builtin = builtinDirect(fieldTypes(index)).isDefined

              def method(name: String)(body: Term): Definition.Method =
                Definition.Method
                  ( (name+index).tt, Nil.to(proscenium.List), fieldTypes(index) )
                  ( _ => body )

              // Non-builtin bodies are potentially large: emit once as a def
              // and call it from both temperature branches.
              val nestedDef: Option[Definition.Method] =
                if builtin then None else Some(method("readNested")(rawParse()))

              def call(method: Definition.Method): Term of fieldType =
                Term.Apply(method.ref).narrow[fieldType]

              def hot(): Term of fieldType =
                nestedDef match
                  case Some(method) => call(method)
                  case None         => rawParse()

              val key: Term of String = Term(fieldNames(index))

              val slow = method("readFieldSlow"):
                '{Json.Parsable.focusing($foci, $key.tt)(${hot()})}

              val read = method("readField"):
                '{if $focused then ${call(slow)} else ${hot()}}

              (nestedDef.toList ::: List(slow, read), read)

      val readDefs: List[Definition.Method] = readers.map(_(1))

      def arms: List[Term.Case] = List.range(0, arity).map: index =>
        val rhs =
          Term.Block
            ( List[Statement]
                ( Term.Assign(slots(index).ref, Term.Apply(readDefs(index).ref)),
                  Term.Assign(seens(index).ref, Term(true)) )

              . to(proscenium.List),
              unit )

        Term.Case(Pattern.Value(Term(index)), rhs)

      def fallthrough: Term.Case =
        Term.Case(Pattern.Wildcard(), '{$parser.directSkipValue()(using $ptactic)})

      val run = Definition.Var("run".tt, Type[Boolean], Term(true))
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

      // One key step: fresh definitions and arm trees per instantiation (trees
      // may not be shared between the unrolled first step and the loop).
      def step(wordStep: Term of Long): Term =
        val word = Definition.Val("word".tt, Type[Long], wordStep)
        val high = Definition.Val("high".tt, Type[Long], '{$parser.directKeyWordHigh})
        val wordRef = word.ref.narrow[Long]
        val highRef = high.ref.narrow[Long]

        // An opaque key (window edge, escapes, oversized) resolves through
        // the generally-consumed interned name; `null` there is a close
        // brace that became visible only after a refill.
        val opaque: Term of Int =
          ' {
              val name = Json.Reader.keyNameOf(Universal.cast[AnyRef]($reader))
              if name == null then -2 else ${namedChain('{name.nn}, 0)}
            }

        val resolveStep: Term =
          Term.If
            ( '{$wordRef == Json.Reader.KeyOpaque},
              opaque,
              Term.Block
                ( List[Statement](high).to(proscenium.List), packedDispatch(wordRef, highRef) ) )

        val found = Definition.Val("found".tt, Type[Int], resolveStep)

        // The refill-revealed close brace (-2) is one more dispatch case
        // rather than a comparison ahead of every dispatch.
        val ended = Term.Case(Pattern.Value(Term(-2)), Term.Assign(run.ref, Term(false)))
        val cases = (arms ::: List(ended, fallthrough)).to(proscenium.List)

        Term.Block
          ( List[Statement](word).to(proscenium.List),
            Term.If
              ( '{$wordRef == Json.Reader.KeyEnd},
                Term.Assign(run.ref, Term(false)),
                Term.Block
                  ( List[Statement](found).to(proscenium.List),
                    Term.Match(found.ref, cases) ) ) )

      val open: Term = '{$parser.directOpenObject()(using $ptactic)}

      // The first key step is unrolled ahead of the loop, so the steady-state
      // step consults no per-key seen/comma state.
      val loop: List[Statement] =
        readers.flatMap(_(0)) :::
          List[Statement]
            ( open,
              run,
              step('{$parser.directKeyWordFirst()}),
              Term.While(run.ref, step('{$parser.directKeyWordNext()})) )

      val absents: List[Term] = List.range(0, arity).map: index =>
        fieldTypes(index).absolve match
          case '[fieldType] =>
            val key: Term of String = Term(fieldNames(index))
            val position: Term of Int = Term(index)
            val absent = absentCode(index).narrow[fieldType]

            val resolveAbsent: Term =
              Term.Assign
                ( slots(index).ref,
                  ' {
                      val declared = wisteria.internal.default[product, fieldType]($position)

                      if !declared.absent then Universal.cast[fieldType](declared)
                      else Json.Parsable.focusing($foci, $key.tt)($absent)
                    } )

            val seen = seens(index).ref.narrow[Boolean]
            Term.If('{!$seen}, resolveAbsent, unit)

      val construct: Term = Term.construct(tpe, slots.map(_.ref).to(proscenium.List)*)

      Term.Block((slots ::: seens ::: loop ::: absents).to(proscenium.List), construct)
      . narrow[product]

    ' {
        val foci = infer[Foci[Json.Focus]]
        val focused = foci.active
        val tactic = infer[Tactic[Json.Error]]
        val parser = Universal.cast[Parser]($reader.rawParser)
        val ptactic = Universal.cast[Tactic[Parse.Error]]($reader.rawTactic)
        ${body('foci, 'focused, 'tactic, 'parser, 'ptactic)}
      }

  // ── The printing side ──────────────────────────────────────────────────
  // A generated printer writes compact JSON text exactly as the derived encoding renders it: a
  // record is an object with its fields in order, leaving out a field whose encoding is
  // absent, and a collection an array. A field with no printer of its own is encoded through
  // its `Encodable in Json` and its tree written in place.

  // How a record field is printed: through an instance that writes it in place, or through its
  // `Encodable`, encoded first so that an absent field can be left out.
  private enum Printing:
    case Generated(instance: Inlinable)
    case Seam(encodable: Term)

  private def printingFor[fieldType: Lucid](cache: Cache)(using Quotes): Printing =
    def seam: Printing =
      Term.summon(Type[fieldType is anticipation.Encodable in Json]).let(Printing.Seam(_)).or:
        halt(m"no Printable or Encodable in Json for ${Type[fieldType].show}")

    val textEncoded = textual(Type[fieldType])

    resolve[fieldType](cache) match
      case Some(seam: EncodedPrinter[?])                         => Printing.Seam(seam.encodable)
      case Some(_: Inlinable.ProductInlinable[?]) if textEncoded => seam
      case Some(instance) if instance.prints                     => Printing.Generated(instance)
      case _                                                     => seam

  private[jacinta] def productWrite[product: Lucid](value: Term of product, out: Term of AnyRef)
    ( using Quotes )
  :   Term of Unit =

    val cache = continued()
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

      // The separator before every field after the first written, and the key.
      def opening(index: Int, written: Term of Boolean): Term of Unit =
        val key: Term of String = Term(fields(index).name.s)

        ' {
            if $written then Json.Printable.writeAscii($out, ",")
            Json.Printable.writeString($out, $key)
            Json.Printable.writeAscii($out, ":")
          }

      def entries(index: Int, written: Term of Boolean): Term of Unit =
        if index == fields.length then '{()}
        else fieldTypes(index).absolve match
          case '[fieldType] =>
            val typed = field(index).narrow[fieldType]

            printings(index) match
              case Printing.Seam(encodable) =>
                ' {
                    val codec =
                      Universal.cast[fieldType is anticipation.Encodable in Json]($encodable)

                    val tree = Json.unseal(codec.encoded($typed))

                    if Json.Printable.present(tree) then
                      ${opening(index, written)}
                      Json.Printable.writeAst($out, tree)
                      ${entries(index + 1, '{true})}
                    else
                      ${entries(index + 1, written)}
                  }

              case Printing.Generated(instance) =>
                val typedInstance = Universal.cast[Inlinable { type Self = fieldType }](instance)

                ' {
                    ${opening(index, written)}
                    ${typedInstance.write(typed, out)}
                    ${entries(index + 1, '{true})}
                  }

      ' {
          Json.Printable.writeAscii($out, "{")
          ${entries(0, '{false})}
          Json.Printable.writeAscii($out, "}")
        }

    finally cache.active -= name

  private[jacinta] def iterableWrite[collection: Lucid]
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
                val elements = proscenium.Traversal.iterable[element]($value).iterator
                Json.Printable.writeAscii($out, "[")
                def write(element: element): Unit = ${instance.write('element, out)}

                if elements.hasNext then write(elements.next())

                while elements.hasNext do
                  Json.Printable.writeAscii($out, ",")
                  write(elements.next())

                Json.Printable.writeAscii($out, "]")
              }

      case _ =>
        halt(m"an inlinable collection requires an applied collection type")

  // Whether the generator builds a type's codec structurally, as a record that does not encode
  // as text: the condition on `import codecs.direct`'s generated instances. A cheap shape test,
  // so a search under the mode stays cheap; anything else keeps the derived path.
  def generates[value: Lucid]: Macro[Inlinable.Generates[value]] =
    val tpe = formless(Type[value])

    if productSupported(tpe) && !textual(tpe) then '{Inlinable.Generates[value]()}
    else halt(m"${tpe.show} has no generated codec")

  // The generated instance is of a class of its own, so its term is known by a bound.
  def inlinablePrintable[value: Lucid]: Macro[(value is Json.Printable)] =
    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedPrintable[value]
    else tpe.absolve match
      case '[formless] =>
        '{Universal.cast[value is Json.Printable](${generatedPrintable[formless]})}

  private def generatedPrintable[value: Lucid]: Macro[(value is Json.Printable)] =
    val cache: Cache = PrintingCache()

    val root: Inlinable = within(cache)(resolve[value](cache)).getOrElse:
      halt:
        m"""
          no Inlinable instance for ${Type[value].show}, and it is not an inlinable product
        """

    val runtime = root.isInstanceOf[NominalPrinter[?]] || root.isInstanceOf[EncodedPrinter[?]]

    if !root.prints || runtime then
      halt(m"${Type[value].show} has no generated printer; use its `Encodable in Json`")

    val instance = Universal.cast[Inlinable { type Self = value }](root)
    val name = Type[value].dealias.show.s

    ' {
        lazy val self: Json.Printable.Direct[value] =
          new Json.Printable.Direct[value]:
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
  def inlinableParsable[value: Lucid]: Macro[(value is Json.Parsable)] =
    val tpe = formless(Type[value])

    if tpe =:= Type[value].dealias then generatedParsable[value]
    else tpe.absolve match
      case '[formless] =>
        '{Universal.cast[value is Json.Parsable](${generatedParsable[formless]})}

  private def generatedParsable[value: Lucid]: Macro[(value is Json.Parsable)] =
    val cache: Cache = Cache()

    val root: Inlinable = resolve[value](cache).getOrElse:
      halt:
        m"""
          no Inlinable instance for ${Type[value].show}, and it is not an inlinable product; use
          `Json.Parsable.staged` or `derived`
        """

    // A runtime-tier root would find the very given under definition — an
    // infinite self-call — or add nothing over the instance it wraps.
    if root.isInstanceOf[RuntimeInlinable[?]] then
      halt:
        m"""
          ${Type[value].show} has no generator of its own; use `Json.Parsable.staged` or
          `derived` rather than `Inlinable.parsable`
        """

    val instance = Universal.cast[Inlinable { type Self = value }](root)
    val name = Type[value].dealias.show.s

    ' {
        lazy val self: Json.Parsable.Direct[value] =
          new Json.Parsable.Direct[value]:
            protected def parseCarrier(reader0: AnyRef): value =
              // A capability class cannot be quoted into a pure hole, so
              // every use casts from the neutral carrier afresh.
              $ {
                  cache.roots(name) = 'self.untyped
                  within(cache)(instance.parse('{Universal.cast[Json.Reader](reader0)}))
                }

        // Sealed per the codec-thunk pattern, like the staged instances: the
        // generated body resolves its capabilities where it is spliced.
        // [quote-wall] staged Parsable generated inside quote
        caps.unsafe.unsafeAssumePure(self)
      }
