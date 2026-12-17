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
package stratiform

import scala.caps
import scala.collection.immutable.Vector
import scala.collection.immutable.{List, Nil}
import scala.collection.mutable as scm
import scala.quoted.{Quotes, quotes}

import anticipation.*
import contingency.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

// The machinery behind `stratiform.Inlinable`: expansion-time instance
// resolution (through an in-macro staging compiler), the structural
// generators for products and collections, and the `Inlinable.parsable`
// entry macro — jacinta's `stagedInternal`, transposed to TEL's entry-based
// reading (an indent travels with the reader) and to the derived engine's
// gathering semantics for repeatable fields.
//
// `Inlinable`'s methods take and return `Term`s. Its reader and its tactic are capabilities,
// which are no `Term`'s exact topic, so each is a term known by a bound,
// `Term of (? <: Tel.Reader)`: in a quote it is a value of that bound, whose methods are called.
// What looks into types and symbols, and what builds trees, is written with Gigantism too; the
// staging summon, which drives a compiler of its own, keeps the stock reflection it hands to
// that compiler. The lists of this file's own model are the stdlib's, indexed by position; a
// list which Gigantism gives or takes is native, and is converted where the two meet.
object stagedInternal:

  // The runtime seam for a field type without an `Inlinable`: the field's
  // `Tel.Parsing` instance, preferring a nominal `Parsable` in scope (a
  // custom instance, a staged sibling) over the `Tel.Field` fallback chain.
  // The generated record body binds it once per parse, so occurrence reads,
  // repeatability dispatch and absence all consult one instance — exactly
  // the derived engine's per-field instance. An inline method because
  // `summonFrom` may only live in one; it expands where the generated
  // parser is spliced.
  inline def fieldInstance[fieldType]: fieldType is Tel.Parsing =
    scala.compiletime.summonFrom:
      case parsable: (`fieldType` is Tel.Parsable) => parsable

      case _ =>
        scala.compiletime.summonInline[fieldType is Tel.Field]

  // ── Expansion-time environment ─────────────────────────────────────────

  private def macroClassloader: ClassLoader =
    val contextual = Thread.currentThread.nn.getContextClassLoader
    if contextual != null then contextual else runtimeClass(this).getClassLoader.nn

  private def currentOutputDirectory(using Quotes): Option[String] =
    try
      val ctx = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
      given dotty.tools.dotc.core.Contexts.Context = ctx
      import dotty.tools.dotc.config.Settings.Setting.value

      Option(ctx.settings.outputDir.value.file).map(_.nn.getCanonicalPath.nn)
    catch case _: Exception => None

  // A symbol defined in the compilation run in progress has no trustworthy
  // classfile (none on a clean build; a stale one from the previous compile
  // on an incremental build), so instance evaluation must refuse it and the
  // caller degrade to a runtime seam.
  private def definedInCurrentRun(using Quotes)(symbol: quotes.reflect.Symbol): Boolean =
    try
      val ctx = Universal.cast[scala.quoted.runtime.impl.QuotesImpl](quotes).ctx
      val run = ctx.run

      if run == null then false else
        val sources = run.nn.units.map(_.source.path).toSet
        val position = symbol.pos
        position.exists: position => sources.contains(position.sourceFile.path)
    catch case _: Exception => false

  private def innerClasspath(using Quotes): String =
    val separator = java.io.File.pathSeparator.nn

    val full =
      dotty.tools.dotc.util.ClasspathFromClassloader(macroClassloader).nn

    currentOutputDirectory match
      case None =>
        full

      case Some(excluded) =>
        val entries = full.split(separator).nn
        val joined = TextBuilder()
        var index = 0

        while index < entries.length do
          val entry = entries(index).nn

          val retain =
            try java.io.File(entry).getCanonicalPath != excluded
            catch case _: java.io.IOException => true

          if retain then
            if !joined.nil then joined.append(separator.tt)
            joined.append(entry.tt)

          index += 1

        joined().s

  // ── Type transport into the staging context ────────────────────────────
  // The outer macro's `Type` cannot cross into the inner compiler, so a type
  // travels as a tree of `java.lang.Class`es and is rebuilt inside with
  // `TypeRepr.typeConstructorOf`. This restricts instance evaluation to
  // class-shaped types (plain classes and applications of them) — opaque
  // and structural types degrade to a runtime seam.

  private case class TypeShape(clazz: Class[?], arguments: List[TypeShape])

  private val primitiveClasses: scala.collection.immutable.Map[String, Class[?]] =
    scala.collection.immutable.Map
      ( "scala.Int"     -> classOf[Int],
        "scala.Long"    -> classOf[Long],
        "scala.Double"  -> classOf[Double],
        "scala.Float"   -> classOf[Float],
        "scala.Boolean" -> classOf[Boolean],
        "scala.Short"   -> classOf[Short],
        "scala.Byte"    -> classOf[Byte],
        "scala.Char"    -> classOf[Char],
        "scala.Unit"    -> classOf[Unit] )

  // The binary name of a class symbol: package segments joined with dots,
  // enclosing type segments with dollars.
  private def binaryName(using Quotes)(symbol: quotes.reflect.Symbol): String =
    import quotes.reflect.*

    def build(symbol: Symbol): String =
      val owner = symbol.owner

      if owner.isPackageDef then
        val prefix = owner.fullName
        if prefix == "<empty>" then symbol.name else prefix+"."+symbol.name
      else
        val ownerName = build(if owner.isClassDef then owner else owner.owner)
        ownerName+"$"+symbol.name

    build(symbol)

  private def shapeOf(using Quotes)(tpe: quotes.reflect.TypeRepr): Option[TypeShape] =
    import quotes.reflect.*

    // Only a type which is itself a class has a shape: an opaque type's class symbol
    // is its bound's (`AnyVal` for `U64`), for which no instance can be found.
    def classFor(tpe: TypeRepr): Option[Class[?]] =
      tpe.classSymbol.filter(_ => tpe.typeSymbol.isClassDef).flatMap: symbol =>
        if definedInCurrentRun(symbol) then None
        else primitiveClasses.get(symbol.fullName).orElse:
          try Some(Class.forName(binaryName(symbol), false, macroClassloader).nn)
          catch
            case _: ReflectiveOperationException => None
            case _: LinkageError                 => None

    tpe.dealias match
      case AppliedType(constructor, arguments) =>
        for
          clazz  <- classFor(constructor)
          shapes <- arguments.foldRight(Option(List.empty[TypeShape])): (argument, list) =>
            list.flatMap: tail => shapeOf(argument).map(_ :: tail)
        yield TypeShape(clazz, shapes)

      case other =>
        classFor(other).map(TypeShape(_, Nil))

  // ── Instance evaluation: the staging summon ────────────────────────────
  // One fresh compiler per summon, over the macro classloader with the
  // current output directory excluded from its classpath. The summon is
  // embedded in the compiled snippet (`summonInline`), so it resolves during
  // the inner compiler's inlining phase, composing conditional instances —
  // the whole instance graph arrives live in one run.
  private def summonViaStaging[field: Lucid](using Quotes): Option[Inlinable] =
    import quotes.reflect.*
    import scala.quoted.staging

    shapeOf(TypeRepr.of[field]).flatMap: shape =>
      try
        given settings: staging.Compiler.Settings =
          staging.Compiler.Settings.make
            ( None, List("-experimental", "-classpath", innerClasspath) )

        given staging.Compiler = staging.Compiler.make(macroClassloader)
        val started = System.nanoTime

        val result: Any = staging.run:
          val quotes2 = summon[Quotes]
          import quotes2.reflect as r2

          def rebuild(shape: TypeShape): r2.TypeRepr =
            val base = r2.TypeRepr.typeConstructorOf(shape.clazz)
            if shape.arguments.isEmpty then base else base.appliedTo(shape.arguments.map(rebuild))

          val target =
            r2.Refinement
              ( r2.TypeRepr.of[Inlinable], "Self",
                r2.TypeBounds(rebuild(shape), rebuild(shape)) )

          target.asType.absolve match
            case '[target] => '{scala.compiletime.summonInline[target]}

        val duration = (System.nanoTime - started)/1000000L

        result match
          case instance: Inlinable =>
            report.info
              ( s"staged summon for ${TypeRepr.of[field].show} took ${duration}ms" )

            Some(instance)

          case _ =>
            None
      catch
        case _: ReflectiveOperationException => None
        case _: LinkageError                 => None
        case _: AssertionError               => None
        case _: Exception                    => None

  // ── The resolution ladder ──────────────────────────────────────────────
  // builtin → staged summon → structural collection/product → (caller's)
  // runtime seam. The cache spans one entry expansion, so a type's staging
  // summon runs at most once however often it recurs in the graph.

  // The per-entry expansion cache: memoized staging summons, and the set of
  // types whose generators are currently on the expansion stack — a
  // recursive occurrence (`Tree` with `children: List[Tree]`) must degrade
  // to the runtime seam rather than expand forever.
  private[stratiform] final class Cache:
    val instances = Registry[String, Option[Inlinable]]()
    val active: scm.Set[String] = scm.Set()

  private def resolve[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    builtinFor(tpe).orElse:
      cache.instances.establish(tpe.show.s)(summonViaStaging[field].map(unwrap))
      . orElse(structuralFor[field](cache))
      . orElse(runtimeFor[field])

  // A `derives`-clause carrier delegates to a structural instance; the
  // ladder works with the delegate so generator identities stay
  // recognizable.
  private def unwrap(instance: Inlinable): Inlinable = instance match
    case derived: Inlinable.ForTel[?]  => Universal.cast[Inlinable](derived.delegate)
    case other                         => other

  // The runtime tiers, resolved with a reflection-level implicit search at
  // expansion time and called through neutral-carrier helpers (the erasing
  // cast crosses the capability boundary, as wisteria's field-instance
  // engine does): a nominal `Parsable` — the recursion tie, since a
  // recursive record's own alias given (a lazy val) is found from inside
  // its own definition — then the `Tel.Field` fallback chain. Neither
  // `summonInline` nor a `using` parameter works for these from inside the
  // generated parser's inline context.
  private def runtimeFor[field: Lucid](using Quotes): Option[Inlinable] =
    def searched(target: Type): Option[Term] = Term.summon(target).option

    searched(Type[field is Tel.Parsable]).map(RuntimeInlinable[field](_)).orElse:
      searched(Type[field is Tel.Field]).map(RuntimeInlinable[field](_))

  private[stratiform] final class RuntimeInlinable[value](parsing: Term) extends Inlinable:
    type Self = value

    def parse(reader: Term of (? <: Tel.Reader), indent: Term of Int)(using Quotes, Lucid[value])
    :   Term of value =

      ' {
          Tel.Parsable.parseField[value]
            ( Universal.cast[AnyRef]($parsing), Universal.cast[AnyRef]($reader), $indent )
        }

    override def absent(tactic: Term of (? <: Tactic[Tel.Error]))(using Quotes, Lucid[value])
    :   Term of value =

      '{Tel.Parsable.absentField[value](Universal.cast[AnyRef]($parsing))(using $tactic)}

  private def builtinFor(tpe: Type)(using Quotes): Option[Inlinable] =
    if tpe =:= Type[Int] then Some(Inlinable.int)
    else if tpe =:= Type[Long] then Some(Inlinable.long)
    else if tpe =:= Type[Boolean] then Some(Inlinable.boolean)
    else if tpe =:= Type[Double] then Some(Inlinable.double)
    else if tpe =:= Type[Text] then Some(Inlinable.text)
    else if tpe =:= Type[String] then Some(Inlinable.string)
    else None

  // Whether two types refer to the same definition.
  private def alike(left: Type, right: Type)(using Quotes): Boolean =
    left.symbol.lay(false): symbol => right.symbol.lay(false)(_ == symbol)

  // The opaque prelude `List`/`Set`/`Sequence` map to their underlying stdlib
  // collection (used to summon a `Factory`, since the opaque companion exposes
  // only a `Conversion`, not a direct instance).
  private[stratiform] def aliasCollectionUnderlying(tpe: Type)(using Quotes): Option[Type] =
    tpe.dealias match
      case Type.Applied(constructor, element) =>
        if alike(constructor, Type[proscenium.List[Any]])
        // A `List` is made of cells of its own, with a `Factory` of its own, as a `Set` is.
        then Some(Type.Applied(constructor, element))
        // A `Set` is a table of its own, with a `Factory` of its own: it stands for itself.
        else if alike(constructor, Type[proscenium.Set[Any]])
        then Some(Type.Applied(constructor, element))
        else if alike(constructor, Type[proscenium.Sequence[Any]])
        then Some(Type.Applied(Type[Vector], element))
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

  // A record's class, which a type that is an inlinable product has.
  private def recordClass(tpe: Type)(using Quotes): Symbol.Class =
    tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))

  // The element type of an applied collection type, and the type at which its `Factory` is
  // summoned: the opaque prelude collections have none, so they are built at the underlying
  // stdlib type and the result cast (a no-op at erasure).
  private def collectionOf(tpe: Type)(using Quotes): (Type, Type) = tpe.dealias match
    case applied: Type.Applied =>
      (applied.lastArgument, aliasCollectionUnderlying(tpe).getOrElse(tpe))

    case _ =>
      halt(m"an inlinable collection requires an applied collection type")

  private def structuralFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    val tpe = Type[field].dealias

    // A `Map` is an `Iterable` of pairs, but its wire form is not a
    // repeated field of tuples — it stays on the runtime seam.
    val isMap = tpe <:< Type[scala.collection.Map[?, ?]]

    if !isMap && (tpe <:< Type[Iterable[Any]] || aliasCollectionUnderlying(tpe).isDefined)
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
  // compose); anything else — singleton variants, `@name` renames, an
  // unresolvable variant — degrades to the runtime seam, preserving the
  // derived semantics exactly.
  private def sumFor[field: Lucid](cache: Cache)(using Quotes): Option[Inlinable] =
    sumVariants(Type[field].dealias).flatMap: variants =>
      val resolvable = variants.forall: (_, variantType) =>
        variantType.absolve match
          case '[variantType] => resolve[variantType](cache).isDefined

      if resolvable then Some(Inlinable.SumInlinable[field]()) else None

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

  private[stratiform] def productSupported(tpe: Type)(using Quotes): Boolean =
    tpe.classSymbol.lay(false): classSymbol =>
      // A class which a method or a value owns is local to it.
      val local = classSymbol.owner match
        case Symbol.Method(_) | Symbol.Field(_) => true
        case _                                  => false

      classSymbol.caseClass && !local && !applied(tpe) &&
        proscenium.List.iterator(classSymbol.constructor.parameters).length == 1 &&
        !hasRenames(classSymbol)

  // A wire keyword's packed form (at most eight printable-ASCII bytes,
  // LSB-first, the same packing as `Tel.Reader.keywordWord`), or `None` when
  // it cannot pack.
  private def packedTelKeyword(name: String): Option[Long] =
    val length = name.length

    val packs = length > 0 && length <= 8 && name.forall: char => char >= '!' && char <= '~'

    if !packs then None else
      var word = 0L
      var position = 0

      while position < length do
        word |= (name.charAt(position).toLong & 0xFF) << (position*8)
        position += 1

      Some(word)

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
  // A single entry read as a collection: one element — the runtime
  // `Tel.Parsable.iterable`'s single-entry behavior. In field position the
  // product generator never calls this: it gathers each occurrence of the
  // keyword directly (see `fieldLoop`), exactly as the derived engine
  // routes repeatable fields through `parseElement`.
  private[stratiform] def iterableBody[collection: Lucid]
    ( reader: Term of (? <: Tel.Reader), indent: Term of Int, element0: Inlinable )
    ( using Quotes )
  :   Term of collection =

    val (elementType, factoryType) = collectionOf(Type[collection])

    elementType.absolve match
      case '[element] => factoryType.absolve match
        case '[stdlib] =>
          val instance = Universal.cast[Inlinable { type Self = element }](element0)

          ' {
              def parseElement(): element = ${instance.parse(reader, indent)}
              val factory = infer[scala.collection.Factory[element, stdlib]]
              val builder = factory.newBuilder
              builder += parseElement()
              Universal.cast[collection](builder.result())
            }

  // ── The product generator ──────────────────────────────────────────────
  // Self-contained monomorphic entry parsing, mirroring the staged parser's
  // semantics: typed local slots and seen flags, literal packed-word keyword
  // dispatch (an opaque keyword resolves through the interned keyword text
  // against literal strings; unknown keywords are skipped), first occurrence
  // read per keyword with focus bookkeeping, declared defaults then absent
  // semantics for missing fields, direct construction. A collection field
  // gathers every occurrence of its keyword into a typed builder — the
  // derived engine's repeatable semantics, with the element's generated
  // code inlined at the occurrence site. A field with no `Inlinable` binds
  // its runtime `Tel.Parsing` instance once per record and keeps the
  // engine's dynamic repeatability dispatch.
  private[stratiform] def productFields[product: Lucid]
    ( reader: Term of (? <: Tel.Reader), indent: Term of Int )
  :   Macro[product] =

    productFields[product](reader, indent, Cache())

  private[stratiform] def productFields[product: Lucid]
    ( reader: Term of (? <: Tel.Reader), indent: Term of Int, cache: Cache )
  :   Macro[product] =

    val name = Type[product].dealias.show.s
    cache.active += name

    try productFields0[product](reader, indent, cache) finally cache.active -= name

  private def productFields0[product: Lucid]
    ( reader: Term of (? <: Tel.Reader), indent: Term of Int, cache: Cache )
  :   Macro[product] =

    ' {
        val foci = infer[Foci[Tel.Focus]]
        val focused = foci.active
        val tactic = infer[Tactic[Tel.Error]]
        ${fieldLoop[product](reader, indent, 'foci, 'tactic, cache)}
      }

  // How one field reads, established at expansion: a builtin leaf, a
  // gathered collection (with its element's generator), any other resolved
  // instance (a nested record, a custom leaf), or the runtime seam.
  private enum Plan:
    case Leaf(instance: Inlinable)
    case Gather(element: Inlinable)
    case Nested(instance: Inlinable)
    case Seam

  private def fieldLoop[product: Lucid]
    ( reader:  Term of (? <: Tel.Reader),
      indent:  Term of Int,
      foci:    Term of (? <: Foci[Tel.Focus]),
      tactic:  Term of (? <: Tactic[Tel.Error]),
      cache:   Cache )
  :   Macro[product] =

    val tpe = Type[product].dealias

    if !productSupported(tpe) then
      halt:
        m"""
          ${tpe.show} is not an inlinable product (a non-generic, top-level or object-nested
          case class with a single parameter list and no `@name` renames); use
          `Tel.Parsable.staged` or `derived`
        """

    val fields = caseFields(recordClass(tpe))
    val arity = fields.length
    val fieldNames: List[String] = fields.map(_.name.s)
    val fieldTypes: List[Type] = fields.map: field => tpe.memberType(field).dealias
    val wireNames: List[String] = fieldNames.map: name => Tel.camelToKebab(name).s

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

    // Keywords compile to literal packed-word comparisons using the same
    // camel→kebab mapping and packing as the staged parser; a wire keyword
    // that cannot pack (longer than eight bytes) always arrives as
    // `KeywordOpaque` and resolves through the literal text step, which
    // matches all fields by string.
    val packedKeywords: List[Option[Long]] =
      List.range(0, arity).map: index => packedTelKeyword(wireNames(index))

    val unit: Term = '{()}
    val miss: Term of Int = Term(-1)

    def zero(fieldType: Type): Term =
      if fieldType =:= Type[Int] then Term(0)
      else if fieldType =:= Type[Long] then Term(0L)
      else if fieldType =:= Type[Double] then Term(0.0)
      else if fieldType =:= Type[Boolean] then Term(false)
      else fieldType.absolve match
        case '[fieldType] => '{Universal.cast[fieldType](null)}

    // A slot, its definition and its reference are one value.
    val slots: List[Definition.Val] = List.range(0, arity).map: index =>
      Definition.Var(("slot"+index).tt, fieldTypes(index), zero(fieldTypes(index)))

    val seens: List[Definition.Val] = List.range(0, arity).map: index =>
      Definition.Var(("seen"+index).tt, Type[Boolean], Term(false))

    def keyText(index: Int): Term of Text =
      val key: Term of String = Term(wireNames(index))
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
                  method("parseElement"+index, Type[element])(instance.parse(reader, indent))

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
                    Type[fieldType is Tel.Parsing],
                    '{stagedInternal.fieldInstance[fieldType]} )

              val instanceRef = instance.ref.narrow[fieldType is Tel.Parsing]

              val repeats =
                Definition.Val
                  ( ("repeats"+index).tt, Type[Boolean], '{Tel.Parsable.repeats($instanceRef)} )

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

              Some:
                method("parseNested"+index, fieldTypes(index))(instance.parse(reader, indent))

        case _ =>
          None

    // ── Dispatch arms ──────────────────────────────────────────────────────

    def firstWins(index: Int, read: Term): Term =
      Term.If
        ( seens(index).ref,
          '{$reader.skipEntry($indent)},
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
                      Tel.Parsable.focusing($foci, $reader, ${keyText(index)})
                        ( ${instance.parse(reader, indent)} )
                    } )

            case Plan.Nested(_) =>
              val call = Term.Apply(nesteds(index).get.ref).narrow[fieldType]

              firstWins
                ( index, '{Tel.Parsable.focusing($foci, $reader, ${keyText(index)})($call)} )

            case Plan.Gather(_) =>
              val gather = gathers(index).get

              elementOf(index).absolve match
                case '[element] =>
                  val builderRef = gather.builder.ref.narrow[scm.Builder[element, fieldType]]
                  val call = Term.Apply(gather.element.ref).narrow[element]

                  ' {
                      $builderRef.addOne
                        ( Tel.Parsable.focusing($foci, $reader, ${keyText(index)})($call) )
                    }

            case Plan.Seam =>
              val seam = seams(index).get
              val instanceRef = seam.instance.ref.narrow[fieldType is Tel.Parsing]
              val bufferRef = seam.buffer.ref.narrow[scm.ListBuffer[Any] | Null]

              val ensure: Term =
                Term.If
                  ( '{$bufferRef == null},
                    Term.Assign(seam.buffer.ref, '{scm.ListBuffer.empty[Any]}),
                    unit )

              val append: Term =
                ' {
                    Universal.cast[scm.ListBuffer[Any]]($bufferRef).addOne
                      ( Tel.Parsable.focusing($foci, $reader, ${keyText(index)}):
                          Tel.Parsable.parseElement($instanceRef, $reader, $indent) )
                  }

              val read: Term =
                ' {
                    Tel.Parsable.focusing($foci, $reader, ${keyText(index)})
                      ( $instanceRef.parse($reader, $indent) )
                  }

              Term.If(seam.repeats.ref, block(ensure, append)(unit), firstWins(index, read))

      Term.Case(Pattern.Value(Term(index)), rhs)

    val fallthrough = Term.Case(Pattern.Wildcard(), '{$reader.skipEntry($indent)})

    // ── The keyword loop: packed-word dispatch with a literal text step for
    // opaque keywords, mirroring the staged parser's single-step protocol. ──

    val run = Definition.Var("run".tt, Type[Boolean], Term(true))
    val word = Definition.Val("word".tt, Type[Long], '{$reader.keywordWord($indent)})
    val wordRef = word.ref.narrow[Long]

    def packedChain(index: Int): Term =
      if index == arity then miss
      else packedKeywords(index) match
        case None => packedChain(index + 1)

        case Some(packed) =>
          Term.If('{$wordRef == ${Term(packed)}}, Term(index), packedChain(index + 1))

    val textStep: Term =
      val name = Definition.Val("name".tt, Type[String], '{$reader.keywordText.s})
      val nameRef = name.ref.narrow[String]

      def stringChain(index: Int): Term =
        if index == arity then miss
        else
          Term.If
            ( '{$nameRef == ${Term(wireNames(index))}}, Term(index), stringChain(index + 1) )

      block(name)(stringChain(0))

    // With enough fields, a perfect hash of their packed keywords in place of the chain.
    // `PerfectHash` takes and gives `Expr`s.
    val packedDispatch: Term =
      val entries = scala.collection.Iterator.range(0, arity).flatMap: index =>
        packedKeywords(index).iterator.map: packed => (index, packed)

      val hashed = PerfectHash.dispatch(entries, wordRef.expr, miss.expr)
      if hashed == null then packedChain(0) else hashed.nn.term

    val resolveStep: Term =
      Term.If('{$wordRef == Tel.Reader.KeywordOpaque}, textStep, packedDispatch)

    val found = Definition.Val("found".tt, Type[Int], resolveStep)

    val step: Term =
      block(word):
        Term.If
          ( '{$wordRef == Tel.Reader.KeywordEnd},
            Term.Assign(run.ref, Term(false)),
            block(found)(Term.Match(found.ref, (arms :+ fallthrough).to(proscenium.List))) )

    val loop: List[Statement] = List(run, Term.While(run.ref, step))

    // ── Fields whose keywords never arrived — and gathered fields, whose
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
                    else Tel.Parsable.focusingUnlocated($foci, ${keyText(index)})($onAbsent)
                  } )

          def whenUnseen(onAbsent: Term of fieldType): Term =
            val seen = seens(index).ref.narrow[Boolean]
            Term.If('{!$seen}, resolveAbsent(onAbsent), unit)

          plans(index) match
            case Plan.Leaf(instance0) =>
              val instance = Universal.cast[Inlinable { type Self = fieldType }](instance0)
              whenUnseen(instance.absent(tactic))

            case Plan.Nested(instance0) =>
              val instance = Universal.cast[Inlinable { type Self = fieldType }](instance0)
              whenUnseen(instance.absent(tactic))

            case Plan.Gather(_) =>
              val gather = gathers(index).get

              elementOf(index).absolve match
                case '[element] =>
                  val builderRef = gather.builder.ref.narrow[scm.Builder[element, fieldType]]
                  Term.Assign(slots(index).ref, '{$builderRef.result()})

            case Plan.Seam =>
              val seam = seams(index).get
              val instanceRef = seam.instance.ref.narrow[fieldType is Tel.Parsing]
              val bufferRef = seam.buffer.ref.narrow[scm.ListBuffer[Any] | Null]

              val gatherFinish: Term =
                Term.Assign
                  ( slots(index).ref,
                    ' {
                        Tel.Parsable.focusingUnlocated($foci, ${keyText(index)}):
                          Tel.Parsable.gathered[fieldType]
                            ( $instanceRef,
                              $bufferRef match
                                case null   => proscenium.Nil
                                case buffer => buffer.toList.to(proscenium.List) )
                      } )

              Term.If
                ( seam.repeats.ref,
                  gatherFinish,
                  whenUnseen('{$instanceRef.absent()(using $tactic)}) )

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

  // ── The sum generator ──────────────────────────────────────────────────
  // A sum's wire form is a single child compound keyed by the variant's
  // kebab-cased name (the AST disjunction's form): consume the entry line,
  // dispatch on the child's keyword — packed-word comparisons with a text
  // step for opaque keywords — and parse the chosen variant in place. Extra
  // entries after the variant are skipped (the AST path reads only the
  // first child compound); an unknown keyword aborts through the splice
  // site's `Tactic[Variant.Error]`, exactly as `delegate` does.
  private[stratiform] def sumBody[sum: Lucid]
    ( reader: Term of (? <: Tel.Reader), indent: Term of Int )
    ( using Quotes )
  :   Term of sum =

    sumBody[sum](reader, indent, Cache())

  private def sumBody[sum: Lucid]
    ( reader: Term of (? <: Tel.Reader), indent: Term of Int, cache: Cache )
    ( using Quotes )
  :   Term of sum =

    val name = Type[sum].dealias.show.s
    cache.active += name

    try sumBody0[sum](reader, indent, cache) finally cache.active -= name

  private def sumBody0[sum: Lucid]
    ( reader: Term of (? <: Tel.Reader), indent: Term of Int, cache: Cache )
    ( using Quotes )
  :   Term of sum =

    val variants = sumVariants(Type[sum].dealias).getOrElse:
      halt:
        m"""
          ${Type[sum].show} is not an inlinable sum (a non-generic sealed type whose variants
          are all case classes without `@name` renames)
        """

    val arity = variants.length
    val wireNames: List[String] = variants.map: (name, _) => Tel.camelToKebab(name).s

    // An unknown keyword aborts: a quote of `Nothing`, which is a term of any type wanted.
    def dispatch(index: Int, word: Term of Long, indent1: Term of Int): Term of sum =
      if index == arity then
        ' {
            provide[Tactic[wisteria.Variant.Error]]:
              abort(wisteria.Variant.Error[sum]($reader.keywordText))
          }
      else
        variants(index)(1).absolve match
          case '[type variantType <: sum; variantType] =>
            val label = variants(index)(0)

            val instance =
              Universal.cast[Inlinable { type Self = variantType }]:
                resolve[variantType](cache).getOrElse(halt(m"no Inlinable for variant $label"))

            val name = wireNames(index)

            val condition: Term of Boolean = packedTelKeyword(name) match
              case Some(packed) =>
                ' {
                    $word == ${Term(packed)} ||
                      ($word == Tel.Reader.KeywordOpaque && $reader.keywordText.s == ${Term(name)})
                  }

              case None =>
                '{$word == Tel.Reader.KeywordOpaque && $reader.keywordText.s == ${Term(name)}}

            ' {
                if $condition then
                  def parseVariant(): variantType = ${instance.parse(reader, indent1)}
                  parseVariant()
                else
                  ${dispatch(index + 1, word, indent1)}
              }

    ' {
        val tactic = infer[Tactic[Tel.Error]]
        $reader.finishLine()
        val indent1 = $indent + 1
        val word = $reader.keywordWord(indent1)

        if word == Tel.Reader.KeywordEnd
        then abort(Tel.Error(Tel.Error.Reason.Absent))(using tactic)
        else
          val result: sum = ${dispatch(0, 'word, 'indent1)}
          var next = $reader.keywordWord(indent1)

          while next != Tel.Reader.KeywordEnd do
            $reader.skipEntry(indent1)
            next = $reader.keywordWord(indent1)

          result
      }

  // ── The entry macro ────────────────────────────────────────────────────
  def inlinableParsable[value: Lucid]: Macro[value is Tel.Parsable] =
    val cache: Cache = Cache()

    if !productSupported(Type[value].dealias) then
      halt:
        m"""
          ${Type[value].show} is not an inlinable product (a non-generic, top-level or
          object-nested case class with a single parameter list and no `@name` renames); use
          `Tel.Parsable.staged` or `derived`
        """

    ' {
        // Sealed per the codec-thunk pattern, like the staged instances: the
        // generated body resolves its capabilities where it is spliced.
        // [quote-wall] codec seal inside quoted staged parser
        caps.unsafe.unsafeAssumePure[value is Tel.Parsable]:
          new Tel.Parsable.Direct[value]:
            protected def parseEntry(reader0: AnyRef, indent: Int): value =
              // A capability class cannot be quoted into a pure hole, so
              // every use casts from the neutral carrier afresh.
              Universal.cast[Tel.Reader](reader0).finishLine()
              val indent1 = indent + 1
              ${productFields[value]('{Universal.cast[Tel.Reader](reader0)}, 'indent1, cache)}

            protected def parseWhole(reader0: AnyRef): value =
              ${productFields[value]('{Universal.cast[Tel.Reader](reader0)}, '{0}, cache)}
      }
