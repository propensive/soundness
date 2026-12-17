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
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import vacuous.*

// The machinery behind `BintelInlinable`: expansion-time instance
// resolution (through an in-macro staging compiler), the structural
// generators for structs, repeatable fields and top-level sums, and the
// `BintelInlinable.parsable` entry macro.
//
// BinTEL has no per-subtree bridge back to the AST path (`Bintel.decode` is
// schema-driven top-down), so there is no runtime seam: a shape the
// generator does not support is rejected at expansion with a message
// directing to `Bintel.read`. The exceptions are custom *scalar* leaves,
// which decode through their `Decodable in Text` — exactly the text
// format's blanket case for the atom the wire carries.
//
// `BintelInlinable`'s methods take and return `Term`s. Its reader and its tactic are
// capabilities, which are no `Term`'s exact topic, so each is a term known by a bound,
// `Term of (? <: BintelReader)`: in a quote it is a value of that bound, whose methods are
// called. What looks into types and symbols, and what builds trees, is written with Gigantism
// too; the staging summon, which drives a compiler of its own, keeps the stock reflection it
// hands to that compiler.
// The lists of this file's own model are the stdlib's, indexed by position; a list which
// Gigantism gives or takes is native, and is converted where the two meet.
object bintelInternal:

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
  // on an incremental build), so instance evaluation must refuse it.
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

  private def summonViaStaging[field: Lucid](using Quotes): Option[BintelInlinable] =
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
              ( r2.TypeRepr.of[BintelInlinable], "Self",
                r2.TypeBounds(rebuild(shape), rebuild(shape)) )

          target.asType.absolve match
            case '[target] => '{scala.compiletime.summonInline[target]}

        val duration = (System.nanoTime - started)/1000000L

        result match
          case instance: BintelInlinable =>
            report.info
              ( s"staged summon for ${TypeRepr.of[field].show} took " +
                s"${duration}ms" )

            Some(instance)

          case _ =>
            None
      catch
        case _: ReflectiveOperationException => None
        case _: LinkageError                 => None
        case _: AssertionError               => None
        case _: Exception                    => None

  // ── The resolution ladder and field plans ──────────────────────────────
  // BinTEL derivation gives every case-class field one flat slot in
  // declaration order, so a field's wire keyword index is its position.
  // Every field compiles to one of: a builtin `Leaf`; a `Nested` struct; an
  // optional wrapper of either; a `Gather` (a repeatable field, appending
  // per occurrence); or a `SeamText` custom scalar (decoded through its
  // `Decodable in Text`, the wire atom's text semantics). Anything else is
  // rejected — the AST path is the fallback.

  private final class Cache:
    val instances = Registry[String, Option[BintelInlinable]]()
    val active: scm.Set[String] = scm.Set()

  private inline val KInt = 0
  private inline val KLong = 1
  private inline val KBoolean = 2
  private inline val KDouble = 3
  private inline val KText = 4
  private inline val KString = 5

  private def builtinKind(tpe: Type)(using Quotes): Option[Int] =
    if tpe =:= Type[Int] then Some(KInt)
    else if tpe =:= Type[Long] then Some(KLong)
    else if tpe =:= Type[Boolean] then Some(KBoolean)
    else if tpe =:= Type[Double] then Some(KDouble)
    else if tpe =:= Type[Text] then Some(KText)
    else if tpe =:= Type[String] then Some(KString)
    else None

  private enum Elem:
    case Scalar(kind: Int)
    case Nested(instance: BintelInlinable)
    case SeamText(decoder: Term, encoding: Option[String])

  private enum Plan:
    case Leaf(kind: Int)
    case Nested(instance: BintelInlinable)
    case OptionalLeaf(kind: Int)
    case OptionalNested(instance: BintelInlinable, innerType: Type)
    case Gather(element: Elem, elementType: Type)
    case SeamText(decoder: Term, encoding: Option[String])

  private def resolve[field: Lucid](cache: Cache)(using Quotes): Option[BintelInlinable] =
    val tpe = Type[field].dealias
    val name = tpe.show.s

    if builtinKind(tpe).isDefined then None else
      cache.instances.establish(name)(summonViaStaging[field].map(unwrap))
      . orElse:
          if productSupported(tpe) && !cache.active.contains(name)
          then Some(BintelInlinable.ProductInlinable[field]())
          else None

  // A `derives`-clause carrier delegates to a structural instance; the
  // ladder works with the delegate so generator identities stay
  // recognizable.
  private def unwrap(instance: BintelInlinable): BintelInlinable = instance match
    case derived: BintelInlinable.ForBintel[?] =>
      Universal.cast[BintelInlinable](derived.delegate)

    case other =>
      other

  // The §21.7 encoding a field type declares via the `Tel.Encoded`
  // marker, read from the literal name type of the resolved instance at
  // expansion time — so the generated leaf pays nothing at runtime to
  // discover it. `None` for undeclared types (the UTF-8 text form).
  private def staticEncoding[fieldType: Lucid](using Quotes): Option[String] =
    Term.summon[fieldType is Tel.Encoded[?]].option.flatMap:
      case '{type name <: Label; $marker: Tel.Encoded[name]} => Type[name].dealias match
        case Type.Constant(text: String) => Some(text)
        case _                           => None

      case _ =>
        None

  // The fields of a case class, in the order of its parameters.
  private def caseFields(classSymbol: Symbol.Class)(using Quotes): List[Symbol.Field] =
    proscenium.List.iterator(classSymbol.fields).toList

  // The parameters of a class's constructor.
  private def parameters(classSymbol: Symbol.Class)(using Quotes): List[Symbol] =
    proscenium.List.iterator(classSymbol.constructor.parameters)
    . flatMap(proscenium.List.iterator(_)).toList

  // A record's class, which a type that is an inlinable struct has.
  private def recordClass(tpe: Type)(using Quotes): Symbol.Class =
    tpe.classSymbol.or(halt(m"${tpe.show} is not a class"))

  // The encoding a field's `@encoding` annotation names, read from the annotation's tree, on
  // the constructor parameter or on the field. A field which carries one is written as its
  // codec's bytes whatever its type, so it is read as an encoded leaf, like a type which
  // declares its encoding with the `Tel.Encoded` marker.
  private def fieldEncoding[product: Lucid](fieldName: String)(using Quotes): Option[String] =
    val classSymbol = recordClass(Type[product].dealias)

    val named: List[Symbol] =
      (parameters(classSymbol) ::: caseFields(classSymbol)).filter(_.name.s == fieldName)

    def literal(annotation: Term): Option[String] =
      proscenium.List.iterator(annotation.sweep { case Term.Literal(string: String) => string })
      . nextOption()

    named.flatMap: symbol =>
      proscenium.List.iterator(symbol.annotations).filter(_.tpe <:< Type[stratiform.encoding])

    . flatMap(literal(_)).headOption

  // A custom scalar leaf: its `Decodable in Text`, resolved at expansion
  // time with a reflection-level search and an erasing cast across the
  // capability boundary (the protobuf port's lesson: neither `summonInline`
  // nor evidence parameters resolve capability-typed codecs from inside the
  // generated parser's inline context).
  private def textDecoder[fieldType: Lucid](using Quotes): Option[Term] =
    Term.summon(Type[fieldType is Decodable in Text]).option

  private def optionalInner(tpe: Type)(using Quotes): Option[Type] =
    val unset = Type[vacuous.Optional.Unset]

    tpe.dealias match
      case Type.Union(left, right) if right =:= unset => Some(left.dealias)
      case Type.Union(left, right) if left =:= unset  => Some(right.dealias)
      case _                                          => None

  // Whether two types refer to the same definition.
  private def alike(left: Type, right: Type)(using Quotes): Boolean =
    left.symbol.lay(false): symbol => right.symbol.lay(false)(_ == symbol)

  // Whether a type is an application of a type constructor to arguments.
  private def applied(tpe: Type): Boolean = tpe match
    case Type.Applied(_, _*) => true
    case _                   => false

  // The opaque prelude `List`/`Set`/`Sequence` don't conform to `Iterable`; each
  // maps to its underlying stdlib collection (used to summon a `Factory`, since
  // the opaque companion exposes only a `Conversion`, not a direct instance).
  private def aliasCollectionUnderlying(tpe: Type)(using Quotes): Option[Type] = tpe match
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

  private def planFor[product: Lucid](fieldName: String, tpe0: Type, cache: Cache)(using Quotes)
  :   Plan =

    val tpe = tpe0.dealias

    def reject(shape: String): Nothing =
      halt:
        m"""
          the field `$fieldName` of ${Type[product].show} is $shape, which the BinTEL parser
          generator does not support; use `Bintel.read`
        """

    // A field with an `@encoding` is its codec's bytes on the wire, and never plain text: it
    // is read through its type's `Decodable in Text`, as a custom scalar is, or not at all.
    val annotated: Option[String] = fieldEncoding[product](fieldName)

    def encoded(leaf: Type): Term = leaf.absolve match
      case '[leafType] =>
        textDecoder[leafType].getOrElse(reject("an encoded scalar of a type with no decoder"))

    // An instance which reads a struct in place: a collection's is not one.
    def structural[field: Lucid]: Option[BintelInlinable] =
      resolve[field](cache).filter(!_.isInstanceOf[BintelInlinable.IterableInlinable[?]])

    builtinKind(tpe) match
      case Some(kind) =>
        annotated match
          case Some(name) => Plan.SeamText(encoded(tpe), Some(name))
          case None       => Plan.Leaf(kind)

      case None if optionalInner(tpe).isDefined =>
        val inner = optionalInner(tpe).get

        builtinKind(inner) match
          case Some(kind) =>
            if annotated.isDefined then reject("an optional scalar with an `@encoding`")
            Plan.OptionalLeaf(kind)

          case None =>
            if inner <:< Type[Iterable[Any]] then reject("an optional collection")

            inner.absolve match
              case '[innerType] =>
                structural[innerType] match
                  case Some(instance) =>
                    Plan.OptionalNested(instance, inner)

                  case None =>
                    textDecoder[innerType] match
                      case Some(_) => reject("an optional custom scalar")
                      case None    => reject("an optional of an unsupported type")

      case None =>
        if tpe <:< Type[scala.collection.Map[?, ?]]
        then reject("a Map (a nested `entries` struct on the wire)")
        else if tpe <:< Type[Iterable[Any]] || aliasCollectionUnderlying(tpe).isDefined
        then tpe match
          case applied: Type.Applied =>
            val elementType = applied.lastArgument.dealias

            builtinKind(elementType) match
              case Some(kind) =>
                annotated match
                  case Some(name) =>
                    Plan.Gather(Elem.SeamText(encoded(elementType), Some(name)), elementType)

                  case None =>
                    Plan.Gather(Elem.Scalar(kind), elementType)

              case None =>
                elementType.absolve match
                  case '[element] =>
                    structural[element] match
                      case Some(instance) =>
                        Plan.Gather(Elem.Nested(instance), elementType)

                      case None =>
                        textDecoder[element] match
                          case Some(decoder) =>
                            Plan.Gather
                              ( Elem.SeamText(decoder, annotated.orElse(staticEncoding[element])),
                                elementType )

                          case None =>
                            reject("a collection of an unsupported element")

          case _ =>
            reject("an unapplied collection type")
        else if sumVariants(tpe).isDefined then
          reject("a sum (nested sums derive to an unresolvable schema Reference)")
        else
          tpe.absolve match
            case '[field] =>
              structural[field] match
                case Some(instance) =>
                  Plan.Nested(instance)

                case None =>
                  textDecoder[field] match
                    case Some(decoder) =>
                      Plan.SeamText(decoder, annotated.orElse(staticEncoding[field]))

                    case None =>
                      if cache.active.contains(tpe.show.s) then reject("recursive")
                      else reject("of an unsupported type")

  private def sumVariants(tpe: Type)(using Quotes): Option[List[(String, Type)]] =
    tpe.classSymbol.option.flatMap: classSymbol =>
      val children = proscenium.List.iterator(classSymbol.children).toList

      val variants = children.collect:
        case Symbol.Class(child) if child.caseClass => (child.name.s, child.tpe)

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

  // `@name` renames change the wire *keyword*, which positional index
  // dispatch never reads — but they mark intent the generator does not
  // otherwise honor for foci paths; renamed records stay on `Bintel.read`.
  private def hasRenames(classSymbol: Symbol.Class)(using Quotes): Boolean =
    val annotated = (parameters(classSymbol) ::: caseFields(classSymbol)).flatMap: symbol =>
      proscenium.List.iterator(symbol.annotations)

    annotated.exists: annotation => annotation.tpe <:< Type[adversaria.name[?]]

  // ── The product generator ──────────────────────────────────────────────
  // One struct body: the child count, then per child a keyword index — the
  // field's declaration position — and the member-typed payload. First
  // occurrence wins for non-repeatable fields (later occurrences are
  // consumed and discarded, exactly as the AST decoder parses every child);
  // repeatable fields gather every occurrence in stream order. Missing
  // fields take their declared default, then the text format's absent
  // semantics, with the same foci bookkeeping as the presented-`Tel`
  // decode.
  private[stratiform] def productBody[product: Lucid]
    ( reader: Term of (? <: BintelReader) )
    ( using Quotes )
  :   Term of product =

    productBody[product](reader, Cache())

  private def productBody[product: Lucid](reader: Term of (? <: BintelReader), cache: Cache)
    ( using Quotes )
  :   Term of product =

    val name = Type[product].dealias.show.s
    cache.active += name

    try productBody0[product](reader, cache) finally cache.active -= name

  private def productBody0[product: Lucid](reader: Term of (? <: BintelReader), cache: Cache)
    ( using Quotes )
  :   Term of product =

    val tpe = Type[product].dealias

    if !productSupported(tpe) then
      halt:
        m"""
          ${tpe.show} is not an inlinable BinTEL struct (a non-generic, top-level or
          object-nested case class with a single parameter list and no `@name` renames); use
          `Bintel.read`
        """

    val fields = caseFields(recordClass(tpe))
    val arity = fields.length
    val fieldNames: List[String] = fields.map(_.name.s)
    val fieldTypes: List[Type] = fields.map: field => tpe.memberType(field).dealias

    val plans: List[Plan] =
      List.range(0, arity).map: i => planFor[product](fieldNames(i), fieldTypes(i), cache)

    // The wire keyword of each field, for foci paths — kebab-cased as the
    // schema derivation names it.
    val keywords: List[String] =
      fieldNames.map: name => Tel.camelToKebab(name).s

    def body
      ( tactic:  Term of (? <: Tactic[Tel.Error]),
        foci:    Term of (? <: Foci[Tel.Focus]),
        focused: Term of Boolean,
        parser:  Term of (? <: BintelParser),
        btactic: Term of (? <: Tactic[Bintel.Error]) )
    :   Term of product =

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

      val unit: Term = '{()}

      def block(statements: Statement*)(result: Term): Term =
        Term.Block(statements, result)

      // One scalar-payload read per builtin kind, with the text format's
      // fault semantics.
      def leafRead(kind: Int): Term = kind.absolve match
        case KInt =>
          ' {
              val atom = Text($parser.directScalar()(using $btactic))

              Numerals.int(atom):
                raise(Tel.Error(Tel.Error.Reason.NotScalar(atom, t"Int")))(using $tactic)
                0
            }

        case KLong =>
          ' {
              val atom = Text($parser.directScalar()(using $btactic))

              Numerals.long(atom):
                raise(Tel.Error(Tel.Error.Reason.NotScalar(atom, t"Long")))(using $tactic)
                0L
            }

        case KBoolean =>
          ' {
              val atom = Text($parser.directScalar()(using $btactic))

              atom.s match
                case "true"  => true
                case "false" => false

                case _ =>
                  raise(Tel.Error(Tel.Error.Reason.NotScalar(atom, t"Boolean")))(using $tactic)
                  false
            }

        case KDouble =>
          ' {
              val atom = Text($parser.directScalar()(using $btactic))

              Numerals.double(atom):
                raise(Tel.Error(Tel.Error.Reason.NotScalar(atom, t"Double")))(using $tactic)
                0.0
            }

        case KText   => '{Text($parser.directScalar()(using $btactic))}
        case KString => '{$parser.directScalar()(using $btactic)}

      def leafSentinel(kind: Int): Term = kind.absolve match
        case KInt     => Term(0)
        case KLong    => Term(0L)
        case KBoolean => Term(false)
        case KDouble  => Term(0.0)
        case KText    => '{t""}
        case KString  => Term("")

      def seamRead(decoder: Term, encoding: Option[String]): Term =
        // An encoded leaf (§21.7) reads codec bytes; the decoded semantic
        // text then flows through the same `Decodable in Text` as the
        // UTF-8 form, so value semantics are identical either way.
        val atom: Term of String = encoding match
          case Some(name) => '{$parser.directEncodedScalar(${Term(name)})(using $btactic)}
          case None       => '{$parser.directScalar()(using $btactic)}

        '{Universal.cast[Any is Decodable in Text]($decoder).decoded(Text($atom))}

      // Per-field gathering state for repeatable fields: a typed builder. Opaque alias
      // fields have no direct `Factory`, so one is summoned at the underlying stdlib type
      // and the builder cast (a no-op at erasure, as the opaque alias erases to that type).
      val builders: scala.collection.immutable.Map[Int, Definition.Val] =
        List.range(0, arity).flatMap: index =>
          plans(index) match
            case Plan.Gather(_, elementType) =>
              elementType.absolve match
                case '[element] => fieldTypes(index).absolve match
                  case '[fieldType] =>
                    val made: Term = aliasCollectionUnderlying(fieldTypes(index)) match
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
                        ( ("builder"+index).tt, Type[scm.Builder[element, fieldType]], made )

                    Some(index -> builder)

            case _ =>
              None

        . toMap

      val builderDefs: List[Statement] = List.range(0, arity).flatMap(builders.get(_))

      // One local def per field, shaped for the JIT, wrapped in the same
      // per-field foci bookkeeping as the presented-`Tel` decode.
      val readDefs: List[Definition.Method] = List.range(0, arity).map: index =>
        val key: Term of String = Term(keywords(index))
        val keyword: Term of Text = '{$key.tt}

        def focusedOver[result: Lucid](raw: Term of result): Term of result =
          ' {
              if $focused then Tel.Parsable.focusingUnlocated($foci, $keyword)($raw) else $raw
            }

        def method(result: Type)(body: Term): Definition.Method =
          Definition.Method(("readField"+index).tt, Nil.to(proscenium.List), result)(_ => body)

        plans(index) match
          case Plan.Leaf(kind) =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                method(fieldTypes(index)):
                  focusedOver[fieldType](leafRead(kind).narrow[fieldType])

          case Plan.OptionalLeaf(kind) =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                method(fieldTypes(index)):
                  focusedOver[fieldType](leafRead(kind).narrow[fieldType])

          case Plan.Nested(instance) =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                val raw =
                  Universal.cast[BintelInlinable { type Self = fieldType }](instance)
                  . parse(reader)

                method(fieldTypes(index))(focusedOver[fieldType](raw))

          case Plan.OptionalNested(instance, innerType) =>
            innerType.absolve match
              case '[innerType] => fieldTypes(index).absolve match
                case '[fieldType] =>
                  val raw =
                    Universal.cast[BintelInlinable { type Self = innerType }](instance)
                    . parse(reader)

                  method(fieldTypes(index)):
                    focusedOver[fieldType]('{Universal.cast[fieldType]($raw)})

          case Plan.SeamText(decoder, encoding) =>
            fieldTypes(index).absolve match
              case '[fieldType] =>
                method(fieldTypes(index)):
                  focusedOver[fieldType]
                    ( '{Universal.cast[fieldType](${seamRead(decoder, encoding)})} )

          case Plan.Gather(element, elementType) =>
            elementType.absolve match
              case '[element] => fieldTypes(index).absolve match
                case '[fieldType] =>
                  val builder = builders(index).ref.narrow[scm.Builder[element, fieldType]]

                  val occurrence: Term of element = element match
                    case Elem.Scalar(kind) =>
                      leafRead(kind).narrow[element]

                    case Elem.Nested(instance0) =>
                      Universal.cast[BintelInlinable { type Self = element }](instance0)
                      . parse(reader)

                    case Elem.SeamText(decoder, encoding) =>
                      '{Universal.cast[element](${seamRead(decoder, encoding)})}

                  method(Type[Unit])('{$builder += ${focusedOver[element](occurrence)}})

      def arms: List[Term.Case] = List.range(0, arity).map: index =>
        def call: Term = Term.Apply(readDefs(index).ref)

        def unseen: Term =
          val seen = seens(index).ref.narrow[Boolean]
          '{!$seen}

        def first: Term =
          block(Term.Assign(slots(index).ref, call), Term.Assign(seens(index).ref, Term(true)))
            ( unit )

        val body: Term = plans(index) match
          case Plan.Gather(_, _) =>
            call

          case Plan.Leaf(_) =>
            // A later occurrence of a scalar field is skipped structurally,
            // as the AST decoder consumes it without a typed parse.
            Term.If(unseen, first, '{$parser.directSkipScalar()(using $btactic)})

          case _ =>
            // A later occurrence of any other field is consumed and
            // discarded — the AST decoder parses every child regardless.
            Term.If(unseen, first, block(call)(unit))

        Term.Case(Pattern.Value(Term(index)), body)

      def badIndex: Term.Case =
        Term.Case
          ( Pattern.Wildcard(),
            '{abort(Bintel.Error(Bintel.Error.Reason.BadKeywordIndex))(using $btactic)} )

      val total = Definition.Val("total".tt, Type[Int], '{$parser.directCount()(using $btactic)})
      val i = Definition.Var("i".tt, Type[Int], Term(0))
      val totalRef = total.ref.narrow[Int]
      val iRef = i.ref.narrow[Int]

      val step: Term =
        val kidx =
          Definition.Val("kidx".tt, Type[Int], '{$parser.directCount()(using $btactic)})

        block(kidx, Term.Match(kidx.ref, (arms ::: List(badIndex)).to(proscenium.List)))
          ( Term.Assign(i.ref, '{$iRef + 1}) )

      val loop: List[Statement] = List(total, i, Term.While('{$iRef < $totalRef}, step))

      // Missing fields: declared default, then the text format's absent
      // semantics under the field's focus.
      val absents: List[Term] = List.range(0, arity).map: index =>
        val key: Term of String = Term(keywords(index))
        val keyword: Term of Text = '{$key.tt}
        val position: Term of Int = Term(index)

        fieldTypes(index).absolve match
          case '[fieldType] =>
            def gathered: Term of fieldType =
              val builder = builders(index).ref
              '{Universal.cast[scm.Builder[?, fieldType]]($builder).result()}

            // A custom scalar aborts: a quote of `Nothing`, which is a term of any type wanted.
            val absentTerm: Term of fieldType = plans(index) match
              case Plan.Leaf(kind) =>
                val sentinel = leafSentinel(kind).narrow[fieldType]
                '{Tel.Parsable.missing[fieldType]($sentinel)(using $tactic)}

              case Plan.OptionalLeaf(_) | Plan.OptionalNested(_, _) =>
                '{Universal.cast[fieldType](vacuous.Unset)}

              case Plan.Nested(instance) =>
                Universal.cast[BintelInlinable { type Self = fieldType }](instance)
                . absent(tactic)

              case Plan.SeamText(_, _) =>
                '{abort(Tel.Error(Tel.Error.Reason.Absent))(using $tactic)}

              case Plan.Gather(_, _) =>
                gathered

            val resolveAbsent: Term =
              Term.Assign
                ( slots(index).ref,
                  ' {
                      val declared = wisteria.internal.default[product, fieldType]($position)

                      if !declared.absent then Universal.cast[fieldType](declared)
                      else Tel.Parsable.focusingUnlocated($foci, $keyword)($absentTerm)
                    } )

            val whenSeen: Term = plans(index) match
              case Plan.Gather(_, _) => Term.Assign(slots(index).ref, gathered)
              case _                 => unit

            val seen = seens(index).ref.narrow[Boolean]
            Term.If('{!$seen}, resolveAbsent, whenSeen)

      val construct: Term = Term.construct(tpe, slots.map(_.ref).to(proscenium.List)*)

      Term.Block
        ( (slots ::: seens ::: builderDefs ::: readDefs ::: loop ::: absents)
          . to(proscenium.List),
          construct )

      . narrow[product]

    ' {
        val tactic = infer[Tactic[Tel.Error]]
        val foci = infer[Foci[Tel.Focus]]
        val focused = foci.active
        val parser = Universal.cast[BintelParser]($reader.rawParser)
        val btactic = Universal.cast[Tactic[Bintel.Error]]($reader.rawTactic)
        ${body('tactic, 'foci, 'focused, 'parser, 'btactic)}
      }

  // ── The sum generator ──────────────────────────────────────────────────
  // A top-level sum's schema root is a struct with one `SelectRef` member:
  // one flat slot per variant, in declaration order, so the first child's
  // keyword index chooses the variant directly. Extra children are
  // consumed and discarded, as the AST decoder parses every child.
  private[stratiform] def sumBody[sum: Lucid](reader: Term of (? <: BintelReader))(using Quotes)
  :   Term of sum =

    sumBody[sum](reader, Cache())

  private def sumBody[sum: Lucid](reader: Term of (? <: BintelReader), cache: Cache)(using Quotes)
  :   Term of sum =

    val name = Type[sum].dealias.show.s
    cache.active += name

    try sumBody0[sum](reader, cache) finally cache.active -= name

  private def sumBody0[sum: Lucid](reader: Term of (? <: BintelReader), cache: Cache)(using Quotes)
  :   Term of sum =

    val variants = sumVariants(Type[sum].dealias).getOrElse:
      halt:
        m"""
          ${Type[sum].show} is not an inlinable BinTEL sum (a non-generic sealed type whose
          variants are all case classes); use `Bintel.read`
        """

    val arity = variants.length

    def instanceFor[variantType: Lucid](index: Int): BintelInlinable { type Self = variantType } =
      Universal.cast[BintelInlinable { type Self = variantType }]:
        resolve[variantType](cache).getOrElse:
          halt(m"no BintelInlinable for variant ${variants(index)(0)}")

    // A keyword index with no variant aborts: a quote of `Nothing`, which is a term of any type
    // wanted.
    def dispatch(index: Int, kidx: Term of Int, btactic: Term of (? <: Tactic[Bintel.Error]))
    :   Term of sum =

      if index == arity then
        '{abort(Bintel.Error(Bintel.Error.Reason.BadKeywordIndex))(using $btactic)}
      else
        variants(index)(1).absolve match
          case '[type variantType <: sum; variantType] =>
            val instance = instanceFor[variantType](index)

            ' {
                if $kidx == ${Term(index)} then
                  def parseVariant(): variantType = ${instance.parse(reader)}
                  parseVariant()
                else
                  ${dispatch(index + 1, kidx, btactic)}
              }

    def discard(index: Int, kidx: Term of Int, btactic: Term of (? <: Tactic[Bintel.Error]))
    :   Term of Unit =

      if index == arity then
        '{abort(Bintel.Error(Bintel.Error.Reason.BadKeywordIndex))(using $btactic)}
      else
        variants(index)(1).absolve match
          case '[type variantType <: sum; variantType] =>
            val instance = instanceFor[variantType](index)

            ' {
                if $kidx == ${Term(index)} then
                  def parseExtra(): variantType = ${instance.parse(reader)}
                  parseExtra()
                  ()
                else
                  ${discard(index + 1, kidx, btactic)}
              }

    ' {
        val tactic = infer[Tactic[Tel.Error]]
        val parser = Universal.cast[BintelParser]($reader.rawParser)
        val btactic = Universal.cast[Tactic[Bintel.Error]]($reader.rawTactic)
        val total = parser.directCount()(using btactic)

        if total == 0 then abort(Tel.Error(Tel.Error.Reason.Absent))(using tactic)
        else
          val kidx = parser.directCount()(using btactic)
          val result: sum = ${dispatch(0, 'kidx, 'btactic)}
          var i = 1

          while i < total do
            val extra = parser.directCount()(using btactic)
            ${discard(0, 'extra, 'btactic)}
            i += 1

          result
      }

  // ── The entry macro ────────────────────────────────────────────────────
  def inlinableParsable[value: Lucid]: Macro[value is Bintel.Parsable] =
    val cache: Cache = Cache()
    val tpe = Type[value].dealias

    val instance: BintelInlinable { type Self = value } =
      if productSupported(tpe) then BintelInlinable.ProductInlinable[value]()
      else if sumVariants(tpe).isDefined then BintelInlinable.SumInlinable[value]()
      else
        Universal.cast[BintelInlinable { type Self = value }]:
          summonViaStaging[value].getOrElse:
            halt(m"${tpe.show} is not an inlinable BinTEL struct or sum; use `Bintel.read`")

    ' {
        // Sealed per the codec-thunk pattern: the generated body resolves its
        // capabilities where it is spliced.
        // [quote-wall] codec seal inside quoted generated parser
        caps.unsafe.unsafeAssumePure[value is Bintel.Parsable]:
          new Bintel.Parsable.Direct[value]:
            protected def parseCarrier(reader0: AnyRef): value =
              // A capability class cannot be quoted into a pure hole, so
              // every use casts from the neutral carrier afresh.
              ${instance.parse('{Universal.cast[BintelReader](reader0)})}
      }
