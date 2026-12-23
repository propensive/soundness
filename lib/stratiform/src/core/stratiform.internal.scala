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

import scala.collection.immutable.Seq
import scala.collection.immutable.{List, Nil, ::}
import scala.quoted.{Expr, Quotes}
import scala.{annotation, caps}

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*

// Compile-time machinery for the `tel"…"` interpolator and extractor.
// Mirrors jacinta.internal in shape: the static parts of a StringContext
// are joined with a marker character, parsed at compile time using the
// runtime Tel.Parser, and the parsed AST is rebuilt as an Expr[Tel] with
// the marker positions filled by runtime hole values.
//
// Phase-2 scope: hole substitution is supported only at the atom-text
// position of a compound — `tel"name $juliet"` works because `$juliet`
// appears immediately after the `name` keyword's separating space. A
// compound-position spread or object/list spread is out of scope for
// this commit (and tracked in doc/spec-notes.md).

object internal:
  // The instances the staged modules generate. Those modules are not capture checked, so a
  // quote of theirs cannot write the type of the exclusive reader a `parse` method takes; the
  // instance is quoted here, around the bodies they give for it.
  def parsable[value: Lucid]
    ( entry: (Term of (? <: Tel.Reader), Term of Int) => Macro[value],
      whole: (Term of (? <: Tel.Reader)) => Macro[value] )
    ( using Quotes )
  :   Term of (value is Tel.Parsable) =

    ' {
        new Tel.Parsable:
          type Self = value

          def shape(): Morphology = Morphology.Any
          def parse(reader0: Tel.Reader^, indent: Int): value = ${entry('reader0, 'indent)}
          override def parse(reader0: Tel.Reader^): value = ${whole('reader0)}
      }

  def bintelParsable[value: Lucid](body: (Term of (? <: BintelReader)) => Macro[value])
    ( using Quotes )
  :   Term of (value is Bintel.Parsable) =

    ' {
        new Bintel.Parsable:
          type Self = value
          def parse(reader0: BintelReader^): value = ${body('reader0)}
      }

  // A native list, from Gigantism, as the stdlib list this file's macros work with.
  private def listed[element](elements: proscenium.List[element]): List[element] =
    proscenium.List.iterator(elements).toList

  // A list of (name, value) pairs, each already lifted, as the stdlib list the schema reads.
  private def paired[value: Lucid](pairs: List[Term of (Text, value)])
  :   Macro[scala.List[(Text, value)]] =

    '{scala.List(${Term.variadic[(Text, value)](pairs.to(proscenium.List))}*)}

  // The layer an `@assign` or `@retract` annotation names, read from the annotation's tree: its
  // argument must be a reference to a singleton object extending `Tel.Layer` with a literal name.
  // Anything else is a compile error at the argument, since only an object's type carries the
  // name statically, and only an object is one stable definition of the layer.
  private def layerName(annotation: Term)(using Quotes): String =
    def unwrap(term: Term): Term = term match
      case Term.Inlined(bindings, inner) if bindings.nil                  => unwrap(inner)
      case Term.Typed(inner, _)                                           => unwrap(inner)
      case other                                                          => other

    annotation match
      case Term.Apply(_, argument0) =>
        val argument = unwrap(argument0)

        argument.symbol match
          case Symbol.Module(_) =>
            ()

          case _ =>
            halt
              ( m"""
                  a layer must be named by its singleton object, declared as
                  `object <name> extends Tel.Layer("<name>")`
                """,
                argument0.position )

        def unnamed: Nothing =
          halt
            ( m"the layer's name must be a string literal, as in `Tel.Layer(\"<name>\")`",
              argument0.position )

        argument.tpe.widen match
          case '[type name <: String & Singleton; Tel.Layer[name]] => Type[name] match
            case Type.Constant(name: String) => name
            case _                           => unnamed

          case _ =>
            unnamed

      case _ =>
        halt(m"a layer annotation takes exactly one layer", annotation.position)

  private def annotated(symbols: List[Symbol], annotation: Type)(using Quotes): List[Term] =
    symbols.flatMap { symbol => listed(symbol.annotations) }.filter(_.tpe <:< annotation)

  // The class a product is derived for. A product may be derived at an intersection or
  // refinement of its class (a sum's variant is derived as `variant & sum`), which is not the
  // class itself.
  private def productClass(tpe: Type)(using Quotes): Optional[Symbol.Class] =
    tpe.dealias.simplified match
      case Type.Intersection(left, right) => productClass(left).or(productClass(right))
      case Type.Refinement(parent, _, _)  => productClass(parent)
      case other                          => other.classSymbol

  // The parameters of a class's constructor, and the field of the class which each one is. A
  // field's annotation may sit on the constructor parameter or on the field, so both are read.
  private def parameters(classSymbol: Optional[Symbol.Class])(using Quotes)
  :   List[(Symbol.Field, List[Symbol])] =

    classSymbol.lay(Nil): classSymbol =>
      val fields = listed(classSymbol.fields)

      listed(classSymbol.constructor.parameters).flatMap(listed(_)).map: parameter =>
        (parameter, parameter :: fields.filter(_.name.s == parameter.name.s).take(1))

  // The identity of the definition `derivation` derives to: its simple name, as wisteria names the
  // definition, and the names of the packages, objects and classes enclosing it, innermost first.
  // Two types of one simple name are told apart by it, and a type reached twice is recognised.
  def identityOf[derivation: Lucid]: Macro[Tels.Schematic.Identity] =
    def sum(tpe: Type): Boolean = tpe.symbol match
      case Symbol.Class(symbol) => !symbol.children.nil
      case _                    => false

    // The type is derived at an intersection or refinement of its class (a sum's variant is
    // derived as `variant & sum`), resolved as wisteria resolves the name.
    def resolve(tpe: Type): Type = tpe.dealias match
      case Type.Intersection(left, right) =>
        if left.termSymbol.absent && sum(left) then resolve(right) else resolve(left)

      case Type.Refinement(base, _, _) => resolve(base)
      case Type.Annotated(under)       => resolve(under)
      case other                       => other

    val resolved = resolve(Type[derivation])
    val symbol: Optional[Symbol] = resolved.termSymbol.or(resolved.symbol)

    // An object's class is named with a trailing `$`, which is not part of the name a user wrote.
    def enclosing(scope: Optional[Symbol]): List[String] = scope.lay(Nil): scope =>
      scope match
        case Symbol.Package(root) if root.root =>
          Nil

        case _ =>
          scope.name.s.stripSuffix("$") :: enclosing(scope.owner)

    val name: Term of String = Term(symbol.lay("<none>")(_.name.s.stripSuffix("$")))

    val segments = enclosing(symbol.let(_.owner)).map[Term of Text]: segment =>
      '{${Term(segment)}.tt}

    ' {
        Tels.Schematic.Identity
          ( $name.tt, proscenium.List(${Term.variadic[Text](segments.to(proscenium.List))}*) )
      }

  // The `@assign` layer of each field of `product` that has one, as (field, layer) pairs.
  def assignments[product: Lucid]: Macro[scala.List[(Text, Text)]] =
    val pairs = parameters(productClass(Type[product])).flatMap: (parameter, symbols) =>
      annotated(symbols, Type[assign]).map(layerName(_)).distinct.map: layer =>
        (parameter.name.s, layer)

    paired[Text]:
      pairs.map[Term of (Text, Text)]: (field, layer) => '{(${Term(field)}.tt, ${Term(layer)}.tt)}

  // The layout annotations of each field of `product` which carries any -- `@key`, `@index`,
  // `@encoding`, `@width` and `@intern` -- as (field, storage) pairs. Their arguments are read
  // from the annotations' trees, so each must be a literal; and what can be seen to be a mistake
  // where the type is declared is a compile error there, in the words the schema's own
  // validation would use of it.
  def storage[product: Lucid]: Macro[scala.List[(Text, Tels.Schematic.Storage)]] =
    // The literals among an annotation's arguments, in the order they are written.
    def literals(annotation: Term): List[Any] =
      listed(annotation.sweep { case Term.Literal(constant) => constant })

    def texts(annotation: Term): List[String] =
      literals(annotation).collect { case string: String => string }

    // Whether a field's type derives to a record or a select, which no scalar's storage
    // describes: a case class or a sum, or an optional one, or a collection of them.
    def structural(tpe: Type): Boolean = tpe.dealias match
      case Type.Union(left, right)  => structural(left) || structural(right)
      case Type.Applied(_, element) => structural(element)

      case other => other.symbol match
        case Symbol.Class(symbol) => symbol.caseClass || symbol.sealedClass || symbol.enumeration
        case _                    => false

    val pairs: List[(String, Term of Tels.Schematic.Storage)] =
      parameters(productClass(Type[product])).flatMap: (parameter, symbols) =>
        // An annotation may sit on the constructor parameter and on the field alike; a symbol
        // gives its annotations last first, and they are wanted in the order they are written.
        def all(annotation: Type): List[Term] =
          annotated(symbols, annotation).distinctBy(_.show.s).reverse

        val keys = all(Type[key])
        val interns = all(Type[intern])

        val indexes: List[List[String]] = all(Type[index]).map: annotation =>
          texts(annotation) match
            case Nil =>
              halt
                ( m"an index is declared by its paths, each written as a literal",
                  annotation.position )

            case paths =>
              paths

        val encodings: List[String] = all(Type[encoding]).map: annotation =>
          texts(annotation) match
            case name :: Nil => name
            case _           => halt(m"an encoding is named by a literal", annotation.position)

        val widths: List[Int] = all(Type[width]).map: annotation =>
          literals(annotation).collect { case bytes: Int => bytes } match
            case bytes :: Nil => bytes
            case _            => halt(m"a width is a literal number of bytes", annotation.position)

        val scalars = all(Type[encoding]) ::: all(Type[width]) ::: interns
        val label = parameter.name.s

        scalars.headOption.foreach: annotation =>
          if structural(parameter.info)
          then halt
            ( m"""
                the field $label is not a scalar, so it has no encoding, width or interning to
                declare
              """,
              annotation.position )

        if widths.nonEmpty && interns.nonEmpty then
          halt(m"a scalar declares both a `width` and `intern` (↯/t.2.31)", interns.head.position)

        if widths.nonEmpty && encodings.isEmpty then
          val encoded = parameter.info.absolve match
            case '[fieldType] => Term.summon[fieldType is Tel.Encoded[?]].present

          if !encoded
          then halt
            ( m"a scalar declares a `width` but no `encoding` (↯/t.2.27)",
              all(Type[width]).head.position )

        if encodings.distinct.length > 1 || widths.distinct.length > 1
        then halt(m"the field $label declares its storage twice", scalars.last.position)

        if keys.isEmpty && indexes.isEmpty && scalars.isEmpty then Nil else
          val paths = indexes.map[Term of proscenium.List[Text]]: index =>
            val texts = index.map[Term of Text]: path => '{${Term(path)}.tt}
            '{proscenium.List(${Term.variadic[Text](texts.to(proscenium.List))}*)}

          val encoding: Term of (? <: Optional[Text]) = encodings.headOption match
            case Some(name) => '{${Term(name)}.tt}
            case None       => '{Unset}

          val width: Term of (? <: Optional[Int]) = widths.headOption match
            case Some(bytes) => Term(bytes)
            case None        => '{Unset}

          val key: Term of Boolean = Term(keys.nonEmpty)
          val intern: Term of Boolean = Term(interns.nonEmpty)

          val storage: Term of Tels.Schematic.Storage =
            ' {
                Tels.Schematic.Storage
                  ( $key,
                    proscenium.List
                      (${Term.variadic[proscenium.List[Text]](paths.to(proscenium.List))}*),
                    $encoding,
                    $width,
                    $intern )
              }

          List(label -> storage)

    paired[Tels.Schematic.Storage]:
      pairs.map[Term of (Text, Tels.Schematic.Storage)]: (field, storage) =>
        '{(${Term(field)}.tt, $storage)}

  // The `@retract` layers of each case of the sum `sum`, as (case, layer) pairs. Retracting every
  // case of a sum from one layer would leave its `select` empty under that layer, so that a
  // required member of the type could never be written (E212); that is a compile error at the
  // last such annotation.
  def retractions[sum: Lucid]: Macro[scala.List[(Text, Text)]] =
    val sum: Optional[Symbol] = Type[sum].symbol
    val name: String = sum.lay("<none>")(_.name.s)

    val cases: List[Symbol] = sum match
      case Symbol.Class(sum) => listed(sum.children)
      case _                 => Nil

    // A case class's annotation may sit on the class or on its companion; an enum's singleton
    // case and a case object are each a value, whose annotations are its own.
    def symbols(symbol: Symbol): List[Symbol] = symbol match
      case Symbol.Class(variant) => variant :: variant.companion.option.toList
      case other                 => List(other)

    val annotations: List[(String, Term)] = cases.flatMap: child =>
      annotated(symbols(child), Type[retract]).map(child.name.s.stripSuffix("$") -> _)

    val pairs = annotations.map { (label, annotation) => (label, layerName(annotation)) }.distinct

    pairs.groupBy(_(1)).foreach: (layer, retracted) =>
      if cases.nonEmpty && retracted.map(_(0)).distinct.length == cases.length then
        val last = annotations.filter { (label, _) => retracted.exists(_(0) == label) }.last(1)

        halt
          ( m"""
              the layer $layer retracts every case of $name, which would leave nothing a member
              of type $name could hold under that layer (E212)
            """,
            last.position )

    paired[Text]:
      pairs.map[Term of (Text, Text)]: (label, layer) => '{(${Term(label)}.tt, ${Term(layer)}.tt)}

  // The marker character interleaved between the static parts. Chosen so
  // it never appears in legitimate TEL source (U+0001 SOH is not a valid
  // sigil and is unlikely to occur in human-authored TEL).
  private final val Marker: Char = '\u0001'
  private final val MarkerString: String = Marker.tt.s

  private def hasMarker(text: Text): Boolean =
    text.spot { index => text(index) == Marker }.present

  // Translate a `Tel.Error`'s span — a 0-based line with byte-oriented column and length into
  // the marker-joined `source` — to a source-file position, so the compiler's caret lands on
  // the offending TEL inside the literal. The markers are one character wide, matching
  // `sourcePosition`'s substitution gaps.
  private def errorPosition[origins <: Tuple: Lucid]
    ( error: Tel.Error, source: String, parts: List[String] )
    ( using Quotes )
  :   Position =

    val utf8 = java.nio.charset.StandardCharsets.UTF_8
    val bytes = source.getBytes(utf8).nn
    val line = error.span.startLine.lay(0)(_.n0)
    val column = error.span.startColumn.lay(0)(_.n0)
    val spanLength = error.span.length.or(1).max(1)

    def lineStart(remaining: Int, from: Int): Int =
      if remaining == 0 || from >= bytes.length then from else
        var index = from
        while index < bytes.length && bytes(index) != '\n'.toByte do index += 1
        lineStart(remaining - 1, (index + 1).min(bytes.length))

    val byteStart = (lineStart(line, 0) + column).min(bytes.length)
    val byteEnd = (byteStart + spanLength).min(bytes.length)
    val charStart = String(bytes, 0, byteStart, utf8).length
    val charEnd = String(bytes, 0, byteEnd, utf8).length

    contextual.Interpolation.sourcePosition
      ( parts.to(proscenium.List), contextual.Interpolation.decodeOrigins[origins],
        1, charStart, (charEnd - charStart).max(1) )

  // The `telp"…"` literal. Reuses `Telp.parse` at macro-expansion time; a
  // `Telp.Error`'s component index is mapped back to the character offset of
  // that component within the literal, and thence to a source position, so
  // the compiler's caret lands on the offending component. Mirrors
  // `jacinta.internal.jsonPointer`, including the rejection of substitutions.
  def telp[parts <: Tuple: Lucid, origins <: Tuple: Lucid](insertions: Term of Variadic[Any])
  :   Macro[Telp] =

    val parts: List[String] = listed(contextual.Interpolation.decodeParts[parts])

    val raw: String = parts match
      case List(raw) => raw
      case _         => halt(m"a TELP literal cannot have substitutions")

    // The character offset of the component at `index`: the first character
    // when the delimiter itself is missing or invalid, else the character
    // after the `index`th further occurrence of the delimiter.
    def offsetOf(index: Int): Int =
      val delimiter: String = raw.take(1)

      if raw.isEmpty || !Telp.delimiters.contains(delimiter) then 0 else
        @annotation.tailrec
        def advance(remaining: Int, from: Int): Int =
          if remaining == 0 then from else
            val next = raw.indexOf(delimiter, from)
            if next < 0 then raw.length else advance(remaining - 1, next + 1)

        advance(index, 1).min(raw.length - 1)

    given Diagnostics = Diagnostics.omit

    recover:
      case error: Telp.Error =>
        val position =
          contextual.Interpolation.sourcePosition
            ( parts.to(proscenium.List), contextual.Interpolation.decodeOrigins[origins], 1,
              offsetOf(error.index), 1 )

        // Every fault the parser finds in a path's text is one kind of failure (telp.md §7), so
        // which rule of the syntax was broken is said here, where the text is at hand.
        val rule: Message =
          if raw.isEmpty then m"a path cannot be empty"
          else if !Telp.delimiters.contains(raw.take(1)) then
            m"""
              its first character must be the delimiter which separates its components, one of
              ${Telp.delimiters}, and ${raw.take(1).tt} is not
            """
          else if raw.contains("\n") || raw.contains("\r") then
            m"a component cannot contain a line break"
          else
            m"a component cannot be empty"

        halt(error, m"${error.message}: $rule", position)

    . protect(Telp.parse(raw.tt))

    '{Telp.unsafeParse(${Term(raw)}.tt)(using Unsafe)}

  def interpolator[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( insertions0: Term of Variadic[Any] )
  :   Macro[Tel] =

    val parts: List[String] = listed(contextual.Interpolation.decodeParts[parts])
    val source: String = parts.mkString(MarkerString)
    val data: Data = Array.from(source.getBytes("UTF-8").nn.iterator)

    val insertions: Seq[Term of Any] = insertions0.absolve match
      case Term.Variadic(insertions) => proscenium.List.iterator(insertions).toVector

    // Parse the assembled source at compile-time to validate syntax. If
    // parsing fails, halt the macro with the error code as the message.
    val document: Tel.Document =
      given Diagnostics = Diagnostics.omit

      // `record` is overridden too: the parser reports recoverable errors (e.g. odd
      // indentation) by raising rather than aborting, and both must land positioned.
      given Tactic.Halt[Tel.Error, Tel.Document] = new Tactic.Halt[Tel.Error, Tel.Document]:
        private def fail(telError: Tel.Error): Nothing =
          halt
            ( telError,
              m"the tel\"…\" literal is invalid because ${telError.reason}",
              errorPosition[origins](telError, source, parts) )

        override def record(error: Diagnostics ?=> Tel.Error): Unit = fail(error)
        override def abort(error: Diagnostics ?=> Tel.Error): Nothing = fail(error)

      Tel.Parser.parse(data)

    abortive:
      var holeIndex: Int = 0

      def consumeHole(): Term of Any =
        val expr = insertions(holeIndex)
        holeIndex += 1
        expr

      def encodeAtomText(term: Term of Any): Term of Text = term.absolve match
        case '{$value: tpe} =>
          val encodable = Term.summon[(? >: tpe) is Encodable in Tel].or:
            halt
              ( m"a value of ${Type[tpe].show} is not Encodable in Tel",
                term.underlying.position )

          '{$encodable.encode($value).primaryAtom}

      // Replace marker occurrences in an atom's Text with the runtime
      // encoded value of the corresponding hole. The hole's encoded form
      // is the first inline atom's text of the produced Tel.
      def substituteMarker(text: Text): Term of Text =
        if !hasMarker(text) then '{${Term(text.s)}.tt}
        else
          val s = text.s
          val pieces = s.split(MarkerString, -1).nn
          var result: Term of String = Term(pieces(0).nn)
          var i = 1

          while i < pieces.length do
            val fragment = encodeAtomText(consumeHole())
            val partExpr: Term of String = Term(pieces(i).nn)
            result = '{$result + $fragment.s + $partExpr}
            i += 1

          '{$result.tt}

      def emitAtom(atom: Tel.Atom): Expr[Tel.Atom] = atom match
        case Tel.Atom.Inline(text, precedingSpaces) =>
          val textExpr = substituteMarker(text)
          val psExpr: Term of Int = Term(precedingSpaces)
          '{Tel.Atom.Inline($textExpr, $psExpr): Tel.Atom}

        case Tel.Atom.Source(text) =>
          val textExpr = substituteMarker(text)
          '{Tel.Atom.Source($textExpr): Tel.Atom}

        case Tel.Atom.Literal(delimiter, text) =>
          val delimExpr: Term of String = Term(delimiter.s)
          val textExpr = substituteMarker(text)
          '{Tel.Atom.Literal($delimExpr.tt, $textExpr): Tel.Atom}

      // The casts happen on the `Expr`s, outside the quotes: any frozen-array-typed term
      // inside a quote picks up a fresh `any.rd` capability that cannot flow into `^{}`.
      // The emitted arrays are fresh and never written, so the frozen form is sound.
      def emitAtomsArray(atoms: Array[Tel.Atom]^{}): Expr[Array[Tel.Atom]^{}] =
        Term.array[Tel.Atom](atoms.map(emitAtom(_).term)*).expr

      def emitComment(c: Tel.Comment): Expr[Tel.Comment] =
        '{Tel.Comment(${Term(c.text.s)}.tt)}

      def emitTabulation(t: Tel.Tabulation): Term of Tel.Tabulation =
        val markers = Term.array[Int](t.markerOffsets.map(Term[Int, Int](_))*)
        val headings = Term.array[Text](t.headings.map(Term[Text, Text](_))*)
        '{Tel.Tabulation($markers, $headings)}

      def emitCompound(c: Tel.Compound): Expr[Tel.Compound] =
        val keywordExpr: Term of String = Term(c.keyword.s)
        val atomsExpr = emitAtomsArray(c.atoms)

        val remarkExpr: Term of (? <: Optional[Text]) = c.remark match
          case text: Text => '{${Term(text.s)}.tt: Optional[Text]}
          case _          => '{Unset}

        val childrenExpr = emitBlocks(c.children)
        '{Tel.Compound(${keywordExpr}.tt, $atomsExpr, $remarkExpr, $childrenExpr)}

      def emitBlock(b: Tel.Block): Expr[Tel.Block] =
        val comments = Term.array[Tel.Comment](b.comments.map(emitComment(_).term)*)

        val tab: Term of (? <: Optional[Tel.Tabulation]) = b.tabulation match
          case t: Tel.Tabulation => '{${emitTabulation(t)}: Optional[Tel.Tabulation]}
          case _                 => '{Unset}

        val compounds = Term.array[Tel.Compound](b.compounds.map(emitCompound(_).term)*)

        val tbl: Term of Int = Term(b.trailingBlankLines)
        '{Tel.Block($comments, $tab, $compounds, $tbl)}

      def emitBlocks(blocks: Array[Tel.Block]^{}): Expr[Array[Tel.Block]^{}] =
        Term.array[Tel.Block](blocks.map(emitBlock(_).term)*).expr

      val directiveExpr: Term of (? <: Optional[Text]) = document.interpreterDirective match
        case text: Text => '{${Term(text.s)}.tt: Optional[Text]}
        case _          => '{Unset}

      val pragmaExpr: Term of (? <: Optional[Tel.Pragma]) = document.pragma match
        case p: Tel.Pragma =>
          val versionExpr = '{(${Term(p.version._1)}, ${Term(p.version._2)})}

          val referenceExpr: Term of (? <: Optional[Tel.Pragma.Reference]) = p.reference match
            case r: Tel.Pragma.Reference =>
              val selectorExpr: Term of (? <: Optional[Tel.Pragma.Reference.Selector]) =
                r.selector match
                  case Tel.Pragma.Reference.Selector.Version(major, minor, patch) =>
                    val version: Term of Tel.Pragma.Reference.Selector =
                      ' {
                          Tel.Pragma.Reference.Selector.Version
                            ( ${Term(major)}, ${Term(minor)}, ${Term(patch)} )
                        }

                    '{$version: Optional[Tel.Pragma.Reference.Selector]}

                  case Tel.Pragma.Reference.Selector.Tag(name) =>
                    val tag: Term of Tel.Pragma.Reference.Selector =
                      '{Tel.Pragma.Reference.Selector.Tag(${Term(name.s)}.tt)}

                    '{$tag: Optional[Tel.Pragma.Reference.Selector]}

                  case _ =>
                    '{Unset}

              val ref: Term of Tel.Pragma.Reference =
                '{Tel.Pragma.Reference(${Term(r.domain.s)}.tt, ${Term(r.name.s)}.tt, $selectorExpr)}

              '{$ref: Optional[Tel.Pragma.Reference]}

            case _ =>
              '{Unset}

          // Hoisted from the `map` below: a quote inside a combinator lambda in a macro
          // risks the `wildApprox` crash.
          def liftText(s: String): Term of Text = '{${Term(s)}.tt}

          val layersExpr: Term of proscenium.List[Text] =
            Term.list[Text](p.layers.map { layer => liftText(layer.s) })

          val signatureExpr: Term of (? <: Optional[Text]) = p.signature match
            case text: Text => '{${Term(text.s)}.tt: Optional[Text]}
            case _          => '{Unset}

          val sigilExpr: Term of (? <: Optional[Char]) = p.sigil match
            case c: Char => '{${Term(c)}: Optional[Char]}
            case _       => '{Unset}

          val bodyExpr = emitBlocks(p.children)

          val pragma: Term of Tel.Pragma =
            ' {
                Tel.Pragma
                  ( $versionExpr,
                    $referenceExpr,
                    $layersExpr,
                    $signatureExpr,
                    $sigilExpr,
                    $bodyExpr )
              }

          '{$pragma: Optional[Tel.Pragma]}

        case _ =>
          '{Unset}

      val lineEndingsExpr: Term of (? <: Tel.LineEndings) = document.lineEndings match
        case Tel.LineEndings.Lf   => '{Tel.LineEndings.Lf}
        case Tel.LineEndings.Crlf => '{Tel.LineEndings.Crlf}

      val childrenExpr = emitBlocks(document.children)

      '{Tel.make(Tel.Document($directiveExpr, $pragmaExpr, $lineEndingsExpr, 0, $childrenExpr))}

  // The extractor counterpart to `interpolator`. Parses the pattern at
  // compile time and produces a function that matches a runtime Tel
  // value against the structural shape, binding marker-containing atom
  // texts to the corresponding hole positions.
  //
  // Returns per contextual.Extrapolation[Tel]:
  //   - Boolean        for 0 holes
  //   - Option[Tel]    for 1 hole (the captured atom-as-scalar Tel)
  //   - Option[Tuple]  for 2+ holes (tuple of captured scalar Tels)
  def extractor[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( scrutinee: Term of Tel )
  :   Macro[Boolean | Option[Tuple | Tel]] =

    val parts: List[String] = listed(contextual.Interpolation.decodeParts[parts])
    val source: String = parts.mkString(MarkerString)
    val holeCount = parts.length - 1

    // Parse the pattern at compile time to validate syntax (and to halt
    // the macro with a clean source-positioned error if it's malformed).
    locally:
      given Diagnostics = Diagnostics.omit

      given Tactic.Halt[Tel.Error, Tel.Document] = new Tactic.Halt[Tel.Error, Tel.Document]:
        private def fail(telError: Tel.Error): Nothing =
          halt
            ( telError,
              m"the tel\"…\" pattern is invalid because ${telError.reason}",
              errorPosition[origins](telError, source, parts) )

        override def record(error: Diagnostics ?=> Tel.Error): Unit = fail(error)
        override def abort(error: Diagnostics ?=> Tel.Error): Nothing = fail(error)

      Tel.Parser.parse(Array.from(source.getBytes("UTF-8").nn.iterator))

    // At runtime the matcher re-parses the assembled pattern source from
    // an embedded byte literal. We could emit the pre-parsed AST as an
    // Expr but that's a substantial amount of code; re-parsing once per
    // match-site invocation is cheap enough for the macro's purpose.
    val patternBytes =
      Term.variadic[Byte]:
        proscenium.List.from(source.getBytes("UTF-8").nn.iterator.map(Term[Byte, Byte](_)))

    val patternBytesExpr: Expr[Data] =
      Universal.cast[Expr[Data]]:
        // In-quote cast so the expanded tree is `Data`-typed; the outer `Expr` cast erases
        // the fresh `any.rd` the checker puts on any frozen-array-typed quote.
        '{Universal.cast[Data](scala.Array[Byte]($patternBytes*))}

    val markerExpr: Term of Char = Term(Marker)

    val matchResult: Term of Option[List[Tel]] =
      ' {
          val pattern: Tel.Document =
            contingency.unsafely(Tel.Parser.parse($patternBytesExpr))

          stratiform.internal.matchDocument(pattern, $scrutinee, $markerExpr)
        }

    if holeCount == 0 then '{$matchResult.isDefined: Boolean}
    else if holeCount == 1 then '{$matchResult.map(_.head): Option[Tel]}
    else
      Type.tuple(List.fill(holeCount)(Type[Tel]).to(proscenium.List)*).absolve match
        case '[type result <: Tuple; result] =>
          ' {
              $matchResult.map: captures =>
                val arr: scala.Array[Object] = Universal.cast[scala.Array[Object]](captures.toArray)
                Universal.cast[result](scala.runtime.Tuples.fromArray(arr))
            }

  // Runtime matcher: returns Some(captures) if input structurally matches
  // pattern (allowing marker characters in pattern atom-texts as capture
  // sites), None otherwise. Captures are emitted in document order.
  def matchDocument
    ( pattern: Tel.Document, input: Tel, marker: Char )
  :   Option[List[Tel]] =

    val captures = scala.collection.mutable.ListBuffer.empty[Tel]

    if matchBlocks(pattern.children, input.subtree.children, marker, captures)
    then Some(captures.toList)
    else None

  private def matchBlocks
    ( pattern: Array[Tel.Block]^{},
     input:   Array[Tel.Block]^{},
     marker:  Char,
     out:     scala.collection.mutable.ListBuffer[Tel] )
  :   Boolean =

    pattern.coextent(input).lay(false): shared =>
      pattern.spot: index => !matchBlock(pattern(index), input(shared(index)), marker, out)
      . absent

  private def matchBlock
    ( pattern: Tel.Block,
     input:   Tel.Block,
     marker:  Char,
     out:     scala.collection.mutable.ListBuffer[Tel] )
  :   Boolean =

    if pattern.compounds.length != input.compounds.length then false
    else
      val left = pattern.compounds
      val right = input.compounds

      left.spot: index => !right.at(index).lay(false)(matchCompound(left.at(index), _, marker, out))
      . absent

  private def matchCompound
    ( pattern: Tel.Compound,
     input:   Tel.Compound,
     marker:  Char,
     out:     scala.collection.mutable.ListBuffer[Tel] )
  :   Boolean =

    if pattern.keyword != input.keyword then false
    else if pattern.atoms.length != input.atoms.length then false
    else
      val left = pattern.atoms
      val right = input.atoms

      val atoms = left.spot: index =>
        !right.at(index).lay(false)(matchAtom(left.at(index), _, marker, out))

      . absent

      atoms && matchBlocks(pattern.children, input.children, marker, out)

  private def matchAtom
    ( pattern: Tel.Atom,
     input:   Tel.Atom,
     marker:  Char,
     out:     scala.collection.mutable.ListBuffer[Tel] )
  :     Boolean = pattern match
    case Tel.Atom.Inline(patText, _) =>
      input match
        case Tel.Atom.Inline(inText, _) => matchAtomText(patText, inText, marker, out)
        case _                          => false

    case Tel.Atom.Source(patText) =>
      input match
        case Tel.Atom.Source(inText) => matchAtomText(patText, inText, marker, out)
        case _                       => false

    case Tel.Atom.Literal(patDelim, patText) =>
      input match
        case Tel.Atom.Literal(inDelim, inText) if patDelim == inDelim =>
          matchAtomText(patText, inText, marker, out)

        case _ => false

  // Match a pattern atom text against an input atom text. The pattern
  // is split by the marker character into N+1 literal segments
  // separated by N hole markers (N >= 0); a successful match
  // satisfies:
  //   - the input starts with segment(0) (prefix)
  //   - the input ends with segment(N) (suffix)
  //   - for each interior marker, the next occurrence of the
  //     following segment is found left-to-right, and the substring
  //     between consumed segments is captured as a `Tel.scalar`
  //
  // Patterns with zero markers degenerate to a literal equality
  // check. Captures are appended to `out` in left-to-right pattern
  // order.
  private def matchAtomText
    ( pattern: Text,
     input:   Text,
     marker:  Char,
     out:     scala.collection.mutable.ListBuffer[Tel] )
  :   Boolean =

    import scala.language.unsafeNulls
    val p: String = pattern.s
    val s: String = input.s

    // Split pattern at every marker; pieces.length == markerCount + 1.
    val pieces = scala.collection.mutable.ArrayBuffer.empty[String]
    var start = 0
    var i = 0

    while i < p.length do
      if p.charAt(i) == marker then
        pieces += p.substring(start, i).nn
        start = i + 1

      i += 1

    pieces += p.substring(start).nn

    if pieces.length == 1 then p == s
    else
      val prefix = pieces(0)
      val suffix = pieces(pieces.length - 1)

      if !s.startsWith(prefix) then false
      else if !s.endsWith(suffix) then false
      else if s.length < prefix.length + suffix.length then false
      else
        // Left-to-right scan the interior segments. The captures
        // are appended to a local buffer so we can roll back on a
        // mid-pattern mismatch without leaving partial captures in
        // `out`.
        val local = scala.collection.mutable.ListBuffer.empty[Tel]
        var pos = prefix.length
        val end = s.length - suffix.length
        var idx = 1
        var ok = true

        while ok && idx < pieces.length - 1 do
          val seg = pieces(idx)

          val found =
            if seg.isEmpty then pos else s.indexOf(seg, pos)

          if found < 0 || found > end then ok = false
          else
            local += Tel.scalar(s.substring(pos, found).nn.tt)
            pos = found + seg.length
            idx += 1

        if !ok then false
        else
          local += Tel.scalar(s.substring(pos, end).nn.tt)
          out ++= local
          true

  // ── Staged parser generation ──────────────────────────────────────────────
  // Generates a monomorphic `Tel.Parsable` for a case class: field values
  // live in typed locals, keywords dispatch through packed-`Long` literal
  // comparisons (with a linear text step for unpackable keywords), builtin
  // primitives read inline off the reader, and the record is built by a
  // direct constructor call — no `Array[Any]` buffer, no `Mirror`, no
  // per-field boxing. Field types beyond the builtins resolve through
  // `Tel.Field` instances (summoned at expansion, initialized lazily so
  // recursive references stay deferred), so semantics — wire keywords,
  // gathering of repeatable fields, first-match-wins duplicates, defaults,
  // absents, error foci — are identical to `ParsableDerivation`. The body is
  // assembled from reflection trees with only small, immediately-scoped
  // quotes: chained quotes carrying `Type` bindings through closures are
  // unpicklable.

  private enum StagedKind derives Discernible:
    case IntK, LongK, BooleanK, TextK, StringK, InstanceK

  def stagedParsable[value: Lucid](renames: Term of Map[Text, Text]): Macro[value is Tel.Parsable] =
    import StagedKind.*

    val tpe = Type[value].dealias
    val classSymbol = tpe.classSymbol.or(halt(m"staged parsing requires a case class"))

    if !classSymbol.caseClass then
      halt:
        m"""
          staged parsing requires a case class; sums and other types use `Tel.Parsable.derived`
        """

    // A class which a method or a value owns is local to it.
    classSymbol.owner match
      case Symbol.Method(_) | Symbol.Field(_) =>
        halt:
          m"""
            staged parsing requires a top-level or object-nested case class; method-local classes
            use `Tel.Parsable.derived`
          """

      case _ =>
        ()

    if proscenium.List.size(classSymbol.constructor.parameters) != 1 then
      halt(m"staged parsing requires a single parameter list; use `Tel.Parsable.derived`")

    def block(statements: Statement*)(result: Term): Term = Term.Block(statements, result)

    def kindOf(fieldType: Type): StagedKind =
      if fieldType =:= Type[Int] then IntK
      else if fieldType =:= Type[Long] then LongK
      else if fieldType =:= Type[Boolean] then BooleanK
      else if fieldType =:= Type[Text] then TextK
      else if fieldType =:= Type[String] then StringK
      else InstanceK

    // Keywords compile to literal packed-word comparisons when no `@name`
    // annotation can rename them (renames resolve at runtime, so annotated
    // classes keep the linear text step for every keyword). The literals use
    // the same camel→kebab mapping `Tel.Parsable.wireKeywords` applies at
    // runtime. A wire keyword that cannot pack (longer than eight bytes)
    // still parses: it always arrives as `KeywordOpaque` and takes the
    // general text step, which matches all fields by string.
    val literalKeys: Boolean =
      val symbols: List[Symbol] =
        listed(classSymbol.constructor.parameters).flatMap(listed(_)) ::: listed(classSymbol.fields)

      annotated(symbols, Type[adversaria.name[?]]).isEmpty

    def packedKeyword(name: String): Option[Long] =
      val length = name.length

      val packs = length > 0 && length <= 8 && name.forall: char => char >= '!' && char <= '~'

      if !packs then None else
        var word = 0L
        var position = 0

        while position < length do
          word |= (name.charAt(position).toLong & 0xFF) << (position*8)
          position += 1

        Some(word)

    // Everything generation needs about one field, so that each step maps over the fields rather
    // than lining up parallel lists by position. `index` is the field's position in the
    // constructor, which the generated code carries as a literal; `packed` is its wire keyword
    // as a literal word, when it packs.
    case class Field
      ( index:     Int,
        name:      String,
        fieldType: Type,
        kind:      StagedKind,
        packed:    Option[Long] )

    val fields: List[Field] = listed(classSymbol.fields).zipWithIndex.map: (symbol, index) =>
      val fieldType = tpe.memberType(symbol).dealias
      val name = symbol.name.s
      Field(index, name, fieldType, kindOf(fieldType), packedKeyword(Tel.camelToKebab(name).s))

    def summonField(field: Field): Term of (? <: Tel.Field | Null) =
      if field.kind != InstanceK then '{null}
      else field.fieldType.absolve match
        case '[fieldType] =>
          Term.summon[fieldType is Tel.Field].or:
            halt(m"no Tel.Field instance for field ${field.name}: ${field.fieldType.show}")

    def declaredDefault(field: Field): Term of Any = field.fieldType.absolve match
      case '[fieldType] =>
        '{wisteria.internal.default[value, fieldType](${Term(field.index)}): Any}

    def zero(fieldType: Type): Term =
      if fieldType =:= Type[Int] then Term(0)
      else if fieldType =:= Type[Long] then Term(0L)
      else if fieldType =:= Type[Boolean] then Term(false)
      else fieldType.absolve match
        case '[fieldType] => '{Universal.cast[fieldType](null)}

    // The reader, the foci and the tactic are capabilities, each a term known by its bound. The
    // arrays are frozen, and stay `Expr`s: each is passed as the quote of a value in a quote,
    // which is known only to be readable, and that does not conform to a bound which is frozen
    // unless it is boxed, as it is in an `Expr`.
    def body
      ( reader:      Term of (? <: Tel.Reader),
        indent:      Term of Int,
        foci:        Term of (? <: Foci[Tel.Focus]),
        tactic:      Term of (? <: Tactic[Tel.Error]),
        keys:        Expr[Array[String]^{}],
        instances:   Expr[Array[Tel.Field | Null]^{}],
        repeatables: Expr[Array[Boolean]^{}],
        fallbacks:   Expr[Array[Any]^{}],
        table:       Term of AnyRef,
        lineAtoms:   Option[Expr[Array[Tel.Atom]^{}]] )
    :   Term of value =

      val bufferType = Type[scala.collection.mutable.ListBuffer[Any] | Null]

      // A field's mutable locals in the generated reader: its value; whether it has been
      // filled; whether a positionally-assigned atom filled it rather than a keyword child — a
      // later same-keyword child then fills a non-repeatable member twice (§20.2 step 5c); and,
      // for a field that may gather (a repeatable instance), its occurrence buffer, allocated
      // lazily on the first occurrence. Each is its definition and, by `ref`, a reference to it.
      case class Local
        ( field:      Field,
          slot:       Definition.Val,
          seen:       Definition.Val,
          atomFilled: Definition.Val,
          buffer:     Option[Definition.Val] )

      val locals: List[Local] = fields.map: field =>
        def local(prefix: String, tpe: Type, initial: Term): Definition.Val =
          Definition.Var((prefix+field.index).tt, tpe, initial)

        val buffer =
          if field.kind != InstanceK then None else Some(local("gather", bufferType, '{null}))

        Local
          ( field,
            local("slot", field.fieldType, zero(field.fieldType)),
            local("seen", Type[Boolean], Term(false)),
            local("atom", Type[Boolean], Term(false)),
            buffer )

      val unit: Term = '{()}

      // One dispatch arm per field: read the value (with focus bookkeeping),
      // honoring the derived engine's semantics — a repeatable field gathers
      // every occurrence, a non-repeatable one keeps its first and skips the
      // rest.
      val arms: List[Term.Case] = locals.map: local =>
        val index = local.field.index

        val keyText: Term of Text = '{$keys.readUnchecked(${Term(index)}).tt}

        def firstWins(read: Term): Term =
          Term.If
            ( local.seen.ref,
              block
                ( Term.If
                    ( local.atomFilled.ref,
                      '{Tel.Parsable.duplicateFill()(using $tactic)},
                      unit ) )
                ( '{$reader.skipEntry($indent)} ),
              block
                ( Term.Assign(local.slot.ref, read), Term.Assign(local.seen.ref, Term(true)) )
                ( unit ) )

        val rhs: Term = local.field.fieldType.absolve match
          case '[fieldType] =>
            local.field.kind match
              case IntK =>
                firstWins:
                  ' {
                      Tel.Parsable.focusing($foci, $reader, $keyText):
                        $reader.int().lay(Tel.Parsable.scalarFault($reader, t"Int", 0))(identity)
                    }

              case LongK =>
                firstWins:
                  ' {
                      Tel.Parsable.focusing($foci, $reader, $keyText):
                        $reader.long().lay(Tel.Parsable.scalarFault($reader, t"Long", 0L))(identity)
                    }

              case BooleanK =>
                firstWins:
                  ' {
                      Tel.Parsable.focusing($foci, $reader, $keyText):
                        $reader.boolean()
                        . lay(Tel.Parsable.scalarFault($reader, t"Boolean", false))(identity)
                    }

              case TextK =>
                firstWins:
                  ' {
                      Tel.Parsable.focusing($foci, $reader, $keyText):
                        $reader.atom()
                        . lay { $reader.fault(Tel.Error.Reason.Absent); t"" } (identity)
                    }

              case StringK =>
                firstWins:
                  ' {
                      Tel.Parsable.focusing($foci, $reader, $keyText):
                        $reader.atom()
                        . lay { $reader.fault(Tel.Error.Reason.Absent); "" } (_.s)
                    }

              case InstanceK =>
                val bufferRef = local.buffer.get.ref

                val bufferExpr =
                  bufferRef.narrow[scala.collection.mutable.ListBuffer[Any] | Null]

                val ensure: Term =
                  Term.If
                    ( '{$bufferExpr == null},
                      Term.Assign(bufferRef, '{scala.collection.mutable.ListBuffer.empty[Any]}),
                      unit )

                val append: Term =
                  ' {
                      Universal.cast[scala.collection.mutable.ListBuffer[Any]]($bufferExpr).addOne
                        ( Tel.Parsable.focusing($foci, $reader, $keyText):
                            Tel.Parsable.parseElement
                              ( Universal.cast[Tel.Parsing]
                                  ( $instances.readUnchecked(${Term(index)}) ),
                                $reader,
                                $indent ) )
                    }

                val read: Term =
                  ' {
                      Tel.Parsable.focusing($foci, $reader, $keyText):
                        Universal.cast[fieldType is Tel.Field]:
                          $instances.readUnchecked(${Term(index)})

                        . parse($reader, $indent)
                    }

                Term.If
                  ( '{$repeatables.readUnchecked(${Term(index)})},
                    block(ensure, append)(unit),
                    firstWins(read) )

        Term.Case(Pattern.Value(Term(index)), rhs)

      val fallthrough = Term.Case(Pattern.Wildcard(), '{$reader.skipEntry($indent)})

      // The §19.2 atom phase over the entry line's own atoms, run before the
      // keyword loop so a repeatable field's atoms precede its same-keyword
      // children (§18.3 step 4). Generated only for the entry form — the
      // document root carries no atoms (§20.2) — and guarded at runtime, so
      // the dominant atomless shape pays a single length test.
      val prepass: List[Statement] = lineAtoms.toList.map[Statement]: atoms =>
        val assignment =
          Definition.Val
            ( t"positional",
              Type[AnyRef],
              '{Tel.Parsable.positionalAssign($table, $atoms)(using $tactic)} )

        val assignmentExpr = assignment.ref.narrow[AnyRef]

        val deliveries: List[Statement] = locals.map[Statement]: local =>
          val index = local.field.index

          val keyText: Term of Text = '{$keys.readUnchecked(${Term(index)}).tt}

          val count: Term of Int =
            '{Tel.Parsable.positionalCount($assignmentExpr, ${Term(index)})}

          val first: Term of Text =
            '{Tel.Parsable.positionalText($assignmentExpr, ${Term(index)}, 0)}

          // A slot filled from an atom is `seen`, so the keyword loop's
          // first-wins step skips a later same-keyword child (and reports
          // the duplicate fill).
          def fill(value: Term): Term =
            block
              ( Term.Assign(local.slot.ref, value),
                Term.Assign(local.seen.ref, Term(true)),
                Term.Assign(local.atomFilled.ref, Term(true)) )
              ( unit )

          val deliver: Term = local.field.fieldType.absolve match
            case '[fieldType] =>
              local.field.kind match
                case IntK =>
                  fill:
                    ' {
                        Tel.Parsable.focusing($foci, $reader, $keyText):
                          Tel.Parsable.atomInt($first)(using $tactic)
                      }

                case LongK =>
                  fill:
                    ' {
                        Tel.Parsable.focusing($foci, $reader, $keyText):
                          Tel.Parsable.atomLong($first)(using $tactic)
                      }

                case BooleanK =>
                  fill:
                    ' {
                        Tel.Parsable.focusing($foci, $reader, $keyText):
                          Tel.Parsable.atomBoolean($first)(using $tactic)
                      }

                case TextK => fill(first)

                case StringK => fill('{$first.s})

                case InstanceK =>
                  val bufferRef = local.buffer.get.ref

                  val bufferExpr =
                    bufferRef.narrow[scala.collection.mutable.ListBuffer[Any] | Null]

                  val ensure: Term =
                    Term.If
                      ( '{$bufferExpr == null},
                        Term.Assign(bufferRef, '{scala.collection.mutable.ListBuffer.empty[Any]}),
                        unit )

                  // §19.2: a repeatable member takes every atom assigned to
                  // it, each becoming one gathered occurrence.
                  val gather: Term =
                    ' {
                        var occurrence = 0

                        while occurrence < $count do
                          Universal.cast[scala.collection.mutable.ListBuffer[Any]]($bufferExpr)
                          . addOne
                            ( Tel.Parsable.focusing($foci, $reader, $keyText):
                                Tel.Parsable.parseAtomElement
                                  ( Universal.cast[Tel.Parsing]
                                      ( $instances.readUnchecked(${Term(index)}) ),
                                    Tel.Parsable.positionalText
                                      ( $assignmentExpr, ${Term(index)}, occurrence ) )
                                  ( using $tactic ) )

                          occurrence += 1
                      }

                  val single: Term =
                    fill:
                      ' {
                          val instance =
                            Universal.cast[fieldType is Tel.Field]:
                              $instances.readUnchecked(${Term(index)})

                          Tel.Parsable.focusing($foci, $reader, $keyText):
                            if instance.nature == Tel.Nature.Flag
                            then instance.parseFlag()(using $tactic)
                            else instance.parseAtom($first)(using $tactic)
                        }

                  Term.If
                    ( '{$repeatables.readUnchecked(${Term(index)})},
                      block(ensure)(gather),
                      single )

          Term.If('{$count > 0}, deliver, unit)

        Term.If
          ( '{$atoms.length > 0},
            Term.Block((assignment :: deliveries).to(proscenium.List), unit),
            unit )

      // The keyword loop. With literal keywords, each step compares the
      // packed word against the wire keywords as immediate constants,
      // resolving an opaque keyword through the linear text step; otherwise
      // (runtime renames) every keyword resolves through the text step.
      val run = Definition.Var(t"run", Type[Boolean], Term(true))
      val word = Definition.Val(t"word", Type[Long], '{$reader.keywordWord($indent)})
      val wordRef = word.ref.narrow[Long]

      def chain(remaining: List[Field]): Term = remaining match
        case Nil => Term(-1)

        case field :: rest => field.packed match
          case None => chain(rest)

          case Some(packed) =>
            Term.If('{$wordRef == ${Term(packed)}}, Term(field.index), chain(rest))

      // With enough fields, a perfect hash of their packed keywords in place of the chain.
      def literals(remaining: List[Field]): scala.collection.immutable.List[(Int, Long)] =
        remaining match
          case Nil => scala.collection.immutable.Nil

          case field :: rest => field.packed match
            case None         => literals(rest)
            case Some(packed) => (field.index, packed) :: literals(rest)

      // `PerfectHash` takes and gives `Expr`s.
      def dispatch: Term =
        val hashed: Expr[Int] | Null =
          PerfectHash.dispatch(literals(fields), wordRef.expr, '{-1})

        if hashed == null then chain(fields) else hashed.nn.term

      val textStep: Term = '{Tel.Parsable.keywordIndex($keys, $reader.keywordText)}

      val resolve: Term =
        if literalKeys then
          Term.If('{$wordRef == Tel.Reader.KeywordOpaque}, textStep, dispatch)
        else
          textStep

      val found = Definition.Val(t"found", Type[Int], resolve)

      val step: Term =
        block(word):
          Term.If
            ( '{$wordRef == Tel.Reader.KeywordEnd},
              Term.Assign(run.ref, Term(false)),
              block(found)(Term.Match(found.ref, (arms :+ fallthrough).to(proscenium.List))) )

      val loop: List[Statement] = List(run, Term.While(run.ref, step))

      // Fields whose keywords never arrived — and repeatable fields, whose
      // collection is always built from the gathered occurrences (zero
      // occurrences build the empty collection; a repeatable field never
      // consults the declared default), exactly as the derived engine does.
      val absents: List[Statement] = locals.map[Statement]: local =>
        val index = local.field.index

        local.field.fieldType.absolve match
          case '[fieldType] =>
            val keyText: Term of Text = '{$keys.readUnchecked(${Term(index)}).tt}

            val onAbsent: Term of fieldType = local.field.kind match
              case InstanceK =>
                ' {
                    Universal.cast[fieldType is Tel.Field]($instances.readUnchecked(${Term(index)}))
                    . absent()(using $tactic)
                  }

              case IntK =>
                '{Tel.Parsable.missing[Int](0)(using $tactic)}.term.narrow[fieldType]

              case LongK =>
                '{Tel.Parsable.missing[Long](0L)(using $tactic)}.term.narrow[fieldType]

              case TextK =>
                '{Tel.Parsable.missing[Text](t"")(using $tactic)}.term.narrow[fieldType]

              case StringK =>
                '{Tel.Parsable.missing[String]("")(using $tactic)}.term.narrow[fieldType]

              case BooleanK =>
                '{Tel.Parsable.missing[Boolean](false)(using $tactic)}.term.narrow[fieldType]

            val resolveAbsent: Term =
              Term.Assign
                ( local.slot.ref,
                  ' {
                      val declared =
                        Universal.cast[Optional[fieldType]]
                          ( $fallbacks.readUnchecked(${Term(index)}) )

                      if !declared.absent then Universal.cast[fieldType](declared)
                      else Tel.Parsable.focusingUnlocated($foci, $keyText)($onAbsent)
                    } )

            val seen = local.seen.ref.narrow[Boolean]
            val whenUnseen: Term = Term.If('{!$seen}, resolveAbsent, unit)

            local.field.kind match
              case InstanceK =>
                val bufferExpr =
                  local.buffer.get.ref.narrow[scala.collection.mutable.ListBuffer[Any] | Null]

                val gatherFinish: Term =
                  Term.Assign
                    ( local.slot.ref,
                      ' {
                          Tel.Parsable.focusingUnlocated($foci, $keyText):
                            Tel.Parsable.gathered[fieldType]
                              ( Universal.cast[Tel.Parsing]
                                  ( $instances.readUnchecked(${Term(index)}) ),
                                ( $bufferExpr match
                                    case null   => Nil
                                    case buffer => buffer.toList )

                                . to(proscenium.List) )
                        } )

                Term.If
                  ( '{$repeatables.readUnchecked(${Term(index)})}, gatherFinish, whenUnseen )

              case _ =>
                whenUnseen

      val construct: Term =
        Term.construct(tpe, locals.map[Term](_.slot.ref).to(proscenium.List)*)

      val statements: List[Statement] =
        locals.map[Statement](_.slot) ::: locals.map[Statement](_.seen) :::
          locals.map[Statement](_.atomFilled) ::: locals.flatMap[Statement](_.buffer.toList) :::
          prepass ::: loop ::: absents

      Term.Block(statements.to(proscenium.List), construct).narrow[value]

    // The foci and the tactic are capabilities, each a term known by its bound.
    def summonOrAbort[required: Lucid](role: String): Term of (? <: required) =
      Term.summon[required].or(halt(m"staged parsing needs a contextual $role"))

    val summonedFoci = summonOrAbort[Foci[Tel.Focus]]("Foci[Tel.Focus]")
    val summonedTactic = summonOrAbort[Tactic[Tel.Error]]("Tactic[Tel.Error]")
    val names: List[Term of String] = fields.map[Term of String]: field => Term(field.name)
    val fieldInstances: List[Term of (? <: Tel.Field | Null)] = fields.map(summonField)
    val defaults: List[Term of Any] = fields.map(declaredDefault)

    // A primitive field's §20.2 nature is fixed by its type here; an
    // instance-backed field's is read from the instance when the positional
    // table is built, so its entry is only a placeholder.
    val kinds: List[Term of (? <: Tel.Nature)] =
      fields.map(_.kind).map[Term of (? <: Tel.Nature)]:
        case BooleanK  => '{Tel.Nature.Flag}
        case InstanceK => '{Tel.Nature.Struct}
        case _         => '{Tel.Nature.Scalar}

    ' {
        // Sealed per the codec-thunk pattern, like the derived instances: the
        // generated parser captures the resolution-scoped tactic and foci.
        // The instance and default arrays are single lazy vals, so recursive
        // self-references stay deferred until the first parse.
        // [quote-wall] codec seal inside quoted generated parser
        caps.unsafe.unsafeAssumePure[value is Tel.Parsable]:
          val foci: Foci[Tel.Focus] = $summonedFoci
          val tactic: Tactic[Tel.Error] = $summonedTactic

          val keys: Array[String]^{} =
            Tel.Parsable.wireKeywords
              ( Array[String](${Term.variadic[String](names.to(proscenium.List))}*), $renames )

          lazy val instances: Array[Tel.Field | Null]^{} =
            Array[Tel.Field | Null]
              (${Term.variadic[Tel.Field | Null](fieldInstances.to(proscenium.List))}*)

          lazy val repeatables: Array[Boolean]^{} =
            instances.remap: instance => instance != null && Tel.Parsable.repeats(instance)

          lazy val fallbacks: Array[Any]^{} =
            Array[Any](${Term.variadic[Any](defaults.to(proscenium.List))}*)

          lazy val natures: Array[Tel.Nature]^{} =
            Array[Tel.Nature](${Term.variadic[Tel.Nature](kinds.to(proscenium.List))}*)

          // The §19.2 profile table: one per generated instance, built on
          // first use so recursive self-references stay deferred, like the
          // instance array it reads.
          lazy val table: AnyRef =
            Tel.Parsable.positionalTable(keys, natures, instances, fallbacks)

          new Tel.Parsable:
            type Self = value
            def shape(): Morphology = Morphology.Any

            def parse(reader: Tel.Reader^, indent: Int): value =
              val atoms = reader.lineAtoms()

              $ {
                  body
                    ( '{reader}, '{indent + 1}, '{foci}, '{tactic}, '{keys}, '{instances},
                      '{repeatables}, '{fallbacks}, '{table}, Some('{atoms}) )
                }

            // The document root carries no atoms (§20.2), so the whole-input
            // form generates no positional pre-pass at all.
            override def parse(reader: Tel.Reader^): value =
              $ {
                  body
                    ( '{reader}, '{0}, '{foci}, '{tactic}, '{keys}, '{instances},
                      '{repeatables}, '{fallbacks}, '{table}, None )
                }
      }
