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

import scala.collection.immutable.Seq
import scala.compiletime.*
import scala.quoted.{Expr, Quotes}
import scala.{annotation, caps}

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import hieroglyph.*
import hypotenuse.Bcd
import prepositional.*
import rudiments.*
import vacuous.*
import wisteria.{Discriminable, Variant}
import zephyrine.*
import murmuration.to

object internal:

  // Reuses `JsonPointer`'s own `Decodable` for validation: the literal is
  // decoded at macro-expansion time and, if it fails, the `JsonPointer.Error`'s
  // offset is mapped back to a source position so the error points exactly at
  // the offending character.
  def jsonPointer[parts <: Tuple: Lucid, origins <: Tuple: Lucid](insertions: Term of Variadic[Any])
  :   Macro[JsonPointer] =

    val raw: String =
      Interpolation.decodeParts[parts].unique.or:
        halt(m"a JSON pointer literal cannot have substitutions")

    // Where the literal's one part starts in its source file.
    val start: Int = Interpolation.decodeOrigins[origins] match
      case (start, _) :: _ => start
      case _               => 0

    recover:
      case error: JsonPointer.Error =>
        val expansion = Position.expansion

        val position = expansion.content.lay(expansion): text =>
          val content = text.s

          if start > 0 && start < content.length then
            val upper = (start + raw.length*6 + 16).min(content.length)
            val mapping = Interpolation.buildMapping(content.substring(start, upper).nn, raw)
            val at = (start + mapping(error.offset.min(raw.length))).min(content.length - 1)
            expansion.span(at, (at + 1).min(content.length))
          else
            expansion

        halt(error, position)

    . protect(raw.tt.as[JsonPointer])

    '{JsonPointer.unsafeParse(${Term(raw)}.tt)(using Unsafe)}

  // Compile-time navigation for schema-typed `Json` values. A `Json of P from R`
  // carries a phantom *position* (`Topic = P`, a Scala model type) within a *root
  // schema* (`Origin = R`). The `Dynamic` methods on `Json` are `transparent
  // inline` and delegate here: when the receiver's position is bound and the field
  // name is a literal, the macro looks the field up in `P`'s structure and yields a
  // `Json of <field-type> from R`; otherwise it falls back to the plain
  // (`Dynamical`-gated) runtime access.

  // Whether two types refer to the same definition.
  private def alike(left: Type, right: Type)(using Quotes): Boolean =
    left.symbol.lay(false): symbol => right.symbol.lay(false)(_ == symbol)

  // Every `type X = …` member of a (possibly nested) refinement, by name.
  private def refinements(tpe: Type)(using Quotes): scala.collection.immutable.Map[Text, Type] =
    tpe.dealias match
      case Type.Refinement(parent, name, member) => refinements(parent).updated(name, member)
      case Type.Intersection(left, right)        => refinements(left) ++ refinements(right)
      case _                                     => scala.collection.immutable.Map()

  // A selection from a `Json`, as the `Json of <position> from <root>` which it is.
  private def located(selection: Term of Json, position: Type, root: Type): Macro[Json] =
    Type.Refinement(Type.Refinement(Type[Json], t"Topic", position), t"Origin", root)
    . absolve match
      case '[type result <: Json; result] => '{Universal.cast[result]($selection)}

  // The single ordered-collection element type of `tpe`, if it is one (`List`,
  // `Vector`, `Seq`, `Chain`, `Array`); `Set` is excluded as it has
  // no positional index.
  private def elementType(tpe: Type)(using Quotes): Optional[Type] =
    def array(constructor: Type): Boolean =
      Symbol.Class.named(t"scala.Array").lay(false): array =>
        constructor.symbol.lay(false)(_ == array)

    // The opaque prelude `List`/`Series` don't conform to `Seq`, so match their
    // type constructors by symbol as well.
    tpe.dealias match
      case Type.Applied(constructor, element)
      if tpe <:< Type[Seq[Any]] || array(constructor) ||
        alike(constructor, Type[proscenium.List[Any]]) ||
        alike(constructor, Type[proscenium.Series[Any]]) =>
        element

      case _ =>
        Unset

  // Reads `Topic` (position) and `Origin` (root) from a receiver, if present.
  private def receiver(self: Term of Json)(using Quotes): Optional[(Type, Type)] =
    val members = refinements(self.tpe.widen).to(Map)

    members.at(t"Topic").let: position => (position, members.at(t"Origin").or(position))

  // The type of a field of the record at a schema position.
  private def fieldType(position: Type, name: String)(using Quotes): Type =
    position.classSymbol.let(_.fields.seek(_.name.s == name))
    . let(position.memberType(_))
    . or(halt(m"the schema position ${position.show} has no field $name"))

  def select(self: Term of Json, field: Term of String): Macro[Json] =

    // Plain (unverified) access: gate on the enabler (resolved at the call site),
    // then read the field totally.
    def plain: Term of Json =
      if Term.summon[(? >: Json) is Dynamical].absent then halt:
        m"""
          dynamic field access on an unverified `Json` requires `import dynamicAccess.dynamicJson`
          or a `dynamically[Json]:` block (or verify the value against a schema first)
        """

      '{$self.selectField($field)}

    receiver(self).lay[Term of (? <: Json)](plain): (position, root) =>
      field.value.lay[Term of (? <: Json)](plain): name =>
        located('{$self.selectField(${Term(name)})}, fieldType(position, name), root)

  def index(self: Term of Json, idx: Term of Int): Macro[Json] =
    def plain: Term of Json =
      val tactic = Term.summon[Tactic[Json.Error]].or:
        halt:
          m"""
            indexing a `Json` array may raise `Json.Error`; a `Tactic[Json.Error]`
            must be in scope (e.g. via `raises Json.Error`)
          """

      '{$self.indexValue($idx)(using $tactic)}

    receiver(self).lay[Term of (? <: Json)](plain): (position, root) =>
      val element = elementType(position).or:
        halt(m"the schema position ${position.show} is not an indexable array type")

      located('{$self.selectIndex($idx)}, element, root)

  def applied(self: Term of Json, field: Term of String, idx: Term of Int): Macro[Json] =
    def plain: Term of Json =
      if Term.summon[(? >: Json) is Dynamical].absent then halt:
        m"""
          dynamic field access on an unverified `Json` requires `import dynamicAccess.dynamicJson`
          or a `dynamically[Json]:` block (or verify the value against a schema first)
        """

      val tactic = Term.summon[Tactic[Json.Error]].or:
        halt:
          m"""
            indexing a `Json` array may raise `Json.Error`; a `Tactic[Json.Error]` must be in scope
            (e.g. via `raises Json.Error`)
          """

      '{$self.selectField($field).indexValue($idx)(using $tactic)}

    receiver(self).lay[Term of (? <: Json)](plain): (position, root) =>
      field.value.lay[Term of (? <: Json)](plain): name =>
        val element = elementType(fieldType(position, name)).or:
          halt(m"the field $name of ${position.show} is not an indexable array")

        located('{$self.selectField(${Term(name)}).selectIndex($idx)}, element, root)

  private final val Marker: Char = '\u0000'
  private final val MarkerString: String = "\u0000"

  // Strip the trailing sentinel pad (if present) from a parity-padded
  // heterogeneous array literal read at compile time, returning just the
  // user-visible elements.
  private def arrayElements(arr: Array[Any]^{}): Array[Any]^{} =
    val n = arr.length

    if n > 0 && Universal.eq(Universal.cast[AnyRef](arr.readUnchecked(n - 1)), Json.Ast.arrayPad)
    then arr.keep(n - 1)
    else arr

  // `spot` finds the first index satisfying the predicate, confined to the text, so the read
  // inside it is total and the search needs no bound of its own.
  private def hasMarker(text: Text): Boolean =
    text.spot{ index => text(index) == Marker }.present

  private def preprocess(parts: List[String]): (List[String], Set[Int]) =
    val spreads = Pool[Int]()

    val cleaned: List[String] = parts.indexed.map: (part, idx) =>
      if idx.n0 > 0 && part.startsWith("*") then
        spreads.put(idx.n0 - 1)
        part.substring(1).nn
      else
        part

    (cleaned, Set.freeze(spreads))

  import Bcd.*

  def interpolator[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( insertions0: Term of Variadic[Any] )
  :   Macro[Json] =

    val parts: List[String] = Interpolation.decodeParts[parts]

    // The (start, end) source offsets of each part.
    val partOrigins: List[(Int, Int)] = Interpolation.decodeOrigins[origins]

    val insertions: Series[Term of Any] = insertions0.absolve match
      case Term.Variadic(insertions) => Series.from(List.iterator(insertions))

    val (parts2, spreads) = preprocess(parts)
    // The parts are `String`s, so `join` (which is `Text`-only) does not apply.
    val source: String = parts2.map(_.tt).join(MarkerString.tt).s
    import hieroglyph.codepages.utf8Codepage
    val data: Array[Byte]^{} = source.tt.in[Data]

    // Map a parser char-offset (within the joined input) back to a source-file
    // Position. The cleaned parts (parts2) are what the parser sees; the
    // original parts may carry a leading `*` for spreads which lives in the
    // source but not in the parser input — `srcSkip` accounts for that. The
    // mapping handles Scala backslash escapes and `$$` in each part. We don't
    // trust the compiler-supplied lit.pos.end (it's unreliable for parts
    // containing $$); the walker discovers the true source-end itself.
    val macroPos = Position.expansion
    val sourceContent: Optional[String] = macroPos.content.let(_.s)

    val perPart: List[((String, Int, Int), Int -> Int)] =
      parts.zip(parts2).zip(partOrigins).map: pair =>
        val ((origPart, parserPart), (srcStart, _)) = pair
        val srcSkip = origPart.length - parserPart.length // 1 for `*`-prefixed spread
        val effectiveStart = srcStart + srcSkip

        val mapping: Int -> Int = sourceContent.lay[Int -> Int](identity): content =>
          if effectiveStart > 0 && effectiveStart < content.length then
            val upper = (effectiveStart + parserPart.length * 6 + 16).min(content.length)
            val sourceText = content.substring(effectiveStart, upper).nn
            Interpolation.buildMapping(sourceText, parserPart)
          else
            (i: Int) => i

        ((parserPart, effectiveStart, srcSkip), mapping)

    def translateOffset(parserOff: Int, len: Int): Position =
      @annotation.tailrec
      def recur(remaining: List[((String, Int, Int), Int -> Int)], acc: Int): Position =
        remaining match
          case ((parserPart, effectiveStart, _), mapping) :: rest =>
            val partLen = parserPart.length

            if parserOff < acc + partLen && effectiveStart > 0 then
              val inPart = parserOff - acc
              val endIn = (inPart + len.max(1)).min(parserPart.length)
              val rawStart = (effectiveStart + mapping(inPart)).max(effectiveStart)
              val rawEnd = (effectiveStart + mapping(endIn)).max(rawStart + 1)
              macroPos.span(rawStart, rawEnd)
            else
              recur(rest, acc + partLen + 1)

          case _ =>
            macroPos

      recur(perPart, 0)

    // Custom Tactic.Halt: translate parser Parse.Error positions to source-file ranges.
    val ast: Json.Ast =
      given diagnostics: Diagnostics = Diagnostics.omit

      given parseTactic: Tactic.Halt[Parse.Error, Json.Ast] =
        new Tactic.Halt[Parse.Error, Json.Ast]:
          override def abort(error: Diagnostics ?=> Parse.Error): Nothing =
            val pe = error

            // The parser counts bytes, and gives where a faulty token began only when it marked
            // one; otherwise the fault is at the byte it had reached, which is its `column`.
            // The literal's parts are characters, so the count is of the characters before it.
            def characters(bytes: Int): Int =
              var count = 0
              var index = 0

              while index < source.length && count < bytes do
                val char = source.charAt(index)

                count +=
                  (if char < 0x80 then 1 else if char < 0x800 || char.surrogate then 2 else 3)

                index += 1

              index

            val reached: Int = pe.position.asMatchable match
              case position: Json.Ast.Position => position.column
              case _                           => 0

            // A fault found at the end of the text, such as an array which is never closed, is
            // marked at the last character: there is nothing after it to mark.
            val off =
              characters(pe.position.offset.or(reached)).min((source.length - 1).max(0))

            val length = pe.position.length.or(0)

            // The mark says where the fault is, so the message does not: the parser's own line
            // and column are of the literal's text, not of the source, and say nothing here.
            halt(pe, pe.unlocated, translateOffset(off, length))

      Json.Ast.parse(data, true)

    abortive:

      var holeIndex: Int = 0

      def consumeHole(): Term of Any =
        val expr =
          insertions.at(holeIndex.z).or(panic(m"an interpolation has a hole with no insertion"))

        holeIndex += 1
        expr

      def encodeValue(expr: Term of Any): Term of Json.Ast = expr.absolve match
        case '{$value: tpe} =>
          val encodable = Term.summon[(? >: tpe) is Encodable in Json].or:
            halt
              ( m"a value of ${Type[tpe].show} is not Encodable in Json",
                expr.underlying.position )

          '{$encodable.encode($value).root}

      def encodeText(expr: Term of Any): Term of String = expr.absolve match
        case '{$value: tpe} =>
          val encodable = Term.summon[(? >: tpe) is Encodable in Text].or:
            halt
              ( m"a value of ${Type[tpe].show} is not Encodable in Text",
                expr.underlying.position )

          '{$encodable.encode($value).s}

      def spreadIterable[t: Lucid](value: Term of Iterable[t], tpe: Type, pos: Position)
      :   Term of Iterable[Json.Ast] =

        val encodable = Term.summon[(? >: t) is Encodable in Json].or:
          halt(m"the elements of ${tpe.show} are not Encodable in Json", pos)

        '{$value.iterator.map($encodable.encode(_).root).to(Iterable)}

      // The opaque prelude collections are not `Iterable`, but each erases to a
      // stdlib collection that is, so a run-time cast to `Iterable` is sound.
      // Detect them by their type-constructor symbol (a quote pattern can't see
      // through the opaque alias).
      def aliasCollection(constructor: Type): Boolean =
        alike(constructor, Type[proscenium.List[Any]]) ||
          alike(constructor, Type[proscenium.Set[Any]]) ||
          alike(constructor, Type[proscenium.Series[Any]])

      def encodeArraySpread(expr: Term of Any): Term of Iterable[Json.Ast] = expr.absolve match
        case '{$value: tpe} =>
          val pos = expr.underlying.position
          // `tpe` is the spliced value's singleton type (`xs.type`); widen it to
          // the collection type before inspecting the constructor.
          // A brand (`List[t] & Populated`) is an intersection: spread the collection component.
          def unbrand(tpe: Type): Type = tpe.dealias match
            case Type.Intersection(left, right) =>
              val collection = unbrand(left)

              collection match
                case Type.Applied(constructor, _*) if aliasCollection(constructor) => collection
                case _                                                             => unbrand(right)

            case other => other

          unbrand(Type[tpe].widen) match
            case Type.Applied(constructor, element) if aliasCollection(constructor) =>
              element.absolve match
                case '[t] =>
                  spreadIterable[t]('{proscenium.Traversal.iterable[t]($value)}, Type[tpe], pos)

            case _ => Type[tpe] match
              case '[Iterable[t]] =>
                spreadIterable[t]('{proscenium.Traversal.iterable[t]($value)}, Type[tpe], pos)

              case _ =>
                halt(m"a `*`-spread requires an Iterable, but got ${Type[tpe].show}", pos)

      // The members a rest hole gives, or one member alone: a collection of some kind.
      type Rest = Term of (? <: Iterable[(String, Json.Ast)])

      def encodeObjectRest(expr: Term of Any): Rest =
        expr.absolve match
          case '{$value: tpe} => Type[tpe] match
            case '[Map[Text, Json]] =>
              ' {
                  // Staged code: the spliced expression must produce a stdlib `Iterable`.
                  Universal.cast[Map[Text, Json]]($value).stdlib.iterator.map: (key, json) =>
                    (key.s, json.root)

                  . toList
                }

            case _ =>
              halt
                ( m"""
                    an object rest hole requires a Map[Text, Json], but got
                    ${Type[tpe].show}
                  """,
                  expr.underlying.position )

      def serializeString(s: String): Term of Json.Ast =
        if !hasMarker(s.tt) then '{Json.Ast(${Term(s)})}
        else
          val parts: scala.Array[String | Null] = s.split(MarkerString, -1).nn
          var resultExpr: Term of String = Term(parts(0).nn)
          var i = 1

          while i < parts.length do
            val fragment = encodeText(consumeHole())
            val partExpr: Term of String = Term(parts(i).nn)
            resultExpr = '{$resultExpr + $fragment + $partExpr}
            i += 1

          '{Json.Ast($resultExpr)}

      def serializeArray(elements: Array[Any]^{}): Term of Json.Ast =
        val n = elements.length

        val indexed = elements.stdlib.zipWithIndex

        // Each element as its value (on the right), or, for a `*`-spread, as the values it
        // gives (on the left).
        val pieces: scala.List[scala.Either[Term of Iterable[Json.Ast], Term of Json.Ast]] =
          indexed.toList.map: (elem, idx) =>
            elem.asMatchable match
              case Unset =>
                if spreads.has(holeIndex) then
                  if idx != n - 1 then halt:
                    m"a `*`-spread is only allowed as the last element of an array"

                  scala.Left(encodeArraySpread(consumeHole()))
                else
                  scala.Right(encodeValue(consumeHole()))

              case other =>
                scala.Right(serialize(other))

        val spread = pieces.collectFirst { case scala.Left(values) => values }

        val values: List[Term of Json.Ast] =
          pieces.collect { case scala.Right(value) => value }.to(List)

        // Without a spread, the number of elements is known, and the array is made as it is.
        spread match
          case None =>
            ' {
                Json.Ast.arr
                  ( Universal.cast[Array[Any]^{}]
                      ( Array[Json.Ast](${Term.variadic[Json.Ast](values)}*) ) )
              }

          case Some(rest) =>
            ' {
                val all =
                  scala.collection.immutable.List(${Term.variadic[Json.Ast](values)}*) ++ $rest

                Json.Ast.arr(Universal.cast[Array[Any]^{}](Array.from(all)))
              }

      def serializeObject(node: Array[Any]^{}): Term of Json.Ast =
        val n = node.length/2

        // Each member as its key and value (on the right), or, for a rest hole, as the members
        // it gives (on the left).
        val pieces: scala.List[scala.Either[Rest, (String, Term of Json.Ast)]] =
          (0 until n).toList.map: i =>
            val k = Universal.cast[String](node.readUnchecked(i*2))
            val v = node.readUnchecked(i*2 + 1)

            if k == MarkerString then
              v.asMatchable match
                case Unset => scala.Left(encodeObjectRest(consumeHole()))

                case _ => halt:
                  m"unexpected non-rest hole in object key position"
            else
              v.asMatchable match
                case Unset => scala.Right((k, encodeValue(consumeHole())))
                case other => scala.Right((k, serialize(other)))

        val members: List[(String, Term of Json.Ast)] =
          pieces.collect { case scala.Right(member) => member }.to(List)

        // Without a rest hole, the keys are known as the code compiles, and the two arrays are
        // made as they are. With one, the members are gathered in the order they are written.
        if List.size(members) == pieces.length then
          val keys: List[Term of String] = members.map: (key, _) => Term(key)
          val values: List[Term of Json.Ast] = members.map(_(1))

          ' {
              Json.Ast.obj
                ( Array[String](${Term.variadic[String](keys)}*),
                  Universal.cast[Array[Any]^{}]
                    ( Array[Json.Ast](${Term.variadic[Json.Ast](values)}*) ) )
            }
        else
          val groups: List[Rest] =
            pieces.map[Rest]:
              case scala.Right((key, value)) => '{Iterable((${Term(key)}, $value))}
              case scala.Left(rest)          => rest

            . to(List)

          ' {
              val all =
                scala.collection.immutable.List
                  (${Term.variadic[Iterable[(String, Json.Ast)]](groups)}*)

                . foldLeft(scala.collection.immutable.List.empty[(String, Json.Ast)])(_ ++ _)

              val keysArr: Array[String]^{} = Array.from(all.map(_(0)))
              val valuesArr: Array[Json.Ast]^{} = Array.from(all.map(_(1)))
              Json.Ast.obj(keysArr, Universal.cast[Array[Any]^{}](valuesArr))
            }

      def serialize(node: Any): Term of Json.Ast = node.asMatchable match
        case Unset =>
          if spreads.has(holeIndex) then halt:
            m"a `*`-spread is only allowed as the last element of an array"

          encodeValue(consumeHole())

        case s: String =>
          serializeString(s)

        case b: Boolean =>
          '{Json.Ast(${Term(b)})}

        case l: Long =>
          '{Json.Ast(${Term(l)})}

        case i: Int =>
          // Small-BCD value parsed at compile time. Surface it as the
          // packed `Int` directly — the runtime `JsonNumber` variant.
          '{Json.Ast(${Term(i)})}

        case d: Double =>
          '{Json.Ast(${Term(d)})}

        case bcd: scala.Array[Double] @unchecked =>
          // High-precision BCD value parsed at compile time. Reconstruct it
          // at runtime from its canonical text form so the literal stays
          // independent of the parser's internal nibble layout.
          val b = Universal.cast[Bcd](bcd)
          val full = b.text
          val negative = b.negative

          val unsigned: String =
            if negative then full.substring(1).nn else full

          '{Json.Ast(Bcd.fromString(${Term(unsigned)}, ${Term(negative)}))}

        // The parser gives `null` as the `JsonNull` object; a Java `null` is not expected, but
        // has meant the same.
        case null | Json.JsonNull =>
          '{Json.Ast(Json.JsonNull)}

        case bcds: scala.Array[Long] @unchecked =>
          // Number-only array literal (BCD-Long packed).
          val longs = Term.variadic[Long](bcds.iterator.map(Term[Long, Long](_)).to(List))
          '{Json.Ast.bcdArr(scala.Array[Long]($longs*))}

        case smalls: scala.Array[Int] @unchecked =>
          // Number-only array literal (small-BCD packed).
          val ints = Term.variadic[Int](smalls.iterator.map(Term[Int, Int](_)).to(List))
          '{Json.Ast.smallBcdArr(scala.Array[Int]($ints*))}

        case arr: (Array[Any]^{}) @unchecked =>
          // Heterogeneous array or object, distinguished by parity.
          if (arr.length & 1) == 0 then serializeObject(arr) else serializeArray(arrayElements(arr))

        case other =>
          halt(m"unexpected JSON AST node ${Universal.toString(other).tt}")

      val ofAst: Term of Json.Ast = serialize(ast)

      '{Json.ast($ofAst)}


  def extractor[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( scrutinee: Term of Json )
  :   Macro[Extrapolation[Json]] =

    val parts: List[String] = Interpolation.decodeParts[parts]

    abortive:
      val (parts2, spreads) = preprocess(parts)
      // The parts are `String`s, so `join` (which is `Text`-only) does not apply.
      val source: String = parts2.map(_.tt).join(MarkerString.tt).s
      import hieroglyph.codepages.utf8Codepage
      val data: Array[Byte]^{} = source.tt.in[Data]
      val ast: Json.Ast = Json.Ast.parse(data, true)

      var nextHole: Int = 0
      var types: List[Type] = Nil

      def descend
        ( array: Term of (? <: scala.Array[Any]),
         pattern: Any,
         scrutinee: Term of Json.Ast,
         accept: Term of Boolean )
      :   Term of Boolean =

        pattern.asMatchable match
          case Unset =>
            // Value-position hole: capture scrutinee as Json
            val idx = nextHole

            if spreads.has(idx) then halt:
              m"a `*`-spread is only allowed as the last element of an array"

            nextHole += 1
            types ::= Type[Json]
            '{$accept && {$array(${Term(idx)}) = Json.ast($scrutinee); true}}

          case s: String if hasMarker(s.tt) =>
            // String-interior holes are not supported in extractors
            halt:
              m"""
                holes inside string literals are not supported in extractors; capture
                the entire string as a single hole instead
              """

          case s: String =>
            ' {
                $accept && $scrutinee.isString && Universal.cast[String]($scrutinee) == ${Term(s)}
              }

          case b: Boolean =>
            ' {
                $accept && $scrutinee.isBoolean && Universal.cast[Boolean]($scrutinee) == ${Term(b)}
              }

          case l: Long =>
            ' {
                $accept && $scrutinee.isLong && Universal.cast[Long]($scrutinee) == ${Term(l)}
              }

          case d: Double =>
            ' {
                $accept && $scrutinee.isDouble && Universal.cast[Double]($scrutinee) == ${Term(d)}
              }

          case bcd: scala.Array[Long] @unchecked =>
            // High-precision BCD literal in the extractor pattern. We
            // compare the scrutinee's BCD against the same literal text
            // form, going via `BigDecimal` so a parsed `Bcd("1.0")` matches
            // a literal `1` in the pattern (and vice versa).
            val s = Universal.cast[Bcd](bcd).text

            ' {
                $accept && $scrutinee.isBcd &&
                  Universal.cast[Bcd]($scrutinee).toBigDecimal == BigDecimal(${Term(s)})
              }

          case null | Json.JsonNull =>
            '{$accept && $scrutinee.isNull}

          case nums: scala.Array[Double] @unchecked =>
            // Number-only array literal in the pattern: descend by treating
            // each Double as an element. Synthesise an `Array[Any]^{}` of
            // unpacked element literals (Long for whole-valued, Double
            // otherwise) so the existing `descendArray` element comparison
            // reuses the numeric-equality cases above.
            val n = nums.length

            val elements0 = Array.tabulate[Any](n): i =>
              val d = nums(i)

              if d.isWhole && d >= Long.MinValue.toDouble && d <= Long.MaxValue.toDouble
              then d.toLong
              else d

            val elements: Array[Any]^{} = elements0

            descendArray(array, elements, scrutinee, accept)

          case arr: (Array[Any]^{}) @unchecked =>
            // Heterogeneous array or object, distinguished by parity.
            if (arr.length & 1) == 0 then descendObject(array, arr, scrutinee, accept)
            else descendArray(array, arrayElements(arr), scrutinee, accept)

          case other =>
            halt(m"unexpected JSON AST node ${Universal.toString(other).tt}")

      def descendArray
        ( array: Term of (? <: scala.Array[Any]),
         elements: Array[Any]^{},
         scrutinee: Term of Json.Ast,
         accept: Term of Boolean )
      :   Term of Boolean =

        val n = elements.length
        // Determine whether the last element is a spread.

        val tailSpread: Boolean =
          n > 0 && (elements.readUnchecked(n - 1).asMatchable match
            case Unset => spreads.has(nextHole + countHolesInPrefix(elements, n - 1))
            case _     => false)

        val prefixLen = if tailSpread then n - 1 else n

        // Length check uses `arrayLength`, which strips sentinel padding.
        val lengthCheck: Term of Boolean =
          if tailSpread then
            '{$accept && $scrutinee.isArray && $scrutinee.arrayLength >= ${Term(prefixLen)}}
          else
            '{$accept && $scrutinee.isArray && $scrutinee.arrayLength == ${Term(prefixLen)}}

        // Recurse into prefix elements
        var combined: Term of Boolean = lengthCheck
        var i = 0

        while i < prefixLen do
          val el = elements.readUnchecked(i)
          val itemExpr = '{$scrutinee.arrayElement(${Term(i)})}
          combined = descend(array, el, itemExpr, combined)
          i += 1

        // Capture the spread tail, if present, as a Json array
        if tailSpread then
          val idx = nextHole
          nextHole += 1
          types ::= Type[Json]

          combined =
            ' {
                $combined && {
                  val total = $scrutinee.arrayLength
                  val tailLen = total - ${Term(prefixLen)}
                  val tail = new scala.Array[Any](tailLen)
                  var k = 0

                  while k < tailLen do
                    tail(k) = $scrutinee.arrayElement(${Term(prefixLen)} + k)
                    k += 1

                  $array(${Term(idx)}) =
                    Json.ast(Json.Ast.arr(Universal.cast[Array[Any]^{}](tail)))

                  true
                }
              }

        combined

      def countHolesInPrefix(elements: Array[Any]^{}, upTo: Int): Int =
        var count = 0
        var i = 0

        while i < upTo do
          count += countHolesIn(elements.readUnchecked(i))
          i += 1

        count

      def countHolesIn(node: Any): Int = node.asMatchable match
        case Unset =>
          1

        case s: String =>
          var c = 0
          var k = 0

          while k < s.length do
            if s.charAt(k) == Marker then c += 1
            k += 1

          c

        case _: scala.Array[Double] @unchecked =>
          // Number-only array literal — never contains holes.
          0

        case arr: (Array[Any]^{}) @unchecked =>
          // Heterogeneous array or object, distinguished by parity.
          if (arr.length & 1) == 0 then
            // Object: alternating key/value. A `MarkerString` key marks an
            // object-rest hole; otherwise recurse into the value.
            val pairs = arr.length/2
            var c = 0
            var k = 0

            while k < pairs do
              // In bounds: `pairs == arr.length/2`, so `k*2 + 1 <= arr.length - 1`.
              val marked = arr.readUnchecked(k*2) match
                case key: String => key == MarkerString
                case _           => false

              if marked then c += 1 else c += countHolesIn(arr.readUnchecked(k*2 + 1))

              k += 1

            c
          else
            // Heterogeneous array (with possible sentinel pad on the end).
            val elems = arrayElements(arr)
            var c = 0

            elems.extent.each: k => c += countHolesIn(elems(k))

            c

        case _ =>
          0

      def descendObject
        ( array: Term of (? <: scala.Array[Any]),
         node: Array[Any]^{},
         scrutinee: Term of Json.Ast,
         accept: Term of Boolean )
      :   Term of Boolean =

        val pairs = node.length/2

        val literalKeys: List[String] =
          List.range(0, pairs).sweep:
            case i if Universal.cast[String](node.readUnchecked(i*2)) != MarkerString =>
              Universal.cast[String](node.readUnchecked(i*2))

        // The keys are counted once, here, where the macro is expanded.
        val literalCount: Int = literalKeys.count { _ => true }

        val hasRest: Boolean =
          (0 until pairs).exists: i =>
            Universal.cast[String](node.readUnchecked(i*2)) == MarkerString

        // Initial: object-shape and key cardinality.
        val cardinality: Term of Boolean =
          if hasRest then
            ' {
                $accept && $scrutinee.isObject &&
                  {
                    val n = $scrutinee.objectSize
                    val keysSet = Pool[String]()
                    var k = 0

                    while k < n do
                      keysSet.put($scrutinee.objectKey(k))
                      k += 1

                    ${Term(literalKeys)}.all(keysSet.holds(_))
                  }
              }
          else
            ' {
                $accept && $scrutinee.isObject &&
                  {
                    val n = $scrutinee.objectSize

                    n == ${Term(literalCount)} && {
                      val keysSet = Pool[String]()
                      var k = 0

                      while k < n do
                        keysSet.put($scrutinee.objectKey(k))
                        k += 1

                      ${Term(literalKeys)}.all(keysSet.holds(_))
                    }
                  }
              }

        var combined: Term of Boolean = cardinality
        var i = 0

        while i < pairs do
          val k = Universal.cast[String](node.readUnchecked(i*2))
          val v = node.readUnchecked(i*2 + 1)
          if k == MarkerString then
            // Rest hole — capture remaining keys/values as a Json object
            val idx = nextHole
            nextHole += 1
            types ::= Type[Json]
            val literalKeysExpr = Term(literalKeys)

            combined =
              ' {
                  $combined && {
                    val n = $scrutinee.objectSize
                    val keep = $literalKeysExpr.to[Set]
                    val keysBuf: Sequence[String]^ = Sequence()
                    val valsBuf: Sequence[Any]^ = Sequence()
                    var j = 0

                    while j < n do
                      val key = $scrutinee.objectKey(j)

                      if !keep.has(key) then
                        keysBuf.add(key)
                        valsBuf.add($scrutinee.objectValue(j))

                      j += 1

                    $array(${Term(idx)}) =
                      Json.ast:
                        Json.Ast.obj
                          ( Series.freeze(keysBuf).to[Array], Series.freeze(valsBuf).to[Array] )

                    true
                  }
                }
          else
            val keyLiteral = Term(k)

            val valueExpr =
              ' {
                  val idx2 = $scrutinee.objectIndexOf($keyLiteral)
                  if idx2 < 0 then Universal.cast[Json.Ast](null) else $scrutinee.objectValue(idx2)
                }

            combined = descend(array, v, valueExpr, combined)

          i += 1

        combined

      val numberOfHoles =
        var c = 0

        repeat(parts2.size - 1):
          c += 1

        c

      // The quote is given the type it is to have, which decides the type of the splice at
      // its end; the cases below then say which of its alternatives it is.
      val result: Term of Extrapolation[Json] =
        ' {
            val extracts = new scala.Array[Any](${Term(numberOfHoles)})

            val matches: Boolean =
              ${descend('extracts, ast, '{$scrutinee.root}, '{true})}

            ( $ {
                  if numberOfHoles == 0 then '{matches}
                  else if numberOfHoles == 1 then
                    '{if !matches then None else Some(Universal.cast[Json](extracts(0)))}
                  else
                    '{if !matches then None else Some(Tuple.fromArray(extracts))}
                }: Extrapolation[Json] )
          }

      types match
        case Nil =>
          '{Universal.cast[Boolean]($result)}

        case only :: Nil =>
          only.absolve match
            case '[type result <: Json; result] =>
              '{Universal.cast[Option[result]]($result)}

        case _ =>
          Type.tuple(types.reverse*).absolve match
            case '[type result <: Tuple; result] =>
              '{Universal.cast[Option[result]]($result)}

  // ── Staged parser generation ──────────────────────────────────────────────
  // Generates a monomorphic `Json.Parsable` for a case class: field values
  // live in typed locals, keys dispatch through a precomputed `KeyTable`
  // into an integer switch, builtin primitives read inline off the token
  // stream, and the record is built by a direct constructor call — no
  // `Array[Any]` buffer, no `Mirror`, no per-field boxing. Field types
  // beyond the builtins resolve through `Json.Field` instances (summoned at
  // expansion, initialized lazily so recursive references stay deferred),
  // so semantics — defaults, `@name`, absent-vs-null, unknown keys,
  // duplicates, error foci — are identical to `ParsableDerivation`. The
  // body is assembled from reflection trees with only small, immediately-
  // scoped quotes: chained quotes carrying `Type` bindings through closures
  // are unpicklable.

  private enum StagedKind derives Discernible:
    case IntK, LongK, DoubleK, FloatK, BooleanK, TextK, StringK, InstanceK

  def stagedParsable[value: Lucid](renames: Term of Map[Text, Text])
  :   Macro[value is Json.Parsable] =

    import StagedKind.*

    val tpe = Type[value].dealias
    val classSymbol = tpe.classSymbol.or(halt(m"staged parsing requires a case class"))

    if !classSymbol.caseClass then
      halt:
        m"""
          staged parsing requires a case class; sums and other types use `Json.Parsable.derived`
        """

    // A class which a method or a value owns is local to it.
    classSymbol.owner match
      case Symbol.Method(_) | Symbol.Field(_) =>
        halt:
          m"""
            staged parsing requires a top-level or object-nested case class; method-local classes
            use `Json.Parsable.derived`
          """

      case _ =>
        ()

    classSymbol.constructor.parameters match
      case _ :: Nil =>
        ()

      case _ =>
        halt(m"staged parsing requires a single parameter list; use `Json.Parsable.derived`")

    def kindOf(fieldType: Type): StagedKind =
      if fieldType =:= Type[Int] then IntK
      else if fieldType =:= Type[Long] then LongK
      else if fieldType =:= Type[Double] then DoubleK
      else if fieldType =:= Type[Float] then FloatK
      else if fieldType =:= Type[Boolean] then BooleanK
      else if fieldType =:= Type[Text] then TextK
      else if fieldType =:= Type[String] then StringK
      else InstanceK

    // Keys compile to literal packed-word comparisons when no `@name`
    // annotation can rename them (renames resolve at runtime, so annotated
    // classes keep the table-resolving step). A field whose name itself
    // cannot pack still parses: an unpackable wire key always takes the
    // general `keyIndex` step, which matches all fields by string.
    val literalKeys: Boolean =
      val parameters = List.iterator(classSymbol.constructor.parameters).flatMap(List.iterator(_))

      val annotations = (parameters ++ List.iterator(classSymbol.fields)).flatMap: symbol =>
        List.iterator(symbol.annotations)

      !annotations.exists: annotation => annotation.tpe <:< Type[adversaria.name[?]]

    def packedName(name: String): Option[(Long, Long)] =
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

    // Everything generation needs about one field, so that each step maps over the fields rather
    // than lining up parallel lists by position. `index` is the field's position in the
    // constructor, which the generated code carries as a literal.
    case class Field
      ( index:     Int,
        name:      String,
        fieldType: Type,
        kind:      StagedKind,
        packed:    Option[(Long, Long)] )

    val fields: List[Field] = classSymbol.fields.indexed.map: (symbol, ordinal) =>
      val fieldType = tpe.memberType(symbol).dealias
      val name = symbol.name.s
      Field(ordinal.n0, name, fieldType, kindOf(fieldType), packedName(name))

    def summonField(field: Field): Term of (? <: Json.Field | Null) =
      if field.kind != InstanceK then '{null}
      else field.fieldType.absolve match
        case '[fieldType] =>
          Term.summon[fieldType is Json.Field].or:
            halt(m"no Json.Field instance for field ${field.name}: ${field.fieldType.show}")

    def declaredDefault(field: Field): Term of Any = field.fieldType.absolve match
      case '[fieldType] =>
        '{wisteria.internal.default[value, fieldType](${Term(field.index)}): Any}

    def zero(fieldType: Type): Term =
      if fieldType =:= Type[Int] then Term(0)
      else if fieldType =:= Type[Long] then Term(0L)
      else if fieldType =:= Type[Double] then Term(0.0)
      else if fieldType =:= Type[Float] then Term(0.0f)
      else if fieldType =:= Type[Boolean] then Term(false)
      else fieldType.absolve match
        case '[fieldType] => '{Universal.cast[fieldType](null)}

    // The reader, the foci and the tactic are capabilities, each a term known by its bound. The
    // arrays are frozen, and stay `Expr`s: each is passed as the quote of a value in a quote,
    // which is known only to be readable, and that does not conform to a bound which is frozen
    // unless it is boxed, as it is in an `Expr`.
    def body
      ( reader:    Term of (? <: Json.Reader),
        foci:      Term of (? <: Foci[Json.Focus]),
        tactic:    Term of (? <: Tactic[Json.Error]),
        // The quoted table reads below are `readUnchecked`: each array is built with one
        // entry per field and `index` ranges over the field indices, so the reads are in
        // bounds by construction; a branded read cannot cross the quote boundary (a spliced
        // frozen array would need a `val` whose reach capture the shared read cannot take).
        keys:      Expr[Array[String]^{}],
        table:     Term of Json.KeyTable,
        instances: Expr[Array[Json.Field | Null]^{}],
        fallbacks: Expr[Array[Any]^{}] )
    :   Term of value =

      // A field's two mutable locals in the generated reader: its value, and whether its key
      // arrived. Each is its definition and, by `ref`, a reference to it.
      case class Local(field: Field, slot: Definition.Val, seen: Definition.Val)

      val locals: List[Local] = fields.map: field =>
        Local
          ( field,
            Definition.Var(("slot"+field.index).tt, field.fieldType, zero(field.fieldType)),
            Definition.Var(("seen"+field.index).tt, Type[Boolean], Term(false)) )

      val unit: Term = '{()}

      // One switch arm per field: read the value (with focus bookkeeping),
      // assign it and mark it seen.
      val arms: List[Term.Case] = locals.map: local =>
        val index: Term of Int = Term(local.field.index)

        val read: Term = local.field.fieldType.absolve match
          case '[fieldType] =>
            val raw: Term = local.field.kind match
              case IntK     => '{$reader.long().toInt}
              case LongK    => '{$reader.long()}
              case DoubleK  => '{$reader.double()}
              case FloatK   => '{$reader.double().toFloat}
              case BooleanK => '{$reader.boolean()}
              case TextK    => '{$reader.string()}
              case StringK  => '{$reader.string().s}

              case InstanceK =>
                ' {
                    Universal.cast[fieldType is Json.Field]($instances.readUnchecked($index))
                    . parse($reader)
                  }

            val typed = raw.narrow[fieldType]
            '{Json.Parsable.focusing($foci, $keys.readUnchecked($index).tt)($typed)}

        val rhs =
          Term.Block
            ( List[Statement]
                ( Term.Assign(local.slot.ref, read), Term.Assign(local.seen.ref, Term(true)) ),
              unit )

        Term.Case(Pattern.Value(index), rhs)

      val fallthrough = Term.Case(Pattern.Wildcard(), '{$reader.skipValue()})
      val cases: List[Term.Case] = (List.iterator(arms) ++ scala.Iterator(fallthrough)).to(List)

      // The key loop. With literal keys, each step scans the key in place
      // and compares its packed words against the field names as immediate
      // constants; otherwise (or whenever the in-place scan cannot run) the
      // general step resolves the key through the table.
      val loop: List[Statement] =
        if literalKeys then
          val run = Definition.Var(t"run", Type[Boolean], Term(true))
          val word = Definition.Val(t"word", Type[Long], '{$reader.keyWord()})
          val high = Definition.Val(t"high", Type[Long], '{$reader.keyWordHigh})
          val wordRef = word.ref.narrow[Long]
          val highRef = high.ref.narrow[Long]

          // `PerfectHash` takes and gives `Expr`s.
          val unknown: Expr[Int] = '{Json.KeyTable.Unknown}

          def chain(remaining: List[Field]): Term = remaining match
            case field :: rest => field.packed match
              case None => chain(rest)

              case Some((lowWord, highWord)) =>
                val low: Term of Long = Term(lowWord)
                val high: Term of Long = Term(highWord)

                Term.If
                  ( '{$wordRef == $low && $highRef == $high}, Term(field.index), chain(rest) )

            case _ =>
              unknown

          // With enough fields, the chain gives way to a perfect hash of their packed names,
          // found here and spliced as arithmetic on the key's two words: the slot it computes
          // selects one field, and one comparison confirms that the key is that field's name.
          def literals(remaining: List[Field]): scala.collection.immutable.List[(Int, Long, Long)] =
            remaining match
              case field :: rest => field.packed match
                case None                   => literals(rest)
                case Some((low, highWord))  => (field.index, low, highWord) :: literals(rest)

              case _ =>
                scala.collection.immutable.Nil

          val hashed: Expr[Int] | Null =
            PerfectHash.dispatch(literals(fields), wordRef.expr, highRef.expr, unknown)

          val dispatch: Term = if hashed == null then chain(fields) else hashed.nn.term

          val resolve: Term =
            Term.If
              ( '{$wordRef == Json.Reader.KeyOpaque},
                '{$reader.keyIndex($table)},
                Term.Block(List[Statement](high), dispatch) )

          val found = Definition.Val(t"found", Type[Int], resolve)
          val foundRef = found.ref.narrow[Int]

          val step: Term =
            Term.Block
              ( List[Statement](word),
                Term.If
                  ( '{$wordRef == Json.Reader.KeyEnd},
                    Term.Assign(run.ref, Term(false)),
                    Term.Block
                      ( List[Statement](found),
                        Term.If
                          ( '{$foundRef == Json.KeyTable.End},
                            Term.Assign(run.ref, Term(false)),
                            Term.Match(found.ref, cases) ) ) ) )

          List[Statement](run, Term.While(run.ref, step))
        else
          val next: Term = '{$reader.keyIndex($table)}
          val cursor = Definition.Var(t"index", Type[Int], next)
          val cursorRef = cursor.ref.narrow[Int]

          List[Statement]
            ( cursor,
              Term.While
                ( '{$cursorRef != Json.KeyTable.End},
                  Term.Block
                    ( List[Statement](Term.Match(cursor.ref, cases)),
                      Term.Assign(cursor.ref, next) ) ) )

      // Fields whose keys never arrived: the declared default, else the
      // field's absent value (`Unset`/`None` for optional shapes, an
      // `Absent` error otherwise).
      val absents: List[Statement] = locals.map[Statement]: local =>
        val index: Term of Int = Term(local.field.index)

        local.field.fieldType.absolve match
          case '[fieldType] =>
            val onAbsent: Term of fieldType = local.field.kind match
              case InstanceK =>
                ' {
                    Universal.cast[fieldType is Json.Field]($instances.readUnchecked($index))
                    . absent()(using $tactic)
                  }

              case _ => '{Json.Parsable.missing[fieldType]()(using $tactic)}

            val resolve: Term =
              ' {
                  val declared =
                    Universal.cast[Optional[fieldType]]($fallbacks.readUnchecked($index))

                  if !declared.absent then Universal.cast[fieldType](declared)
                  else
                    Json.Parsable.focusing($foci, $keys.readUnchecked($index).tt)
                      ( $onAbsent )
                }

            val seen = local.seen.ref.narrow[Boolean]
            Term.If('{!$seen}, Term.Assign(local.slot.ref, resolve), unit)

      val open: Term = '{$reader.openObject()}

      val statements: scala.Iterator[Statement] =
        scala.Iterator(open) ++ List.iterator(locals).map(_.slot) ++
          List.iterator(locals).map(_.seen) ++ List.iterator(loop) ++ List.iterator(absents)

      Term.Block(statements.to(List), Term.construct(tpe, locals.map[Term](_.slot.ref)*))
      . narrow[value]

    def summonOrAbort[required: Lucid](role: String): Term of (? <: required) =
      Term.summon[required].or(halt(m"staged parsing needs a contextual $role"))

    val summonedFoci = summonOrAbort[Foci[Json.Focus]]("Foci[Json.Focus]")
    val summonedTactic = summonOrAbort[Tactic[Json.Error]]("Tactic[Json.Error]")
    val names: List[Term of String] = fields.map[Term of String]: field => Term(field.name)
    val fieldInstances: List[Term of (? <: Json.Field | Null)] = fields.map(summonField)
    val defaults: List[Term of Any] = fields.map(declaredDefault)

    ' {
        // Sealed per the codec-thunk pattern, like the derived instances: the
        // generated parser captures the resolution-scoped tactic and foci.
        // The instance and default arrays are single lazy vals, so recursive
        // self-references stay deferred until the first parse.
        // [quote-wall] generated parser in quote captures tactic and foci
        caps.unsafe.unsafeAssumePure[value is Json.Parsable]:
          val foci: Foci[Json.Focus] = $summonedFoci
          val tactic: Tactic[Json.Error] = $summonedTactic

          val keys: Array[String]^{} =
            Json.Parsable.wireKeys(Array[String](${Term.variadic[String](names)}*), $renames)

          val table: Json.KeyTable = Json.KeyTable(keys)

          lazy val instances: Array[Json.Field | Null]^{} =
            Array[Json.Field | Null](${Term.variadic[Json.Field | Null](fieldInstances)}*)

          lazy val fallbacks: Array[Any]^{} = Array[Any](${Term.variadic[Any](defaults)}*)

          new Json.Parsable:
            type Self = value
            def shape(): Morphology = Morphology.Any

            def parse(reader: Json.Reader^): value =
              $ {
                  body
                    ( '{reader}, '{foci}, '{tactic}, '{keys}, '{table}, '{instances},
                      '{fallbacks} )
                }
      }

  // Generates a monomorphic `Json.Parsable` for a sealed sum with a
  // field-discriminated wire shape: the tag is located with `discriminant`'s
  // bounded scan-ahead (which rewinds), dispatched through a chain of
  // monomorphic string comparisons against the wire variant names (renames
  // applied once, at instance construction), and the chosen variant parses
  // the whole object directly through its `Json.Field` instance (summoned at
  // expansion, so a sibling staged given composes) — no per-occurrence map
  // building, no generic-equality dispatch, no `delegate` fold. A missing
  // tag and an unknown tag raise exactly as `ParsableDerivation.disjunction`
  // does: `Json.Error(Absent)` and wisteria's `Variant.Error`, each through
  // the same deferred `provide` summons the derived engine uses.
  def stagedSum[value: Lucid](renames: Term of Map[Text, Text]): Macro[value is Json.Parsable] =
    val tpe = Type[value].dealias

    val classSymbol =
      tpe.classSymbol.or(halt(m"staged sum parsing requires a sealed trait or enum"))

    tpe match
      case Type.Applied(_, _*) =>
        halt(m"staged parsing does not support generic sums; use `Json.Parsable.derived`")

      case _ =>
        ()

    val children = classSymbol.children

    if children.nil then halt(m"staged sum parsing requires at least one variant")

    // A variant of the sum: its position among the variants, which the generated code carries
    // as a literal, its name and its type.
    case class Alternative(index: Int, name: String, tpe: Type)

    val alternatives: List[Alternative] = children.indexed.map: (child, ordinal) =>
      child match
        case Symbol.Class(variant) if variant.caseClass =>
          Alternative(ordinal.n0, variant.name.s, variant.tpe)

        case _ =>
          halt:
            m"""
              staged sum parsing requires every variant to be a case class; singleton variants
              use `Json.Parsable.derived`
            """

    def summonVariant(alternative: Alternative): Term of (? <: Json.Field) =
      alternative.tpe.absolve match
        case '[variantType] =>
          Term.summon[variantType is Json.Field].or:
            halt:
              m"""
                no Json.Field instance for variant ${alternative.name}:
                ${alternative.tpe.show}
              """

    val discriminator: Term of (? <: (value is Discriminable in Json)) =
      Term.summon[value is Discriminable in Json].or:
        halt:
          m"""
            staged sum parsing needs a contextual `Discriminable in Json`, like
            `jacinta.discriminables.jsonByKindDiscriminable`
          """

    val names: List[Term of String] =
      alternatives.map[Term of String]: alternative => Term(alternative.name)

    val variantInstances: List[Term of (? <: Json.Field)] = alternatives.map(summonVariant)

    // The dispatch chain: one monomorphic comparison per variant, ending in
    // the derived engine's unknown-variant raise. The reader is a term known by its bound; the
    // arrays are frozen, so each stays an `Expr`. The chain ends in an abort, a quote of
    // `Nothing`, which is a term of any type wanted.
    def dispatch
      ( remaining:    List[Alternative],
        reader:       Term of (? <: Json.Reader),
        wire:         Term of Text,
        wireString:   Term of String,
        variants:     Expr[Array[Json.Field]^{}],
        wireVariants: Expr[Array[String]^{}] )
    :   Term of value =

      remaining match
        case alternative :: rest => alternative.tpe.absolve match
          case '[type variantType <: value; variantType] =>
            val index: Term of Int = Term(alternative.index)

            ' {
                if $wireVariants.readUnchecked($index) == $wireString then
                  Universal.cast[variantType is Json.Field]($variants.readUnchecked($index))
                  . parse($reader)
                else
                  ${dispatch(rest, reader, wire, wireString, variants, wireVariants)}
              }

        case _ =>
          ' {
              provide[Tactic[Variant.Error]]:
                abort(Variant.Error[value]($wire))
            }

    ' {
        // Sealed per the codec-thunk pattern, like the derived instances: the
        // variant instances may capture resolution-scoped tactics. The variant
        // array is a single lazy val, so recursive references stay deferred.
        // [quote-wall] generated sum parser in quote captures tactics
        caps.unsafe.unsafeAssumePure[value is Json.Parsable]:
          val discriminable: value is Discriminable in Json = $discriminator
          val tagField: Text = Json.Parsable.discriminantField(discriminable)

          val wireVariants: Array[String]^{} =
            Json.Parsable.wireKeys(Array[String](${Term.variadic[String](names)}*), $renames)

          lazy val variants: Array[Json.Field]^{} =
            Array[Json.Field](${Term.variadic[Json.Field](variantInstances)}*)

          new Json.Parsable:
            type Self = value
            def shape(): Morphology = Morphology.Any

            def parse(reader: Json.Reader^): value =
              provide[Tactic[Json.Error]]:
                val wire: Text = reader.discriminant(tagField).or:
                  abort(Json.Error(Json.Error.Reason.Absent))

                val wireString: String = wire.s

                $ {
                    dispatch
                      ( alternatives, '{reader}, '{wire}, '{wireString}, '{variants},
                        '{wireVariants} )
                  }
      }
