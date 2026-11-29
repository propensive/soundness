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

import scala.collection.immutable.IndexedSeq
import scala.collection.immutable.Seq
import scala.compiletime.*
import scala.quoted.*
import scala.{annotation, caps}

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import denominative.dysasymptotics.linearSize
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import hypotenuse.Bcd
import prepositional.*
import rudiments.*
import vacuous.*
import wisteria.{Discriminable, Variant}
import zephyrine.*

object internal:

  // Reuses `JsonPointer`'s own `Decodable` for validation: the literal is
  // decoded at macro-expansion time and, if it fails, the `JsonPointer.Error`'s
  // offset is mapped back to a source position so the error points exactly at
  // the offending character.
  def jsonPointer[parts <: Tuple: Type, origins <: Tuple: Type](insertions: Expr[Seq[Any]])
  :   Macro[JsonPointer] =

    import quotes.reflect.*

    def recur[tuple: Type](strings: List[String]): List[String] = Type.of[tuple] match
      case '[head *: tail] =>
        recur[tail]
          ( TypeRepr.of[head]
            . literal[String]
            . or(halt(m"an interpolator's parts are string-literal types")) :: strings )

      case _ => strings

    def firstOrigin[tuple: Type]: Int = Type.of[tuple] match
      case '[head *: tail] => TypeRepr.of[head].dealias match
        case AppliedType(_, scala.List(ConstantType(IntConstant(start)), _*)) =>
          start

        case _ =>
          0

      case _ => 0

    val parts = recur[parts](Nil)

    val raw: String =
      parts.unique.or(halt(m"a JSON pointer literal cannot have substitutions"))

    val start: Int = firstOrigin[origins]

    recover:
      case error: JsonPointer.Error =>
        val sourceFile = Position.ofMacroExpansion.sourceFile

        val position = sourceFile.content match
          case Some(content: String) if start > 0 && start < content.length =>
            val upper = (start + raw.length*6 + 16).min(content.length)
            val mapping = Interpolation.buildMapping(content.substring(start, upper).nn, raw)
            val at = (start + mapping(error.offset.min(raw.length))).min(content.length - 1)
            Position(sourceFile, at, (at + 1).min(content.length))

          case _ =>
            Position.ofMacroExpansion

        halt(error.message, position)

    . protect(raw.tt.as[JsonPointer])

    '{JsonPointer.unsafeParse(${Expr(raw)}.tt)(using Unsafe)}

  // Compile-time navigation for schema-typed `Json` values. A `Json of P from R`
  // carries a phantom *position* (`Topic = P`, a Scala model type) within a *root
  // schema* (`Origin = R`). The `Dynamic` methods on `Json` are `transparent
  // inline` and delegate here: when the receiver's position is bound and the field
  // name is a literal, the macro looks the field up in `P`'s structure and yields a
  // `Json of <field-type> from R`; otherwise it falls back to the plain
  // (`Dynamical`-gated) runtime access.

  // Every `type X = …` member of a (possibly nested) refinement, by name.
  private def armsFor(using Quotes)
    ( arms: List[quotes.reflect.CaseDef], fallthrough: quotes.reflect.CaseDef )
  :   scala.collection.immutable.List[quotes.reflect.CaseDef] =

    // `quotes.reflect`'s `Match` takes a stdlib list of `CaseDef`s.
    arms.stdlib :+ fallthrough

  private def refinements(using quotes: Quotes)(repr: quotes.reflect.TypeRepr)
  :   scala.collection.immutable.Map[Text, quotes.reflect.TypeRepr] =

    import quotes.reflect.*

    repr.dealias match
      case Refinement(parent, name, TypeBounds(_, hi)) => refinements(parent).updated(name.tt, hi)
      case Refinement(parent, name, info)              => refinements(parent).updated(name.tt, info)
      case AndType(left, right)                        => refinements(left) ++ refinements(right)
      case _                                           => scala.collection.immutable.Map()

  // Builds the refined type `Json of <position> from <root>`.
  private def jsonType(using quotes: Quotes)
    ( position: quotes.reflect.TypeRepr, root: quotes.reflect.TypeRepr )
  :   quotes.reflect.TypeRepr =

    import quotes.reflect.*

    Refinement
      ( Refinement(TypeRepr.of[Json], "Topic", TypeBounds(position, position)),
        "Origin",
        TypeBounds(root, root) )

  // The single ordered-collection element type of `repr`, if it is one (`List`,
  // `Vector`, `Seq`, `Chain`, `Array`); `Set` is excluded as it has
  // no positional index.
  private def elementType(using quotes: Quotes)(repr: quotes.reflect.TypeRepr)
  :   Optional[quotes.reflect.TypeRepr] =

    import quotes.reflect.*

    // The opaque prelude `List`/`Sequence` don't conform to `Seq`, so match their
    // type constructors by symbol as well.
    val listSym = TypeRepr.of[proscenium.List[Any]].typeSymbol
    val seriesSym = TypeRepr.of[proscenium.Sequence[Any]].typeSymbol

    repr.dealias match
      case AppliedType(constructor, scala.collection.immutable.List(element))
      if repr <:< TypeRepr.of[Seq[Any]] || constructor.typeSymbol == defn.ArrayClass ||
        constructor.typeSymbol == listSym || constructor.typeSymbol == seriesSym =>
        element

      case _ =>
        Unset

  // Reads `Topic` (position) and `Origin` (root) from a receiver, if present.
  private def receiver(using quotes: Quotes)(self: Expr[Json])
  :   Optional[(quotes.reflect.TypeRepr, quotes.reflect.TypeRepr)] =

    import quotes.reflect.*
    val members = refinements(self.asTerm.tpe.widen).to(Map)

    members.at(t"Topic").let: position => (position, members.at(t"Origin").or(position))

  def select(self: Expr[Json], field: Expr[String]): Macro[Json] =

    // Plain (unverified) access: gate on the enabler (resolved at the call site),
    // then read the field totally.
    def plain: Expr[Json] =
      if Expr.summon[(? >: Json) is Dynamical].nil then halt:
        m"""
          dynamic field access on an unverified `Json` requires `import dynamicAccess.dynamicJson`
          or a `dynamically[Json]:` block (or verify the value against a schema first)
        """

      '{$self.selectField($field)}

    receiver(self) match
      case (position0, root0) =>
        val position = position0.asInstanceOf[quotes.reflect.TypeRepr]
        val root = root0.asInstanceOf[quotes.reflect.TypeRepr]

        field.value match
          case Some(name) => position.typeSymbol.caseFields.find(_.name == name) match
            case Some(member) =>
              jsonType(position.memberType(member), root).asType.absolve match
                case '[type result <: Json; result] =>
                  '{$self.selectField(${Expr(name)}).asInstanceOf[result]}

            case None =>
              halt(m"the schema position ${position.show} has no field $name")

          case None =>
            plain

      case _ =>
        plain

  def index(self: Expr[Json], idx: Expr[Int]): Macro[Json] =
    import quotes.reflect.*

    receiver(self) match
      case (position0, root0) =>
        val position = position0.asInstanceOf[TypeRepr]
        val root = root0.asInstanceOf[TypeRepr]
        val element = elementType(position)

        val elementJson = element.or:
          halt(m"the schema position ${position.show} is not an indexable array type")

        jsonType(elementJson, root).asType.absolve match
          case '[type result <: Json; result] =>
            '{$self.selectIndex($idx).asInstanceOf[result]}

      case _ => Expr.summon[Tactic[Json.Error]] match
        case Some(tactic) =>
          '{$self.indexValue($idx)(using $tactic)}

        case None =>
          halt:
            m"""
              indexing a `Json` array may raise `Json.Error`; a `Tactic[Json.Error]`
              must be in scope (e.g. via `raises Json.Error`)
            """

  def applied(self: Expr[Json], field: Expr[String], idx: Expr[Int]): Macro[Json] =
    import quotes.reflect.*

    def plain: Expr[Json] =
      if Expr.summon[(? >: Json) is Dynamical].nil then halt:
        m"""
          dynamic field access on an unverified `Json` requires `import dynamicAccess.dynamicJson`
          or a `dynamically[Json]:` block (or verify the value against a schema first)
        """

      Expr.summon[Tactic[Json.Error]] match
        case Some(tactic) => '{$self.selectField($field).indexValue($idx)(using $tactic)}

        case None =>
          halt:
            m"""
              indexing a `Json` array may raise `Json.Error`; a `Tactic[Json.Error]` must be in scope
              (e.g. via `raises Json.Error`)
            """

    receiver(self) match
      case (position0, root0) =>
        val position = position0.asInstanceOf[TypeRepr]
        val root = root0.asInstanceOf[TypeRepr]

        field.value match
          case Some(name) => position.typeSymbol.caseFields.find(_.name == name) match
            case Some(member) =>
              val element = elementType(position.memberType(member))

              val elementJson = element.or:
                halt(m"the field $name of ${position.show} is not an indexable array")

              jsonType(elementJson, root).asType.absolve match
                case '[type result <: Json; result] =>
                  '{$self.selectField(${Expr(name)}).selectIndex($idx).asInstanceOf[result]}

            case None =>
              halt(m"the schema position ${position.show} has no field $name")

          case None =>
            plain

      case _ =>
        plain

  private final val Marker: Char = '\u0000'
  private final val MarkerString: String = "\u0000"

  // Strip the trailing sentinel pad (if present) from a parity-padded
  // heterogeneous array literal read at compile time, returning just the
  // user-visible elements.
  private def arrayElements(arr: Array[Any]^{}): Array[Any]^{} =
    val n = arr.length

    if n > 0 && (arr.readUnchecked(n - 1).asInstanceOf[AnyRef] eq Json.Ast.arrayPad)
    then arr.keep(n - 1)
    else arr

  // `spot` finds the first index satisfying the predicate, confined to the text, so the read
  // inside it is total and the search needs no bound of its own.
  private def hasMarker(text: Text): Boolean =
    text.spot{ index => text(index) == Marker }.present

  private def preprocess(parts: List[String]): (List[String], Set[Int]) =
    var spreads: Set[Int] = Set()

    val cleaned: List[String] = parts.indexed.map: (part, idx) =>
      if idx.n0 > 0 && part.startsWith("*") then
        spreads = spreads :+ (idx.n0 - 1)
        part.substring(1).nn
      else
        part

    (cleaned, spreads)

  import Bcd.*

  def interpolator[parts <: Tuple: Type, origins <: Tuple: Type]
    ( insertions0: Expr[Seq[Any]] )
  :   Macro[Json] =

    import quotes.reflect.*

    def recur[tuple: Type](strings: List[String]): List[String] = Type.of[tuple] match
      case '[head *: tail] =>
        recur[tail]
          ( TypeRepr.of[head]
            . literal[String]
            . or(halt(m"an interpolator's parts are string-literal types")) :: strings )

      case _ => strings

    val parts = recur[parts](Nil)

    // Decode Origins into a List[(Int, Int)] of (start, end) source offsets per part.
    def recurOrigins[tuple: Type](acc: List[(Int, Int)]): List[(Int, Int)] =
      Type.of[tuple] match
        case '[head *: tail] =>
          val pair = TypeRepr.of[head].dealias match
            case AppliedType
              ( _, scala.List(ConstantType(IntConstant(s)), ConstantType(IntConstant(e))) ) =>
              (s, e)

            case _ =>
              (0, 0)

          recurOrigins[tail](pair :: acc)

        // The Origins tuple is built innermost-first, so it is already reversed;
        // prepend-accumulation restores source order (matching `recur` for the parts).
        case _ =>
          acc

    val partOrigins: List[(Int, Int)] = recurOrigins[origins](Nil)

    val insertions: Seq[Expr[Any]] = insertions0.absolve match
      case Varargs(insertions) => insertions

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
    val sourceFile = Position.ofMacroExpansion.sourceFile
    val macroPos = Position.ofMacroExpansion

    val sourceContent: Optional[String] = sourceFile.content match
      case Some(s: String) => s
      case _               => Unset

    val perPart: IndexedSeq[((String, Int, Int), Int -> Int)] =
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

      . stdlib.toIndexedSeq

    def translateOffset(parserOff: Int, len: Int): Position =
      var acc = 0
      var i = 0

      while i < perPart.length do
        val ((parserPart, effectiveStart, _), mapping) = perPart(i)
        val partLen = parserPart.length

        if parserOff < acc + partLen && effectiveStart > 0 then
          val inPart = parserOff - acc
          val endIn = (inPart + len.max(1)).min(parserPart.length)
          val rawStart = (effectiveStart + mapping(inPart)).max(effectiveStart)
          val rawEnd = (effectiveStart + mapping(endIn)).max(rawStart + 1)
          return Position(sourceFile, rawStart, rawEnd)

        acc += partLen + 1
        i += 1

      macroPos

    // Custom HaltTactic: translate parser Parse.Error positions to source-file ranges.
    val ast: Json.Ast =
      given diagnostics: Diagnostics = Diagnostics.omit

      given parseTactic: HaltTactic[Parse.Error, Json.Ast] =
        new HaltTactic[Parse.Error, Json.Ast]:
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
                  ( if char < 0x80 then 1
                    else if char < 0x800 || Character.isSurrogate(char) then 2
                    else 3 )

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
            halt(pe.unlocated, translateOffset(off, length))

      Json.Ast.parse(data, true)

    abortive:

      var holeIndex: Int = 0

      def consumeHole(): Expr[Any] =
        val expr = insertions(holeIndex)
        holeIndex += 1
        expr

      def encodeValue(expr: Expr[Any]): Expr[Json.Ast] = expr.absolve match
        case '{$value: tpe} =>
          Expr.summon[(? >: tpe) is Encodable in Json] match
            case Some('{$enc: Encodable}) =>
              '{$enc.encode($value).root}

            case _ =>
              halt
                ( m"a value of ${TypeRepr.of[tpe].show} is not Encodable in Json",
                  expr.asTerm.underlyingArgument.pos )

      def encodeText(expr: Expr[Any]): Expr[String] = expr.absolve match
        case '{$value: tpe} =>
          Expr.summon[(? >: tpe) is Encodable in Text] match
            case Some('{$enc: Encodable}) =>
              '{$enc.encode($value).s}

            case _ =>
              halt
                ( m"a value of ${TypeRepr.of[tpe].show} is not Encodable in Text",
                  expr.asTerm.underlyingArgument.pos )

      def spreadIterable[t: Type](value: Expr[Iterable[t]], tpe: TypeRepr, pos: Position)
      :   Expr[Iterable[Json.Ast]] =

        Expr.summon[(? >: t) is Encodable in Json] match
          case Some('{$enc: Encodable}) =>
            '{$value.iterator.map($enc.encode(_).root).to(Iterable)}

          case _ =>
            halt(m"the elements of ${tpe.show} are not Encodable in Json", pos)

      // The opaque prelude collections are not `Iterable`, but each erases to a
      // stdlib collection that is, so a run-time cast to `Iterable` is sound.
      // Detect them by their type-constructor symbol (a quote pattern can't see
      // through the opaque alias).
      val aliasCollectionSyms =
        Set
          ( TypeRepr.of[proscenium.List[Any]].typeSymbol,
            TypeRepr.of[proscenium.Set[Any]].typeSymbol,
            TypeRepr.of[proscenium.Sequence[Any]].typeSymbol )

      def encodeArraySpread(expr: Expr[Any]): Expr[Iterable[Json.Ast]] = expr.absolve match
        case '{$value: tpe} =>
          val pos = expr.asTerm.underlyingArgument.pos
          // `tpe` is the spliced value's singleton type (`xs.type`); widen it to
          // the collection type before inspecting the constructor.
          // A brand (`List[t] & Populated`) is an intersection: spread the collection component.
          def unbrand(repr: TypeRepr): TypeRepr = repr.dealias match
            case AndType(left, right) =>
              val l = unbrand(left)

              l match
                case AppliedType(constructor, _)
                  if aliasCollectionSyms.has(constructor.typeSymbol) =>
                  l

                case _ =>
                  unbrand(right)

            case other => other

          unbrand(TypeRepr.of[tpe].widen) match
            case AppliedType(constructor, scala.collection.immutable.List(element))
            if aliasCollectionSyms.has(constructor.typeSymbol) =>
              element.asType.absolve match
                case '[t] =>
                  spreadIterable[t]('{$value.asInstanceOf[Iterable[t]]}, TypeRepr.of[tpe], pos)

            case _ => Type.of[tpe] match
              case '[Iterable[t]] =>
                spreadIterable[t]('{$value.asInstanceOf[Iterable[t]]}, TypeRepr.of[tpe], pos)

              case _ =>
                halt(m"a `*`-spread requires an Iterable, but got ${TypeRepr.of[tpe].show}", pos)

      def encodeObjectRest(expr: Expr[Any]): Expr[Iterable[(String, Json.Ast)]] =
        expr.absolve match
          case '{$value: tpe} => Type.of[tpe] match
            case '[Map[Text, Json]] =>
              ' {
                  // Staged code: the spliced expression must produce a stdlib `Iterable`.
                  $value.asInstanceOf[Map[Text, Json]].stdlib.iterator.map: (key, json) =>
                    (key.s, json.root)

                  . toList
                }

            case _ =>
              halt
                ( m"""
                    an object rest hole requires a Map[Text, Json], but got
                    ${TypeRepr.of[tpe].show}
                  """,
                  expr.asTerm.underlyingArgument.pos )

      def serializeString(s: String): Expr[Json.Ast] =
        if !hasMarker(s.tt) then '{Json.Ast(${Expr(s)})}
        else
          val parts: scala.Array[String | Null] = s.split(MarkerString, -1).nn
          var resultExpr: Expr[String] = Expr(parts(0).nn)
          var i = 1

          while i < parts.length do
            val fragment = encodeText(consumeHole())
            val partExpr = Expr(parts(i).nn)
            resultExpr = '{$resultExpr + $fragment + $partExpr}
            i += 1

          '{Json.Ast($resultExpr)}

      def serializeArray(elements: Array[Any]^{}): Expr[Json.Ast] =
        val n = elements.length

        val indexed = elements.stdlib.zipWithIndex

        // Each element as its value (on the right), or, for a `*`-spread, as the values it
        // gives (on the left).
        val pieces: scala.List[scala.Either[Expr[Iterable[Json.Ast]], Expr[Json.Ast]]] =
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
        val values: scala.List[Expr[Json.Ast]] = pieces.collect { case scala.Right(value) => value }

        // Without a spread, the number of elements is known, and the array is made as it is.
        spread match
          case None =>
            '{Json.Ast.arr(Array[Json.Ast](${Varargs(values)}*).asInstanceOf[Array[Any]^{}])}

          case Some(rest) =>
            ' {
                val all = scala.collection.immutable.List(${Varargs(values)}*) ++ $rest
                Json.Ast.arr(Array.from(all).asInstanceOf[Array[Any]^{}])
              }

      def serializeObject(node: Array[Any]^{}): Expr[Json.Ast] =
        val n = node.length/2

        // Each member as its key and value (on the right), or, for a rest hole, as the members
        // it gives (on the left).
        type Rest = Expr[Iterable[(String, Json.Ast)]]

        val pieces: scala.List[scala.Either[Rest, (String, Expr[Json.Ast])]] =
          (0 until n).toList.map: i =>
            val k = node.readUnchecked(i*2).asInstanceOf[String]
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

        val members: scala.List[(String, Expr[Json.Ast])] =
          pieces.collect { case scala.Right(member) => member }

        // Without a rest hole, the keys are known as the code compiles, and the two arrays are
        // made as they are. With one, the members are gathered in the order they are written.
        if members.length == pieces.length then
          ' {
              Json.Ast.obj
                ( Array[String](${Varargs(members.map { (key, _) => Expr(key) })}*),
                  Array[Json.Ast](${Varargs(members.map(_(1)))}*).asInstanceOf[Array[Any]^{}] )
            }
        else
          val groups: scala.List[Rest] = pieces.map:
            case scala.Right((key, value)) => '{Iterable((${Expr(key)}, $value))}
            case scala.Left(rest)          => rest

          ' {
              val all =
                ${Expr.ofList(groups)}
                . foldLeft(scala.collection.immutable.List.empty[(String, Json.Ast)])(_ ++ _)

              val keysArr: Array[String]^{} = Array.from(all.map(_(0)))
              val valuesArr: Array[Json.Ast]^{} = Array.from(all.map(_(1)))
              Json.Ast.obj(keysArr, valuesArr.asInstanceOf[Array[Any]^{}])
            }

      def serialize(node: Any): Expr[Json.Ast] = node.asMatchable match
        case Unset =>
          if spreads.has(holeIndex) then halt:
            m"a `*`-spread is only allowed as the last element of an array"

          encodeValue(consumeHole())

        case s: String =>
          serializeString(s)

        case b: Boolean =>
          '{Json.Ast(${Expr(b)})}

        case l: Long =>
          '{Json.Ast(${Expr(l)})}

        case i: Int =>
          // Small-BCD value parsed at compile time. Surface it as the
          // packed `Int` directly — the runtime `JsonNumber` variant.
          '{Json.Ast(${Expr(i)})}

        case d: Double =>
          '{Json.Ast(${Expr(d)})}

        case bcd: scala.Array[Double] @unchecked =>
          // High-precision BCD value parsed at compile time. Reconstruct it
          // at runtime from its canonical text form so the literal stays
          // independent of the parser's internal nibble layout.
          val b = bcd.asInstanceOf[Bcd]
          val full = b.text
          val negative = b.negative

          val unsigned: String =
            if negative then full.substring(1).nn else full

          '{Json.Ast(Bcd.fromString(${Expr(unsigned)}, ${Expr(negative)}))}

        // The parser gives `null` as the `JsonNull` object; a Java `null` is not expected, but
        // has meant the same.
        case null | Json.JsonNull =>
          '{Json.Ast(Json.JsonNull)}

        case bcds: scala.Array[Long] @unchecked =>
          // Number-only array literal (BCD-Long packed).
          val seq: Expr[Seq[Long]] = Expr(bcds.toSeq)
          '{Json.Ast.bcdArr($seq.toArray)}

        case smalls: scala.Array[Int] @unchecked =>
          // Number-only array literal (small-BCD packed).
          val seq: Expr[Seq[Int]] = Expr(smalls.toSeq)
          '{Json.Ast.smallBcdArr($seq.toArray)}

        case arr: (Array[Any]^{}) @unchecked =>
          // Heterogeneous array or object, distinguished by parity.
          if (arr.length & 1) == 0 then serializeObject(arr) else serializeArray(arrayElements(arr))

        case other =>
          halt(m"unexpected JSON AST node ${other.toString.tt}")

      val ofAst: Expr[Json.Ast] = serialize(ast)

      '{Json.ast($ofAst)}


  def extractor[parts <: Tuple: Type, origins <: Tuple: Type]
    ( scrutinee: Expr[Json] )
  :   Macro[Extrapolation[Json]] =

    import quotes.reflect.*

    def recur[tuple: Type](strings: List[String]): List[String] = Type.of[tuple] match
      case '[head *: tail] =>
        recur[tail]
          ( TypeRepr.of[head]
            . literal[String]
            . or(halt(m"an interpolator's parts are string-literal types")) :: strings )

      case _ => strings

    val parts = recur[parts](Nil)

    abortive:
      val (parts2, spreads) = preprocess(parts)
      // The parts are `String`s, so `join` (which is `Text`-only) does not apply.
      val source: String = parts2.map(_.tt).join(MarkerString.tt).s
      import hieroglyph.codepages.utf8Codepage
      val data: Array[Byte]^{} = source.tt.in[Data]
      val ast: Json.Ast = Json.Ast.parse(data, true)

      var nextHole: Int = 0
      var types: List[TypeRepr] = Nil

      def descend
        ( array: Expr[scala.Array[Any]],
         pattern: Any,
         scrutinee: Expr[Json.Ast],
         accept: Expr[Boolean] )
      :   Expr[Boolean] =

        pattern.asMatchable match
          case Unset =>
            // Value-position hole: capture scrutinee as Json
            val idx = nextHole

            if spreads.has(idx) then halt:
              m"a `*`-spread is only allowed as the last element of an array"

            nextHole += 1
            types ::= TypeRepr.of[Json]
            '{$accept && {$array(${Expr(idx)}) = Json.ast($scrutinee); true}}

          case s: String if hasMarker(s.tt) =>
            // String-interior holes are not supported in extractors
            halt:
              m"""
                holes inside string literals are not supported in extractors; capture
                the entire string as a single hole instead
              """

          case s: String =>
            ' {
                $accept && $scrutinee.isString && $scrutinee.asInstanceOf[String] == ${Expr(s)}
              }

          case b: Boolean =>
            ' {
                $accept && $scrutinee.isBoolean && $scrutinee.asInstanceOf[Boolean] == ${Expr(b)}
              }

          case l: Long =>
            ' {
                $accept && $scrutinee.isLong && $scrutinee.asInstanceOf[Long] == ${Expr(l)}
              }

          case d: Double =>
            ' {
                $accept && $scrutinee.isDouble && $scrutinee.asInstanceOf[Double] == ${Expr(d)}
              }

          case bcd: scala.Array[Long] @unchecked =>
            // High-precision BCD literal in the extractor pattern. We
            // compare the scrutinee's BCD against the same literal text
            // form, going via `BigDecimal` so a parsed `Bcd("1.0")` matches
            // a literal `1` in the pattern (and vice versa).
            val s = bcd.asInstanceOf[Bcd].text

            ' {
                $accept && $scrutinee.isBcd &&
                  $scrutinee.asInstanceOf[Bcd].toBigDecimal == BigDecimal(${Expr(s)})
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
            halt(m"unexpected JSON AST node ${other.toString.tt}")

      def descendArray
        ( array: Expr[scala.Array[Any]],
         elements: Array[Any]^{},
         scrutinee: Expr[Json.Ast],
         accept: Expr[Boolean] )
      :   Expr[Boolean] =

        val n = elements.length
        // Determine whether the last element is a spread.

        val tailSpread: Boolean =
          n > 0 && (elements.readUnchecked(n - 1).asMatchable match
            case Unset => spreads.has(nextHole + countHolesInPrefix(elements, n - 1))
            case _     => false)

        val prefixLen = if tailSpread then n - 1 else n

        // Length check uses `arrayLength`, which strips sentinel padding.
        val lengthCheck: Expr[Boolean] =
          if tailSpread then
            '{$accept && $scrutinee.isArray && $scrutinee.arrayLength >= ${Expr(prefixLen)}}
          else
            '{$accept && $scrutinee.isArray && $scrutinee.arrayLength == ${Expr(prefixLen)}}

        // Recurse into prefix elements
        var combined: Expr[Boolean] = lengthCheck
        var i = 0

        while i < prefixLen do
          val el = elements.readUnchecked(i)
          val itemExpr = '{$scrutinee.arrayElement(${Expr(i)})}
          combined = descend(array, el, itemExpr, combined)
          i += 1

        // Capture the spread tail, if present, as a Json array
        if tailSpread then
          val idx = nextHole
          nextHole += 1
          types ::= TypeRepr.of[Json]

          combined =
            ' {
                $combined && {
                  val total = $scrutinee.arrayLength
                  val tailLen = total - ${Expr(prefixLen)}
                  val tail = new scala.Array[Any](tailLen)
                  var k = 0

                  while k < tailLen do
                    tail(k) = $scrutinee.arrayElement(${Expr(prefixLen)} + k)
                    k += 1

                  $array(${Expr(idx)}) =
                    Json.ast(Json.Ast.arr(tail.asInstanceOf[Array[Any]^{}]))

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
              if arr.readUnchecked(k*2) == MarkerString then c += 1
              else c += countHolesIn(arr.readUnchecked(k*2 + 1))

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
        ( array: Expr[scala.Array[Any]],
         node: Array[Any]^{},
         scrutinee: Expr[Json.Ast],
         accept: Expr[Boolean] )
      :   Expr[Boolean] =

        val pairs = node.length/2

        val literalKeys =
          (0 until pairs).toList.collect:
            case i if node.readUnchecked(i*2).asInstanceOf[String] != MarkerString =>
              node.readUnchecked(i*2).asInstanceOf[String]

        val hasRest: Boolean =
          (0 until pairs).exists: i => node.readUnchecked(i*2).asInstanceOf[String] == MarkerString

        // Initial: object-shape and key cardinality.
        val cardinality: Expr[Boolean] =
          if hasRest then
            ' {
                $accept && $scrutinee.isObject &&
                  {
                    val n = $scrutinee.objectSize
                    var keysSet = Set.empty[String]
                    var k = 0

                    while k < n do
                      keysSet = keysSet :+ $scrutinee.objectKey(k)
                      k += 1

                    ${Expr(literalKeys)}.all(keysSet.has(_))
                  }
              }
          else
            ' {
                $accept && $scrutinee.isObject &&
                  {
                    val n = $scrutinee.objectSize

                    n == ${Expr(literalKeys.length)} && {
                      var keysSet = Set.empty[String]
                      var k = 0

                      while k < n do
                        keysSet = keysSet :+ $scrutinee.objectKey(k)
                        k += 1

                      ${Expr(literalKeys)}.all(keysSet.has(_))
                    }
                  }
              }

        var combined: Expr[Boolean] = cardinality
        var i = 0

        while i < pairs do
          val k = node.readUnchecked(i*2).asInstanceOf[String]
          val v = node.readUnchecked(i*2 + 1)
          if k == MarkerString then
            // Rest hole — capture remaining keys/values as a Json object
            val idx = nextHole
            nextHole += 1
            types ::= TypeRepr.of[Json]
            val literalKeysExpr = Expr(literalKeys)

            combined =
              ' {
                  $combined && {
                    val n = $scrutinee.objectSize
                    val keep = $literalKeysExpr.toSet
                    val keysBuf = scala.collection.mutable.ArrayBuffer.empty[String]
                    val valsBuf = scala.collection.mutable.ArrayBuffer.empty[Any]
                    var j = 0

                    while j < n do
                      val key = $scrutinee.objectKey(j)

                      if !keep.contains(key) then
                        keysBuf += key
                        valsBuf += $scrutinee.objectValue(j)

                      j += 1

                    $array(${Expr(idx)}) =
                      Json.ast(Json.Ast.obj(Array.from(keysBuf), Array.from(valsBuf)))

                    true
                  }
                }
          else
            val keyLiteral = Expr(k)

            val valueExpr =
              ' {
                  val idx2 = $scrutinee.objectIndexOf($keyLiteral)
                  if idx2 < 0 then null.asInstanceOf[Json.Ast] else $scrutinee.objectValue(idx2)
                }

            combined = descend(array, v, valueExpr, combined)

          i += 1

        combined

      val numberOfHoles =
        var c = 0

        repeat(parts2.size - 1):
          c += 1

        c

      val result: Expr[Extrapolation[Json]] =
        ' {
            val extracts = new scala.Array[Any](${Expr(numberOfHoles)})

            val matches: Boolean =
              ${descend('extracts, ast, '{$scrutinee.root}, '{true})}

            $ {
                if numberOfHoles == 0 then '{matches}
                else if numberOfHoles == 1 then
                  '{if !matches then None else Some(extracts(0).asInstanceOf[Json])}
                else
                  '{if !matches then None else Some(Tuple.fromArray(extracts))}
              }
          }

      types match
        case Nil =>
          '{$result.asInstanceOf[Boolean]}

        case only :: Nil =>
          only.asType.absolve match
            case '[type result <: Json; result] =>
              '{$result.asInstanceOf[Option[result]]}

        case _ =>
          // `AppliedType` and `TupleClass` are `quotes.reflect` APIs over stdlib lists.
          AppliedType
            ( defn.TupleClass(types.stdlib.length).info.typeSymbol.typeRef, types.stdlib.reverse )

          . asType
          . absolve match
            case '[type result <: Tuple; result] =>
              '{$result.asInstanceOf[Option[result]]}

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

  private enum StagedKind:
    case IntK, LongK, DoubleK, FloatK, BooleanK, TextK, StringK, InstanceK

  def stagedParsable[value: Type](renames: Expr[Map[Text, Text]])(using Quotes)
  :   Expr[value is Json.Parsable] =

    import quotes.reflect.*
    import StagedKind.*

    val tpe = TypeRepr.of[value].dealias

    val classSymbol = tpe.classSymbol.getOrElse:
      report.errorAndAbort("jacinta: staged parsing requires a case class")

    if !classSymbol.flags.is(Flags.Case) then
      report.errorAndAbort
        ( "jacinta: staged parsing requires a case class; sums and other types use " +
          "`Json.Parsable.derived`" )

    if classSymbol.owner.isTerm then
      report.errorAndAbort
        ( "jacinta: staged parsing requires a top-level or object-nested case class; " +
          "method-local classes use `Json.Parsable.derived`" )

    val ctor = classSymbol.primaryConstructor

    if ctor.paramSymss.filterNot(_.exists(_.isTypeParam)).length != 1 then
      report.errorAndAbort
        ( "jacinta: staged parsing requires a single parameter list; use " +
          "`Json.Parsable.derived`" )

    def kindOf(fieldType: TypeRepr): StagedKind =
      if fieldType =:= TypeRepr.of[Int] then IntK
      else if fieldType =:= TypeRepr.of[Long] then LongK
      else if fieldType =:= TypeRepr.of[Double] then DoubleK
      else if fieldType =:= TypeRepr.of[Float] then FloatK
      else if fieldType =:= TypeRepr.of[Boolean] then BooleanK
      else if fieldType =:= TypeRepr.of[Text] then TextK
      else if fieldType =:= TypeRepr.of[String] then StringK
      else InstanceK

    // Keys compile to literal packed-word comparisons when no `@name`
    // annotation can rename them (renames resolve at runtime, so annotated
    // classes keep the table-resolving step). A field whose name itself
    // cannot pack still parses: an unpackable wire key always takes the
    // general `keyIndex` step, which matches all fields by string.
    val literalKeys: Boolean =
      val annotated = ctor.paramSymss.flatten.filterNot(_.isTypeParam).flatMap(_.annotations) ++
        classSymbol.caseFields.flatMap(_.annotations)

      !annotated.exists: annotation => annotation.tpe <:< TypeRepr.of[adversaria.name[?]]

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
        fieldType: TypeRepr,
        kind:      StagedKind,
        packed:    Option[(Long, Long)] )

    val fields: List[Field] =
      // `caseFields` is a stdlib list, as `quotes.reflect` returns it.
      List.from:
        classSymbol.caseFields.zipWithIndex.map: (symbol, index) =>
          val fieldType = tpe.memberType(symbol).dealias
          Field(index, symbol.name, fieldType, kindOf(fieldType), packedName(symbol.name))

    def summonField(field: Field): Expr[Json.Field | Null] =
      if field.kind != InstanceK then '{null}
      else field.fieldType.asType.absolve match
        case '[fieldType] =>
          Expr.summon[fieldType is Json.Field].getOrElse:
            report.errorAndAbort
              ( s"jacinta: no Json.Field instance for field ${field.name}: " +
                field.fieldType.show )

    def declaredDefault(field: Field): Expr[Any] = field.fieldType.asType.absolve match
      case '[fieldType] =>
        '{wisteria.internal.default[value, fieldType](${Expr(field.index)}): Any}

    def zero(fieldType: TypeRepr): Term =
      if fieldType =:= TypeRepr.of[Int] then Literal(IntConstant(0))
      else if fieldType =:= TypeRepr.of[Long] then Literal(LongConstant(0L))
      else if fieldType =:= TypeRepr.of[Double] then Literal(DoubleConstant(0.0))
      else if fieldType =:= TypeRepr.of[Float] then Literal(FloatConstant(0.0f))
      else if fieldType =:= TypeRepr.of[Boolean] then Literal(BooleanConstant(false))
      else fieldType.asType.absolve match
        case '[fieldType] => '{null.asInstanceOf[fieldType]}.asTerm

    def body
      ( reader:    Expr[Json.Reader],
        foci:      Expr[Foci[Json.Focus]],
        tactic:    Expr[Tactic[Json.Error]],
        // The quoted table reads below are `readUnchecked`: each array is built with one
        // entry per field and `index` ranges over the field indices, so the reads are in
        // bounds by construction; a branded read cannot cross the quote boundary (a spliced
        // frozen array would need a `val` whose reach capture the shared read cannot take).
        keys:      Expr[Array[String]^{}],
        table:     Expr[Json.KeyTable],
        instances: Expr[Array[Json.Field | Null]^{}],
        fallbacks: Expr[Array[Any]^{}] )
    :   Expr[value] =

      val owner = Symbol.spliceOwner

      // A field's two mutable locals in the generated reader: its value, and whether its key
      // arrived.
      case class Local(field: Field, slot: Symbol, seen: Symbol)

      val locals: List[Local] = fields.map: field =>
        val slot =
          Symbol.newVal
            ( owner, "slot"+field.index, field.fieldType, Flags.Mutable, Symbol.noSymbol )

        val seen =
          Symbol.newVal
            ( owner, "seen"+field.index, TypeRepr.of[Boolean], Flags.Mutable, Symbol.noSymbol )

        Local(field, slot, seen)

      val cursor = Symbol.newVal(owner, "index", TypeRepr.of[Int], Flags.Mutable, Symbol.noSymbol)

      val slotDefs = locals.map: local => ValDef(local.slot, Some(zero(local.field.fieldType)))

      val seenDefs = locals.map: local => ValDef(local.seen, Some(Literal(BooleanConstant(false))))

      // One switch arm per field: read the value (with focus bookkeeping),
      // assign it and mark it seen.
      val arms = locals.map: local =>
        val index = local.field.index

        val read: Term = local.field.fieldType.asType.absolve match
          case '[fieldType] =>
            val raw: Expr[fieldType] = local.field.kind match
              case IntK     => '{$reader.long().toInt}.asExprOf[fieldType]
              case LongK    => '{$reader.long()}.asExprOf[fieldType]
              case DoubleK  => '{$reader.double()}.asExprOf[fieldType]
              case FloatK   => '{$reader.double().toFloat}.asExprOf[fieldType]
              case BooleanK => '{$reader.boolean()}.asExprOf[fieldType]
              case TextK    => '{$reader.string()}.asExprOf[fieldType]
              case StringK  => '{$reader.string().s}.asExprOf[fieldType]

              case InstanceK =>
                ' {
                    $instances.readUnchecked(${Expr(index)}).asInstanceOf[fieldType is Json.Field]
                    . parse($reader)
                  }

            '{Json.Parsable.focusing($foci, $keys.readUnchecked(${Expr(index)}).tt)($raw)}.asTerm

        val rhs =
          Block
            ( scala.collection.immutable.List
                ( Assign(Ref(local.slot), read),
                  Assign(Ref(local.seen), Literal(BooleanConstant(true))) ),
              Literal(UnitConstant()) )

        CaseDef(Literal(IntConstant(index)), None, rhs)

      val fallthrough = CaseDef(Wildcard(), None, '{$reader.skipValue()}.asTerm)

      // The key loop. With literal keys, each step scans the key in place
      // and compares its packed words against the field names as immediate
      // constants; otherwise (or whenever the in-place scan cannot run) the
      // general step resolves the key through the table.
      val loop: List[Statement] =
        if literalKeys then
          val owner2 = owner

          val run = Symbol.newVal(owner2, "run", TypeRepr.of[Boolean], Flags.Mutable,
            Symbol.noSymbol)

          val word = Symbol.newVal(owner2, "word", TypeRepr.of[Long], Flags.EmptyFlags,
            Symbol.noSymbol)

          val high = Symbol.newVal(owner2, "high", TypeRepr.of[Long], Flags.EmptyFlags,
            Symbol.noSymbol)

          val found = Symbol.newVal(owner2, "found", TypeRepr.of[Int], Flags.EmptyFlags,
            Symbol.noSymbol)

          val wordRef = Ref(word).asExprOf[Long]
          val highRef = Ref(high).asExprOf[Long]

          def chain(remaining: List[Field]): Term = remaining.absolve match
            case Nil => '{Json.KeyTable.Unknown}.asTerm

            case field :: rest => field.packed match
              case None => chain(rest)

              case Some((low, highWord)) =>
                If
                  ( '{$wordRef == ${Expr(low)} && $highRef == ${Expr(highWord)}}.asTerm,
                    Literal(IntConstant(field.index)),
                    chain(rest) )

          // With enough fields, the chain gives way to a perfect hash of their packed names,
          // found here and spliced as arithmetic on the key's two words: the slot it computes
          // selects one field, and one comparison confirms that the key is that field's name.
          def literals(remaining: List[Field]): scala.collection.immutable.List[(Int, Long, Long)] =
            remaining.absolve match
              case Nil => scala.collection.immutable.Nil

              case field :: rest => field.packed match
                case None                   => literals(rest)
                case Some((low, highWord))  => (field.index, low, highWord) :: literals(rest)

          val hashed: Expr[Int] | Null =
            PerfectHash.dispatch(literals(fields), wordRef, highRef, '{Json.KeyTable.Unknown})

          val dispatch: Term = if hashed == null then chain(fields) else hashed.asTerm

          val resolve: Term =
            If
              ( '{$wordRef == Json.Reader.KeyOpaque}.asTerm,
                '{$reader.keyIndex($table)}.asTerm,
                Block
                  ( scala.collection.immutable.List
                      ( ValDef(high, Some('{$reader.keyWordHigh}.asTerm)) ),
                    dispatch ) )

          val step: Term =
            Block
              ( scala.collection.immutable.List(ValDef(word, Some('{$reader.keyWord()}.asTerm))),
                If
                  ( '{$wordRef == Json.Reader.KeyEnd}.asTerm,
                    Assign(Ref(run), Literal(BooleanConstant(false))),
                    Block
                      ( scala.collection.immutable.List(ValDef(found, Some(resolve))),
                        If
                          ( '{${Ref(found).asExprOf[Int]} == Json.KeyTable.End}.asTerm,
                            Assign(Ref(run), Literal(BooleanConstant(false))),
                            Match(Ref(found), armsFor(arms, fallthrough)) ) ) ) )

          List
            ( ValDef(run, Some(Literal(BooleanConstant(true)))),
              While(Ref(run), step) )
        else
          val next: Term = '{$reader.keyIndex($table)}.asTerm
          val dispatch = Match(Ref(cursor), armsFor(arms, fallthrough))

          List
            ( ValDef(cursor, Some(next)),
              While
                ( '{${Ref(cursor).asExprOf[Int]} != Json.KeyTable.End}.asTerm,
                  Block(scala.collection.immutable.List(dispatch), Assign(Ref(cursor), next)) ) )

      // Fields whose keys never arrived: the declared default, else the
      // field's absent value (`Unset`/`None` for optional shapes, an
      // `Absent` error otherwise).
      val absents: List[Term] = locals.map: local =>
        val index = local.field.index

        local.field.fieldType.asType.absolve match
          case '[fieldType] =>
            val onAbsent: Expr[fieldType] = local.field.kind match
              case InstanceK =>
                ' {
                    $instances.readUnchecked(${Expr(index)}).asInstanceOf[fieldType is Json.Field]
                    . absent()(using $tactic)
                  }

              case _ => '{Json.Parsable.missing[fieldType]()(using $tactic)}

            val resolve: Term =
              ' {
                  val declared =
                    $fallbacks.readUnchecked(${Expr(index)}).asInstanceOf[Optional[fieldType]]

                  if !declared.absent then declared.asInstanceOf[fieldType]
                  else
                    Json.Parsable.focusing($foci, $keys.readUnchecked(${Expr(index)}).tt)
                      ( $onAbsent )
                }

              . asTerm

            If
              ( '{!${Ref(local.seen).asExprOf[Boolean]}}.asTerm,
                Assign(Ref(local.slot), resolve),
                Literal(UnitConstant()) )

      val construct: Term =
        val typeArguments = tpe match
          case AppliedType(_, arguments) => arguments
          // `AppliedType`'s arguments are a stdlib list.
          case _                         => Nil.stdlib

        val newTerm = Select(New(Inferred(tpe)), ctor)

        val applied =
          if typeArguments.isEmpty then newTerm
          else TypeApply(newTerm, typeArguments.map { argument => Inferred(argument) })

        // `Apply` takes a stdlib list of argument terms.
        Apply(applied, locals.map { local => Ref(local.slot) }.stdlib)

      Block
        // The element types differ (`ValDef` and `Statement`), and `Concatenable` is invariant
        // where `:::` widened, so the concatenation happens on the stdlib side.
        ( ('{$reader.openObject()}.asTerm ::
          (slotDefs.stdlib ::: seenDefs.stdlib ::: loop.stdlib ::: absents.stdlib).to(List))
          . stdlib,
          construct )

      . asExprOf[value]

    def summonOrAbort[required: Type](role: String): Expr[required] =
      Expr.summon[required].getOrElse:
        report.errorAndAbort(s"jacinta: staged parsing needs a contextual $role")

    val fociExpr = summonOrAbort[Foci[Json.Focus]]("Foci[Json.Focus]")
    val tacticExpr = summonOrAbort[Tactic[Json.Error]]("Tactic[Json.Error]")
    val nameExprs = fields.map: field => Expr(field.name)
    val instanceExprs = fields.map(summonField)
    val fallbackExprs = fields.map(declaredDefault)

    ' {
        // Sealed per the codec-thunk pattern, like the derived instances: the
        // generated parser captures the resolution-scoped tactic and foci.
        // The instance and default arrays are single lazy vals, so recursive
        // self-references stay deferred until the first parse.
        // [quote-wall] generated parser in quote captures tactic and foci
        caps.unsafe.unsafeAssumePure[value is Json.Parsable]:
          val foci: Foci[Json.Focus] = $fociExpr
          val tactic: Tactic[Json.Error] = $tacticExpr

          val keys: Array[String]^{} =
            Json.Parsable.wireKeys(Array[String](${Varargs[String](nameExprs.stdlib)}*), $renames)

          val table: Json.KeyTable = Json.KeyTable(keys)
          lazy val instances: Array[Json.Field | Null]^{} =
            // `Varargs` takes a stdlib `Seq`.
            Array[Json.Field | Null](${Varargs[Json.Field | Null](instanceExprs.stdlib)}*)

          lazy val fallbacks: Array[Any]^{} = Array[Any](${Varargs[Any](fallbackExprs.stdlib)}*)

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
  def stagedSum[value: Type](renames: Expr[Map[Text, Text]])(using Quotes)
  :   Expr[value is Json.Parsable] =

    import quotes.reflect.*

    val tpe = TypeRepr.of[value].dealias

    val classSymbol = tpe.classSymbol.getOrElse:
      report.errorAndAbort("jacinta: staged sum parsing requires a sealed trait or enum")

    tpe match
      case AppliedType(_, _) =>
        report.errorAndAbort
          ( "jacinta: staged parsing does not support generic sums; use `Json.Parsable.derived`" )

      case _ =>
        ()

    val children = classSymbol.children

    if children.isEmpty then
      report.errorAndAbort("jacinta: staged sum parsing requires at least one variant")

    if !children.forall { child => child.isClassDef && child.flags.is(Flags.Case) } then
      report.errorAndAbort
        ( "jacinta: staged sum parsing requires every variant to be a case class; singleton " +
          "variants use `Json.Parsable.derived`" )

    val variantTypes: scala.collection.immutable.List[TypeRepr] = children.map(_.typeRef)
    val variantNames: scala.collection.immutable.List[String] = children.map(_.name)
    val arity = children.length

    def summonVariant(index: Int): Expr[Json.Field] =
      variantTypes(index).asType.absolve match
        case '[variantType] =>
          Expr.summon[variantType is Json.Field].getOrElse:
            report.errorAndAbort
              ( s"jacinta: no Json.Field instance for variant ${variantNames(index)}: " +
                variantTypes(index).show )

    val discriminableExpr: Expr[value is Discriminable in Json] =
      Expr.summon[value is Discriminable in Json].getOrElse:
        report.errorAndAbort
          ( "jacinta: staged sum parsing needs a contextual `Discriminable in Json`, like " +
            "`jacinta.discriminables.jsonByKindDiscriminable`" )

    val nameExprs = variantNames.map: name => Expr(name)
    val variantExprs = List.range(0, arity).map(summonVariant)

    // The dispatch chain: one monomorphic comparison per variant, ending in
    // the derived engine's unknown-variant raise.
    def dispatch
      ( index:        Int,
        reader:       Expr[Json.Reader],
        wire:         Expr[Text],
        wireString:   Expr[String],
        variants:     Expr[Array[Json.Field]^{}],
        wireVariants: Expr[Array[String]^{}] )
    :   Expr[value] =

      if index == arity then
        ' {
            provide[Tactic[Variant.Error]]:
              abort(Variant.Error[value]($wire))
          }
      else
        variantTypes(index).asType.absolve match
          case '[type variantType <: value; variantType] =>
            ' {
                if $wireVariants.readUnchecked(${Expr(index)}) == $wireString then
                  $variants.readUnchecked(${Expr(index)}).asInstanceOf[variantType is Json.Field]
                  . parse($reader)
                else
                  ${dispatch(index + 1, reader, wire, wireString, variants, wireVariants)}
              }

    ' {
        // Sealed per the codec-thunk pattern, like the derived instances: the
        // variant instances may capture resolution-scoped tactics. The variant
        // array is a single lazy val, so recursive references stay deferred.
        // [quote-wall] generated sum parser in quote captures tactics
        caps.unsafe.unsafeAssumePure[value is Json.Parsable]:
          val discriminable: value is Discriminable in Json = $discriminableExpr
          val tagField: Text = Json.Parsable.discriminantField(discriminable)

          val wireVariants: Array[String]^{} =
            Json.Parsable.wireKeys(Array[String](${Varargs[String](nameExprs)}*), $renames)

          lazy val variants: Array[Json.Field]^{} =
            // `Varargs` takes a stdlib `Seq`.
            Array[Json.Field](${Varargs[Json.Field](variantExprs.stdlib)}*)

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
                      ( 0, '{reader}, '{wire}, '{wireString}, '{variants}, '{wireVariants} )
                  }
      }
