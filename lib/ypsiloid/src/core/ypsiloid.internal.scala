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
package ypsiloid

// Residue: `head` and the frozen-array subscript `apply` are partial; both await the
// partial-operations tranche.

import scala.collection.immutable.IndexedSeq
import scala.collection.immutable.Seq
import scala.compiletime.*
import scala.quoted.Quotes

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import distillate.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import vacuous.*
import zephyrine.*
import murmuration.to

// `y"…"` interpolator and extractor macros.
//
// Modelled on jacinta.internal — and structurally near-identical — but
// uses a *sentinel-string* hole marker instead of a null-byte parser
// hole mode. The macro joins parts with `MarkerString`, parses the
// result via `Yaml.Parser`, and recognises occurrences of
// `Str(MarkerString)` in the resulting AST as placeholders. This
// avoids any parser change.
//
// Errors reported by `Yaml.Parser` carry `(offset, length)` on the
// `Parse.Error.position` (set by `Yaml.Parser.errorAt`); a custom
// `Tactic.Halt` translates those positions back through the
// part-origins map to source-file ranges, so diagnostics highlight
// the exact bad span in the user's `y"…"` template.
object internal:
  // A unique sentinel that is highly unlikely to appear in normal
  // YAML content. Any occurrence in the parsed AST is treated as a
  // hole produced by the macro's part-joining step.
  private final val MarkerString: String = "__YPHOLE__"

  private def hasMarker(s: String): Boolean = Primitive.contains(s, MarkerString)

  private def stripPad(arr: Array[Any]^{}): Array[Any]^{} =
    val n = arr.length

    if n > 0 && Universal.eq(Universal.cast[AnyRef](arr.readUnchecked(n - 1)), Yaml.Ast.arrayPad)
    then arr.keep(n - 1)
    else arr

  private def preprocess(parts: List[String]): (List[String], Set[Int]) =
    val spreads = Pool[Int]()

    val cleaned: List[String] = parts.indexed.map: (part, idx) =>
      if idx.n0 > 0 && Primitive.startsWith(part, "*") then
        spreads.put(idx.n0 - 1)
        Primitive.substring(part, 1)
      else
        part

    (cleaned, Set.freeze(spreads))

  // Reuses `YamlPath`'s own `Decodable` for validation: the literal is decoded
  // at macro-expansion time and, if it fails, the `YamlPath.Error`'s offset is
  // mapped back to a source position so the error points exactly at the
  // offending character. Mirrors `jacinta.internal.jsonPointer`.
  def yamlPath[parts <: Tuple: Lucid, origins <: Tuple: Lucid](insertions: Term of Variadic[Any])
  :   Macro[YamlPath] =

    val parts = Interpolation.decodeParts[parts]

    val raw: String =
      parts.unique.or(halt(m"a YAML path literal cannot have substitutions"))

    val start: Int = Interpolation.decodeOrigins[origins] match
      case (start, _) :: _ => start
      case _               => 0

    recover:
      case error: YamlPath.Error =>
        val expansion = Position.expansion

        val position = expansion.content.lay(expansion): content =>
          if start > 0 && start < Primitive.length(content) then
            val upper = (start + Primitive.length(raw)*6 + 16).min(Primitive.length(content))

            val mapping =
              Interpolation.buildMapping(Primitive.substring(content, start, upper), raw)

            val offset = mapping(error.offset.min(Primitive.length(raw)))
            val at = (start + offset).min(Primitive.length(content) - 1)
            expansion.span(at, (at + 1).min(Primitive.length(content)))
          else
            expansion

        halt(error, position)

    . protect(raw.as[YamlPath])

    '{YamlPath.unsafeParse(${Term(raw)})(using Unsafe)}

  def interpolator[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( insertions0: Term of Variadic[Any] )
  :   Macro[Yaml] =

    val parts = Interpolation.decodeParts[parts]

    val partOrigins: List[(Int, Int)] = Interpolation.decodeOrigins[origins]

    val insertions: IndexedSeq[Term of Any] = insertions0.absolve match
      case Term.Variadic(insertions) => List.iterator(insertions).toIndexedSeq

    val (parts2, spreads) = preprocess(parts)
    val source: String = parts2.stdlib.mkString(MarkerString)

    val macroPos = Position.expansion
    val sourceContent: Optional[String] = macroPos.content

    val perPart: IndexedSeq[((String, Int, Int), Int -> Int)] =
      parts.stdlib.zip(parts2.stdlib).zip(partOrigins.stdlib).map: pair =>
        val ((origPart, parserPart), (srcStart, _)) = pair
        val srcSkip = Primitive.length(origPart) - Primitive.length(parserPart)
        val effectiveStart = srcStart + srcSkip

        val mapping: Int -> Int = sourceContent.lay(identity[Int]): content =>
          if effectiveStart > 0 && effectiveStart < Primitive.length(content) then
            val limit = effectiveStart + Primitive.length(parserPart) * 6 + 16
            val upper = limit.min(Primitive.length(content))
            val sourceText = Primitive.substring(content, effectiveStart, upper)
            Interpolation.buildMapping(sourceText, parserPart)
          else
            (i: Int) => i

        ((parserPart, effectiveStart, srcSkip), mapping)

      . toIndexedSeq

    def translateOffset(parserOff: Int, len: Int): Position =
      var acc = 0
      var i = 0

      while i < perPart.length do
        val ((parserPart, effectiveStart, _), mapping) = perPart(i)
        val partLen = Primitive.length(parserPart)

        if parserOff < acc + partLen && effectiveStart > 0 then
          val inPart = parserOff - acc
          val endIn = (inPart + len.max(1)).min(Primitive.length(parserPart))
          val rawStart = (effectiveStart + mapping(inPart)).max(effectiveStart)
          val rawEnd = (effectiveStart + mapping(endIn)).max(rawStart + 1)
          return macroPos.span(rawStart, rawEnd)

        acc += partLen + Primitive.length(MarkerString)
        i += 1

      macroPos

    val ast: Yaml.Ast =
      given diagnostics: Diagnostics = Diagnostics.omit

      given parseTactic: Tactic.Halt[Parse.Error, Yaml.Ast] =
        new Tactic.Halt[Parse.Error, Yaml.Ast]:
          override def abort(error: Diagnostics ?=> Parse.Error): Nothing =
            val pe = error

            // A fault found at the end of the text, such as a mapping which is never closed, is
            // marked at the last character: there is nothing after it to mark.
            val off = pe.position.offset.or(0).min((Primitive.length(source) - 1).max(0))
            val length = pe.position.length.or(0)

            // The mark says where the fault is, so the message does not: the parser's own line
            // and column are of the literal's text, not of the source, and say nothing here.
            halt(pe, pe.unlocated, translateOffset(off, length))

      Yaml.Parser.parse(source)

    abortive:

      var holeIndex: Int = 0

      def consumeHole(): Term of Any =
        val term = insertions(holeIndex)
        holeIndex += 1
        term

      def encodeValue(term: Term of Any): Term of Yaml.Ast = term.absolve match
        case '{$value: tpe} =>
          val encodable =
            Term.summon[(? >: tpe) is Encodable in Yaml].or:
              halt
                ( m"a value of ${Type[tpe].show} is not Encodable in Yaml",
                  term.underlying.position )

          '{Yaml.unseal($encodable.encode($value))}

      def encodeText(term: Term of Any): Term of String = term.absolve match
        case '{$value: tpe} =>
          val encodable =
            Term.summon[(? >: tpe) is Encodable in Text].or:
              halt
                ( m"a value of ${Type[tpe].show} is not Encodable in Text",
                  term.underlying.position )

          '{$encodable.encode($value)}

      def encodeArraySpread(term: Term of Any): Term of (? <: Iterable[Yaml.Ast]) =
        term.absolve match
          case '{$value: tpe} => Type[tpe] match
            case '[Iterable[t]] =>
              val encodable =
                Term.summon[(? >: t) is Encodable in Yaml].or:
                  halt
                    ( m"the elements of ${Type[tpe].show} are not Encodable in Yaml",
                      term.underlying.position )

              ' {
                  proscenium.Traversal.iterable[t]($value).iterator
                  . map: item => Yaml.unseal($encodable.encode(item))
                  . to(Iterable)
                }

            case _ =>
              halt
                ( m"a `*`-spread requires an Iterable, but got ${Type[tpe].show}",
                  term.underlying.position )

      def encodeObjectRest(term: Term of Any): Term of (? <: Iterable[(String, Yaml.Ast)]) =
        term.absolve match
          case '{$value: tpe} => Type[tpe] match
            case '[Map[Text, Yaml]] =>
              ' {
                  // Staged code: the spliced expression must produce a stdlib `Iterable`.
                  Universal.cast[Map[Text, Yaml]]($value).stdlib.iterator.map: (key, yaml) =>
                    (key, Yaml.unseal(yaml))

                  . toList
                }

            case _ =>
              halt
                ( m"""
                    an object rest hole requires a Map[Text, Yaml], but got
                    ${Type[tpe].show}
                  """,
                  term.underlying.position )

      def serializeString(s: String): Term of Yaml.Ast =
        if !hasMarker(s) then '{Yaml.Ast(${Term(s)})}
        else
          val parts = Primitive.split(s, MarkerString, -1)
          var resultExpr: Term of String = Term(parts(0).nn)
          var i = 1

          while i < parts.length do
            val fragment = encodeText(consumeHole())
            val partExpr: Term of String = Term(parts(i).nn)
            resultExpr = '{$resultExpr + $fragment + $partExpr}
            i += 1

          '{Yaml.Ast(${resultExpr})}

      def serializeArray(elements: Array[Any]^{}): Term of Yaml.Ast =
        val n = elements.length

        val pieces: List[Term of (? <: Iterable[Yaml.Ast])] =
          elements.stdlib.zipWithIndex.toList.map[Term of (? <: Iterable[Yaml.Ast])]: (elem, idx) =>
            elem.asMatchable match
              case s: String if s == MarkerString =>
                if spreads.has(holeIndex) then
                  if idx != n - 1 then halt:
                    m"a `*`-spread is only allowed as the last element of a sequence"

                  encodeArraySpread(consumeHole())
                else
                  val v = encodeValue(consumeHole())
                  '{Iterable($v)}

              case other =>
                val v = serialize(other)
                '{Iterable($v)}

          . to(List)

        ' {
            val all =
              scala.Seq(${Term.variadic[Iterable[Yaml.Ast]](pieces).expr}*)
              . foldLeft(scala.collection.immutable.List.empty[Yaml.Ast])(_ ++ _)
            Yaml.Ast.Sequence(Array.from(all))
          }

      def serializeObject(node: Array[Any]^{}): Term of Yaml.Ast =
        val n = node.length/2

        val pieces: List[Term of (? <: Iterable[(String, Yaml.Ast)])] =
          (0 until n).toList.map[Term of (? <: Iterable[(String, Yaml.Ast)])]: i =>
            val k = Universal.cast[String](node.readUnchecked(i*2))
            val v = node.readUnchecked(i*2 + 1)

            if k == MarkerString then
              v.asMatchable match
                case s: String if s == MarkerString =>
                  encodeObjectRest(consumeHole())

                case _ => halt:
                  m"unexpected non-rest hole in mapping key position"
            else
              v.asMatchable match
                case s: String if s == MarkerString =>
                  val expr = encodeValue(consumeHole())
                  '{Iterable((${Term(k)}, $expr))}

                case other =>
                  val expr = serialize(other)
                  '{Iterable((${Term(k)}, $expr))}

          . to(List)

        ' {
            val all =
              scala.Seq(${Term.variadic[Iterable[(String, Yaml.Ast)]](pieces).expr}*)
              . foldLeft(scala.collection.immutable.List.empty[(String, Yaml.Ast)])(_ ++ _)

            val arr = Array.allocate[Any](all.length*2)
            var k = 0

            all.each: pair =>
              arr(k*2)     = Universal.cast[Any](Yaml.Ast.Str(pair(0)))
              arr(k*2 + 1) = Universal.cast[Any](pair(1))
              k += 1

            Yaml.Ast.mapFromAnyArray(Array.freeze(arr))
          }

      def serialize(node: Any): Term of Yaml.Ast = node.asMatchable match
        case s: String if s == MarkerString =>
          if spreads.has(holeIndex) then halt:
            m"a `*`-spread is only allowed as the last element of a sequence"

          encodeValue(consumeHole())

        case s: String =>
          serializeString(s)

        case b: Boolean =>
          '{Yaml.Ast(${Term(b)})}

        case l: Long =>
          '{Yaml.Ast(${Term(l)})}

        case d: Double =>
          '{Yaml.Ast(${Term(d)})}

        case null =>
          '{Yaml.Ast.Null}

        case arr: (Array[Any]^{}) @unchecked =>
          if (arr.length & 1) == 0 then serializeObject(arr) else serializeArray(stripPad(arr))

        case other =>
          halt(m"unexpected YAML AST node ${Universal.toString(other)}")

      val ofAst: Term of Yaml.Ast = serialize(ast)

      '{Yaml.ast($ofAst)}


  def extractor[parts <: Tuple: Lucid, origins <: Tuple: Lucid]
    ( scrutinee: Term of Yaml )
  :   Macro[Extrapolation[Yaml]] =

    val parts = Interpolation.decodeParts[parts]

    abortive:
      val (parts2, spreads) = preprocess(parts)
      val source: String = parts2.stdlib.mkString(MarkerString)

      val ast: Yaml.Ast =
        given diagnostics: Diagnostics = Diagnostics.omit
        Yaml.Parser.parse(source)

      var nextHole: Int = 0
      var types: List[Type] = Nil

      def descend
        ( array: Term of (? <: scala.Array[Any]),
         pattern: Any,
         scrutinee: Term of Yaml.Ast,
         accept: Term of Boolean )
      :   Term of Boolean =

        pattern.asMatchable match
          case s: String if s == MarkerString =>
            val idx = nextHole

            if spreads.has(idx) then halt:
              m"a `*`-spread is only allowed as the last element of a sequence"

            nextHole += 1
            types ::= Type[Yaml]
            '{$accept && {$array(${Term(idx)}) = Yaml.ast($scrutinee); true}}

          case s: String if hasMarker(s) =>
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

          case null =>
            '{$accept && $scrutinee.isNull}

          case arr: (Array[Any]^{}) @unchecked =>
            if (arr.length & 1) == 0 then descendObject(array, arr, scrutinee, accept)
            else descendArray(array, stripPad(arr), scrutinee, accept)

          case other =>
            halt(m"unexpected YAML AST node ${Universal.toString(other)}")

      def descendArray
        ( array: Term of (? <: scala.Array[Any]),
         elements: Array[Any]^{},
         scrutinee: Term of Yaml.Ast,
         accept: Term of Boolean )
      :   Term of Boolean =

        val n = elements.length

        val tailSpread: Boolean =
          n > 0 && (elements.readUnchecked(n - 1).asMatchable match
            case s: String if s == MarkerString =>
              spreads.has(nextHole + countHolesInPrefix(elements, n - 1))

            case _ => false)

        val prefixLen = if tailSpread then n - 1 else n

        val lengthCheck: Term of Boolean =
          if tailSpread then
            '{$accept && $scrutinee.isArray && $scrutinee.arrayLength >= ${Term(prefixLen)}}
          else
            '{$accept && $scrutinee.isArray && $scrutinee.arrayLength == ${Term(prefixLen)}}

        var combined: Term of Boolean = lengthCheck
        var i = 0

        while i < prefixLen do
          val el = elements.readUnchecked(i)
          val itemExpr = '{$scrutinee.arrayElement(${Term(i)})}
          combined = descend(array, el, itemExpr, combined)
          i += 1

        if tailSpread then
          val idx = nextHole
          nextHole += 1
          types ::= Type[Yaml]

          combined =
            ' {
                $combined && {
                  val total = $scrutinee.arrayLength
                  val tailLen = total - ${Term(prefixLen)}
                  val tail = Array.allocate[Any](tailLen)
                  var k = 0

                  while k < tailLen do
                    tail(k) = Universal.cast[Any]($scrutinee.arrayElement(${Term(prefixLen)} + k))
                    k += 1

                  $array(${Term(idx)}) =
                    Yaml.ast(Yaml.Ast.seqFromAnyArray(Array.freeze(tail)))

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
        case s: String if s == MarkerString => 1

        case s: String =>
          var c = 0
          var idx = 0
          val mlen = Primitive.length(MarkerString)

          while idx + mlen <= Primitive.length(s) do
            if Primitive.regionMatches(s, idx, MarkerString, 0, mlen) then
              c += 1
              idx += mlen
            else
              idx += 1

          c

        case arr: (Array[Any]^{}) @unchecked =>
          if (arr.length & 1) == 0 then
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
            val elems = stripPad(arr)
            var c = 0

            elems.extent.each: k => c += countHolesIn(elems(k))

            c

        case _ => 0

      def descendObject
        ( array: Term of (? <: scala.Array[Any]),
         node: Array[Any]^{},
         scrutinee: Term of Yaml.Ast,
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
            val idx = nextHole
            nextHole += 1
            types ::= Type[Yaml]
            val literalKeysExpr = Term(literalKeys)

            combined =
              ' {
                  $combined && {
                    val n = $scrutinee.objectSize
                    val keep = $literalKeysExpr.to[Set]
                    val keysBuf = scala.collection.mutable.ArrayBuffer.empty[String]
                    val valsBuf = scala.collection.mutable.ArrayBuffer.empty[Any]
                    var j = 0

                    while j < n do
                      val key = $scrutinee.objectKey(j)

                      if !keep.has(key) then
                        keysBuf += key
                        valsBuf += $scrutinee.objectValue(j)

                      j += 1

                    val arr = Array.allocate[Any](keysBuf.length*2)
                    var m = 0

                    while m < keysBuf.length do
                      arr(m*2)     = Universal.cast[Any](Yaml.Ast.Str(keysBuf(m)))
                      arr(m*2 + 1) = valsBuf(m)
                      m += 1

                    $array(${Term(idx)}) =
                      Yaml.ast(Yaml.Ast.mapFromAnyArray(Array.freeze(arr)))

                    true
                  }
                }
          else
            val keyLiteral = Term(k)

            val valueExpr =
              ' {
                  val idx2 = $scrutinee.objectIndexOf($keyLiteral)
                  if idx2 < 0 then Universal.cast[Yaml.Ast](null) else $scrutinee.objectValue(idx2)
                }

            combined = descend(array, v, valueExpr, combined)

          i += 1

        combined

      val numberOfHoles =
        var c = 0

        repeat(parts2.size - 1):
          c += 1

        c

      val result: Term of (? <: Extrapolation[Yaml]) =
        ' {
            val extracts = new scala.Array[Any](${Term(numberOfHoles)})

            val matches: Boolean =
              ${descend('extracts, ast, '{Yaml.unseal($scrutinee)}, '{true})}

            $ {
                if numberOfHoles == 0 then '{matches}
                else if numberOfHoles == 1 then
                  '{if !matches then None else Some(Universal.cast[Yaml](extracts(0)))}
                else
                  '{if !matches then None else Some(Tuple.fromArray(extracts))}
              }
          }

      types match
        case only :: Nil =>
          only.absolve match
            case '[type result <: Yaml; result] =>
              '{Universal.cast[Option[result]]($result)}

        case _ :: _ =>
          Type.tuple(types.reverse*).absolve match
            case '[type result <: Tuple; result] =>
              '{Universal.cast[Option[result]]($result)}

        case _ =>
          '{Universal.cast[Boolean]($result)}
