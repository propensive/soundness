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
package gossamer

import java.nio.charset.StandardCharsets

import scala.collection.immutable.Seq
import scala.collection.immutable.{List, Nil, ::}
import scala.quoted.{Expr, Quotes}

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import hieroglyph.*
import kaleidoscope.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object internal:
  // Both `t""` and `txt""` build a Text by escape-processing each static part
  // at compile time and converting each substitution via Showable at runtime.
  // Only the final treatment differs: txt collapses runs of whitespace and
  // double-newlines into single newlines for multi-line literals.
  private def textInterpolator
    ( context:    Term of StringContext,
      insertions: Term of Variadic[Any],
      normalize:  Boolean )
  :   Macro[Text] =

    val rawParts: List[String] =
      context.value.or:
        halt(m"the StringContext extension method parameter does not appear to be inline")

      . parts.toList

    val escapedParts: List[String] = rawParts.map: part =>
      try TextEscapes.escape(part.tt).s catch case error: TextEscapes.Error => error match
        case TextEscapes.Error(msg) => halt(msg)

    val insertionTerms: List[Term of Any] = insertions.absolve match
      case Term.Variadic(terms) => proscenium.List.iterator(terms).toList

    val showedInsertions: List[Term of String] = insertionTerms.map: term =>
      term.absolve match
        case '{$value: tpe} =>
          // The type is named as it was declared, and not as the singleton type of the value
          // which was substituted. A `Boolean` has an instance, but one which needs to be told
          // which words to use, so the failure for one is the want of those.
          val showable = Term.summon[(? >: tpe) is Showable].or:
            val widened = Type[tpe].widen

            if widened <:< Type[Boolean] then
              val advice =
                m"import one from affirmations, such as affirmations.trueFalseAffirmation"

              val message =
                m"a Boolean is shown in the words of an Affirmation, and none is in scope; $advice"

              halt(message, term.position)
            else
              halt(m"a value of ${widened.repr.show} is not Showable", term.position)

          showable.absolve match
            case '{$showable: Showable} => '{$showable.text($value).s}

    var concatenation: Term of String = Term(escapedParts.head)
    var i = 0

    while i < showedInsertions.length do
      val insertion = showedInsertions(i)
      val nextPart: Term of String = Term(escapedParts(i + 1))
      val current = concatenation
      concatenation = '{$current + $insertion + $nextPart}
      i += 1

    if normalize then
      // A manual join, not `String.join(_, array*)`: a Java varargs splice of an array value
      // is rejected under separation checking (the formal is a pure array).
      ' {
          val parts = $concatenation.split("\\n\\s*\\n").nn
          val builder = new java.lang.StringBuilder()
          var index = 0

          while index < parts.length do
            if index > 0 then builder.append('\n')
            builder.append(parts(index).nn.replaceAll("\\s\\s*", " ").nn.trim.nn)
            index += 1

          anticipation.Text(String(builder))
        }
    else
      '{anticipation.Text($concatenation)}

  def t(context: Term of StringContext, insertions: Term of Variadic[Any]): Macro[Text] =
    textInterpolator(context, insertions, normalize = false)

  def txt(context: Term of StringContext, insertions: Term of Variadic[Any]): Macro[Text] =
    textInterpolator(context, insertions, normalize = true)

  object opaques:
    // The frozen byte array itself (`Data`): pure under `-Zfrozen-pure`, which classifies an
    // opaque alias over a frozen array as deriving from no capability class.
    opaque type Ascii = Array[Byte]^{}
    opaque type Grapheme = String

    object Grapheme:
      given discernible: Grapheme is Discernible =
        Universal.cast[Grapheme is Discernible](summon[String is Discernible])

      def apply(string: String): Grapheme = string

      given showable: Grapheme is Showable = grapheme => grapheme.tt

      // A grapheme is a *cluster* of codepoints, and escaping it the way a `Text` is escaped
      // would hide exactly the structure a reader is looking at (a ZWJ sequence would become a
      // row of `\uXXXX`s), so the cluster is shown as it is, inside guillemets which
      // distinguish it from the `t"…"` of the `Text` it erases to. The grapheme is widened to
      // `Grapheme` before `text` is called: the accessor is an inline extension on an opaque
      // type, and its expansion is not available through a subtype.
      given inspectable: [grapheme <: Grapheme] => grapheme is Inspectable = grapheme =>
        ("‹"+(grapheme: Grapheme).text.s+"›").tt

      // Width of a grapheme is the maximum width of its constituent codepoints. For
      // combining-mark sequences (e.g. e + ́) this gives the base character's width;
      // for joiner-glued graphemes (RI flag pairs, ZWJ family emoji, Hangul jamo
      // syllables) this avoids the over-counting that summing per-codepoint widths
      // would produce — one cell on the terminal regardless of how many codepoints
      // make up the cluster.
      given measurable: (charM: Char is Measurable) => Grapheme is Measurable = grapheme =>
        val s: String = grapheme
        var max = 0
        var i = 0

        while i < s.length do
          val cp = java.lang.Character.codePointAt(s, i)

          val w =
            if java.lang.Character.charCount(cp) == 2
            then charM.width(s.charAt(i)) + charM.width(s.charAt(i + 1))
            else charM.width(s.charAt(i))

          if w > max then max = w
          i += java.lang.Character.charCount(cp)

        max

      extension (grapheme: Grapheme)
        def text: Text = grapheme.tt
        def chars: Int = grapheme.length

    object Ascii:
      // Accumulates bytes in a growing array of them, as `TextBuilder` accumulates characters:
      // an appended `Ascii` is copied in as a block.
      class Builder(size: Optional[Int] = Unset) extends Draft[Ascii]:
        private val buffer: java.io.ByteArrayOutputStream =
          java.io.ByteArrayOutputStream(size.or(32))

        protected update def put(ascii: Ascii): Unit =
          buffer.write(Array.unsafeJvm(ascii.bytes), 0, ascii.bytes.length)

        protected update def putChar(char: Char): Unit = buffer.write(char.toInt)
        update def put(char: Char): Unit = buffer.write(char.toInt)
        protected update def wipe(): Unit = buffer.reset()
        protected def result(): Ascii = Ascii(Array.unsafeFrozen(buffer.toByteArray.nn))
        def length: Int = buffer.size

      def apply(bytes: Data): Ascii = bytes

      given showable: Ascii is Showable =
        // Read-only use of the underlying JVM array: the `String` constructor copies.
        ascii => String(Universal.cast[scala.Array[Byte]](ascii), StandardCharsets.US_ASCII).nn.tt

      // `Ascii` erases to an array of bytes, so without an instance it renders as an array of
      // numbers, and its `Showable` produces bare text, indistinguishable from a `Text`. The
      // bytes are shown as the characters they encode, escaped as a text literal's characters
      // are escaped, and marked `ascii"…"`, which is close to the source form.
      given inspectable: [ascii <: Ascii] => ascii is Inspectable = ascii =>
        val builder: TextBuilder^ = TextBuilder()
        builder.append("ascii\"".tt)
        showable.text(ascii).each: char => builder.append(Inspectable.escape(char, true))

        builder.append('"')
        builder()

      given concatenable: Ascii is Concatenable:
        type Result = Ascii
        type Operand = Ascii
        def concat(left: Ascii, right: Ascii): Ascii = textual.concat(left, right)

      extension (ascii: Ascii) def bytes: Data = ascii

      // The instance is named, for here an `Ascii` is seen as the bytes it is made of.
      given affixable: (Ascii is Affixable by Text) = affixableTextual[Ascii](using textual)

      given textual: Ascii is Textual:
        type Result = Byte
        type Show[value] = value is Showable

        val empty: Ascii = Array.empty[Byte]

        // The erasure of the opaque alias is the underlying JVM array, so the `ClassTag` is
        // the element tag's array form; synthesis cannot see through the stdlib's opaque.
        val classTag: ClassTag[Ascii] = Universal.cast[ClassTag[Ascii]](summon[ClassTag[Byte]].wrap)

        def apply(text: Text): Ascii = text.sysData
        def single(operand: Byte): Ascii = Array(operand)
        def fromChar(char: Char): Byte = char.toByte

        // Read from the underlying JVM array: `ascii.length` and `ascii.size` are both the
        // extensions this instance provides, so neither can be defined by the other.
        def length(ascii: Ascii): Int = Universal.cast[scala.Array[Byte]](ascii).length

        def text(ascii: Ascii): Text =
          String(Universal.cast[scala.Array[Byte]](ascii), StandardCharsets.US_ASCII).nn.tt

        def access(ascii: Ascii, index: Ordinal): Byte =
          ascii.readUnchecked(index.n0)

        def builder(size: Optional[Int]): Draft[Ascii]^ = Builder(size)
        def size(ascii: Ascii): Int = length(ascii)

        def map(ascii: Ascii)(lambda: Byte => Byte): Ascii = ascii.map(lambda)

        def concat(left: Ascii, right: Ascii): Ascii =
          Array.build[Byte](left.length + right.length): array =>
            array.place(left, Prim)
            array.place(right, left.length.z)

        // A direct scan of the bytes: the collections' `indexOfSlice` boxes every byte it
        // compares. An empty `sub` is found wherever the search starts.
        def indexOf(ascii: Ascii, sub: Text, start: Ordinal): Optional[Ordinal] =
          val count = sub.length

          @tailrec
          def plain(index: Int): Boolean =
            if index == count then true
            else if Textual.text.access(sub, index.z) >= 128 then false
            else plain(index + 1)

          // An ASCII `sub` is compared a character at a time with the bytes, since each is
          // its own encoding; any other is encoded first, as `apply` encodes it.
          val direct = plain(0)
          val needle: Ascii = if direct then empty else apply(sub)
          val size = if direct then count else length(needle)
          val last = length(ascii) - size

          def unit(index: Int): Byte =
            if direct then Textual.text.access(sub, index.z).toByte else access(needle, index.z)

          @tailrec
          def matches(position: Int, index: Int): Boolean =
            if index == size then true
            else if access(ascii, (position + index).z) != unit(index) then false
            else matches(position, index + 1)

          @tailrec
          def recur(position: Int): Optional[Ordinal] =
            if position > last then Unset
            else if matches(position, 0) then position.z
            else recur(position + 1)

          recur(start.n0.max(0))

        override def join(parts: Iterator[Ascii]^): Ascii = join(parts, empty)

        // The parts are gathered and measured first, so that the result is allocated once, at
        // its final size, and each part is copied into it as a block.
        override def join(parts: Iterator[Ascii]^, separator: Ascii): Ascii =
          val pieces: Buffer[Ascii]^ = Buffer()

          // A loop of its own, as in `Text`'s `join`
          @tailrec
          def gather(): Unit = parts.next() match
            case Iterator.Exhausted =>
              ()

            case piece: Ascii @unchecked =>
              pieces.add(piece)
              gather()

          gather()
          val count = pieces.size
          val gap = length(separator)

          @tailrec
          def measure(index: Int, total: Int): Int =
            if index < count then measure(index + 1, total + length(pieces.read(index)))
            else total

          Array.build[Byte](measure(0, 0) + gap*(count - 1).max(0)): array =>
            @tailrec
            def recur(index: Int, offset: Int): Unit = if index < count then
              val piece = pieces.read(index)
              if index > 0 then array.place(separator, offset.z)
              val start = if index > 0 then offset + gap else offset
              array.place(piece, start.z)
              recur(index + 1, start + length(piece))

            recur(0, 0)

        override def blank(ascii: Ascii, index: Ordinal): Boolean =
          java.lang.Character.isWhitespace(access(ascii, index).toChar)

        def show[value](value: value)(using show: Show[value]): Ascii =
          Ascii(show.text(value).sysData)

        def segment(ascii: Ascii, interval: Interval): Ascii =
          val limit = length(ascii)
          val start = interval.start.n0.max(0).min(limit)
          val end = interval.limit.n0.max(start).min(limit)

          // The copy is a fresh array, which nothing else refers to.
          Array.unsafeFrozen:
            java.util.Arrays.copyOfRange(Universal.cast[scala.Array[Byte]](ascii), start, end).nn

  def ascii(context: Term of StringContext, parts: Term of Variadic[Ascii]): Macro[Ascii] =
    val dynamicParts: List[Term of Ascii] = parts.absolve match
      case Term.Variadic(parts) => proscenium.List.iterator(parts).toList

    val literalParts: List[String] =
      context.value.or:
        halt(m"the StringContext extension method parameter does not appear to be inline")

      . parts.to(List)

    val origins = contextual.Interpolation.literalOrigins(context, literalParts.length)

    // Deliberate stdlib opt-out: this file works in `sci.List` (imported above), so the opaque
    // `origins` list bridges at this boundary.
    val staticParts: List[Term of Ascii] = literalParts.zip(origins.stdlib).map: (part, origin) =>
      val bytes: Array[Term of Byte]^{} = part.tt.chars.indexed.remap: (char, ordinal) =>
        if char >= 128 then
          val position =
            contextual.Interpolation.sourcePosition
              ( scala.List(part).to(proscenium.List), scala.List(origin).to(proscenium.List),
                1, ordinal.n0 )

          halt(42, 2, m"$char is not a valid ASCII character", position)

        Term[Byte, Byte](char.toByte)

      '{Ascii(${Term.array[Byte](bytes*)})}

    def recur(first: List[Term of Ascii], second: List[Term of Ascii], term: Term of Ascii)
    :   Term of Ascii =

      first match
        case head :: tail => recur(second, tail, '{$term+$head})
        case Nil          => term

    recur(staticParts.tail.to(List), dynamicParts, staticParts.head)

  // The term beneath every `Inlined` wrapper, whatever it binds.
  private def unwrap(term: Term): Term = term match
    case Term.Inlined(_, inner) => unwrap(inner)
    case other                  => other

  // The lambda and the closures made from its cases stay `Expr`s: each is of a function type,
  // which captures, and so cannot be the `Topic` of a `Term`.
  def extractMacro[textual: Lucid, value: Lucid]
    ( text:    Term of textual,
      start:   Term of Ordinal,
      lambda:  Expr[Scanner^ ?=> textual ~> value],
      textual: Term of (textual is Textual) )
  :   Macro[Chain[value]] =

    val decomposed: Optional[(Symbol.Field, proscenium.List[Term.Case])] =
      unwrap(lambda.term) match
        case Term.Lambda(parameters, body) =>
          (proscenium.List.iterator(parameters).toList, unwrap(body)) match
            case (scanner :: Nil, Term.Lambda(_, Term.Match(_, cases))) => (scanner, cases)
            case _                                                      => Unset

        case _ =>
          Unset

    decomposed.lay[Term of Chain[value]]
      ( // Cannot decompose — fall back to a runtime driver that advances by matchEnd.
        ' {
            val input = $textual.text($text)

            def step(from: Int): Chain[value] =
              if from >= input.s.length then Chain() else
                val scanner = Scanner(from)

                $lambda(using scanner).lift($text) match
                  case Some(head) =>
                    head #:: step(scanner.matchEnd.or(input.s.length).max(from + 1))

                  case _ =>
                    Chain()

            step($start.n0)
          } ):
      (scanner, cases) =>
        // Build one (Int, textual) => Option[(matchStart, matchEnd, value)] closure per case,
        // substituting the outer scanner param with a fresh local in each.
        val closures: List[Expr[(Int, textual) => Option[(Int, Int, value)]]] =
          proscenium.List.iterator(cases).toList.map: clause =>
            '{ (from: Int, input: textual) =>
                val local = Scanner(from)

                $ {
                    val reference: Term = 'local.term

                    val substituted = clause.rewrite:
                      case ident: Term.Ident if ident.symbol.lay(false)(_ == scanner) => reference

                    val result: Term of value = substituted.body.narrow[value]

                    val found: Term of Option[(Int, Int, value)] =
                      ' {
                          Some
                            ( ( local.nextStart.or(Int.MaxValue),
                                local.matchEnd.or(Int.MaxValue),
                                $result ) )
                        }

                    val absent: Term of Option[(Int, Int, value)] = '{None}
                    val matched = Term.Case(substituted.pattern, substituted.guard, found)
                    val otherwise = Term.Case(Pattern.Wildcard(), absent)

                    Term.Match('input.term, proscenium.List(matched, otherwise))
                    . narrow[Option[(Int, Int, value)]]
                  }
              }

        ' {
            val input = $textual.text($text)
            val length = input.s.length
            val cases = ${Expr.ofList(closures)}

            def step(from: Int): Chain[value] =
              if from >= length then Chain() else
                var best: Optional[(Int, Int, value)] = Unset
                val it = cases.iterator

                while it.hasNext do
                  it.next()(from, $text) match
                    case Some(candidate) =>
                      best.let: existing => if candidate(0) < existing(0) then best = candidate
                      . or:
                        best = candidate

                    case _ =>

                best.lay(Chain()): triple => triple(2) #:: step(triple(1).max(from + 1))

            step($start.n0)
          }


  def fuzzyMacro[result: Lucid]
    ( text:      Term of Text,
      threshold: Term of Double,
      cases:     Term of (Text ~> result),
      proximity: Term of (Proximity { type Operand = Double }) )
  :   Macro[result] =

    val clauses: List[Term.Case] = unwrap(cases) match
      case Term.Lambda(_, Term.Match(_, clauses)) => proscenium.List.iterator(clauses).toList

      case _ =>
        halt(m"fuzzy requires a partial-function literal")

    def wildcard(pattern: Pattern): Boolean = pattern match
      case Pattern.Wildcard()                  => true
      case Pattern.Bind(_, Pattern.Wildcard()) => true
      case _                                   => false

    // Find the first String literal anywhere in the pattern tree.
    // Works for both `case "puck"` (a literal) and `case t"puck"` (an extractor built from the
    // literal).
    def literal(pattern: Pattern): Option[String] =
      proscenium.List.iterator(pattern.sweep { case Term.Literal(text: String) => text })
      . nextOption()

    val (specific, fallback) =
      if clauses.nonEmpty && wildcard(clauses.last.pattern)
      then (clauses.init, Some(clauses.last))
      else (clauses, None)

    specific.foreach: clause =>
      if wildcard(clause.pattern)
      then halt(m"the wildcard case in a fuzzy match must be the last case")

    val patternExprs: List[Expr[Text]] = specific.map: clause =>
      literal(clause.pattern) match
        case Some(text) =>
          '{Text(${Term(text)})}

        case None =>
          halt(m"fuzzy case patterns must be a string literal or `t\"…\"` literal")

    // The thunks stay `Expr`s: a function type captures, so it cannot be a `Topic`.
    val nonWildcardThunks: List[Expr[() => result]] = specific.map: clause =>
      val body: Term of result = clause.body.narrow[result]
      '{() => $body}

    val wildcardThunk: Option[Expr[() => result]] = fallback.map: clause =>
      val matched: Term of result = Term.Match(text, proscenium.List(clause)).narrow[result]
      '{() => $matched}

    val patternsExpr = Expr.ofList(patternExprs)
    val thunksExpr = Expr.ofList(nonWildcardThunks)

    wildcardThunk match
      case Some(wcThunk) =>
        ' {
            val scrutinee = $text
            val limit = $threshold
            val measure = $proximity
            val patterns = $patternsExpr
            val thunks = $thunksExpr
            var bestIdx = -1
            var bestDist = Double.PositiveInfinity
            var i = 0

            while i < patterns.length && bestDist > 0.0 do
              val d = measure.distance(scrutinee, patterns(i))

              if d <= limit && d < bestDist then
                bestDist = d
                bestIdx = i

              i += 1

            if bestIdx >= 0 then thunks(bestIdx)() else $wcThunk()
          }

      case None =>
        ' {
            val scrutinee = $text
            val limit = $threshold
            val measure = $proximity
            val patterns = $patternsExpr
            val thunks = $thunksExpr
            var bestIdx = -1
            var bestDist = Double.PositiveInfinity
            var i = 0

            while i < patterns.length && bestDist > 0.0 do
              val d = measure.distance(scrutinee, patterns(i))

              if d <= limit && d < bestDist then
                bestDist = d
                bestIdx = i

              i += 1

            if bestIdx >= 0 then thunks(bestIdx)() else throw new MatchError(scrutinee)
          }
