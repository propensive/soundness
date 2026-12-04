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
import scala.quoted.{Expr, Quotes, quotes}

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
      insertions: Term of Seq[Any],
      normalize:  Boolean )
    ( using Quotes )
  :   Term of Text =

    val rawParts: List[String] =
      context.value.or:
        halt(m"the StringContext extension method parameter does not appear to be inline")

      . parts.toList

    val escapedParts: List[String] = rawParts.map: part =>
      try TextEscapes.escape(part.tt).s catch case error: TextEscapes.Error => error match
        case TextEscapes.Error(msg) => halt(msg)

    val insertionTerms: List[Term of Any] = insertions.absolve match
      case Term.Varargs(terms) => proscenium.List.iterator(terms).toList

    val showedInsertions: List[Term of String] = insertionTerms.map: term =>
      term.absolve match
        case '{$value: tpe} =>
          val showable = Term.summon[(? >: tpe) is Showable].or:
            halt(m"a value of ${Type[tpe].quoted.show} is not Showable")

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

          anticipation.Text(builder.toString)
        }
    else
      '{anticipation.Text($concatenation)}


  def t(context: Term of StringContext, insertions: Term of Seq[Any])(using Quotes)
  :   Term of Text =

    textInterpolator(context, insertions, normalize = false)

  def txt(context: Term of StringContext, insertions: Term of Seq[Any])(using Quotes)
  :   Term of Text =

    textInterpolator(context, insertions, normalize = true)

  object opaques:
    // The frozen byte array itself (`Data`): pure under `-Zfrozen-pure`, which classifies an
    // opaque alias over a frozen array as deriving from no capability class.
    opaque type Ascii = Array[Byte]^{}
    opaque type Grapheme = String

    object Grapheme:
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
      def apply(bytes: Data): Ascii = bytes

      given showable: Ascii is Showable =
        // Read-only use of the underlying JVM array: the `String` constructor copies.
        ascii => String(ascii.asInstanceOf[scala.Array[Byte]], StandardCharsets.US_ASCII).nn.tt

      // `Ascii` erases to an array of bytes, so without an instance it renders as an array of
      // numbers, and its `Showable` produces bare text, indistinguishable from a `Text`. The
      // bytes are shown as the characters they encode, escaped as a text literal's characters
      // are escaped, and marked `ascii"…"`, which is close to the source form.
      given inspectable: [ascii <: Ascii] => ascii is Inspectable = ascii =>
        val builder: StringBuilder = new StringBuilder("ascii\"")
        showable.text(ascii).each: char => builder.append(Inspectable.escape(char, true).s)

        builder.append('"').toString.tt

      given concatenable: Ascii is Concatenable:
        type Result = Ascii
        type Operand = Ascii
        def concat(left: Ascii, right: Ascii): Ascii = textual.concat(left, right)

      extension (ascii: Ascii) def bytes: Data = ascii

      given textual: Ascii is Textual:
        type Result = Byte
        type Show[value] = value is Showable

        val empty: Ascii = Array.empty[Byte]

        // The erasure of the opaque alias is the underlying JVM array, so the `ClassTag` is
        // the element tag's array form; synthesis cannot see through the stdlib's opaque.
        val classTag: ClassTag[Ascii] = summon[ClassTag[Byte]].wrap.asInstanceOf[ClassTag[Ascii]]

        def apply(text: Text): Ascii = text.sysData
        def single(operand: Byte): Ascii = Array(operand)
        def fromChar(char: Char): Byte = char.toByte

        // Read from the underlying JVM array: `ascii.length` and `ascii.size` are both the
        // extensions this instance provides, so neither can be defined by the other.
        def length(ascii: Ascii): Int = ascii.asInstanceOf[scala.Array[Byte]].length

        def text(ascii: Ascii): Text =
          String(ascii.asInstanceOf[scala.Array[Byte]], StandardCharsets.US_ASCII).nn.tt

        def access(ascii: Ascii, index: Ordinal): Byte =
          ascii.readUnchecked(index.n0)

        def builder(size: Optional[Int]): Builder[Ascii] = AsciiBuilder(size)
        def size(ascii: Ascii): Int = length(ascii)

        def map(ascii: Ascii)(lambda: Byte => Byte): Ascii = ascii.map(lambda)

        def concat(left: Ascii, right: Ascii): Ascii =
          Array.build[Byte](left.length + right.length): array =>
            array.place(left, Prim)
            array.place(right, left.length.z)

        def indexOf(ascii: Ascii, sub: Text, start: Ordinal): Optional[Ordinal] =
          ascii.stdlib.indexOfSlice(apply(sub).stdlib).puncture(-1).let(_.z)

        def show[value](value: value)(using show: Show[value]): Ascii =
          Ascii(show.text(value).sysData)

        def segment(ascii: Ascii, interval: Interval): Ascii =
          Array.from(ascii.stdlib.slice(interval.start.n0, interval.limit.n0))

  def ascii(context: Term of StringContext, parts: Term of Seq[Ascii])(using Quotes)
  :   Term of Ascii =

    val dynamicParts: List[Term of Ascii] = parts.absolve match
      case Term.Varargs(parts) => proscenium.List.iterator(parts).toList

    val literalParts: List[String] =
      context.value.or:
        halt(m"the StringContext extension method parameter does not appear to be inline")

      . parts.to(List)

    val origins = contextual.Interpolation.literalOrigins(context, literalParts.length)

    // Deliberate stdlib opt-out: this file works in `sci.List` (imported above), so the opaque
    // `origins` list bridges at this boundary.
    val staticParts: List[Term of Ascii] = literalParts.zip(origins.stdlib).map: (part, origin) =>
      val bytes: Array[Expr[Byte]]^{} = part.tt.chars.indexed.remap: (char, ordinal) =>
        if char >= 128 then
          val position =
            contextual.Interpolation.sourcePosition
              ( scala.List(part).to(proscenium.List), scala.List(origin).to(proscenium.List),
                1, ordinal.n0 )

          halt(42, 2, m"$char is not a valid ASCII character", position)

        // An `Expr`, as `Array.quoted` takes its elements.
        Expr[Byte](char.toByte)

      '{Ascii(${Array.quoted(bytes)})}

    def recur(first: List[Term of Ascii], second: List[Term of Ascii], term: Term of Ascii)
    :   Term of Ascii =

      first match
        case head :: tail => recur(second, tail, '{$term+$head})
        case Nil          => term

    recur(staticParts.tail.to(List), dynamicParts, staticParts.head)


  // Not converted: this and `fuzzyMacro` take a pattern-matching lambda apart into its
  // `CaseDef`s, and build a `Match` from them, and Gigantism has no shapes for either.
  def extractMacro[textual: Lucid, value: Lucid]
    ( text:    Expr[textual],
      start:   Expr[Ordinal],
      lambda:  Expr[Scanner^ ?=> textual ~> value],
      textual: Expr[textual is Textual] )
    ( using Quotes )
  :   Expr[Chain[value]] =

    import quotes.reflect.*

    def unwrap(term: Term): Term = term match
      case Inlined(_, _, inner) => unwrap(inner)
      case other                => other

    val outer = unwrap(lambda.asTerm)

    val decomposed: Option[(Symbol, List[CaseDef])] = outer match
      case Block(List(DefDef(_, List(TermParamClause(List(scannerVal))), _, Some(body))), _) =>
        val scannerSym = scannerVal.symbol

        unwrap(body) match
          case Block(List(DefDef(_, _, _, Some(Match(_, caseDefs)))), _) =>
            Some((scannerSym, caseDefs))

          case _ =>
            None

      case _ =>
        None

    decomposed match
      case None =>
        // Cannot decompose — fall back to a runtime driver that advances by matchEnd.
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
          }

      case Some((scannerSym, caseDefs)) =>
        // Build one (Int, textual) => Option[(matchStart, matchEnd, value)] closure per case,
        // substituting the outer scanner param with a fresh local in each.
        val closures: List[Expr[(Int, textual) => Option[(Int, Int, value)]]] =
          caseDefs.map: caseDef =>
            '{ (from: Int, input: textual) =>
                val scanner = Scanner(from)

                $ {
                    val scannerRef = 'scanner.asTerm
                    val inputRef = 'input.asTerm

                    object Subst extends TreeMap:
                      override def transformTerm(tree: Term)(owner: Symbol): Term =
                        tree match
                          case Ident(_) if tree.symbol == scannerSym =>
                            scannerRef

                          case _ =>
                            super.transformTerm(tree)(owner)

                    val substituted = Subst.transformCaseDef(caseDef)(Symbol.spliceOwner)

                    val rhsWrapped =
                      ' {
                          Some
                            ( ( scanner.nextStart.or(Int.MaxValue),
                                scanner.matchEnd.or(Int.MaxValue),
                                ${substituted.rhs.asExprOf[value]} ) )
                        }

                      . asTerm

                    val matchedCase = CaseDef(substituted.pattern, substituted.guard, rhsWrapped)
                    val wildcard = CaseDef(Wildcard(), None, '{None}.asTerm)
                    val matchTerm = Match(inputRef, List(matchedCase, wildcard))
                    matchTerm.asExprOf[Option[(Int, Int, value)]]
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
    ( text:      Expr[Text],
      threshold: Expr[Double],
      cases:     Expr[Text ~> result],
      proximity: Expr[Proximity { type Operand = Double }] )
    ( using Quotes )
  :   Expr[result] =

    import quotes.reflect.*

    def unwrap(term: Term): Term = term match
      case Inlined(_, _, inner) => unwrap(inner)
      case other                => other

    val caseDefs: List[CaseDef] = unwrap(cases.asTerm) match
      case Block(List(DefDef(_, _, _, Some(Match(_, cs)))), _) =>
        cs

      case _ =>
        halt(m"fuzzy requires a partial-function literal")

    def isWildcard(pattern: Tree): Boolean = pattern match
      case Wildcard()          => true
      case Bind(_, Wildcard()) => true
      case _                   => false

    // Find the first String literal anywhere in the pattern tree.
    // Works for both `case "puck"` (Literal(StringConstant)) and `case t"puck"`
    // (Unapply on a SimpleTExtractor built from the literal).
    def findLiteral(tree: Tree): Option[String] =
      var found: Option[String] = None

      val finder = new TreeAccumulator[Unit]:
        def foldTree(unit: Unit, t: Tree)(owner: Symbol): Unit =
          if found.isDefined then () else t match
            case Literal(StringConstant(s)) => found = Some(s)
            case _                          => foldOverTree(unit, t)(owner)

      finder.foldTree((), tree)(Symbol.spliceOwner)
      found

    val (nonWildcard, wildcard) =
      if caseDefs.nonEmpty && isWildcard(caseDefs.last.pattern)
      then (caseDefs.init, Some(caseDefs.last))
      else (caseDefs, None)

    nonWildcard.foreach: cd =>
      if isWildcard(cd.pattern)
      then halt(m"the wildcard case in a fuzzy match must be the last case")

    val patternExprs: List[Expr[Text]] = nonWildcard.map: cd =>
      findLiteral(cd.pattern) match
        case Some(s) => '{Text(${Expr(s)})}
        case None    => halt(m"fuzzy case patterns must be a string literal or `t\"…\"` literal")

    val nonWildcardThunks = nonWildcard.map: cd => '{() => ${cd.rhs.asExprOf[result]}}

    val wildcardThunk = wildcard.map: cd =>
      val matchTerm = Match(text.asTerm, List(cd))
      '{() => ${matchTerm.asExprOf[result]}}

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
