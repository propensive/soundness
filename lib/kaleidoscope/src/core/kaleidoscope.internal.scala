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
package kaleidoscope

import java.util.regex.{Pattern, PatternSyntaxException}

import scala.collection.immutable.Seq
import scala.language.experimental.pureFunctions
import scala.quoted.Quotes

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import fulminate.*
import gigantism.*
import praxinoscope.*
import prepositional.*
import vacuous.*

import proscenium.dysasymptotics.linearSize
import murmuration.map
import rudiments.{head, occupied, tail, total}

object internal:
  transparent inline def expandRegexJvm(inline context: StringContext): Any =
    ${regexJvm('context)}

  transparent inline def expandRegexRe2(inline context: StringContext): Any =
    ${regexRe2('context)}

  transparent inline def expandGlobJvm(inline context: StringContext): Any =
    ${globJvm('context)}

  transparent inline def expandGlobRe2(inline context: StringContext): Any =
    ${globRe2('context)}

  // An extractor is a term of whichever type its capture groups give it, known here only to be
  // some type.
  type Extractor = Term of (? <: Any)

  def globJvm(context: Term of StringContext)(using Quotes): Extractor = glob(context, false)
  def globRe2(context: Term of StringContext)(using Quotes): Extractor = glob(context, true)
  def regexJvm(context: Term of StringContext)(using Quotes): Extractor = regex(context, false)
  def regexRe2(context: Term of StringContext)(using Quotes): Extractor = regex(context, true)

  private def literal(context: Term of StringContext)(using Quotes): StringContext =
    context.value.or(halt(m"the pattern is not a literal"))

  // The parts of the literal, of which an interpolated string always has one at least.
  private def parts(context: Term of StringContext)(using Quotes): List[String] & Populated =
    literal(context).parts.to(List).occupied.or(halt(m"the pattern has no parts"))

  private def glob(context: Term of StringContext, re2Backend: Boolean)(using Quotes)
  :   Extractor =

    // The parts have been transformed from glob to regex syntax, so parser offsets no longer
    // correspond to the source literal; unknown origins make errors fall back to the whole
    // expansion.
    val parts = this.parts(context)
    def regex(part: String): String = Glob.parse(Text(part)).regex.s

    extractor
      ( List.prepend(parts.tail.map("([^/\\\\]*)"+regex(_)), regex(parts.head)),
        List.fill(parts.size)((0, 0)),
        re2Backend )

  private def regex(context: Term of StringContext, re2Backend: Boolean)(using Quotes)
  :   Extractor =

    val parts = this.parts(context)
    extractor(parts, Interpolation.literalOrigins(context, parts.size), re2Backend)

  private def extractor
    ( parts: List[String] & Populated, origins: List[(Int, Int)], re2Backend: Boolean )
    ( using Quotes )
  :   Extractor =

    // A parser error's index refers to the parts joined with nothing standing in for the
    // substitutions, since a substitution binds the capture group that immediately follows it.
    // An index at end-of-input (an unclosed group, say) is clamped onto the last character.
    def fail(error: Regex.Error): Nothing =
      val length = parts.map(_.length).total
      val offset = error.index.min(length - 1).max(0)
      // The mark says where, so the message gives the reason alone, without the index the
      // error carries when it is raised as the code runs.
      halt
        ( m"""
            ${error.bolt.label} the regular expression could not be parsed because
            ${error.reason}
          """,
          Interpolation.sourcePosition(parts, origins, 0, offset) )

    val regex =
      given Diagnostics = Diagnostics.omit

      given Tactic.Halt[Regex.Error, Regex] = new Tactic.Halt[Regex.Error, Regex]:
        override def abort(error: Diagnostics ?=> Regex.Error): Nothing = fail(error)

      Regex.parse(parts.map(Text(_)))

    val types = regex.captureGroups.stdlib.map[Type]: group =>
      group.quantifier match
        case Regex.Quantifier.Exactly(1) =>
          if group.charMatcher then Type[Char] else Type[Text]

        case Regex.Quantifier.Between(0, 1) =>
          if group.charMatcher then Type[Optional[Char]] else Type[Optional[Text]]

        case _ =>
          if group.charMatcher then Type[List[Char]] else Type[List[Text]]

    // This needs to be `lazy`
    lazy val tupleType: Type = if types.length == 1 then types.head else Type.tuple(types*)
    try Pattern.compile(parts.stdlib.mkString) catch case exception: PatternSyntaxException =>
      import errorDiagnostics.emptyDiagnostics
      fail(Regex.Error(exception.getIndex, Regex.Error.Reason.InvalidPattern))

    // `import regexBackends.re2` at the use site switches the expansion to the praxinoscope
    // engine, in which case the pattern is validated against the RE2 subset here (so that
    // backreferences, lookaround and the like fail at compile time), compiled, and staged into
    // the emitted extractor, which pre-seeds the engine's cache at class load.
    val re2Motif: Option[Motif] =
      if !re2Backend then None else
        given Diagnostics = Diagnostics.omit

        given Tactic.Halt[Motif.Error, Motif] = new Tactic.Halt[Motif.Error, Motif]:
          override def abort(error: Diagnostics ?=> Motif.Error): Nothing =
            val failure = error
            val length = parts.map(_.length).total
            val offset = failure.index.min(length - 1).max(0)

            halt
              ( m"""
                  ${failure.bolt.label} the regular expression could not be compiled because
                  ${failure.reason}
                """,
                Interpolation.sourcePosition(parts, origins, 0, offset) )

        Some(Motif.parse(regex.plainPattern))

    val formType: Type = if re2Backend then Type[Re2] else Type[JavaBaseRegex]

    val staged: Term of Optional[Motif] = re2Motif match
      case Some(compiled) => '{${Term(compiled)}: Optional[Motif]}
      case None           => '{Unset}

    // For a captureless literal, additionally compile the whole-match test by subset
    // construction to a static DFA: a specialized, allocation-free matcher that neither
    // backtracks nor tracks threads.
    val fsa: Term of Optional[Fsa] = re2Motif match
      case Some(compiled) if types.length == 0 =>
        val key: Term of String = Term(compiled.pattern.s)

        praxinoscope.internal.matcher(compiled.program).lay[Term of Optional[Fsa]]('{Unset}):
          generated => '{Fsa.of($key)($generated): Optional[Fsa]}

      case _ =>
        '{Unset}

    formType.absolve match
      case '[form] =>
        val engine = Term.summon[form is Regex.Engine].or:
          halt(m"the regular expression engine is not available")

        if types.length == 0
        then '{new NoExtraction[form](${Term(parts.head)}, $staged, $fsa)(using $engine)}
        else tupleType.absolve match
          case '[resultType] =>
            ' {
                new RExtractor[Option[resultType], form](${Term(parts: List[String])}, $staged)(using
                    $engine)
              }

  class NoExtraction[form]
    ( pattern: String,
      staged:  Optional[Motif] = Unset,
      matcher: Optional[Fsa] = Unset )
    ( using engine: form is Regex.Engine ):

    staged match
      case staged: Motif => Regex.Engine.install(staged)
      case _             => ()

    def apply(): Regex in form = Regex.unsafeFrom(List(pattern))(using Unsafe).to[form]

    def unapply(scrutinee: Text)(using scanner: Scanner^): Boolean =
      scanner.nextStart match
        case index: Int =>
          engine.matches(Regex.unsafeFrom(List(pattern))(using Unsafe), scrutinee)

        case _ =>
          matcher
          . lay(engine.matches(Regex.unsafeFrom(List(pattern))(using Unsafe), scrutinee)): fsa =>
            fsa.matches(scrutinee)

  class RExtractor[result, form](parts: List[String], staged: Optional[Motif] = Unset)
    ( using engine: form is Regex.Engine ):

    staged match
      case staged: Motif => Regex.Engine.install(staged)
      case _             => ()

    def unapply(scrutinee: Text)(using scanner: Scanner^): result =
      val result = engine.matchGroups(Regex.unsafeFrom(parts)(using Unsafe), scrutinee)
      val result2 = Universal.cast[Option[Array[List[Text | Char] | Optional[Text | Char]]^{}]]
        ( result )

      if parts.size == 2
      then
        Universal.cast[result]:
          result2.map: (groups: Array[List[Text | Char] | Optional[Text | Char]]^{}) =>
            groups.stdlib.head
      else
        Universal.cast[result]:
          result2.map: (groups: Array[List[Text | Char] | Optional[Text | Char]]^{}) =>
            Tuple.fromArray(Universal.cast[scala.Array[Object]](Array.unsafeJvm(groups)))
