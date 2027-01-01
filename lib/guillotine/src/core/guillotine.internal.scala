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
package guillotine

import scala.collection.immutable as sci
import scala.collection.immutable.Seq
import scala.collection.immutable.{List, Nil}
import scala.language.experimental.pureFunctions
import scala.quoted.{Expr, Quotes}

import anticipation.*
import contextual.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

object internal:
  def sh(context: Term of StringContext, insertions: Term of Variadic[Any]): Macro[Any] =
    val parts: List[String] =
      context.value.or:
        halt(m"the StringContext extension method parameter does not appear to be inline")

      . parts.toList

    val insertionTerms: List[Term of Any] = insertions.absolve match
      case Term.Variadic(terms) => proscenium.List.iterator(terms).toList

    // Each literal part's source-file range, so that parse errors can be positioned at the
    // offending character within the literal; if the literals don't match the resolved parts,
    // positions fall back to the whole macro expansion.
    val partOrigins: List[(Int, Int)] =
      proscenium.List.iterator(Interpolation.literalOrigins(context, parts.length)).toList

    val macroPos = Position.expansion
    val sourceContent: Option[String] = macroPos.content.option

    // Per part, precompute the value→source offset mapping (accounting for `$$` and `\uHHHH`
    // escapes, whose source spelling is longer than their value).
    val perPart: Seq[((String, Int), Int -> Int)] =
      parts.zip(partOrigins).map: (part, origin) =>
        val srcStart = origin(0)

        val mapping: Int -> Int = sourceContent match
          case Some(content) if srcStart > 0 && srcStart < Primitive.length(content) =>
            val upper = (srcStart + Primitive.length(part)*6 + 16).min(Primitive.length(content))
            Interpolation.buildMapping(Primitive.substring(content, srcStart, upper), part)

          case _ =>
            identity

        ((part, srcStart), mapping)

      . toIndexedSeq

    // Map a parser offset (in "value space", where each substitution occupies one position, as
    // in `Sh.Runtime.insert`) to a source-file position.
    def position(offset: Int, length: Int): Position =
      var acc = 0
      var i = 0

      while i < perPart.length do
        val ((part, srcStart), mapping) = perPart(i)

        if offset < acc + Primitive.length(part) && srcStart > 0 then
          val inPart = offset - acc
          val endIn = (inPart + length.max(1)).min(Primitive.length(part))
          val rawStart = (srcStart + mapping(inPart)).max(srcStart)
          val rawEnd = (srcStart + mapping(endIn)).max(rawStart + 1)
          return macroPos.span(rawStart, rawEnd)

        acc += Primitive.length(part) + 1
        i += 1

      macroPos

    def rethrow[result](block: => result): result =
      try block
      catch case error: Sh.Error => halt(error.detail, position(error.offset, 1))

    // The literal is tokenized once, here, with a character which appears nowhere in it standing
    // for each substitution. The arguments which result are the command's, and say where in
    // them each substitution goes, so the code which is made constructs the command: nothing is
    // tokenized when it runs.
    val marker: Char =
      scala.Iterator.range(0xe000, 0xf900).map(_.toChar).find: char =>
        parts.forall(Primitive.indexOf(_, char) < 0)

      . getOrElse(halt(m"the command uses every private-use character"))

    // The words in which a quotation was opened: such a word is an argument even if it turns
    // out to be empty, which a word made only of a substitution of no parameters is not.
    var quoted: sci.Set[Int] = sci.Set()

    def tokenize(state: Sh.State, part: String): Sh.State =
      var current = state
      var index = 0

      while index < Primitive.length(part) do
        val before = current.current
        current = rethrow(Sh.Runtime.parse(current, Primitive.charAt(part, index).tt))

        if current.current != before &&
          (current.current == Sh.Context.Quotes1 || current.current == Sh.Context.Quotes2)
        then quoted = quoted + (current.arguments.length - 1)

        index += 1

      current

    var checkState = tokenize(rethrow(Sh.Runtime.initial), parts.head)

    // Each substitution's parameters, and whether it stands within a quotation.
    var holes: List[(Term of Sh.Parameters, Boolean)] = Nil
    var i = 0

    while i < insertionTerms.length do
      val head = insertionTerms(i)
      val nextPart = parts(i + 1)

      head.absolve match
        case '{$value: tpe} =>
          val typeclass: Term of (? <: Insertion[Sh.Parameters, tpe]) =
            Term.summon[Insertion[Sh.Parameters, tpe]].or:
              // The type as it would be written, not the singleton type of the `val` it is.
              val name: String = Type[tpe].widen.dealias.symbol.lay("")(_.name)

              val shown: String =
                if Primitive.isEmpty(name) || Primitive.contains(name, "$")
                then Type[tpe].widen.show
                else name

              val article =
                if Primitive.indexOf("AEIOUaeiou", Primitive.charAt(shown, 0)) >= 0
                then "an"
                else "a"

              halt
                ( m"""
                    ${article} ${shown} cannot be substituted into a command: its type needs an
                    instance of `Parameterizable`, which gives the text of a parameter
                  """,
                  head.position )

          val inQuotes =
            checkState.current == Sh.Context.Quotes1 || checkState.current == Sh.Context.Quotes2

          val embedded: Term of Sh.Parameters = '{$typeclass.embed($value)}
          holes = holes :+ (embedded, inQuotes)

          checkState =
            rethrow(Sh.Runtime.insert(checkState, Sh.Parameters(marker.tt)))

          checkState = tokenize(checkState, nextPart)

      i += 1

    val arguments: List[String] = rethrow(Sh.Runtime.complete(checkState)).arguments.toList

    // A word of the command: the literal text and the substitutions which make up one argument,
    // or, where a substitution outside a quotation gives several parameters, several.
    var next = 0

    val words: List[(Boolean, Term of Text, Term of sci.List[Text])] =
      arguments.zipWithIndex.map: (argument, index) =>
        var spread = false
        var text: Term of String = '{""}
        var pieces: List[Term of sci.List[Text]] = Nil
        var start = 0

        def literal(end: Int): Unit = if end > start then
          val part = Primitive.substring(argument, start, end)
          text = '{$text+${Term(part)}}
          pieces = pieces :+ '{sci.List(${Term(part)})}

        var position = Primitive.indexOf(argument, marker)

        while position >= 0 do
          literal(position)
          val (parameters, inQuotes) = holes(next)
          next += 1

          if inQuotes then
            text = '{$text+Sh.Runtime.quoted($parameters)}
            pieces = pieces :+ '{sci.List(Sh.Runtime.quoted($parameters))}
          else
            spread = true
            pieces = pieces :+ '{$parameters.params.toList}

          start = position + 1
          position = Primitive.indexOf(argument, marker, start)

        literal(Primitive.length(argument))
        if quoted.contains(index) then pieces = pieces :+ '{sci.List("")}

        val word: Term of Text =
          if Primitive.indexOf(argument, marker) < 0 then Term(argument) else text

        val pieces2: Term of sci.List[Text] =
          '{Sh.Runtime.word(${Expr.ofList(pieces.map(_.expr))})}

        (spread, word, pieces2)

    val command: Term of Command =
      if words.exists(_(0)) then '{Sh.Runtime.command(${Expr.ofList(words.map(_(2).expr))})}
      else '{Command(${Term.variadic(words.map(_(1)).to(proscenium.List))}*)}

    val executable = Type.Constant(Primitive.split(parts.head, " ").head.nn)

    Type.Refinement(Type[Command], "Exec", executable).absolve match
      case '[type commandType <: Command; commandType] =>
        '{Universal.cast[commandType]($command)}
