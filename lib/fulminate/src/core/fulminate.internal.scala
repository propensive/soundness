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
package fulminate

import scala.compiletime.*
import scala.quoted.Quotes

import anticipation.*
import gigantism.*
import murmuration.*
import prepositional.*
import symbolism.*

object internal:
  opaque type Diagnostics = Boolean

  object Diagnostics:
    val capture: Diagnostics = true
    val omit: Diagnostics = false

  extension (diagnostics: Diagnostics) def captureStack: Boolean = diagnostics

  transparent inline def mSubMessages[param](inline subs: param): List[Message] =
    inline subs.asMatchable match
      case tuple: Tuple =>
        Message[tuple.type](tuple, scala.collection.immutable.Nil)

      case other =>
        import unsafeExceptions.canThrowAny
        List(infer[(? >: other.type) is Communicable].message(other))

  def mMacro[param: Lucid](context: Term of StringContext, subs: Term of param): Macro[Message] =
    // Fulminate is beneath its own `m""` interpolator, and beneath Vacuous, whose operations on
    // an `Optional` report through it: so an error here is a `Message` made by hand, and an
    // absent value is matched on.
    def fail(text: String): Nothing = halt(Message(text))

    val parts: List[String] = context.value match
      case context: StringContext => context.parts.to(List)
      case _                      => fail("the interpolated string is not a literal")

    def parseUnicode(part: String, current: Int): Char =
      if current + 4 > Primitive.length(part)
      then fail("the unicode escape is incomplete")
      else
        // Four digits, each one `parseInt` reads, cannot fail to parse or overflow.
        val seq = Primitive.substring(part, current, current + 4)

        if seq.stdlib.forall(Character.digit(_, 16) >= 0) then Integer.parseInt(seq, 16).toChar
        else fail(s"invalid unicode escape: \\u$seq")

    def decodeEscape(char: Char): Char = char match
      case 'n'   => '\n'
      case 'r'   => '\r'
      case 'f'   => '\f'
      case 'b'   => '\b'
      case 't'   => '\t'
      case 'e'   => '\u001b'
      case '\\'  => '\\'
      case '"'   => '"'
      case '\''  => '\''
      case other => fail(s"the character $other should not be escaped")

    def decode(segment: String): String =
      def loop(current: Int, accumulator: String): String =
        if current >= Primitive.length(segment)
        then accumulator
        else Primitive.charAt(segment, current) match
          case '\\' =>
            if current + 1 >= Primitive.length(segment)
            then fail("the final character of an m\"\" part cannot be an escape")
            else Primitive.charAt(segment, current + 1) match
              case 'u'  => loop(current + 6, accumulator + parseUnicode(segment, current + 2))
              case char => loop(current + 2, accumulator + decodeEscape(char))

          case char =>
            loop(current + 1, accumulator + char)

      loop(0, "")

    val groups: List[String] =
      Primitive.split(List.iterator(parts).mkString("\u0000"), "`", -1).map(_.nn).iterator.to(List)

    if List.size(groups)%2 == 0 then fail("the m\"\" interpolator has an unmatched backtick")

    // Hoisted from the `map` below: a quote (with its implicit `ToExpr` search) inside a
    // combinator lambda in a macro risks the `wildApprox` crash.
    def liftText(text: String): Term of Text = Term(text)

    // A message is its texts and, between them, the messages substituted into it. The texts are
    // written as one string, which `Message.joined` takes apart: a list of them made here is
    // most of a kilobyte of JavaScript at every `m""`, and Soundness has thousands (#2815). A
    // text which has a null character of its own, as only an escape can give it, cannot be
    // joined to others by one, and is written in a list.
    //
    // `Term.list` splices `List.from` inside the quote, not a conversion: the Factory
    // route mints a fresh capture in the *generated* code, which `Message`'s pure fields
    // then reject at every `m""` call site.
    def toMessage(texts: List[String], messages: List[Term of Message]): Term of Message =
      val joined: Term of String = Term(List.iterator(texts).mkString("\u0000"))

      if texts.exists(Primitive.indexOf(_, '\u0000') >= 0) then
        val textsTerm: Term of List[Text] = Term.list[Text](texts.map(liftText))
        '{Message($textsTerm, ${Term.list[Message](messages)})}
      else messages.absolve match
        case Nil                    => '{Message.joined($joined)}
        case one :: Nil             => '{Message.joined($joined, $one)}
        case one :: two :: Nil      => '{Message.joined($joined, $one, $two)}
        case _                      => '{Message.joined($joined, ${Term.list[Message](messages)})}


    def sequence(group: String, startIndex: Int, subListRef: Term of List[Message])
    :   (List[String], List[Term of Message], Int) =

      val segments = Primitive.split(group, "\u0000", -1).map(_.nn).iterator.to(List)
      val count = List.size(segments)

      // Hoisted for the same `wildApprox` reason as `liftText` above.
      def substitution(index: Int): Term of Message = '{List.at($subListRef, ${Term(index)})}

      val messages: List[Term of Message] =
        List.range(0, count - 1).map: index => substitution(startIndex + index)

      (segments.map(decode), messages, startIndex + count - 1)


    def assemble(subListRef: Term of List[Message]): Term of Message =
      val indexed: List[(String, Int)] = groups.zip(List.range(0, List.size(groups)))

      val (texts, messages, _) =
        indexed.fold((List[String](), List[Term of Message](), 0)):
          case ((texts, messages, index), (group, i)) =>
            val (texts2, messages2, nextIndex) = sequence(group, index, subListRef)

            // A group between backticks is a message of its own, substituted as one.
            if i%2 == 0
            then (texts + texts2, messages + messages2, nextIndex)
            else
              ( texts,
                messages + List(toMessage(texts2, messages2)),
                nextIndex )

      toMessage(texts, messages)

    assemble('{mSubMessages[param]($subs)})
