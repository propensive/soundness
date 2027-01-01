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

import scala.annotation.targetName
import scala.compiletime.*

import anticipation.*
import symbolism.*

object Message:
  def apply(value: Text): Message = Message(List(value))

  // A line with the spaces at each end removed, and each run of whitespace within it made a
  // single space. Only the space itself is removed at the ends: a run there which holds a tab,
  // or any other whitespace, leaves one space.
  private[fulminate] def collapse(line: String): String =
    val builder: java.lang.StringBuilder = java.lang.StringBuilder(Primitive.length(line))
    var gap: Boolean = false
    var hard: Boolean = false

    line.stdlib.foreach: char =>
      if char == ' ' then gap = true
      else if char == '\t' || char == '\n' || char == '\u000b' || char == '\f' || char == '\r'
      then
        gap = true
        hard = true
      else
        if gap && (hard || builder.length > 0) then builder.append(' ')
        gap = false
        hard = false
        builder.append(char)

    if gap && hard then builder.append(' ')
    String(builder)

  // In `Message`'s own companion (not `Communicable`'s) so it is in implicit scope when resolving
  // `Message is Transcribable to carrier` — letting `Loggable.fanOut` log a bare `Message`.
  given communicable: Message is Communicable = identity(_)

  // A message made of its texts, joined by null characters, and of the messages between them:
  // what `m""` expands to, and nothing else should call. Each is a small call and not the
  // making of two lists, and those for no message, one and two need no list at all.
  private def pieces(joined: String, end: Int, done: List[Text]): List[Text] =
    val index = Primitive.lastIndexOf(joined, '\u0000', end - 1)
    val piece = Primitive.substring(joined, index + 1, end)
    if index < 0 then piece :: done else pieces(joined, index, piece :: done)

  def joined(text: String, messages: List[Message]): Message =
    Message(pieces(text, Primitive.length(text), Nil), messages)

  def joined(text: String): Message = joined(text, Nil)
  def joined(text: String, one: Message): Message = joined(text, one :: Nil)

  def joined(text: String, one: Message, two: Message): Message =
    joined(text, one :: two :: Nil)

  // The accumulator is `sci.List` internally: inline proxies are judged by their underlying
  // type, so an opaque-typed accumulator dealiases mid-expansion and fails to recombine.
  transparent inline def apply[tuple <: Tuple]
    ( inline messages: tuple, done: scala.collection.immutable.List[Message] )
  :   List[Message] =

    fields[tuple](messages, 0, done)

  // The fields are read by their positions, which the type gives, and not by taking the tuple
  // apart with `*:`: that pattern goes through `scala.runtime.Tuples`, which makes a tuple of
  // any size, and so links every one of `Tuple1` to `Tuple22` into a Scala.js or Scala Native
  // program (120 KB of one, #2815).
  transparent inline def fields[tuple <: Tuple]
    ( product: scala.Product, index: Int, done: scala.collection.immutable.List[Message] )
  :   List[Message] =

    inline erasedValue[tuple] match
      case _: (message *: tail) =>
        val message2 = Universal.cast[message](product.productElement(index))
        val communicable = infer[(? >: message) is Communicable]
        fields[tail](product, index + 1, communicable.message(message2) :: done)

      case _ =>
        done.reverse.to(List)


case class Message(texts: List[Text], messages: List[Message] = Nil) derives Discernible:
  @targetName("append")
  infix def + (right: Message): Message =
    // A message has a text more than it has messages, so neither has none: the last of
    // these is joined to the first of those.
    def bridge(left: List[Text]): List[Text] = left.absolve match
      case last :: Nil =>
        right.texts.absolve match
          case first :: rest => (last + first) :: rest

      case head :: tail =>
        head :: bridge(tail)

    Message(bridge(texts), messages + right.messages)

  def segments: List[Text | Message] =
    def recur(parts: List[Text], messages: List[Message]): List[Text | Message] =
      (parts, messages).absolve match
        case (head :: tail, message :: rest) => message :: head :: recur(tail, rest)
        case (Nil, _)                        => Nil

    texts.absolve match
      case first :: rest => first :: recur(rest, messages)

  def fold[render](initial: render)(append: (render, Text, Int) => render): render =
    def recur(done: render, textTodo: List[Text], messagesTodo: List[Message], level: Int): render =
      (textTodo, messagesTodo).absolve match
        case (text :: _, Nil) =>
          append(done, text, level)

        case (text :: texts, sub :: messages) =>
          val prefix = recur(append(done, text, level), sub.texts, sub.messages, level + 1)
          recur(prefix, texts, messages, level)

    recur(initial, texts, messages, 0)

  def text: Text = unwrap(fold[String]("") { (acc, next, level) => acc+next })

  def colorText: Text = unwrap:
    val esc = 27.toChar

    fold[String](""): (acc, next, level) =>
      if Primitive.isEmpty(next) then acc else level match
        case 0 => acc+next
        case 1 => s"$acc$esc[3m$next$esc[0m"
        case _ => s"$acc$esc[3m$esc[1m$next$esc[0m"

  // Joins the lines of a message into paragraphs: a line break becomes a space, and a blank
  // line a line break. No regular expression is used, since a single `replaceAll` or `split`
  // links the whole of `java.util.regex` into a Scala.js or Scala Native program.
  def unwrap(string: String): Text =
    val buffer: TextBuilder^ = TextBuilder()

    def breaks(count: Int): Unit = if count > 0 then
      buffer.append("\n")
      breaks(count - 1)

    // `blanks` counts the empty lines since the last one written: they are written only when
    // another line follows, so that empty lines at the end are dropped, and a message with no
    // text at all is the empty text.
    def recur(start: Int, blanks: Int): Text =
      if start > Primitive.length(string) then buffer() else
        val index = Primitive.indexOf(string, '\n', start)
        val end = if index < 0 then Primitive.length(string) else index

        if end == start then recur(end + 1, blanks + 1) else
          val line = Primitive.substring(string, start, end)
          breaks(blanks)

          if line.stdlib.forall(_.isWhitespace) then buffer.append("\n") else
            if !buffer.nil then buffer.append(" ")
            buffer.append(Message.collapse(line))

          recur(end + 1, 0)

    recur(0, 0)
