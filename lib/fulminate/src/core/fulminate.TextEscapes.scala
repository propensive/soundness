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

import scala.annotation.*

import anticipation.*

object TextEscapes:
  import errorDiagnostics.stackTracesDiagnostics


  def standardEscape(text: Text, cur: Int, esc: Boolean)
  :   (Int, Int, Boolean) throws TextEscapes.Error =

    Primitive.charAt(text, cur) match
      case '\\' if !esc => (-1, cur + 1, true)
      case '\\'         => ('\\', cur + 1, false)
      case 'n' if esc   => ('\n', cur + 1, false)
      case 'r' if esc   => ('\r', cur + 1, false)
      case 'f' if esc   => ('\f', cur + 1, false)
      case 'b' if esc   => ('\b', cur + 1, false)
      case 't' if esc   => ('\t', cur + 1, false)
      case 'u' if esc   => (parseUnicode(text.stdlib.slice(cur + 1, cur + 5)), cur + 5, false)
      case 'e' if esc   => ('\u001b', cur + 1, false)
      case '"' if esc   => ('"', cur + 1, false)
      case '\'' if esc  => ('\'', cur + 1, false)

      case ch if esc =>
        throw TextEscapes.Error
          ( Message
              ( List("the character ", " should not be escaped"),
                List(Message(ch.tt)) ) )

      case ch =>
        (ch, cur + 1, false)


  private def parseUnicode(chars: String): Char throws TextEscapes.Error =
    if Primitive.length(chars) < 4
    then throw TextEscapes.Error(Message("the unicode escape is incomplete"))
    else Integer.parseInt(chars, 16).toChar

  def escape(text: Text): Text throws TextEscapes.Error =
    val buffer: TextBuilder^ = TextBuilder()

    @tailrec
    def recur(cur: Int = 0, esc: Boolean): Unit =
      if cur < Primitive.length(text) then
        val (char, index, escape) = standardEscape(text, cur, esc)
        if char >= 0 then buffer.append(char.toChar)
        recur(index, escape)
      else if esc
      then
        throw TextEscapes.Error(Message("the final character cannot be an escape"))

    recur(0, false)

    buffer()

  // TextEscapes.Error → TextEscapes.Error
  case class Error(initMessage: Message)(using Diagnostics)
  extends fulminate.Error(15, 2, 0)(initMessage) derives Discernible
