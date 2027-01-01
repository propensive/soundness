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
package hieroglyph

import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*
import symbolism.*
import vacuous.*

object internal:
  opaque type CharRange = Long

  object CharRange:
    def apply(from: Int, to: Int): CharRange = (from.toLong << 32) + to.toLong
    def apply(char: Char): CharRange = (char.toLong << 32) + char.toInt
    def apply(char: Int): CharRange = (char.toLong << 32) + char

    given textualizable: CharRange is Textualizable = range => "${range.from}..${range.to}"

    // In the companion, so it resolves through implicit scope with no import: the ranges are
    // ordered as the `Long`s they are, which is by their first codepoint.
    given comparable: CharRange is Comparable = Comparable.long

  extension (range: CharRange)
    def from: Int = (range >> 32).toInt

    def to: Int = range.toInt
    def contains(char: Char): Boolean = char.toInt >= from && char.toInt <= to

  def encoding(context0: Term of StringContext): Macro[Encoding] =
    val context: StringContext = context0.value.or(halt(m"the encoding is not a literal"))

    Encoding.unapply(context.parts.head) match
      case None => halt(35, 2, m"the encoding ${context.parts.head} was not available")

      case Some(encoding) =>
        if !encoding.charset.isRegistered
        then warn
          ( m"""
              the encoding ${Text(encoding.charset.displayName.nn)} is not an IANA-registered
              encoding, and may not be universally available
            """ )

        val name = Primitive.toLowerCase(context.parts.head)

        if encoding.charset == java.nio.charset.StandardCharsets.UTF_8 then '{Encoding.Utf8}
        else if encoding.charset == java.nio.charset.StandardCharsets.US_ASCII
        then '{Encoding.Ascii}
        else if encoding.charset == java.nio.charset.StandardCharsets.ISO_8859_1
        then '{Encoding.Latin1}
        else if encoding.charset.canEncode then '{Encoding.codec(${Term(name)})}
        else '{Encoding.decodeOnlyCodec(${Term(name)})}

  def char(context: Term of StringContext): Macro[Char | Text] =
    val name: Text =
      Primitive.toUpperCase
        ( context.value.or(halt(m"the character name is not a literal")).parts.head )

    Unicode(name) match
      case char: Char => Term(char)
      case text: Text => Term(text)
      case _          => halt(35, 3, m"the unicode character $name does not exist")
