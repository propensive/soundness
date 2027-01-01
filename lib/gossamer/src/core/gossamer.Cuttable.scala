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

import java.util.regex.*

import scala.collection.immutable as sci
import scala.language.experimental.pureFunctions

import anticipation.*
import denominative.*
import kaleidoscope.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*

object Cuttable:
  given textualText: [textual: {Textual, Countable}] => textual is Cuttable by Text =
    (text, delimiter, limit) =>
      val dLength = delimiter.length

      @tailrec
      def recur(start: Ordinal, results: List[textual]): List[textual] =
        textual.indexOf(text, delimiter, start)
        . lay(text.segment(start till text.length.z) :: results):
            index => recur(index + dLength, text.segment(start till index) :: results)

      recur(Prim, Nil).reverse

  given textualRegex: [textual: {Textual, Countable}, form]
  =>  textual is Cuttable by (Regex in form) =
    (text, regex, limit) =>
      val string = textual.text(text)
      val matcher = Pattern.compile(regex.pattern).nn.matcher(string).nn

      // The pieces *between* matches, with the text after the last match as the final piece
      // (so there is always at least one, the invariant `cut` relies on). A zero-width match at
      // the cursor is not a cut, or the scan would never advance.
      @tailrec
      def recur(start: Ordinal, results: List[textual]): List[textual] =
        if matcher.find(start.n0) && matcher.end > start.n0
        then recur(matcher.end.z, text.segment(start till matcher.start.z) :: results)
        else text.segment(start till text.length.z) :: results

      recur(Prim, Nil).reverse

  // A manual `indexOf` scan rather than `String.split(Pattern.quote(…))`: splitting on a literal
  // delimiter needs no regex, and the scala-wasm javalib's regex engine traps at runtime
  // (`allocation size too large`), so the regex form made any wasm-reachable `Text.cut` unusable.
  // Matches `String.split`'s positive-limit semantics (trailing empties kept).
  given textText: Text is Cuttable by Text = (text, delimiter, limit) =>
    val string = text
    val delim = delimiter
    val dLength = delim.length

    if dLength == 0 || limit == 1 then List(text) else
      val buffer = sci.List.newBuilder[Text]
      var start = 0
      var count = 1
      var index = Primitive.indexOf(string, delim, start)

      while index >= 0 && count < limit do
        buffer += Primitive.substring(string, start, index)
        start = index + dLength
        count += 1
        index = Primitive.indexOf(string, delim, start)

      buffer += Primitive.substring(string, start)
      buffer.result().to(List)

  // ASCII text is cut by scanning its bytes, a single-character delimiter being compared with
  // each byte directly, where the generic instance above would make an `Optional` of every
  // place it finds. The limit is the greatest number of pieces, as it is for `Text`.
  given asciiText: Ascii is Cuttable by Text = (ascii, delimiter, limit) =>
    val textual = Ascii.textual
    val size = textual.length(ascii)
    val gap = delimiter.length
    val single = gap == 1 && Textual.text.access(delimiter, Prim) < 128
    val byte: Byte = if single then Textual.text.access(delimiter, Prim).toByte else 0

    @tailrec
    def scan(index: Int): Int =
      if index >= size then -1 else if textual.access(ascii, index.z) == byte then index
      else scan(index + 1)

    def find(start: Int): Int =
      if single then scan(start) else textual.indexOf(ascii, delimiter, start.z).lay(-1)(_.n0)

    if gap == 0 || limit == 1 then List(ascii) else
      val buffer = sci.List.newBuilder[Ascii]

      @tailrec
      def recur(start: Int, count: Int): Unit =
        val index = if count < limit then find(start) else -1

        if index < 0 then buffer += textual.segment(ascii, start.z till size.z) else
          buffer += textual.segment(ascii, start.z till index.z)
          recur(index + gap, count + 1)

      recur(0, 1)
      buffer.result().to(List)

  given textRegex: [form] => Text is Cuttable by (Regex in form) = (text, regex, limit) =>
    Primitive.split(text, regex.pattern, limit).iterator.map(_.nn).to(List)

  given textualText: [textual] => (cuttable: textual is Cuttable by Text)
  =>  textual is Cuttable by Char =

    (text, delimiter, limit) => cuttable.cut(text, delimiter.tt, limit)

trait Cuttable extends Typeclass.Pure, Operable:
  def cut(value: Self, delimiter: Operand, limit: Int): List[Self]
