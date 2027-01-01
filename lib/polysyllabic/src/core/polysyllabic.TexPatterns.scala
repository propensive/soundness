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
package polysyllabic

import anticipation.*
import distillate.*
import hieroglyph.*
import vacuous.*

private[polysyllabic] object TexPatterns:
  case class File
    ( patterns:   Array[Text]^{},
      exceptions: Array[Text]^{},
      leftMin:    Int,
      rightMin:   Int )

  // Decode one TeX hyphenation pattern. `hy3ph` ↦ (`hyph`, [0,0,3,0,0]). Digits
  // sit between letters; missing digits are 0. The score array has one slot per
  // inter-letter gap including the before-first and after-last positions, so it
  // is always one longer than the letter count. `.`-anchored patterns keep the
  // `.` as a sentinel letter in the key (the algorithm pads its input the same
  // way).
  def parsePattern(raw: Text): (Text, Array[Byte]^{}) =
    val s = raw
    val n = Primitive.length(s)
    var letterCount = 0
    var i = 0

    while i < n do
      if !Primitive.charAt(s, i).digit then letterCount += 1
      i += 1

    val scores = Array.allocate[Byte](letterCount + 1)
    val letters = TextBuilder(letterCount)
    var letterIndex = 0
    i = 0

    while i < n do
      val c = Primitive.charAt(s, i)

      if c.digit then scores(letterIndex) = (c - '0').toByte
      else
        letters.append(c)
        letterIndex += 1

      i += 1

    (letters(), Array.freeze(scores))

  // Decode one TeX exception entry. `as-so-ciate` ↦ (`associate`, [2, 4]).
  // The break offsets count letter positions in the dehyphenated word.
  def parseException(raw: Text): (Text, Array[Int]^{}) =
    val s = raw
    val n = Primitive.length(s)
    val letters = TextBuilder(n)
    val breaks = Array.allocate[Int](n)
    var count = 0
    var i = 0

    while i < n do
      val c = Primitive.charAt(s, i)

      if c == '-' then
        breaks(count) = letters.length
        count += 1
      else
        letters.append(c)

      i += 1

    val exact = Array.allocate[Int](count)
    exact.place(breaks, 0, 0, count)
    (letters(), Array.freeze(exact))

  // Strip `%`-to-end-of-line comments from a TeX file. Backslash-escaped
  // percents are not used in hyphenation pattern files, so a naive scan
  // suffices.
  private def stripComments(text: Text): String =
    val s = text
    val out = TextBuilder(Primitive.length(s))
    var i = 0

    while i < Primitive.length(s) do
      val c = Primitive.charAt(s, i)

      if c == '%' then
        while i < Primitive.length(s) && Primitive.charAt(s, i) != '\n' do i += 1
      else
        out.append(c)
        i += 1

    out()

  // Find `\directive{ … }` and return the whitespace-separated tokens of its
  // body. Returns an empty array if the directive is absent.
  private def block(content: String, directive: String): Array[Text]^{} =
    val marker = directive + "{"
    val start = Primitive.indexOf(content, marker)

    if start < 0 then Array.empty[Text] else
      val bodyStart = start + Primitive.length(marker)
      val bodyEnd = Primitive.indexOf(content, '}', bodyStart)

      if bodyEnd < 0 then Array.empty[Text] else
        val body = Primitive.substring(content, bodyStart, bodyEnd)

        val tokens =
          Primitive.split(body, "\\s+").iterator.map(_.nn).filter(Primitive.length(_) > 0)
        // `Array.from`, not `Array.from()`: the conversion route mints a fresh `any.rd` which
        // cannot meet the expected `^{}`; `from` is the capture-precise constructor.
        Array.from(tokens)

  // Look for `\directive=N` or `\directive N`, returning N if found.
  private def intValue(content: String, directive: String): Optional[Int] =
    val idx = Primitive.indexOf(content, directive)

    if idx < 0 then Unset else
      var i = idx + Primitive.length(directive)
      while i < Primitive.length(content) &&
        (Primitive.charAt(content, i) == ' ' || Primitive.charAt(content, i) == '=')
      do i += 1
      val start = i
      while i < Primitive.length(content) && Primitive.charAt(content, i).digit do i += 1

      Numerals.int(Primitive.substring(content, start, i))(Unset)

  // Parse a hyphenation pattern file in the TeX wire format. Recognises
  // `\patterns{…}`, `\hyphenation{…}`, and optional `\lefthyphenmin`/
  // `\righthyphenmin` directives. Falls back to English minima (2/3) when the
  // file has no directives — the convention for hyph-utf8 files that embed the
  // minima in YAML comments instead.
  def parseFile(content: Text): File =
    val stripped = stripComments(content)

    File
      ( patterns   = block(stripped, "\\patterns"),
        exceptions = block(stripped, "\\hyphenation"),
        leftMin    = intValue(stripped, "\\lefthyphenmin").or(2),
        rightMin   = intValue(stripped, "\\righthyphenmin").or(3) )
