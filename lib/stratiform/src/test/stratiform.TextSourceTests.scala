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
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package stratiform

import soundness.*

import strategies.throwUnsafely

// TEL read from text, with no codepage in scope anywhere in this file: TEL is UTF-8 by
// definition, so a source of characters is read without one being chosen (#2709). The rows are
// those of #2763: positions on a tabulated row are code-point offsets (§16.1, §16.2), however
// many bytes encode the characters before them.
object TextSourceTests extends Suite("tel-text", m"Stratiform text-source tests"):
  case class Player(name: Text, part: Text) derives Discernible

  private def reason(source: Text): Tel.Error.Reason = capture[Tel.Error](source.read[Tel]).reason
  private def span(source: Text): Span = capture[Tel.Error](source.read[Tel]).span

  def run(): Unit =
    suite(m"Reading text without a codepage"):
      test(m"a document is read from text"):
        t"greeting hello\n".read[Tel].show
      . assert(_ == t"greeting hello\n")

      test(m"characters outside ASCII survive the reading"):
        t"greeting «salut, Cléopâtre» 🎭\n".read[Tel].show
      . assert(_ == t"greeting «salut, Cléopâtre» 🎭\n")

      test(m"a derived value is read from text"):
        t"name Portia\npart heiress\n".read[Player in Tel]
      . assert(_ == Player(t"Portia", t"heiress"))

      test(m"every document of a source is read from text"):
        t"greeting hello\n##\ngreeting adieu\n".read[List[Tel]].map(_.show)
      . assert(_ == List(t"greeting hello", t"greeting adieu\n"))

      test(m"the documents of a source are read lazily from text"):
        t"greeting hello\n##\ngreeting adieu\n".read[Chain[Tel]].to[List].map(_.show)
      . assert(_ == List(t"greeting hello", t"greeting adieu\n"))

      test(m"a chain of text is read as one document"):
        Chain(t"greeting ", t"hello\n").read[Tel].show
      . assert(_ == t"greeting hello\n")

    suite(m"Tabulation positions are code points"):
      test(m"an ASCII row aligned to its markers is read"):
        t"# word      # gender\nnoun cafe   m\nnoun the    m\n".read[Tel].show
      . assert(_ == t"# word      # gender\nnoun cafe   m\nnoun the    m\n")

      test(m"a row aligned by code point is read"):
        t"# word      # gender\nnoun café   m\nnoun thé    m\n".read[Tel].show
      . assert(_ == t"# word      # gender\nnoun café   m\nnoun thé    m\n")

      test(m"a row aligned by byte is rejected"):
        reason(t"# word      # gender\nnoun café  m\nnoun thé   m\n")
      . assert(_ == Tel.Error.Reason.HardSpaceWrongPosition)

      test(m"the rejected run is reported in code-point columns"):
        span(t"# word      # gender\nnoun café  m\n")
      . assert(_ == Tel.Error.spanAt(2, 10, 2))

      test(m"a row is aligned by code point past a character outside the basic plane"):
        t"# word      # gender\nmask 🎭      m\n".read[Tel].show
      . assert(_ == t"# word      # gender\nmask 🎭      m\n")

      test(m"a heading outside ASCII is one position for each character"):
        t"# rôle      # âge\nPortia      26\n".read[Tel].show
      . assert(_ == t"# rôle      # âge\nPortia      26\n")

      test(m"a row aligned to the bytes of its headings is rejected"):
        reason(t"# rôle      # âge\nPortia       26\n")
      . assert(_ == Tel.Error.Reason.HardSpaceWrongPosition)

      test(m"a value which fills its column in code points is not too wide"):
        t"# a     # b     # c\nx       éééééé  z\n".read[Tel].show
      . assert(_ == t"# a     # b     # c\nx       éééééé  z\n")

      test(m"a value reaching the separator in code points is too wide"):
        reason(t"# a     # b     # c\nx       ééééééé z\n")
      . assert(_ == Tel.Error.Reason.ColumnValueTooWide)

      test(m"a heading outside the basic plane keeps the next marker's offset when written"):
        t"# 🎭 mask    # part\nPortia      heiress\n".read[Tel].show
      . assert(_ == t"# 🎭 mask    # part\nPortia      heiress\n")

      test(m"an error after characters outside ASCII is at its code-point column"):
        span(t"rôle Cléopâtre \n")
      . assert(_ == Tel.Error.spanAt(1, 15, 1))
