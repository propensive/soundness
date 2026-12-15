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
package punctuation

import soundness.*

import strategies.throwUnsafely

import htmlDoms.whatwg
import proscenium.dysasymptotics.linearSize

// The suite's own classloader: under fume the suite (and its `mdspec.json` resource) lives in
// an isolating classloader, not the system one.
given testClassloader: Classloader = Classloader[Tests.type]

object Tests extends Suite("markdown", m"Punctuation tests"):
  def run(): Unit =
    case class Testcase
      ( markdown:   Text,
        html:       Text,
        example:    Int,
        start_line: Int,
        end_line:   Int,
        section:    Text )

    // The examples the serializer does not yet write so that they read back the same, at any
    // width; and those which a narrow width breaks besides.
    val unstable: Set[Int] =
      Set
        (
          9, 14, 20, 23, 33, 39, 40, 61, 70, 76, 81, 82, 87, 93, 95, 106, 126, 130, 138, 144, 146,
          192, 193, 194, 195, 196, 198, 200, 201, 202, 203, 204, 205, 206, 208, 210, 214, 215,
          216, 217, 237, 238, 280, 281, 282, 283, 284, 294, 296, 300, 301, 307, 312, 315, 317,
          319, 320, 321, 323, 331, 334, 461, 463, 527, 528, 529, 530, 531, 532, 533, 534, 535,
          536, 537, 538, 539, 540, 541, 542, 543, 544, 545, 549, 550, 553, 554, 555, 556, 557,
          558, 559, 560, 561, 562, 563, 564, 565, 566, 567, 568, 569, 570, 571, 573, 576, 577,
          582, 583, 584, 585, 586, 587, 588, 589, 591, 592, 593, 603 )

    val narrow: Set[Int] =
      Set
        (
          13, 28, 158, 169, 170, 182, 209, 304, 305, 342, 420, 421, 434, 435, 508, 518, 519, 524,
          548, 579, 590, 602, 608, 617, 620, 622, 625, 627, 628, 630 )

    cp"/punctuation/mdspec.json"
    . read[Json]
    . as[List[Testcase]]
    . group(_.section)
    . filter(_(0) != "HTML blocks")
    . each: (section, cases) =>
        suite(section.communicate):
          cases.each: testcase =>
            safely(testcase.html.read[Html of whatwg.Flow]).let: html =>
              if !Set(308, 309, 475, 598, 605).has(testcase.example) then
                test(m"Commonmark test case ${testcase.example}"):
                  Parser.parse(testcase.markdown).html.show
                . assert(_ == html.show)

                test(m"Commonmark test case ${testcase.example}, streamed in single chars"):
                  Parser.parse(Iterator.from(testcase.markdown.s.grouped(1).map(_.tt)).stream).html
                  . show
                . assert(_ == html.show)

    suite(m"Streaming reads"):
      test(m"markdown reads from a fragmented stream through the Aggregable given"):
        val md = t"# Title\n\nA [link][ref] here.\n\n[ref]: https://example.org\n"

        summon[(Markdown of Layout) is Aggregable by Text]
        . accept(Iterator.from(md.s.grouped(3).map(_.tt)).stream)
        . children.size
      . assert(_ == 2)

    // A missing `Inspectable` is never a compile error — `derived` always succeeds and
    // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
    // only be held in place by asserting on the renderings themselves.
    suite(m"Native-rendering coverage"):
      test(m"punctuation's types inspect natively"):
        Inspectable.fallbacks
         ( Parser.parse(t"# Title\n\nA *word*.\n").inspect,
           Parser.parse(t"- one\n- two\n\n> quoted\n\n```scala\nval x = 1\n```\n").inspect )
      . assert(_ == Nil)

      test(m"a document inspects as its parsed tree"):
        Parser.parse(t"# Title\n").inspect
      . assert:
          _ == Text("Markdown(linkRefs:[] ╱ children:[Heading(1ˢᵗ ╱ 1 ╱ [Textual(t\"Title\")])])")

    suite(m"Serializer round-trip"):
      def roundTrip(markdown: Text): Markdown of Layout =
        Parser.parse(Parser.parse(markdown).show)

      test(m"simple heading"):
        roundTrip(t"# Title\n").children.head
      . assert:
          case Layout.Heading(_, 1, Prose.Textual(t"Title")) => true
          case _                                             => false

      test(m"emphasis and strong"):
        roundTrip(t"Hello **bold** and *em* here.\n").children.head
      . assert:
          case Layout.Paragraph(_, prose*) =>
            prose.exists:
              case Prose.Strong(_*) => true
              case _                => false
            && prose.exists:
              case Prose.Emphasis(_*) => true
              case _                  => false

          case _ => false

      test(m"fenced code block preserves content"):
        val src = t"```scala\nval x = 1\n```\n"
        val first = Parser.parse(src).children.head
        val again = Parser.parse(Parser.parse(src).show).children.head

        (first, again).match
          case (Layout.CodeBlock(_, a, b), Layout.CodeBlock(_, c, d)) => (a, b) == (c, d)
          case _                                                     => false
      . assert(_ == true)

      test(m"link with title"):
        val src = t"See [docs](https://example.org \"Docs\") here.\n"
        Parser.parse(Parser.parse(src).show).children.head
      . assert:
          case Layout.Paragraph(_, _, Prose.Link(t"https://example.org", t"Docs", _*), _*) => true
          case _                                                                          => false

      test(m"blockquote nests paragraph"):
        val src = t"> hello\n"
        Parser.parse(Parser.parse(src).show).children.head
      . assert:
          case Layout.BlockQuote(_, Layout.Paragraph(_, Prose.Textual(t"hello"))) => true
          case _                                                                  => false

      test(m"bullet list with two items"):
        val src = t"- one\n- two\n"
        Parser.parse(Parser.parse(src).show).children.head
      . assert:
          case Layout.BulletList(_, true, items*) if items.size == 2 => true
          case _                                                     => false

      test(m"ordered list with two items"):
        val src = t"1. one\n2. two\n"
        Parser.parse(Parser.parse(src).show).children.head
      . assert:
          case Layout.OrderedList(_, 1, true, _, items*) if items.size == 2 => true
          case _                                                            => false

      // An inline construct which opens a paragraph or a heading is not the start of a block,
      // and is written as it stands.
      test(m"a paragraph may open with emphasis"):
        Parser.parse(t"*Exit* pursued by a bear.\n").show
      . assert(_ == t"*Exit* pursued by a bear.\n")

      test(m"a paragraph may open with a code span"):
        Parser.parse(t"`exeunt` ends the scene.\n").show
      . assert(_ == t"`exeunt` ends the scene.\n")

      test(m"a heading may open with emphasis"):
        Parser.parse(t"# *Hamlet*, Prince of Denmark\n").show
      . assert(_ == t"# *Hamlet*, Prince of Denmark\n")

      test(m"a paragraph which opens with a block marker is escaped"):
        Parser.parse(t"\\# not a heading\n").show
      . assert(_ == t"\\# not a heading\n")

    // Whatever the serializer writes must read back as the document it was written from. The
    // two are compared as the HTML they render to, which leaves out the line each block began
    // on and nothing else. Every example of the specification is a document to try it on, at
    // the default width, which never wraps, and at two which do.
    suite(m"Serializer round-trip over the CommonMark examples"):
      val widths: List[Optional[Int]] = List(Unset, 20, 80)

      cp"/punctuation/mdspec.json".read[Json].as[List[Testcase]].each: testcase =>
        val document = Parser.parse(testcase.markdown)

        widths.each: width =>
          val broken = unstable.has(testcase.example) || width.or(0) == 20 && narrow.has(testcase.example)

          if !broken then
            test(m"example ${testcase.example} at width ${width.or(0)}"):
              given Markdown.Formatting = Markdown.Formatting(width)
              Parser.parse(document.show).html.show
            . assert(_ == document.html.show)

    // A block in a quote or a list item is written a line at a time, each line behind the
    // prefixes of the levels around it. These are the texts themselves, since two which read
    // back the same may still differ in where a prefix or a blank line falls.
    suite(m"Serializer nesting"):
      test(m"a quote of two paragraphs keeps its marker on the line between"):
        Parser.parse(t"> To be\n>\n> or not to be\n").show
      . assert(_ == t"> To be\n>\n> or not to be\n")

      test(m"a quote in a quote"):
        Parser.parse(t"> > Lear\n> >\n> > Fool\n").show
      . assert(_ == t"> > Lear\n> >\n> > Fool\n")

      test(m"a list item holds a quote and a code block behind its indent"):
        Parser.parse(t"- Exit\n\n  > pursued by\n\n  ```\n  a bear\n  ```\n- Enter\n").show
      . assert(_ == t"- Exit\n  \n  > pursued by\n  \n  ```\n  a bear\n  ```\n\n- Enter\n")

      test(m"a list which opens an item shares the line with its marker"):
        Parser.parse(t"1. - Rosencrantz\n   - Guildenstern\n2. Hamlet\n").show
      . assert(_ == t"1. - Rosencrantz\n   - Guildenstern\n2. Hamlet\n")

      test(m"a list in a quote"):
        Parser.parse(t"> - Goneril\n> - Regan\n>\n> Cordelia\n").show
      . assert(_ == t"> - Goneril\n> - Regan\n>\n> Cordelia\n")

      test(m"a paragraph in a quote wraps behind the marker"):
        given Markdown.Formatting = Markdown.Formatting.bounded(20)
        Parser.parse(t"> alpha beta gamma delta epsilon zeta\n").show
      . assert(_ == t"> alpha beta gamma\n> delta epsilon zeta\n")

    suite(m"Serializer wrapping"):
      def squash(text: Text): Text = text.cut(t"\n").join(t"").cut(t" ").join(t"")
      val src = t"alpha beta gamma delta epsilon zeta eta theta iota kappa"
      val document = Parser.parse(src+t"\n")

      test(m"bounded width keeps every line within the limit"):
        given Markdown.Formatting = Markdown.Formatting.bounded(20)
        val wrapped = document.show
        wrapped.cut(t"\n").filter(_ != t"").all(_.length <= 20)
      . assert(_ == true)

      test(m"wrapping actually breaks the paragraph onto several lines"):
        given Markdown.Formatting = Markdown.Formatting.bounded(20)
        val wrapped = document.show
        wrapped.cut(t"\n").filter(_ != t"").size
      . assert(_ > 1)

      test(m"wrapping preserves the words and their order"):
        given Markdown.Formatting = Markdown.Formatting.bounded(20)
        val wrapped = document.show
        squash(wrapped)
      . assert(_ == squash(src))

      test(m"the default width never wraps"):
        document.show.cut(t"\n").filter(_ != t"").size
      . assert(_ == 1)

    suite(m"Terminal renderer"):
      import hyphenations.englishHyphenation
      import termcapDefinitions.xtermTrueColorTermcap

      test(m"heading is styled and followed by a rule"):
        val md = Parser.parse(t"# Hello\n")
        md.terminal(width = 20).plain
      . assert(_.s.contains("Hello"))

      test(m"link content carries an OSC 8 escape"):
        val md = Parser.parse(t"See [home](https://example.org/) here.\n")
        md.terminal(width = 60).render(xtermTrueColorTermcap).s
      . assert(_.contains("\u001B]8;;https://example.org/"))

      test(m"long word hyphenates at width 20"):
        val md = Parser.parse(t"supercalifragilisticexpialidocious is a word.\n")
        md.terminal(width = 20).plain.s
      . assert(_.contains("‐"))

      test(m"thematic break is a horizontal rule of the requested width"):
        val md = Parser.parse(t"---\n")
        md.terminal(width = 10).plain.s
      . assert(_.contains("──────────"))

      test(m"Printable reads width from Termcap"):
        given Termcap:
          def ansi = false
          def color = ColorDepth.NoColor
          override def width = 12

        val md = Parser.parse(t"---\n")
        summon[(Markdown of Layout) is Printable].print(md, summon[Termcap]).s
      . assert(_.contains("────────────"))
