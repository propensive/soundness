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

import java.lang as jl

import soundness.*

import strategies.throwUnsafely
import textMetrics.eastAsianScriptsMetric
import errorDiagnostics.stackTracesDiagnostics
import proscenium.dysasymptotics.linearSize
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

case class DecodeIssues(items: List[(Int, Charset.Error)] = Nil)(using Diagnostics)
extends Error(m"${items.size} decoding issues"):
  def +(position: Int, error: Charset.Error): DecodeIssues =
    DecodeIssues(items :+ (position, error))

object Tests extends Suite("unicode", m"Hieroglyph tests"):
  def run(): Unit =
    val japanese = "平ぱ記動テ使村方島おゃぎむ万離ワ学つス携"
    val japaneseData = Array.unsafeFrozen(Primitive.getBytes(japanese, "UTF-8"))

    suite(m"Character widths"):
      test(m"Check narrow character width"):
        'a'.metrics
      . assert(_ == 1)

      test(m"Check Japanese character width"):
        '身'.metrics
      . assert(_ == 2)

      test(m"Check metrics of string of Japanese text: \"平ぱ記...つス携\""):
        japanese.metrics
      . assert(_ == 40)

    suite(m"Character classification"):
      test(m"an ASCII letter is a letter, and not a digit"):
        ('a'.letter, 'a'.digit, 'a'.alphanumeric)
      . assert(_ == (true, false, true))

      test(m"a digit is a digit, and not a letter"):
        ('7'.letter, '7'.digit, '7'.alphanumeric)
      . assert(_ == (false, true, true))

      test(m"a non-ASCII letter is a letter"):
        ('é'.letter, 'é'.alphanumeric)
      . assert(_ == (true, true))

      test(m"punctuation is neither letter nor digit"):
        ('.'.letter, '.'.digit, '.'.alphanumeric)
      . assert(_ == (false, false, false))

      test(m"case is distinguished"):
        ('A'.majuscular, 'A'.minuscular, 'a'.majuscular, 'a'.minuscular)
      . assert(_ == (true, false, false, true))

      test(m"a caseless character is neither majuscular nor minuscular"):
        ('7'.majuscular, '7'.minuscular)
      . assert(_ == (false, false))

      test(m"a titlecase digraph is titular, and converts to its title case"):
        ('ǅ'.titular, 'ǆ'.titular, 'ǆ'.titlecase)
      . assert(_ == (true, false, 'ǅ'))

      test(m"a character converts to upper and lower case"):
        ('a'.majuscule, 'Ä'.minuscule, '7'.majuscule)
      . assert(_ == ('A', 'ä', '7'))

      test(m"a digit has a value in a radix which admits it"):
        ('7'.numeral(10), 'f'.numeral(16), 'g'.numeral(16), '٣'.numeral(10))
      . assert(_ == (7, 15, Unset, 3))

      test(m"a Roman numeral has a numeric value, and a letter has none"):
        ('Ⅻ'.numeric, '5'.numeric, '½'.numeric, '.'.numeric)
      . assert(_ == (12, 5, Unset, Unset))

      test(m"a surrogate pair combines into one codepoint"):
        val text = String(java.lang.Character.toChars(0x1f600))
        val high = Primitive.charAt(text, 0)
        val low = Primitive.charAt(text, 1)

        ( high.highSurrogate, low.lowSurrogate, high.surrogate, 'a'.surrogate,
          high.surrogatePair(low), high.codepoint(low) )
      . assert(_ == (true, true, true, false, true, 0x1f600))

      test(m"identifier characters are told apart"):
        ( '$'.javaIdentifierStart, '7'.javaIdentifierStart, '7'.javaIdentifierPart,
          '$'.unicodeIdentifierStart, '_'.unicodeIdentifierPart, '\u200b'.ignorable,
          'a'.ignorable )
      . assert(_ == (true, false, true, false, true, true, false))

      test(m"space separators, ideographs and defined characters"):
        ( ' '.separator, '\t'.separator, '身'.ideographic, 'Ⅻ'.alphabetic, '\uffff'.defined,
          '('.mirrored )
      . assert(_ == (true, false, true, true, false, true))

    suite(m"General categories"):
      test(m"each character has its category"):
        List('A', 'a', 'ǅ', '7', '-', '(', ')', '+', '$', ' ', '\u0007').map(_.category)
      . assert(_ == List
          ( Unicode.Category.UppercaseLetter, Unicode.Category.LowercaseLetter,
            Unicode.Category.TitlecaseLetter, Unicode.Category.DecimalNumber,
            Unicode.Category.DashPunctuation, Unicode.Category.OpenPunctuation,
            Unicode.Category.ClosePunctuation, Unicode.Category.MathSymbol,
            Unicode.Category.CurrencySymbol, Unicode.Category.SpaceSeparator,
            Unicode.Category.Control ))

      test(m"a category has Unicode's abbreviation"):
        List('A', '-', '\u0301', '\uffff').map(_.category.abbreviation)
      . assert(_ == List("Lu", "Pd", "Mn", "Cn"))

      test(m"every category belongs to exactly one major class"):
        List.tabulate(Unicode.Category.values.length)(Unicode.Category.fromOrdinal).filter:
          category =>
            List
              ( category.letter, category.mark, category.number, category.punctuation,
                category.symbol, category.separator, category.other )
            . count(identity) != 1
      . assert(_ == Nil)

      test(m"the major classes are those of the abbreviation's first letter"):
        List.tabulate(Unicode.Category.values.length)(Unicode.Category.fromOrdinal).filter:
          category =>
            val first = Primitive.charAt(category.abbreviation, 0)
            !(first == 'L' && category.letter || first == 'M' && category.mark
              || first == 'N' && category.number || first == 'P' && category.punctuation
              || first == 'S' && category.symbol || first == 'Z' && category.separator
              || first == 'C' && category.other)
      . assert(_ == Nil)

    suite(m"Roundtrip decoding"):

      test(m"Decode Japanese from UTF-8"):
        import textSanitizers.skipSanitizer
        charsets.utf8Charset.decoded(japaneseData)
      . assert(_ == japanese)

      for chunk <- 1 to 25 do
        test(m"Decode Japanese text in chunks of size $chunk"):
          import textSanitizers.skipSanitizer
          charsets.utf8Charset.decoded(Chain.from(japaneseData.stdlib.grouped(chunk).map(Array.from(_)))).join
        . assert(_ == japanese)

      val badUtf8 = Data(45, -62, 49, 48)

      test(m"Decode invalid UTF-8 sequence, skipping errors"):
        import textSanitizers.skipSanitizer
        charsets.utf8Charset.decoded(badUtf8)
      . assert(_ == "-10")

      test(m"Decode invalid UTF-8 with question mark substitution"):
        import textSanitizers.substituteSanitizer
        charsets.utf8Charset.decoded(badUtf8)
      . assert(_ == "-?10")

      test(m"Decode invalid UTF-8 sequence, throwing exception"):
        import textSanitizers.strictSanitizer
        capture[Charset.Error](charsets.utf8Charset.decoded(badUtf8))
      . assert(_ == Charset.Error(1, enc"UTF-8"))

      test(m"An encoding which cannot encode says why it has no encoder"):
        demilitarize:
          enc"ISO-2022-CN".encoder
        . map(_.message)
      . assert(_.exists(_.contains("can be decoded but not encoded")))

      test(m"Ensure that decoding is finished"):
        import textSanitizers.strictSanitizer
        given Codepage = enc"UTF-8".encoder
        capture[Charset.Error](charsets.utf8Charset.decoded(Array.from("café".in[Data].stdlib.dropRight(1))))
      . assert(_ == Charset.Error(3, enc"UTF-8"))

    suite(m"Accruing decode errors"):
      val badUtf8 = Data(45, -62, 49, 48)
      val worseUtf8 = Data(45, -62, 49, -62, 48)

      test(m"Valid UTF-8 accrues no errors"):
        validate[Charset.Focus](DecodeIssues()):
          case error: Charset.Error => accrual + (prior.let(_.position).or(0), error)
        . protect:
            import textSanitizers.accrueSanitizer
            charsets.utf8Charset.decoded(japaneseData)
      . assert(_.items.size == 0)

      test(m"A single bad sequence accrues one error"):
        validate[Charset.Focus](DecodeIssues()):
          case error: Charset.Error => accrual + (prior.let(_.position).or(0), error)
        . protect:
            import textSanitizers.accrueSanitizer
            charsets.utf8Charset.decoded(badUtf8)
      . assert(_.items == List((1, Charset.Error(1, enc"UTF-8"))))

      test(m"Both bad sequences accrue (decoding does not stop at the first)"):
        validate[Charset.Focus](DecodeIssues()):
          case error: Charset.Error => accrual + (prior.let(_.position).or(0), error)
        . protect:
            import textSanitizers.accrueSanitizer
            charsets.utf8Charset.decoded(worseUtf8)
      . assert(_.items == List((1, Charset.Error(1, enc"UTF-8")), (3, Charset.Error(3, enc"UTF-8"))))

      test(m"Decoded text substitutes the replacement character at each error"):
        var text: Text = ""
        validate[Charset.Focus](DecodeIssues()):
          case error: Charset.Error => accrual + (prior.let(_.position).or(0), error)
        . protect:
            import textSanitizers.accrueSanitizer
            text = charsets.utf8Charset.decoded(worseUtf8)
        text
      . assert(_ == "-?1?0")

    suite(m"Superscript and subscript characters"):
      test(m"every digit has a superscript form"):
        "0123456789".stdlib.map(_.superscript.or('?')).stdlib.mkString
      . assert(_ == "\u2070\u00b9\u00b2\u00b3\u2074\u2075\u2076\u2077\u2078\u2079")

      test(m"every digit has a subscript form"):
        "0123456789".stdlib.map(_.subscript.or('?')).stdlib.mkString
      . assert(_ == "\u2080\u2081\u2082\u2083\u2084\u2085\u2086\u2087\u2088\u2089")

      // The superscript operators are U+207A-U+207E; their subscript counterparts at
      // U+208A-U+208E differ only in the low nibble, which is how they came to be swapped.
      test(m"the operators have superscript forms"):
        "()+-=".stdlib.map(_.superscript.or('?')).stdlib.mkString
      . assert(_ == "\u207d\u207e\u207a\u207b\u207c")

      test(m"the operators have subscript forms"):
        "()+-=".stdlib.map(_.subscript.or('?')).stdlib.mkString
      . assert(_ == "\u208d\u208e\u208a\u208b\u208c")

      test(m"every superscript form is distinct from its subscript form"):
        "0123456789()+-=".stdlib.forall: char =>
          char.superscript.or('?') != char.subscript.or('?')
      . assert(_ == true)

      test(m"a letter has no superscript or subscript form"):
        ('z'.superscript, 'z'.subscript)
      . assert(_ == (Unset, Unset))

    // The mirror of the chunked decoding tests above: a surrogate pair split across two chunks
    // must still encode as one astral character, which encoding each chunk alone would corrupt.
    suite(m"Chunked encoding"):
      val astral = "\ud83d\ude00 smiles \ud83c\udf0d wide"

      def joined(chunks: Chain[Data]): Data =
        Array.unsafeFrozen(chunks.stdlib.flatMap(_.stdlib).toArray)

      test(m"encoding a whole text agrees with encoding it in one chunk"):
        joined(codepages.utf8Codepage.encoded(Chain(astral))).to[List]
      . assert(_ == codepages.utf8Codepage.encoded(astral).to[List])

      for chunk <- 1 to 12 do
        test(m"encode astral text in chunks of size $chunk"):
          val chunks = Chain(astral.slices(chunk)*)
          joined(codepages.utf8Codepage.encoded(chunks)).to[List]
        . assert(_ == codepages.utf8Codepage.encoded(astral).to[List])

      test(m"an unmappable character is replaced by default"):
        codepages.asciiCodepage.encoded("caf\u00e9").to[List].map(_.toChar)
      . assert(_ == List('c', 'a', 'f', '?'))

      test(m"the strict sanitizer raises Codepage.Error for the character"):
        import encodingSanitizers.strictEncodingSanitizer
        capture[Codepage.Error](codepages.asciiCodepage.encoded("caf\u00e9")).char
      . assert(_ == '\u00e9')

      test(m"the strict sanitizer raises from a chunked encoding too"):
        import encodingSanitizers.strictEncodingSanitizer

        capture[Codepage.Error]:
          joined(codepages.asciiCodepage.encoded(Chain("ca", "f\u00e9", "s")))
        . char
      . assert(_ == '\u00e9')

      test(m"the strict sanitizer leaves encodable text alone"):
        import encodingSanitizers.strictEncodingSanitizer
        codepages.asciiCodepage.encoded("cafe").to[List].map(_.toChar)
      . assert(_ == List('c', 'a', 'f', 'e'))

      test(m"a strict chunked encoding agrees with the default for encodable text"):
        import encodingSanitizers.strictEncodingSanitizer
        val chunks = Chain(astral.slices(3)*)
        joined(codepages.utf8Codepage.encoded(chunks)).to[List]
      . assert(_ == codepages.utf8Codepage.encoded(astral).to[List])

      test(m"a chunked encoding round-trips through the decoder"):
        import textSanitizers.skipSanitizer
        val chunks = Chain(astral.slices(3)*)
        charsets.utf8Charset.decoded(joined(codepages.utf8Codepage.encoded(chunks)))
      . assert(_ == astral)

      test(m"an encoding which has only the platform's codec is encoded and decoded in chunks"):
        import textSanitizers.skipSanitizer
        val chunks = Chain(astral.slices(3)*)
        val data = joined(codepages.utf16Codepage.encoded(chunks))
        charsets.utf16Charset.decoded(Chain.from(data.stdlib.grouped(5).map(Array.from(_)))).join
      . assert(_ == astral)

      test(m"a text of more than one block is encoded and decoded whole"):
        import textSanitizers.skipSanitizer
        val long = t"x$astral"*700
        val data = joined(codepages.utf8Codepage.encoded(Chain(long)))
        (data.length, charsets.utf8Charset.decoded(Chain(data)).join == long)
      . assert(_ == (Primitive.getBytes(t"x$astral"*700, "UTF-8").length, true))

      test(m"a decoding error's position counts the bytes of every block before it"):
        import textSanitizers.strictSanitizer
        val whole = codepages.utf8Codepage.encoded("\u00e9"*3001)
        val chunks = Chain(Data('x'.toByte), whole, Data(-1.toByte))
        capture[Charset.Error](charsets.utf8Charset.decoded(chunks).join)
      . assert(_ == Charset.Error(6003, enc"UTF-8"))

      test(m"an empty chain encodes to no data"):
        joined(codepages.utf8Codepage.encoded(Chain())).to[List]
      . assert(_ == Nil)

    suite(m"Compile-time tests"):
      test(m"Check that an invalid encoding produces an error"):
        demilitarize(enc"ABCDEF").map(_.message)
      . assert(_ == List("↯/s.35.2 the encoding ABCDEF was not available"))

      test(m"Non-encoding has a decoder method"):
        demilitarize:
          import textSanitizers.skipSanitizer
          enc"ISO-2022-CN".decoder

        . map(_.message)

      . assert(_ == List())

      test(m"Check that a non-encoding encoding has no encoder method"):
        demilitarize(enc"ISO-2022-CN".encoder).map(_.message)
      . assert(_.size == 1)

      test(m"Encoding has an encoder method"):
        demilitarize(enc"ISO-8859-1".encoder).map(_.message)
      . assert(_ == List())

    suite(m"Wide-Character Width (Kuhn algorithm)"):
      test(m"ASCII letter is width 1"):
        WideCharacterWidth.width('a'.toInt)
      . assert(_ == 1)

      test(m"NUL is zero-width"):
        WideCharacterWidth.width(0)
      . assert(_ == 0)

      test(m"C0 control char is zero-width"):
        WideCharacterWidth.width(0x07)
      . assert(_ == 0)

      test(m"DEL (0x7F) is zero-width"):
        WideCharacterWidth.width(0x7f)
      . assert(_ == 0)

      test(m"combining grave accent is zero-width"):
        WideCharacterWidth.width(0x0300)
      . assert(_ == 0)

      test(m"zero-width joiner is zero-width"):
        WideCharacterWidth.width(0x200d)
      . assert(_ == 0)

      test(m"CJK ideograph is wide"):
        WideCharacterWidth.width('日'.toInt)
      . assert(_ == 2)

      test(m"Hangul syllable is wide"):
        WideCharacterWidth.width(0xac00)
      . assert(_ == 2)

      test(m"Fullwidth Latin is wide"):
        WideCharacterWidth.width(0xff21)
      . assert(_ == 2)

      test(m"narrow halfwidth katakana is width 1"):
        WideCharacterWidth.width(0xff66)
      . assert(_ == 1)

      test(m"emoji man (supplementary plane) is wide via codepoint"):
        WideCharacterWidth.width(0x1f468)
      . assert(_ == 2)

    suite(m"Grapheme cluster boundaries"):
      test(m"empty string yields single sentinel"):
        GraphemeBreak.boundaries("").to[List]
      . assert(_ == List(0))

      test(m"ASCII string boundaries"):
        GraphemeBreak.boundaries("abc").to[List]
      . assert(_ == List(0, 1, 2, 3))

      test(m"CR LF stays one cluster"):
        GraphemeBreak.boundaries("a\r\nb").to[List]
      . assert(_ == List(0, 1, 3, 4))

      test(m"combining diaeresis joins with space"):
        GraphemeBreak.boundaries(Text(" ̈ ")).to[List]
      . assert(_ == List(0, 2, 3))

      test(m"two regional indicators form one flag"):
        GraphemeBreak.boundaries(Text("🇬🇧🇫🇷")).to[List].size
      . assert(_ == 3)

      // UAX #29 conformance against the official GraphemeBreakTest.txt fixture.
      test(m"UAX #29 conformance"):
        val resourcePath = "/hieroglyph/GraphemeBreakTest.txt"
        val stream = runtimeClass(this).getResourceAsStream(resourcePath).nn
        val lines = List.from(scala.io.Source.fromInputStream(stream).getLines())

        var failures: List[(Int, String)] = Nil

        lines.indexed.each: (rawLine, idx) =>
          val withoutComment =
            if Primitive.indexOf(rawLine, '#') >= 0
            then Primitive.substring(rawLine, 0, Primitive.indexOf(rawLine, '#'))
            else rawLine

          val trimmed = Primitive.trim(withoutComment)

          if !Primitive.isEmpty(trimmed) then
            val tokens: List[String] =
              Array.unsafeFrozen(Primitive.split(trimmed, "\\s+")).to[List].map(_.nn)
            val sb = jl.StringBuilder()
            val expected = scala.collection.mutable.ArrayBuffer[Int]()

            tokens.each:
              case "÷" => expected += sb.length
              case "×" => ()
              case hex => sb.appendCodePoint(Integer.parseInt(hex, 16))

            val input = Universal.toString(sb).nn
            val actual = GraphemeBreak.boundaries(input).to[List]

            if actual != List.from(expected) then failures = (idx.n0 + 1, rawLine) :: failures

        failures.size

      . assert(_ == 0)

    suite(m"Collation"):
      val root = CollationTable.root

      test(m"Hangul syllable decomposes arithmetically"):
        Normalization.decompose("각").to[List]
      . assert(_ == List(0x1100, 0x1161, 0x11a8))

      test(m"é decomposes to e plus combining acute"):
        Normalization.decompose("é").to[List]
      . assert(_ == List('e'.toInt, 0x301))

      test(m"combining marks reorder canonically by combining class"):
        Normalization.decompose("ą́").to[List]
      . assert(_ == List('a'.toInt, 0x328, 0x301))

      test(m"æ expands to sort between ae and af"):
        (root.compare("æ", "ae") > 0, root.compare("æ", "af") < 0)
      . assert(_ == (true, true))

      test(m"accents order before case: cafe < café < caff"):
        (root.compare("cafe", "café") < 0, root.compare("café", "caff") < 0)
      . assert(_ == (true, true))

      test(m"case is a tertiary difference: abc < ABC"):
        root.compare("abc", "ABC") < 0
      . assert(_ == true)

      test(m"unmapped CJK take implicit weights in codepoint order"):
        root.compare("丂", "中") < 0
      . assert(_ == true)

      test(m"tailored ó sorts primary-after o and before p"):
        val polish = root.tailor(List(CollationRule("o", "ó", CollationLevel.Primary)))

        ( polish.compare("oz", "ó") < 0,
          polish.compare("ó", "p") < 0,
          root.compare("ó", "oz") < 0 )
      . assert(_ == (true, true, true))

      // UTS #10 conformance against the official CollationTest fixture: every line's sort
      // key must be no greater than its successor's, with ties broken by comparing the NFD
      // forms of the two lines by codepoint.
      test(m"UTS #10 conformance (non-ignorable)"):
        val resourcePath = "/hieroglyph/CollationTest_NON_IGNORABLE_SHORT.txt"
        val stream = runtimeClass(this).getResourceAsStream(resourcePath).nn
        val lines = List.from(scala.io.Source.fromInputStream(stream).getLines())

        def compareCps(left: Array[Int], right: Array[Int]): Int =
          val leftView = left.stdlib
          val rightView = right.stdlib
          val limit = leftView.length.min(rightView.length)
          var index = 0
          var result = 0

          while result == 0 && index < limit do
            if leftView(index) != rightView(index)
            then result = if leftView(index) < rightView(index) then -1 else 1

            index += 1

          if result == 0 then leftView.length.compare(rightView.length) else result

        var previousCps = Array[Int]()
        var previousKey = Array[Int]()
        var first = true
        var failures = 0

        lines.each: rawLine =>
          val hash = Primitive.indexOf(rawLine, '#')

          val data =
            Primitive.trim(if hash >= 0 then Primitive.substring(rawLine, 0, hash) else rawLine)

          if !Primitive.isEmpty(data) then
            val tokens = Primitive.split(data, "\\s+")
            val cps = Array.scratch[Int](tokens.length)
            var index = 0

            while index < tokens.length do
              cps(index) = Integer.parseInt(tokens(index).nn, 16)
              index += 1

            val sequence = Normalization.decompose(Array.unsafeFrozen(cps))
            val key = root.key(sequence)

            if !first then
              val order = root.compareKeys(previousKey, key)

              if order > 0 || (order == 0 && compareCps(previousCps, sequence) > 0)
              then failures += 1

            previousCps = sequence
            previousKey = key
            first = false

        failures
      . assert(_ == 0)
