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
package caesura

import soundness.*

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import caesura.optics.{dsvCellLens, dsvRowEachOptical, dsvRowFilterOptical, dsvRowOptical}

given decimalizer: Decimalizer = Decimalizer(1)

case class Staging(title: Text, acts: Int, tragic: Boolean, performed: Double)

// A format with a quote which no cell has, so that a cell may begin with `"`.
object Unquoted:
  inline given format: Dsv.Format = Dsv.Format(false, '\t', '\u0000', '\u0000')

object Tests extends Suite("dsv", m"Caesura tests"):
  def run(): Unit =
    suite(m"Embedded sheets"):
      // The sheet is a resource of the tests' compilation alone (`req/test`).
      test(m"a row is a case class of its cells, in order"):
        import Unquoted.format
        cp"/caesura/plays.tsv".embed[List[Staging] in Dsv].map(_.title)

      . assert(_ == List(t"Hamlet", t"Twelfth Night", t"\"Quoted\""))

      test(m"a cell is a number or a boolean where its field is"):
        import Unquoted.format

        cp"/caesura/plays.tsv".embed[List[Staging] in Dsv].map: staging =>
          (staging.acts, staging.tragic, staging.performed)

      . assert(_ == List((5, true, 1601.5), (5, false, 1602.0), (1, false, 0.5)))

      test(m"a row is a tuple of its cells"):
        import Unquoted.format
        cp"/caesura/plays.tsv".embed[List[(Text, Int)] in Dsv].map(_(1))

      . assert(_ == List(5, 5, 1))

      test(m"a sheet is read in a format which is imported"):
        import dsvFormats.tsvFormat
        cp"/caesura/plays.tsv".embed[List[Staging] in Dsv].map(_.title)

      . assert(_ == List(t"Hamlet", t"Twelfth Night", t"Quoted"))

      test(m"the heading of a format which has one is not a row"):
        import dsvFormats.tsvWithHeaderFormat
        cp"/caesura/plays.tsv".embed[List[Staging] in Dsv].map(_.title)

      . assert(_ == List(t"Twelfth Night", t"Quoted"))

      test(m"the sheet is not on the classpath the tests run with"):
        Optional(runtimeClass(this).getResourceAsStream("/caesura/plays.tsv")).absent

      . assert(_ == true)

    suite(m"Streaming rows"):
      import dsvFormats.csvFormat

      test(m"rows of a stream as an iterator"):
        t"a,b\nc,d\ne,f".source[Text].rows.to[List]
      . assert(_ == List(Dsv(t"a", t"b"), Dsv(t"c", t"d"), Dsv(t"e", t"f")))

      test(m"quoted newlines survive one-char chunks"):
        Iterator.from(t"\"1\n2\",x\ny,z".s.grouped(1).map(_.tt)).stream.rows.to[List]
      . assert(_ == List(Dsv(t"1\n2", t"x"), Dsv(t"y", t"z")))

      test(m"header rows carry column names"):
        import dsvFormats.csvWithHeaderFormat
        t"name,age\nalpha,1\nbeta,2".source[Text].rows.map(_[Text](t"name").or(t"?")).to[List]
      . assert(_ == List(t"alpha", t"beta"))

    suite(m"Direct parsing"):
      import dsvFormats.csvFormat

      test(m"read a single record directly"):
        t"Hamlet,Elsinore".read[DirectPlay in Dsv]
      . assert(_ == DirectPlay(t"Hamlet", t"Elsinore"))

      test(m"`in[Text over Dsv]` writes a single record"):
        DirectPlay(t"Hamlet", t"Elsinore").in[Text over Dsv]
      . assert(_ == t"Hamlet,Elsinore")

      test(m"`in[Text over Dsv]` writes what `read[T in Dsv]` reads"):
        DirectPlay(t"a, b", t"c").in[Text over Dsv].read[DirectPlay in Dsv]
      . assert(_ == DirectPlay(t"a, b", t"c"))

      test(m"`in[Data over Dsv]` writes what `read[T in Dsv]` reads"):
        import codepages.utf8Codepage
        import charsets.utf8Charset, textSanitizers.strictSanitizer
        DirectPlay(t"Julius Cæsar", t"Rome").in[Data over Dsv].read[DirectPlay in Dsv]
      . assert(_ == DirectPlay(t"Julius Cæsar", t"Rome"))

      test(m"read every row as a List directly"):
        t"a,b\nc,d\ne,f".read[List[DirectPlay] in Dsv]
      . assert(_ == List(DirectPlay(t"a", t"b"), DirectPlay(t"c", t"d"), DirectPlay(t"e", t"f")))

      test(m"typed rows stream one value per row"):
        t"x,1\ny,2".source[Text].rowsOf[DirectStat].map(_.count).to[List]
      . assert(_ == List(1, 2))

      test(m"direct read locates fields by heading"):
        import dsvFormats.csvWithHeaderFormat
        t"count,name\n3,alpha".read[DirectStat in Dsv]
      . assert(_ == DirectStat(t"alpha", 3, Unset))

      test(m"a short row parses a trailing Optional to Unset"):
        t"z,9".read[DirectStat in Dsv]
      . assert(_ == DirectStat(t"z", 9, Unset))

      test(m"a present trailing Optional parses positionally"):
        t"z,9,note".read[DirectStat in Dsv]
      . assert(_ == DirectStat(t"z", 9, t"note"))

      test(m"quoted cells with embedded newlines parse directly"):
        t"\"1\n2\",x".read[DirectPlay in Dsv]
      . assert(_ == DirectPlay(t"1\n2", t"x"))

      test(m"`codecs.direct` parses a record with no instance of its own directly"):
        import codecs.direct

        given playSeam: (Play is Decodable in Dsv) =
          _ => panic(m"the read decoded the record through its Decodable")

        t"Hamlet,Elsinore".read[Play in Dsv]
      . assert(_ == Play(t"Hamlet", t"Elsinore"))

      test(m"`codecs.direct` parses every row of a record with no instance of its own"):
        import codecs.direct
        t"a,b\nc,d".read[List[Play] in Dsv]
      . assert(_ == List(Play(t"a", t"b"), Play(t"c", t"d")))

      test(m"`codecs.derived` decodes even where a direct parser is in scope"):
        import codecs.derived

        // A sentinel decoder: only the derived path can return it.
        given (DirectPlay is Decodable in Dsv) = _ => DirectPlay(t"derived", t"")

        t"Hamlet,Elsinore".read[DirectPlay in Dsv]
      . assert(_ == DirectPlay(t"derived", t""))

      test(m"`codecs.strict` reads a record directly"):
        import codecs.strict

        given playSeam: (Play is Decodable in Dsv) =
          _ => panic(m"the read decoded the record through its Decodable")

        (t"Hamlet,Elsinore".read[Play in Dsv], t"a,b\nc,d".read[List[Play] in Dsv])
      . assert(_ == (Play(t"Hamlet", t"Elsinore"), List(Play(t"a", t"b"), Play(t"c", t"d"))))

      test(m"`codecs.strict` rejects a type with no direct parser"):
        val errors = demilitarize:
          import codecs.strict
          t"7".read[Int in Dsv]

        errors.map(_.message.contains("has no direct codec"))
      . assert(_ == List(true))

    suite(m"Parsing tests"):
      import dsvFormats.csvFormat

      test(m"simple parse"):
        t"""hello,world""".read[Sheet].rows.head
      . assert(_ == Dsv(t"hello", t"world"))

      test(m"simple parse with quotes"):
        t""""hello","world"""".read[Sheet].rows.head
      . assert(_ == Dsv(t"hello", t"world"))

      test(m"empty unquoted field at start"):
        t",hello,world".read[Sheet].rows.head
      . assert(_ == Dsv(t"", t"hello", t"world"))

      test(m"empty unquoted field at end"):
        t"hello,world,".read[Sheet].rows.head
      . assert(_ == Dsv(t"hello", t"world", t""))

      test(m"empty unquoted field in middle"):
        t"hello,,world".read[Sheet].rows.head
      . assert(_ == Dsv(t"hello", t"", t"world"))

      test(m"empty quoted field at start"):
        t""""","hello","world"""".read[Sheet].rows.head
      . assert(_ == Dsv(t"", t"hello", t"world"))

      test(m"empty quoted field at end"):
        t""""hello","world",""""".read[Sheet].rows.head
      . assert(_ == Dsv(t"hello", t"world", t""))

      test(m"empty quoted field in middle"):
        t""""hello","","world"""".read[Sheet].rows.head
      . assert(_ == Dsv(t"hello", t"", t"world"))

      test(m"quoted comma"):
        t""""hello,world"""".read[Sheet].rows.head
      . assert(_ == Dsv(t"hello,world"))

      test(m"escaped quotes"):
        t""""hello""world"""".read[Sheet].rows.head
      . assert(_ == Dsv(t"""hello"world"""))

      test(m"misplaced quote"):
        capture[Dsv.Error](t"""hello,wo"rld""".read[Sheet])
      . assert(_ == Dsv.Error(summon[Dsv.Format], Dsv.Error.Reason.MisplacedQuote, Prim, Sec, 8))

      test(m"misplaced quote reports row and offset on a later row"):
        capture[Dsv.Error](t"""a,b\nc,d\nef,g"h""".read[Sheet].rows.to[List])
      . assert(_ == Dsv.Error(summon[Dsv.Format], Dsv.Error.Reason.MisplacedQuote, Prim.next.next, Sec, 12))

      test(m"multi-line CSV without trailing newline"):
        t"""puck,snug\nmoth,snout""".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"puck", t"snug"), Dsv(t"moth", t"snout")))

      test(m"multi-line CSV with trailing newline"):
        t"""puck,snug\nmoth,snout\n""".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"puck", t"snug"), Dsv(t"moth", t"snout")))

      test(m"multi-line CSV with CR and LF"):
        t"""puck,snug\r\nmoth,snout\r\n""".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"puck", t"snug"), Dsv(t"moth", t"snout")))

      test(m"multi-line CSV with quoted newlines"):
        t""""puck","snug"\n"moth","snout"\n""".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"puck", t"snug"), Dsv(t"moth", t"snout")))

      test(m"multi-line CSV with newlines and quotes in cells"):
        t""""p""uck","Hello\nWorld"\nmoth,"1\n2\n3\n"\n""".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"p\"uck", t"Hello\nWorld"), Dsv(t"moth", t"1\n2\n3\n")))

      test(m"multi-line CSV with quoted quotes adjacent to newlines"):
        t""""p""uck","Hello\nWorld"\nmoth,"1""\n""2\n3\n"\n""".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"p\"uck", t"Hello\nWorld"), Dsv(t"moth", t"1\"\n\"2\n3\n")))

      test(m"CSV with quoted quotes adjacent to delimiters"):
        t""""p""uck","${"\"\""}Hello\nWorld${t"\"\""}"\n""".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"p\"uck", t"\"Hello\nWorld\"")))


    suite(m"Alternative formats"):
      test(m"Parse TSV data without header"):
        import dsvFormats.tsvFormat
        t"Hello\tWorld\n".read[Sheet].rows.to[List]
      . assert(_ == List(Dsv(t"Hello", t"World")))

      test(m"Parse TSV data with header"):
        import dsvFormats.tsvWithHeaderFormat
        t"Greeting\tAddressee\nHello\tWorld\n".read[Sheet]
      . assert: sheet =>
          // `x <: Optional[x.type]` conformance is rejected for the binary opaque `Map` when its
          // key type arrives via the `soundness` export alias (a compiler quirk to investigate);
          // the cast is erasure-identical.
          val columns =
            Universal.cast[Optional[Map[Text, Int]]]:
              Map(t"Greeting" -> 0, t"Addressee" -> 1)
          val expected = Sheet(Array(Dsv(Array(t"Hello", t"World"), columns)),
              dsvFormats.tsvWithHeaderFormat, Array(t"Greeting", t"Addressee"))
          sheet == expected



    suite(m"Dynamic JSON access"):
      import dynamicAccess.dynamicDsv

      test(m"Access field by name"):
        import dsvFormats.tsvWithHeaderFormat
        import dsvRedesignations.unchangedRedesignation
        val dsv = t"greeting\taddressee\nHello\tWorld\n".read[Sheet]
        dsv.rows.head.let(_.addressee[Text])
      . assert(_ == t"World")

      test(m"Access field by mapped name"):
        import dsvFormats.tsvWithHeaderFormat
        import dsvRedesignations.capitalizedWordsRedesignation
        val dsv = t"Personal Greeting\tTarget Person\nHello\tWorld\n".read[Sheet]
        dsv.rows.head.let(_.targetPerson[Text])
      . assert(_ == t"World")

      test(m"Access field by name 2"):
        import dsvFormats.tsvWithHeaderFormat
        import dsvRedesignations.unchangedRedesignation
        val dsv = t"greeting\tnumber\nHello\t23\n".read[Sheet]
        dsv.rows.head.let(_.number[Int])
      . assert(_ == 23)



    test(m"decode case class"):
      import dsvFormats.csvFormat
      t"""Hamlet,Elsinore""".read[Sheet].rows.head.let(_.as[Play])
    . assert(_ == Play(t"Hamlet", t"Elsinore"))

    test(m"decode complex case class"):
      import dsvFormats.csvFormat
      t"""0.1,Hamlet,Elsinore,4,Othello,Venice""".read[Sheet].rows.head.let(_.as[Season])
    . assert(_ == Season(0.1, Play(t"Hamlet", t"Elsinore"), 4, Play(t"Othello", t"Venice")))

    test(m"`read[T in Dsv]` decodes a single record directly"):
      import dsvFormats.csvFormat
      t"""Hamlet,Elsinore""".read[Play in Dsv]
    . assert(_ == Play(t"Hamlet", t"Elsinore"))

    test(m"`read[T in Dsv]` decodes a record by headings"):
      import dsvFormats.csvWithHeaderFormat
      t"greeting,name\nhail,Macbeth".read[Hail in Dsv]
    . assert(_ == Hail(t"Macbeth", t"hail"))

    test(m"`read[T in Dsv]` decodes the first record of a one-char-chunk stream"):
      import dsvFormats.csvFormat
      val stream = Iterator.from("Hamlet,Elsinore\nOthello,Venice\n".grouped(1).nn.map(_.tt)).stream
      Dsv.aggregableIn[Play].accept(stream)
    . assert(_ == Play(t"Hamlet", t"Elsinore"))

    test(m"`read[T in Dsv]` decodes by headings from a one-char-chunk stream"):
      import dsvFormats.csvWithHeaderFormat
      val stream = Iterator.from("greeting,name\nhail,Macbeth\n".grouped(1).nn.map(_.tt)).stream
      Dsv.aggregableIn[Hail].accept(stream)
    . assert(_ == Hail(t"Macbeth", t"hail"))

    test(m"encode case class"):
      Play(t"Hamlet", t"Elsinore").dsv
    . assert(_ == Dsv(t"Hamlet", t"Elsinore"))

    test(m"encode complex case class"):
      Season(0.1, Play(t"Hamlet", t"Elsinore"), 4, Play(t"Othello", t"Venice")).dsv
    . assert(_ == Dsv(t"0.1", t"Hamlet", t"Elsinore", t"4", t"Othello", t"Venice"))

    // A missing `Inspectable` is never a compile error — `derived` always succeeds and
    // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
    // only be held in place by asserting on the renderings themselves.
    suite(m"Native-rendering coverage"):
      test(m"caesura's types inspect natively"):
        Inspectable.fallbacks(Sheet(Array(Dsv(t"hello", t"world"))).inspect)
      . assert(_ == Nil)

      test(m"a sheet inspects as its rows of cells"):
        Sheet(Array(Dsv(t"hello", t"world"))).inspect
      . assert:
          _ == Text("Sheet(format:○ ╱ columns:○ ╱ rows:⟦⟨ t\"hello\" t\"world\" ⟩⟧)")

    test(m"convert simple row to string"):
      import dsvFormats.csvFormat
      Sheet(Array(Dsv(t"hello", t"world"))).show
    . assert(_ == t"""hello,world""")

    test(m"convert complex row to string"):
      import dsvFormats.csvFormat
      Sheet(Array(Dsv(t"0.1", t"two", t"three", t"4", t"five", t"six"))).show
    . assert(_ == t"""0.1,two,three,4,five,six""")

    test(m"convert row with escaped quote"):
      import dsvFormats.csvFormat
      Sheet(Array(Dsv(t"hello\"world"))).show
    . assert(_ == t""""hello""world"""")

    test(m"convert row with delimiter in cell"):
      import dsvFormats.csvFormat
      Sheet(Array(Dsv(t"hello, world", t"test"))).show
    . assert(_ == t""""hello, world",test""")

    test(m"convert row with newline in cell"):
      import dsvFormats.csvFormat
      Sheet(Array(Dsv(t"line1\nline2", t"test"))).show
    . assert(_ == t""""line1\nline2",test""")

    test(m"convert row with carriage return in cell"):
      import dsvFormats.csvFormat
      Sheet(Array(Dsv(t"line1\rline2", t"test"))).show
    . assert(_ == t""""line1\rline2",test""")

    test(m"simple parse TSV"):
      import dsvFormats.tsvFormat
      t"hello\tworld".read[Sheet]
    . assert(_ == Sheet(Array(Dsv(t"hello", t"world")), format = dsvFormats.tsvFormat))

    test(m"decode case class from TSV"):
      import dsvFormats.tsvFormat
      t"Hamlet\tElsinore".read[Sheet].rows.head.let(_.as[Play])
    . assert(_ == Play(t"Hamlet", t"Elsinore"))

    test(m"decode case class from CSV by headings"):
      import dsvFormats.csvWithHeaderFormat
      t"greeting,name\nhail,Macbeth".read[Sheet].rows.head.let(_.as[Hail])
    . assert(_ == Hail(t"Macbeth", t"hail"))

    test(m"convert case class to TSV"):
      import dsvFormats.tsvFormat
      List(Play(t"Hamlet", t"Elsinore")).dsv.show
    . assert(_ == t"Hamlet\tElsinore")

    suite(m"Optics"):
      import dsvFormats.csvWithHeaderFormat
      import dynamicAccess.dynamicDsv
      def sheet: Sheet = t"name,age\nPercy,30\nHal,25".read[Sheet]

      test(m"cell lens reads a cell by column name"):
        sheet.rows.head.let(summon["name" is Lens from Dsv onto Text](_))
      . assert(_ == t"Percy")

      test(m"cell lens replaces a cell by column name"):
        sheet.rows.head.let(_.lens(_.name = t"Poins").data.head)
      . assert(_ == t"Poins")

      test(m"row optic updates a cell in the n-th row"):
        sheet.lens(_(Sec).name = t"Poins").rows.to[List].map(_.data.head.or(t"?"))
      . assert(_ == List(t"Percy", t"Poins"))

      test(m"each-row optic updates every row"):
        sheet.lens(_(Each).name = t"X").rows.to[List].map(_.data.head.or(t"?"))
      . assert(_ == List(t"X", t"X"))

      test(m"filter-row optic updates only matching rows"):
        sheet.lens(_(Filter[Dsv](_.data.head == t"Hal")).name = t"X")
         .rows.to[List].map(_.data.head.or(t"?"))
      . assert(_ == List(t"Percy", t"X"))

    suite(m"Roundtrip"):
      import dsvFormats.csvFormat

      test(m"case class survives encode, render, parse and decode"):
        Season(0.1, Play(t"Hamlet", t"Elsinore"), 4, Play(t"Othello", t"Venice")).dsv.show
         .read[Sheet].rows.head.let(_.as[Season])
      . assert(_ == Season(0.1, Play(t"Hamlet", t"Elsinore"), 4, Play(t"Othello", t"Venice")))

      test(m"quoted cell survives a parse/render roundtrip"):
        t""""hello, world",test""".read[Sheet].show
      . assert(_ == t""""hello, world",test""")

      test(m"multi-row data survives a parse/render roundtrip"):
        t"puck,snug\nmoth,snout".read[Sheet].show
      . assert(_ == t"puck,snug\nmoth,snout")

    suite(m"Optional fields"):
      test(m"an Optional field spans one column"):
        Spannable.derived[Greeting].spans().to[List]
      . assert(_ == List(1, 1))

      test(m"decode a present trailing Optional positionally"):
        import dsvFormats.csvFormat
        t"hello,world".read[Greeting in Dsv]
      . assert(_ == Greeting(t"hello", t"world"))

      test(m"a short row decodes a trailing Optional to Unset"):
        import dsvFormats.csvFormat
        t"hello".read[Greeting in Dsv]
      . assert(_ == Greeting(t"hello", Unset))

      // These assert through the suite's ambient throwing tactic rather than `capture`: a derived
      // row decoder is a fresh capability (its field decoders take the tactic), which may not
      // close over `capture`'s tracked block parameter.
      test(m"a wrong-typed Optional cell raises Unparseable by default"):
        import dsvFormats.csvFormat
        try t"hello,abc".read[Sheet].rows.head.let(_.as[Tally].count)
        catch case error: Dsv.Error => error.reason
      . assert(_ == Dsv.Error.Reason.Unparseable(t"abc", t"Int"))

      test(m"strict absence raises Absent for a short row's trailing Optional"):
        import dsvFormats.csvFormat
        import optionalityOptions.strictDsvAbsence
        try t"hello".read[Sheet].rows.head.let(_.as[Tally].count)
        catch case error: Dsv.Error => error.reason
      . assert(_ == Dsv.Error.Reason.Absent)

      test(m"lenient faults read a wrong-typed Optional cell as Unset"):
        import dsvFormats.csvFormat
        import optionalityOptions.lenientDsvFaults
        t"hello,abc".read[Sheet].rows.head.let(_.as[Tally])
      . assert(_ == Tally(t"hello", Unset))

      test(m"strict absence raises Absent on the direct path"):
        import dsvFormats.csvFormat
        import optionalityOptions.strictDsvAbsence
        try t"hello".read[Tally in Dsv].count
        catch case error: Dsv.Error => error.reason
      . assert(_ == Dsv.Error.Reason.Absent)

      test(m"lenient faults read a wrong-typed Optional cell as Unset on the direct path"):
        import dsvFormats.csvFormat
        import optionalityOptions.lenientDsvFaults
        t"hello,abc".read[Tally in Dsv]
      . assert(_ == Tally(t"hello", Unset))

      test(m"decode a present Optional column by heading"):
        import dsvFormats.csvWithHeaderFormat
        t"word,name\nhello,world".read[Greeting in Dsv]
      . assert(_ == Greeting(t"hello", t"world"))

      test(m"a missing Optional column decodes to Unset"):
        import dsvFormats.csvWithHeaderFormat
        t"word\nhello".read[Greeting in Dsv]
      . assert(_ == Greeting(t"hello", Unset))

    // A source of no records and a row of no cells are both valid documents: neither is an
    // error in itself, and whatever a type then needs from them is reported field by field.
    suite(m"Empty documents"):
      test(m"an empty source is a sheet of no rows"):
        import dsvFormats.csvFormat
        t"".read[Sheet].rows.to[List]
      . assert(_ == List())

      test(m"an empty source reports its first field absent"):
        import dsvFormats.csvFormat
        try t"".read[Greeting in Dsv].word
        catch case error: Dsv.Error => error.reason
      . assert(_ == Dsv.Error.Reason.Absent)

      test(m"an empty stream reports its first field absent"):
        import dsvFormats.csvFormat
        val stream = Iterator.from("".grouped(1).nn.map(_.tt)).stream
        try Dsv.aggregableIn[Greeting].accept(stream).word
        catch case error: Dsv.Error => error.reason
      . assert(_ == Dsv.Error.Reason.Absent)

      test(m"an empty source reports a field absent on the direct path"):
        import dsvFormats.csvFormat
        try t"".read[DirectStat in Dsv].name
        catch case error: Dsv.Error => error.reason
      . assert(_ == Dsv.Error.Reason.Absent)

      test(m"a row of no cells decodes as one empty cell"):
        Dsv(Array[Text]()).as[Motto].text
      . assert(_ == t"")

      test(m"a primitive reports the cell of an empty row absent"):
        import dsvFormats.csvFormat
        try Dsv(Array[Text]()).as[Int]
        catch case error: Dsv.Error => error.reason
      . assert(_ == Dsv.Error.Reason.Absent)

    suite(m"Repeated headings"):
      import dsvFormats.csvWithHeaderFormat

      test(m"a sheet has a heading as often as it is written"):
        t"speaker,line,speaker\nPuck,3,Oberon".read[Sheet].columns.let(_.to[List])
      . assert(_ == List(t"speaker", t"line", t"speaker"))

      test(m"a row has a heading as often as it is written"):
        val sheet = t"speaker,line,speaker\nPuck,3,Oberon".read[Sheet]
        sheet.rows.head.let(_.header).let(_.to[List])
      . assert(_ == List(t"speaker", t"line", t"speaker"))

      test(m"a sheet which arrives as a stream has every heading"):
        val source: Chain[Text] = List(t"speaker,line,spe", t"aker\nPuck,3,Oberon").to[Chain]
        source.read[Sheet].columns.let(_.to[List])
      . assert(_ == List(t"speaker", t"line", t"speaker"))

      test(m"two empty headings are both headings"):
        t"speaker,,\nPuck,3,Oberon".read[Sheet].columns.let(_.to[List])
      . assert(_ == List(t"speaker", t"", t""))

      test(m"a repeated heading names the last column it heads"):
        t"speaker,line,speaker\nPuck,3,Oberon".read[Sheet].rows.head.let(_[Text](t"speaker"))
      . assert(_ == t"Oberon")

      test(m"a heading written once names its column beside a repeated one"):
        t"speaker,line,speaker\nPuck,3,Oberon".read[Sheet].rows.head.let(_[Text](t"line"))
      . assert(_ == t"3")

      test(m"the rows of a stream are read under a repeated heading"):
        val source: Chain[Text] = List(t"speaker,line,speaker\nPuck,3,Oberon").to[Chain]
        source.source[Text].rows.to[List].map(_.header.let(_.to[List]))
      . assert(_ == List(List(t"speaker", t"line", t"speaker")))

      test(m"a row made with its columns has them as its headings"):
        Dsv(Array(t"Puck", t"3"), Map(t"speaker" -> 0, t"line" -> 1)).header.let(_.to[List])
      . assert(_ == List(t"speaker", t"line"))

      test(m"a column with no name has an empty heading"):
        Dsv(Array(t"Puck", t"3"), Map(t"line" -> 1)).header.let(_.to[List])
      . assert(_ == List(t"", t"line"))

      test(m"a row made with headings has them in their order"):
        val headings = Array(t"speaker", t"speaker")
        Dsv(Array(t"Puck", t"Oberon"), Map(t"speaker" -> 1), headings).header.let(_.to[List])
      . assert(_ == List(t"speaker", t"speaker"))

    suite(m"Cell spanning"):
      test(m"a flat product spans one column per field"):
        Spannable.derived[Play].spans().to[List]
      . assert(_ == List(1, 1))

      test(m"a nested product sums each field's child spans"):
        Spannable.derived[Season].spans().to[List]
      . assert(_ == List(1, 2, 1, 2))

      test(m"the total column count is the sum of all spans"):
        Spannable.derived[Season].spans().total
      . assert(_ == 6)

    suite(m"Field renaming"):
      test(m"unchanged redesignation preserves the field name"):
        import dsvRedesignations.unchangedRedesignation
        summon[Dsv.Redesignation].transform(t"targetPerson")
      . assert(_ == t"targetPerson")

      test(m"capitalizedWords redesignation maps to capitalised words"):
        import dsvRedesignations.capitalizedWordsRedesignation
        summon[Dsv.Redesignation].transform(t"targetPerson")
      . assert(_ == t"Target Person")

      test(m"lowerWords redesignation maps to lower-case words"):
        import dsvRedesignations.lowerWordsRedesignation
        summon[Dsv.Redesignation].transform(t"targetPerson")
      . assert(_ == t"target person")


case class Play(title: Text, place: Text) derives Discernible
case class DirectPlay(title: Text, place: Text) derives Discernible
object DirectPlay:
  given parsable: DirectPlay is Dsv.Parsable = Dsv.Parsable.derived

case class DirectStat(name: Text, count: Int, note: Optional[Text]) derives Discernible
object DirectStat:
  given parsable: DirectStat is Dsv.Parsable = Dsv.Parsable.derived
case class Season(rate: Double, opener: Play, weeks: Int, closer: Play) derives Discernible
case class Hail(name: Text, greeting: Text) derives Discernible
case class Greeting(word: Text, name: Optional[Text]) derives Discernible
case class Tally(name: Text, count: Optional[Int]) derives Discernible
// Not a case class, so that no product decoder is derived for it: it is read from one cell.
class Motto(val text: Text)
object Motto:
  given decodable: Motto is Decodable in Text = Motto(_)
