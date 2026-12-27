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

import scala.language.unsafeNulls
import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import parasite.*, threads.virtualThreads, probates.cancelProbate
import probably.*
import probably.Baseline.Compare.Min
import proscenium.*
import rudiments.*
import quantitative.*
import quantitative.Byte
import sedentary.*
import superlunary.embeddings.automaticEmbedding
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import turbulence.*
import vacuous.*

enum Library:
  case Caesura, Univocity, OpenCsv, CommonsCsv, FastCsv

enum Corpus:
  case Tiny, Medium, MediumQuoted, Large, Tsv

// How a long sheet is read: by one parser from its text, as parts by two, four or eight tasks,
// by one parser from a stream of its text, which is how a sheet which is not all in memory is
// read, or by Univocity, whose time is what a machine's speed that day is measured by.
enum Reading:
  case Whole, Two, Four, Eight, Streamed, Univocity

// The lengths of the long sheets, in characters.
enum Extent(val chars: Int):
  case Kb16  extends Extent(16*1024)
  case Kb32  extends Extent(32*1024)
  case Kb64  extends Extent(64*1024)
  case Kb256 extends Extent(256*1024)
  case Mb1   extends Extent(1024*1024)
  case Mb4   extends Extent(4*1024*1024)
  case Mb16  extends Extent(16*1024*1024)

object Benchmarks extends Suite("dsv-bench", m"Caesura benchmarks") uses parasite.threads:
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  // ─── fixtures ─────────────────────────────────────────────────────────────

  // Tiny: 10 rows × 5 numeric columns, no quoting. Per-call overhead.
  lazy val csvSmall: String =
    val sb = new _root_.java.lang.StringBuilder
    var i = 0
    while i < 10 do
      sb.append(i).append(',').append(i*2).append(',').append(i*3).append(',')
        .append(i*4).append(',').append(i*5).append('\n')
      i += 1
    scala.Universal.toString(sb)

  // Medium unquoted: 1 000 rows × 8 cols of mixed numeric/short text.
  lazy val csvMedium: String =
    val sb = new _root_.java.lang.StringBuilder
    var i = 0
    while i < 1000 do
      sb.append(i).append(',')
        .append("user").append(i).append(',')
        .append(i % 7).append(',')
        .append(1700000000L + i).append(',')
        .append(if (i & 1) == 0 then "true" else "false").append(',')
        .append("region-").append(i % 12).append(',')
        .append(i*1.25).append(',')
        .append("event_").append(i).append('\n')
      i += 1
    scala.Universal.toString(sb)

  // Medium quoted: 1 000 rows × 8 cols, every cell wrapped in "...". A handful
  // of cells contain embedded commas and "" escapes to exercise the slow path.
  lazy val csvMediumQuoted: String =
    val sb = new _root_.java.lang.StringBuilder
    var i = 0
    while i < 1000 do
      sb.append('"').append(i).append('"').append(',')
        .append('"').append("user, with comma ").append(i).append('"').append(',')
        .append('"').append(i % 7).append('"').append(',')
        .append('"').append(1700000000L + i).append('"').append(',')
        .append("\"a \"\"quoted\"\" word\"").append(',')
        .append('"').append("region-").append(i % 12).append('"').append(',')
        .append('"').append(i*1.25).append('"').append(',')
        .append('"').append("event_").append(i).append('"').append('\n')
      i += 1
    scala.Universal.toString(sb)

  // Large unquoted: 100 000 rows × 10 cols mixed. Pure throughput.
  lazy val csvLarge: String =
    val sb = new _root_.java.lang.StringBuilder(12 * 1024 * 1024)
    var i = 0
    while i < 100000 do
      sb.append(i).append(',')
        .append("user").append(i).append(',')
        .append(i % 7).append(',')
        .append(1700000000L + i).append(',')
        .append(if (i & 1) == 0 then "true" else "false").append(',')
        .append("region-").append(i % 12).append(',')
        .append(i*1.25).append(',')
        .append("event_").append(i).append(',')
        .append("category-").append(i % 50).append(',')
        .append((i*7919L)%100003L).append('\n')
      i += 1
    scala.Universal.toString(sb)

  // Medium TSV: same shape as csvMedium but tab-delimited, no quoting.
  lazy val tsvMedium: String =
    val sb = new _root_.java.lang.StringBuilder
    var i = 0
    while i < 1000 do
      sb.append(i).append('\t')
        .append("user").append(i).append('\t')
        .append(i % 7).append('\t')
        .append(1700000000L + i).append('\t')
        .append(if (i & 1) == 0 then "true" else "false").append('\t')
        .append("region-").append(i % 12).append('\t')
        .append(i*1.25).append('\t')
        .append("event_").append(i).append('\n')
      i += 1
    scala.Universal.toString(sb)

  // Text views (for Caesura).
  lazy val csvSmallText:        Text = Text(csvSmall)
  lazy val csvMediumText:       Text = Text(csvMedium)
  lazy val csvMediumQuotedText: Text = Text(csvMediumQuoted)
  lazy val csvLargeText:        Text = Text(csvLarge)
  lazy val tsvMediumText:       Text = Text(tsvMedium)

  // A long sheet of a shape, of the first length at or beyond `chars` at which a row ends. The
  // cells of a benchmark each have a JVM of their own, which reads one sheet over and over, so
  // the last one made is the only one kept.
  private val longest: _root_.java.util.concurrent.atomic.AtomicReference[(String, Text)] =
    new _root_.java.util.concurrent.atomic.AtomicReference(("", Text("")))

  def long(shape: String, chars: Int): Text =
    val key = shape+":"+chars

    if longest.get._1 != key then
      val speakers: scala.Array[String] =
        scala.Array("Hamlet", "Ophelia", "Horatio", "Gertrude", "Claudius", "Laertes", "Polonius")

      val verses: scala.Array[String] =
        scala.Array
          ( "To be, or not to be, that is the question",
            "Whether 'tis nobler in the mind to suffer",
            "The slings and arrows of outrageous fortune",
            "Or to take arms against a sea of troubles",
            "And by opposing end them: to die, to sleep",
            "No more; and by a sleep, to say we end",
            "The heart-ache, and the thousand natural shocks",
            "That flesh is heir to? 'Tis a consummation",
            "Devoutly to be wished. To die, to sleep",
            "To sleep, perchance to dream; ay, there's the rub",
            "For in that sleep of death, what dreams may come" )

      val sb = new _root_.java.lang.StringBuilder(chars + 256)
      var i = 0

      while sb.length < chars do
        shape match
          // Ten cells of numbers and short words, none of them quoted.
          case "plain" =>
            sb.append(i).append(',')
              .append("user").append(i).append(',')
              .append(i % 7).append(',')
              .append(1700000000L + i).append(',')
              .append(if (i & 1) == 0 then "true" else "false").append(',')
              .append("region-").append(i % 12).append(',')
              .append(i*1.25).append(',')
              .append("event_").append(i).append(',')
              .append("category-").append(i % 50).append(',')
              .append((i*7919L)%100003L).append('\n')

          // Eight cells, every one quoted, some with a delimiter or a doubled quote.
          case "quoted" =>
            sb.append('"').append(i).append('"').append(',')
              .append('"').append("user, with comma ").append(i).append('"').append(',')
              .append('"').append(i % 7).append('"').append(',')
              .append('"').append(1700000000L + i).append('"').append(',')
              .append("\"a \"\"quoted\"\" word\"").append(',')
              .append('"').append("region-").append(i % 12).append('"').append(',')
              .append('"').append(i*1.25).append('"').append(',')
              .append('"').append("event_").append(i).append('"').append('\n')

          // A speaker, a speech of several lines in one quoted cell, and a number.
          case _ =>
            sb.append(speakers(i%speakers.length)).append(',')
              .append('"').append(verses(i%verses.length)).append(",\n")
              .append(verses((i + 3)%verses.length)).append(";\n")
              .append("and \"\"").append(verses((i + 5)%verses.length)).append("\"\"\n")
              .append('"').append(',')
              .append(i).append('\n')

        i += 1

      longest.set((key, Text(scala.Universal.toString(sb))))

    longest.get._2

  // How many rows a sheet has, and how many characters its cells have between them.
  def census(sheet: Sheet): Long =
    var total = 0L
    sheet.rows.foreach { row => row.data.foreach { cell => total += cell.s.length + 1 } }
    total*1000003L + sheet.rows.length

  // ─── benchmarks ───────────────────────────────────────────────────────────

  def documentFor(corpus: Corpus): String = corpus match
    case Corpus.Tiny         => csvSmall
    case Corpus.Medium       => csvMedium
    case Corpus.MediumQuoted => csvMediumQuoted
    case Corpus.Large        => csvLarge
    case Corpus.Tsv          => tsvMedium

  def run(): Unit =
    val bench = Bench()

    // One benchmark, two axes: five libraries against five corpora, anchored to Caesura,
    // rendered as a grid of mean times followed by a grid of relative rates per corpus.
    // Each corpus rides `References` as a spliced value: two staged trees per library (the
    // TSV column parses through a different entry point), extracted once per run.
    bench(m"Parse DSV documents")
      ( target = 1*Second, baseline = Library.Caesura, comparison = Baseline(compare = Min) )

    . sized: (_: Library, corpus: Corpus) =>
        val size: OperationSize =
          caesura.Benchmarks.documentFor(corpus).getBytes("UTF-8").nn.length*Byte

        size

    . over(Axis(Library), Axis(Corpus)):
        (library, corpus) =>
          val document: Text = Text(caesura.Benchmarks.documentFor(corpus))
          val tsv: Boolean = corpus == Corpus.Tsv

          library match
            case Library.Caesura =>
              if tsv then
                '{
                    import dsvFormats.tsvFormat
                    var n = 0
                    $document.read[Sheet].rows.foreach { _ => n += 1 }
                    n
                }
              else
                '{
                    import dsvFormats.csvFormat
                    var n = 0
                    $document.read[Sheet].rows.foreach { _ => n += 1 }
                    n
                }

            case Library.Univocity =>
              if tsv then
                '{
                    val settings = new com.univocity.parsers.tsv.TsvParserSettings()
                    settings.getFormat.setLineSeparator("\n")
                    val parser = new com.univocity.parsers.tsv.TsvParser(settings)
                    parser.beginParsing(new _root_.java.io.StringReader($document.s))
                    var n = 0
                    var row: scala.Array[String] = parser.parseNext()

                    while row != null do
                      n += 1
                      row = parser.parseNext()

                    parser.stopParsing()
                    n
                }
              else
                '{
                    val settings = new com.univocity.parsers.csv.CsvParserSettings()
                    settings.getFormat.setLineSeparator("\n")
                    val parser = new com.univocity.parsers.csv.CsvParser(settings)
                    parser.beginParsing(new _root_.java.io.StringReader($document.s))
                    var n = 0
                    var row: scala.Array[String] = parser.parseNext()

                    while row != null do
                      n += 1
                      row = parser.parseNext()

                    parser.stopParsing()
                    n
                }

            case Library.OpenCsv =>
              if tsv then
                '{
                    val parser = new com.opencsv.CSVParserBuilder().withSeparator('\t').build()

                    val reader =
                      new com.opencsv.CSVReaderBuilder(new _root_.java.io.StringReader($document.s))
                        .withCSVParser(parser).build()

                    var n = 0
                    var row: scala.Array[String] = reader.readNext()

                    while row != null do
                      n += 1
                      row = reader.readNext()

                    reader.close()
                    n
                }
              else
                '{
                    val input = new _root_.java.io.StringReader($document.s)
                    val reader = new com.opencsv.CSVReader(input)
                    var n = 0
                    var row: scala.Array[String] = reader.readNext()

                    while row != null do
                      n += 1
                      row = reader.readNext()

                    reader.close()
                    n
                }

            case Library.CommonsCsv =>
              if tsv then
                '{
                    val records =
                      org.apache.commons.csv.CSVFormat.TDF
                        .parse(new _root_.java.io.StringReader($document.s))

                    val it = records.iterator()
                    var n = 0
                    while it.hasNext do { it.next(); n += 1 }
                    records.close()
                    n
                }
              else
                '{
                    val records =
                      org.apache.commons.csv.CSVFormat.DEFAULT
                        .parse(new _root_.java.io.StringReader($document.s))

                    val it = records.iterator()
                    var n = 0
                    while it.hasNext do { it.next(); n += 1 }
                    records.close()
                    n
                }

            case Library.FastCsv =>
              if tsv then
                '{
                    val reader =
                      de.siegmar.fastcsv.reader.CsvReader.builder()
                        .fieldSeparator('\t')
                        .ofCsvRecord(new _root_.java.io.StringReader($document.s))

                    val it = reader.iterator()
                    var n = 0
                    while it.hasNext do { it.next(); n += 1 }
                    reader.close()
                    n
                }
              else
                '{
                    val reader =
                      de.siegmar.fastcsv.reader.CsvReader.builder()
                        .ofCsvRecord(new _root_.java.io.StringReader($document.s))

                    val it = reader.iterator()
                    var n = 0
                    while it.hasNext do { it.next(); n += 1 }
                    reader.close()
                    n
                }

    // A long sheet whose text is all in memory, read whole and read as parts by several
    // tasks. Every cell has a JVM with the same heap and the same collector, one whose own
    // work is done by several threads: under the default, a single-threaded collector would
    // be what the parts wait for. A cell which reads in parts pays for its `supervise`, as a
    // caller with no `Monitor` would, and has a grain small enough that the number of parts
    // is the number asked for.
    val large = Bench(heap = t"2g", gc = t"Parallel")

    // The parts must make the sheet the whole does, and each shape must be one which is
    // divided, or the times below would be those of one parser.
    def divisible(shape: String): Unit =
      import dsvFormats.csvFormat
      val text = caesura.Benchmarks.long(shape, 262144)
      val whole = text.read[Sheet]

      val parts: Optional[Sheet] =
        supervise(Dsv.Parallelism(4, 1024).attempt(text, summon[Dsv.Format]))

      val found: Long = parts.lay(-1L)(census(_))
      assert(found >= 0L, shape+" was not divided")
      assert(found == census(whole), shape+" differs when it is read in parts")

    divisible("plain")
    divisible("quoted")
    divisible("verses")

    suite(m"Parse long sheets in parts"):
      def measure(shape: Text): Unit =
        large(m"Parse $shape")
          ( target = 1*Second, baseline = Reading.Whole, comparison = Baseline(compare = Min) )

        . sized: (_: Reading, extent: Extent) =>
            val size: OperationSize = extent.chars*Byte
            size

        . over(Axis(Reading), Axis(Extent)):
            case (reading, extent) =>
              val name: String = shape.s
              val chars: Int = extent.chars

              reading match
                case Reading.Whole =>
                  '{
                      import dsvFormats.csvFormat
                      caesura.Benchmarks.long($name, $chars).read[Sheet]
                  }

                case Reading.Two =>
                  '{
                      import dsvFormats.csvFormat

                      supervise:
                        given Dsv.Parallelism = Dsv.Parallelism(2, 1024)
                        caesura.Benchmarks.long($name, $chars).read[Sheet]
                  }

                case Reading.Four =>
                  '{
                      import dsvFormats.csvFormat

                      supervise:
                        given Dsv.Parallelism = Dsv.Parallelism(4, 1024)
                        caesura.Benchmarks.long($name, $chars).read[Sheet]
                  }

                case Reading.Eight =>
                  '{
                      import dsvFormats.csvFormat

                      supervise:
                        given Dsv.Parallelism = Dsv.Parallelism(8, 1024)
                        caesura.Benchmarks.long($name, $chars).read[Sheet]
                  }

                case Reading.Streamed =>
                  '{
                      import dsvFormats.csvFormat
                      Chain(caesura.Benchmarks.long($name, $chars)).read[Sheet]
                  }

                case Reading.Univocity =>
                  '{
                      val settings = new com.univocity.parsers.csv.CsvParserSettings()
                      settings.getFormat.setLineSeparator("\n")
                      settings.setMaxCharsPerColumn(65536)
                      val parser = new com.univocity.parsers.csv.CsvParser(settings)

                      parser.parseAll
                        ( new _root_.java.io.StringReader
                            ( caesura.Benchmarks.long($name, $chars).s ) )
                  }

      measure(t"plain")
      measure(t"quoted")
      measure(t"verses")
