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
package stratiform

import scala.sys

import scala.language.unsafeNulls
import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import denominative.*
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import hieroglyph.*, codepages.utf8Codepage
import parasite.*, threads.virtualThreads, probates.cancelProbate
import probably.*
import proscenium.*
import quantitative.*
import quantitative.Byte
import sedentary.*
import spectacular.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*
import zephyrine.*

// Parser-throughput benchmarks against TEL-converted versions of the
// eight JSON samples that the `jacinta.Benchmarks` suite uses. The
// JSON → TEL conversion (and the inferred Tels schema for each
// sample) are produced one-off by `etc/json-to-tel-bench.py` and
// committed under `lib/stratiform/res/bench/stratiform/`. The bench
// runs both the schemaless and the schema-aware parse path so the
// effect of the §19.5 schema-driven recovery overhead can be read
// directly off the table.

// The BinTEL decode corpus: an order book mirroring the crossparse corpus's
// shape, without its sum — a sum in field position derives to an
// unresolvable schema Reference, which BinTEL's AST path cannot decode
// either. Top-level, so the schema derivation and the generated parser see
// ordinary class symbols.
case class BLineItem(sku: Text, description: Text, quantity: Int, price: Double, taxed: Boolean)
case class BCustomer(id: Long, name: Text, email: Text, region: Text)

case class BOrder
  ( reference: Text, customer: BCustomer, items: List[BLineItem], priority: Boolean,
    discount: Double )

case class BOrders(orders: List[BOrder])

// The serialization corpus: the 500-entry log document of `example5.tel`, as case classes, so
// that it can be encoded to a `Tel` whose atoms hold strings, as a server's response would.
case class BLog
  ( timestamp: Long, level: Text, service: Text, requestId: Text, userId: Int, message: Text )

case class BLogs(logs: List[BLog])

// The long-text corpus: speeches, most of whose bytes are the content of `lines`. The other
// documents are short tokens throughout, so they say nothing of how fast long content is
// passed over.
case class BSpeech(speaker: Text, play: Text, act: Int, scene: Int, lines: Text)
case class BSpeeches(speeches: List[BSpeech])

object Benchmarks extends Suite("tel-bench", m"Stratiform parser benchmarks"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  // Load a benchmark resource as raw UTF-8 bytes.
  private def loadBytes(name: String): Data =
    val stream = runtimeClass(this).getResourceAsStream("/stratiform/" + name)
    if stream == null then sys.error("missing benchmark resource: " + name)
    val out = new _root_.java.io.ByteArrayOutputStream
    val buf = new scala.Array[Byte](8192)
    var n = stream.read(buf)
    while n >= 0 do
      if n > 0 then out.write(buf, 0, n)
      n = stream.read(buf)

    stream.close()
    Array.unsafeFrozen(out.toByteArray.nn)

  // Load and parse a schema TEL document into a Tels via the
  // reconstructor — this is the schema the parser will use to drive
  // §19.5 recovery on the matching data file.
  private def loadSchema(name: String): Tels =
    val bytes = loadBytes(name)
    val tel = Tel.parse(bytes)
    tel.as[Tels]

  // Pre-load every example: the bench harness re-runs each `bench`
  // block thousands of times, so loading the resource per iteration
  // would skew the measurement towards the resource I/O.
  lazy val example1Bytes:  Data = loadBytes("example1.tel")
  lazy val example2Bytes:  Data = loadBytes("example2.tel")
  lazy val example3Bytes:  Data = loadBytes("example3.tel")
  lazy val example4Bytes:  Data = loadBytes("example4.tel")
  lazy val example5Bytes:  Data = loadBytes("example5.tel")
  lazy val example6Bytes:  Data = loadBytes("example6.tel")
  lazy val example7Bytes:  Data = loadBytes("example7.tel")
  lazy val example8Bytes:  Data = loadBytes("example8.tel")

  lazy val example1Schema: Tels = loadSchema("example1.schema.tel")
  lazy val example2Schema: Tels = loadSchema("example2.schema.tel")
  lazy val example3Schema: Tels = loadSchema("example3.schema.tel")
  lazy val example4Schema: Tels = loadSchema("example4.schema.tel")
  lazy val example5Schema: Tels = loadSchema("example5.schema.tel")
  lazy val example6Schema: Tels = loadSchema("example6.schema.tel")
  lazy val example7Schema: Tels = loadSchema("example7.schema.tel")
  lazy val example8Schema: Tels = loadSchema("example8.schema.tel")

  def lineItem(order: Int, item: Int): BLineItem =
    BLineItem
      ( sku         = t"SKU-$order-$item",
        description = t"component-${(order*7 + item*3) % 20}-assembly",
        quantity    = (order + item) % 9 + 1,
        price       = ((order*13 + item*7) % 400).toDouble + 0.25*(item % 4),
        taxed       = (order + item) % 2 == 0 )

  def order(index: Int): BOrder =
    val regions = List("north", "south", "east", "west")

    BOrder
      ( reference = t"ORD-2026-${1000 + index}",
        customer  = BCustomer
          ( id     = 10000L + index,
            name   = t"customer-$index",
            email  = t"user$index@example.com",
            region = regions.stdlib(index % 4) ),
        items     = List.tabulate(6)(lineItem(index, _)),
        priority  = index % 3 == 0,
        discount  = 0.25*(index % 3) )

  lazy val bintelCorpus: BOrders = BOrders(List.tabulate(12)(order(_)))
  lazy val bintelData: Data = bintelCorpus.bintel

  given bintelParsable: (BOrders is Bintel.Parsable) = BintelInlinable.parsable[BOrders]

  // ── Serialization ──────────────────────────────────────────────────────
  //
  // Every arm writes the 500-entry log document to a discarding `OutputStream`, as a server
  // writing a response body would: once parsed from `example5.tel`, whose atoms are slices of
  // the parser's arena, and once encoded from case classes, whose atoms are strings. `show`
  // renders the whole text first; `emit` streams chunks from a fiber, or pushes them
  // synchronously as text or as UTF-8 bytes; and `lend` lends its own UTF-8 blocks.
  lazy val logsParsed: Tel = Tel.parse(example5Bytes)

  lazy val logsEncoded: Tel =
    import Tel.given
    val levels = scala.Array("info", "debug", "warn", "error")
    val services = scala.Array("auth", "api", "db", "cache", "worker")

    def log(index: Int): BLog =
      BLog
        ( 1700000000L + index, levels(index & 3), services(index%5),
          ("req-"+index), 1000 + index%50, ("event "+index+" processed") )

    BLogs(List.tabulate(500)(log(_))).encode

  // ── Long text ──────────────────────────────────────────────────────────
  //
  // Speeches as an encoder writes them, parsed back: each speech on one line of prose, and
  // each broken into lines of verse, so that a value is a single long line in one document
  // and a block of several lines in the other.
  val speeches: scala.Array[(String, String, Int, Int, String)] =
    scala.Array
      ( ( "Hamlet", "Hamlet", 3, 1,
          "To be, or not to be, that is the question: Whether 'tis nobler in the mind to "+
          "suffer The slings and arrows of outrageous fortune, Or to take arms against a sea "+
          "of troubles And by opposing end them." ),
        ( "Portia", "The Merchant of Venice", 4, 1,
          "The quality of mercy is not strain'd, It droppeth as the gentle rain from heaven "+
          "Upon the place beneath: it is twice blest; It blesseth him that gives and him "+
          "that takes: 'Tis mightiest in the mightiest: it becomes The throned monarch "+
          "better than his crown." ),
        ( "Jaques", "As You Like It", 2, 7,
          "All the world's a stage, And all the men and women merely players: They have "+
          "their exits and their entrances; And one man in his time plays many parts, His "+
          "acts being seven ages." ),
        ( "Prospero", "The Tempest", 4, 1,
          "Our revels now are ended. These our actors, As I foretold you, were all spirits "+
          "and Are melted into air, into thin air: And, like the baseless fabric of this "+
          "vision, The cloud-capp'd towers, the gorgeous palaces, The solemn temples, the "+
          "great globe itself, Yea, all which it inherit, shall dissolve And, like this "+
          "insubstantial pageant faded, Leave not a rack behind." ),
        ( "King Henry", "Henry V", 3, 1,
          "Once more unto the breach, dear friends, once more; Or close the wall up with our "+
          "English dead. In peace there's nothing so becomes a man As modest stillness and "+
          "humility: But when the blast of war blows in our ears, Then imitate the action of "+
          "the tiger." ) )

  // A speech's words as lines of verse: a line is ended at the first space after its
  // fortieth character.
  def verse(words: String): String =
    val sb = new _root_.java.lang.StringBuilder
    var column = 0
    var index = 0

    while index < Primitive.length(words) do
      val char = Primitive.charAt(words, index)
      if char == ' ' && column >= 40 then { sb.append('\n'); column = 0 }
      else { sb.append(char); column += 1 }
      index += 1

    Universal.toString(sb).nn

  def speechesBytes(count: Int)(rewrite: String => String): Data =
    import Tel.given

    def speech(index: Int): BSpeech =
      val (speaker, play, act, scene, words) = speeches(index%speeches.length)
      val next = speeches((index + 1)%speeches.length)(4)
      val lines = if index%3 == 2 then words+" "+next else words
      BSpeech(speaker, play, act, scene, rewrite(lines))

    BSpeeches(List.tabulate(count)(speech(_))).encode.show.in[Data]

  lazy val proseBytes: Data = speechesBytes(300)(identity)
  lazy val verseBytes: Data = speechesBytes(300)(verse)

  // Called by the agreement checks in `run()` as well as by the staged bodies.
  def decodeBintelAst(): BOrders = Bintel.read[BOrders](bintelData)
  def decodeBintelInlined(): BOrders = Bintel.parse[BOrders](bintelData)

  def run(): Unit =
    val bench = Bench()

    assert(decodeBintelInlined() == bintelCorpus, "BinTEL inlined decode disagrees")
    assert(decodeBintelAst() == bintelCorpus, "BinTEL AST decode disagrees")

    suite(m"Decode a BinTEL order corpus to case classes"):
      bench(m"BinTEL inlined")
        (target = 1*Second, warmups = 15):
        '{ stratiform.Benchmarks.decodeBintelInlined() }

      bench(m"BinTEL via AST")(target = 1*Second):
        '{ stratiform.Benchmarks.decodeBintelAst() }

    suite(m"Write 500 log entries, parsed from example5.tel, to an output stream"):
      val size = Primitive.getBytes(stratiform.Benchmarks.logsParsed.show, "UTF-8").length*Byte

      bench(m"show, then write the whole text")(target = 1*Second, operationSize = size):
        '{
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = stratiform.Benchmarks.logsParsed.show
            java.io.OutputStream.nullOutputStream().nn.write(Primitive.getBytes(text, utf8))
        }

      bench(m"emit, streamed chunk by chunk")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn

            supervise:
              Tel.emit(stratiform.Benchmarks.logsParsed).each: chunk =>
                out.write(Primitive.getBytes(chunk, utf8))
        }

      bench(m"emit, pushed synchronously")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val tel = stratiform.Benchmarks.logsParsed
            Tel.emit[Text](tel, chunk => out.write(Primitive.getBytes(chunk, utf8)))
        }

      bench(m"emit, pushed as UTF-8 bytes")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val tel = stratiform.Benchmarks.logsParsed
            Tel.emit[Data](tel, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        }

      bench(m"lend, borrowed UTF-8 blocks")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn

            Tel.lend(stratiform.Benchmarks.logsParsed): region =>
              interval =>
                val extent: Interval = interval
                val raw = unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw))
                out.write(raw, extent.start.n0, extent.size)
        }

    suite(m"Write 500 log entries, encoded from case classes, to an output stream"):
      val size = Primitive.getBytes(stratiform.Benchmarks.logsEncoded.show, "UTF-8").length*Byte

      bench(m"show, then write the whole text")(target = 1*Second, operationSize = size):
        '{
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = stratiform.Benchmarks.logsEncoded.show
            java.io.OutputStream.nullOutputStream().nn.write(Primitive.getBytes(text, utf8))
        }

      bench(m"emit, streamed chunk by chunk")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn

            supervise:
              Tel.emit(stratiform.Benchmarks.logsEncoded).each: chunk =>
                out.write(Primitive.getBytes(chunk, utf8))
        }

      bench(m"emit, pushed synchronously")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val tel = stratiform.Benchmarks.logsEncoded
            Tel.emit[Text](tel, chunk => out.write(Primitive.getBytes(chunk, utf8)))
        }

      bench(m"emit, pushed as UTF-8 bytes")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            val tel = stratiform.Benchmarks.logsEncoded
            Tel.emit[Data](tel, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        }

      bench(m"lend, borrowed UTF-8 blocks")(target = 1*Second, operationSize = size):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn

            Tel.lend(stratiform.Benchmarks.logsEncoded): region =>
              interval =>
                val extent: Interval = interval
                val raw = unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw))
                out.write(raw, extent.start.n0, extent.size)
        }

    suite(m"Example 1 — web-app servlet config"):
      val size = example1Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example1Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example1Bytes, stratiform.Benchmarks.example1Schema )
          }

    suite(m"Example 2 — small menu fragment"):
      val size = example2Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example2Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example2Bytes, stratiform.Benchmarks.example2Schema )
          }

    suite(m"Example 3 — SVG viewer menu"):
      val size = example3Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example3Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example3Bytes, stratiform.Benchmarks.example3Schema )
          }

    suite(m"Example 4 — 100 user records"):
      val size = example4Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example4Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example4Bytes, stratiform.Benchmarks.example4Schema )
          }

    suite(m"Example 5 — 500 log entries"):
      val size = example5Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example5Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example5Bytes, stratiform.Benchmarks.example5Schema )
          }

    suite(m"Example 6 — 50 high-precision blockchain transactions"):
      val size = example6Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example6Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example6Bytes, stratiform.Benchmarks.example6Schema )
          }

    suite(m"Example 7 — 1000 small integers"):
      val size = example7Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example7Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example7Bytes, stratiform.Benchmarks.example7Schema )
          }

    suite(m"Example 8 — 1000 small decimals"):
      val size = example8Bytes.length*Byte

      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = size ):
        '{ Tel.parse(stratiform.Benchmarks.example8Bytes) }

      bench(m"Parse (schema-aware)")(target = 1*Second, operationSize = size):
        ' {
            Tel.parse
             ( stratiform.Benchmarks.example8Bytes, stratiform.Benchmarks.example8Schema )
          }

    suite(m"300 speeches, each on one line"):
      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = proseBytes.length*Byte ):
        '{ Tel.parse(stratiform.Benchmarks.proseBytes) }

    suite(m"300 speeches, each in lines of verse"):
      bench(m"Parse (no schema)")
       ( target = 1*Second, operationSize = verseBytes.length*Byte ):
        '{ Tel.parse(stratiform.Benchmarks.verseBytes) }
