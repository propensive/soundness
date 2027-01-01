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
import turbulence.*
import vacuous.*
import zephyrine.*

// What it costs to write a RaTEL image and to read one back: the canonical writer, which
// lays out a document's rows and loads its index; the reader's verification of an image and
// its recovery of the document; and the two ways an image is written from another's rows,
// sealed and with slack. The document is a playbill of parts, each with a key, so that the
// image has an index to sort and to load, and each with several lines, so that it has
// lists.
object RatelBenchmarks extends Suite("ratel-bench", m"Stratiform RaTEL benchmarks"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  val parts: Int = 2000

  lazy val schema: Tels =
    val text =
      Text("""|tel 1.0 specification.tel/tels:2.1.0
          |
          |name playbill
          |
          |record Part
          |  field name String key
          |  field play String
          |  field line String repeatable
          |  field note String optional
          |
          |document
          |  field part Part repeatable
          |""".stripMargin)

    Tels.Validation.validate(text.read[Tel].as[Tels])

  private val plays: scala.List[String] =
    scala.List("Hamlet", "Macbeth", "Othello", "King Lear", "The Tempest", "Twelfth Night")

  private val lines: scala.List[String] =
    scala.List
      ( "To be, or not to be, that is the question", "Out, out, brief candle",
        "The readiness is all", "Nothing will come of nothing",
        "We are such stuff as dreams are made on", "If music be the food of love, play on",
        "The rest is silence" )

  // The parts are not in the order of their keys, so the index has sorting to do.
  lazy val document: Tel =
    val builder = new java.lang.StringBuilder("tel 1.0\n")
    var index = 0

    while index < parts do
      val number = index*7919%parts
      builder.append("\npart\n  name part-").append("%06d".stdlib.format(number)).append('\n')
      builder.append("  play  ").append(plays(number%plays.length)).append('\n')
      var line = 0

      while line < 1 + number%5 do
        builder.append("  line  ").append(lines((number + line)%lines.length)).append('\n')
        line += 1

      if number%3 == 0 then builder.append("  note  Enter, attended\n")
      index += 1

    Universal.toString(builder).nn.read[Tel]

  lazy val element: Tel.Element = Tel.Type.assign(document, schema)
  lazy val image: Data = Ratel.encode(element, schema).data

  def encode(): Int = Ratel.encode(element, schema).data.length
  def verify(): Unit = Ratel.open(Offheap(image)).verify()
  def materialise(): Int = Ratel.open(Offheap(image)).materialise().children.length

  def seal(): Long =
    val target = Holding()
    Ratel.open(Offheap(image)).seal(target)
    target.u64(8L)

  def repack(): Long =
    val target = Holding()
    Ratel.open(Offheap(image)).repack(target, 2.0)
    target.u64(8L)

  def run(): Unit =
    val bench = Bench()
    val size = image.length*Byte

    // The writers agree before they are timed: an image sealed from another's rows is the
    // image the canonical writer makes.
    assert(seal() == image.length.toLong, "a sealed image is not as long as the canonical one")
    assert(materialise() == parts, "the image does not hold every part")
    verify()

    suite(m"A playbill of 2000 parts, with an index of their names"):
      bench(m"Write the image from the document")(target = 1*Second, operationSize = size):
        '{ stratiform.RatelBenchmarks.encode() }

      bench(m"Verify the image")(target = 1*Second, operationSize = size):
        '{ stratiform.RatelBenchmarks.verify() }

      bench(m"Recover the document from the image")(target = 1*Second, operationSize = size):
        '{ stratiform.RatelBenchmarks.materialise() }

      bench(m"Seal the image from its rows")(target = 1*Second, operationSize = size):
        '{ stratiform.RatelBenchmarks.seal() }

      bench(m"Repack the image with slack")(target = 1*Second, operationSize = size):
        '{ stratiform.RatelBenchmarks.repack() }
