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
package turbulence

import scala.collection.immutable.IndexedSeq

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import enigmatic.*, blockCipherModes.cbc, blockCipherPaddings.pkcs7
import gastronomy.providers.javaBaseProvider, gastronomy.cryptoPermits.permitUnauthenticatedCrypto
import parasite.*, threads.virtualThreads, probates.panicProbate
import anticipation.*
import contingency.*, strategies.throwUnsafely
import denominative.*
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import hieroglyph.*, charsets.utf8Charset, codepages.utf8Codepage,
    textSanitizers.strictSanitizer
import lineSeparation.adaptiveLinefeedLineSeparation
import monotonous.*, alphabets.base64Standard, alphabets.hexLowerCase, alphabets.base32LowerCase
import prepositional.*
import probably.*
import proscenium.*
import quantitative.*
import quantitative.Byte
import rudiments.*
import sedentary.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*
import zephyrine.*
import pneumatic.*

// Hex at four sizes, each way: a digest, a line, a page and a whole corpus, against the JDK's
// `HexFormat`, which is not an intrinsic. A suite of its own, since `Benchmarks` has reached the
// size of class a JVM accepts.
object HexBenchmarks extends Suite("hex-bench", m"Hex encoding: Soundness vs the JDK"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  // The hex corpora: a digest, a line, a page and the whole streaming corpus, with their
  // encodings.
  lazy val hexDigest: Data = turbulence.Benchmarks.slice(0, 32)
  lazy val hexLine: Data = turbulence.Benchmarks.slice(0, 256)
  lazy val hexPage: Data = turbulence.Benchmarks.slice(0, 4096)
  lazy val hexCorpus: Data = turbulence.Benchmarks.input
  lazy val hexDigestArray: scala.Array[Byte] = Universal.cast[scala.Array[Byte]](hexDigest)
  lazy val hexLineArray: scala.Array[Byte] = Universal.cast[scala.Array[Byte]](hexLine)
  lazy val hexPageArray: scala.Array[Byte] = Universal.cast[scala.Array[Byte]](hexPage)
  lazy val hexCorpusArray: scala.Array[Byte] = turbulence.Benchmarks.inputArray
  lazy val hexDigestText: Text = hexDigest.serialize[Hex]
  lazy val hexLineText: Text = hexLine.serialize[Hex]
  lazy val hexPageText: Text = hexPage.serialize[Hex]
  lazy val hexCorpusText: Text = hexCorpus.serialize[Hex]

  def run(): Unit =
    val bench = Bench()

    suite(m"Hex encode and decode by size"):
      bench(m"Soundness  serialize[Hex]  32 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexDigest.length*Byte ):
        '{ turbulence.HexBenchmarks.hexDigest.serialize[Hex].s.length }

      bench(m"JDK  HexFormat.formatHex  32 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexDigest.length*Byte ):
        '{ java.util.HexFormat.of.nn.formatHex(turbulence.HexBenchmarks.hexDigestArray).nn.length }

      bench(m"Soundness  deserialize[Hex]  32 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexDigest.length*Byte ):
        '{ turbulence.HexBenchmarks.hexDigestText.deserialize[Hex].length }

      bench(m"JDK  HexFormat.parseHex  32 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexDigest.length*Byte ):
        '{ java.util.HexFormat.of.nn.parseHex(turbulence.HexBenchmarks.hexDigestText.s).nn.length }

      bench(m"Soundness  serialize[Hex]  256 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexLine.length*Byte ):
        '{ turbulence.HexBenchmarks.hexLine.serialize[Hex].s.length }

      bench(m"JDK  HexFormat.formatHex  256 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexLine.length*Byte ):
        '{ java.util.HexFormat.of.nn.formatHex(turbulence.HexBenchmarks.hexLineArray).nn.length }

      bench(m"Soundness  deserialize[Hex]  256 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexLine.length*Byte ):
        '{ turbulence.HexBenchmarks.hexLineText.deserialize[Hex].length }

      bench(m"JDK  HexFormat.parseHex  256 B")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexLine.length*Byte ):
        '{ java.util.HexFormat.of.nn.parseHex(turbulence.HexBenchmarks.hexLineText.s).nn.length }

      bench(m"Soundness  serialize[Hex]  4 KiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexPage.length*Byte ):
        '{ turbulence.HexBenchmarks.hexPage.serialize[Hex].s.length }

      bench(m"Soundness  serialize[Hex], tuned for vectors  4 KiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexPage.length*Byte ):
        '{
            import performanceTuning.simdHexEncoding
            turbulence.HexBenchmarks.hexPage.serialize[Hex].s.length
        }

      bench(m"JDK  HexFormat.formatHex  4 KiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexPage.length*Byte ):
        '{ java.util.HexFormat.of.nn.formatHex(turbulence.HexBenchmarks.hexPageArray).nn.length }

      bench(m"Soundness  deserialize[Hex]  4 KiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexPage.length*Byte ):
        '{ turbulence.HexBenchmarks.hexPageText.deserialize[Hex].length }

      bench(m"JDK  HexFormat.parseHex  4 KiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexPage.length*Byte ):
        '{ java.util.HexFormat.of.nn.parseHex(turbulence.HexBenchmarks.hexPageText.s).nn.length }

      bench(m"Soundness  serialize[Hex]  4 MiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexCorpus.length*Byte ):
        '{ turbulence.HexBenchmarks.hexCorpus.serialize[Hex].s.length }

      bench(m"Soundness  serialize[Hex], tuned for vectors  4 MiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexCorpus.length*Byte ):
        '{
            import performanceTuning.simdHexEncoding
            turbulence.HexBenchmarks.hexCorpus.serialize[Hex].s.length
        }

      bench(m"JDK  HexFormat.formatHex  4 MiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexCorpus.length*Byte ):
        '{ java.util.HexFormat.of.nn.formatHex(turbulence.HexBenchmarks.hexCorpusArray).nn.length }

      bench(m"Soundness  deserialize[Hex]  4 MiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexCorpus.length*Byte ):
        '{ turbulence.HexBenchmarks.hexCorpusText.deserialize[Hex].length }

      bench(m"JDK  HexFormat.parseHex  4 MiB")
        ( target = 1*Second, operationSize = turbulence.HexBenchmarks.hexCorpus.length*Byte ):
        '{ java.util.HexFormat.of.nn.parseHex(turbulence.HexBenchmarks.hexCorpusText.s).nn.length }
