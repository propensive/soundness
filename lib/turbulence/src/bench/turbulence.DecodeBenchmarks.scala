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

// UTF-8 decoding by what is decoded: the mixed corpus, whose ASCII runs are short; ASCII lines;
// and lines of verse with an accented letter or two in each, the shape of most European text.
// Each against the JDK's `String` constructor, whose decoder is an intrinsic.
object DecodeBenchmarks extends Suite("decode-bench", m"UTF-8 decoding by content"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  // ~4 MB of Katharine's lesson from Henry V, III.iv: mostly ASCII, an accent every line or two.
  lazy val accentedData: Data =
    val lines = scala.List
      ( "Comment appelez-vous les ongles? Les ongles? nous les appelons de nails.",
        "Un peu, madame.",
        "Je te prie, m'enseignez; il faut que j'apprenne à parler.",
        "Comment appelez-vous la main en Anglois?",
        "La main? elle est appelée de hand.",
        "De hand. Et les doigts?",
        "Les doigts? ma foi, j'oublie les doigts; mais je me souviendrai.",
        "C'est assez pour une fois: allons-nous à dîner." )

    val builder = new java.lang.StringBuilder(4 << 20)
    var line = 0

    while builder.length < (4 << 20) do
      builder.append(lines((line*5)%lines.length)).append('\n')
      line += 1

    Data(Universal.toString(builder).getBytes("UTF-8").nn*)

  lazy val accentedArray: scala.Array[Byte] = Universal.cast[scala.Array[Byte]](accentedData)

  def run(): Unit =
    val bench = Bench()
    val textSize = turbulence.Benchmarks.textData.length*Byte
    val logSize = turbulence.Benchmarks.logData.length*Byte
    val accentedSize = accentedData.length*Byte

    suite(m"UTF-8 decode by content (4 MB)"):
      bench(m"Soundness  via(Charset) fold, mixed text")
        ( target = 1*Second, operationSize = textSize ):
        '{
            var total = 0L

            turbulence.Benchmarks.textData.stream.via(summon[Charset])
            . drain(region => range => total += (range: Interval).size)

            total
        }

      bench(m"JDK  new String, mixed text")(target = 1*Second, operationSize = textSize):
        '{
            java.lang.String
              ( turbulence.Benchmarks.textArray, java.nio.charset.StandardCharsets.UTF_8 )
            . length
        }

      bench(m"Soundness  via(Charset) fold, ASCII lines")
        ( target = 1*Second, operationSize = logSize ):
        '{
            var total = 0L

            turbulence.Benchmarks.logData.stream.via(summon[Charset])
            . drain(region => range => total += (range: Interval).size)

            total
        }

      bench(m"JDK  new String, ASCII lines")(target = 1*Second, operationSize = logSize):
        '{
            java.lang.String
              ( turbulence.Benchmarks.logArray, java.nio.charset.StandardCharsets.UTF_8 )
            . length
        }

      bench(m"Soundness  via(Charset) fold, accented verse")
        ( target = 1*Second, operationSize = accentedSize ):
        '{
            var total = 0L

            turbulence.DecodeBenchmarks.accentedData.stream.via(summon[Charset])
            . drain(region => range => total += (range: Interval).size)

            total
        }

      bench(m"JDK  new String, accented verse")(target = 1*Second, operationSize = accentedSize):
        '{
            java.lang.String
              ( turbulence.DecodeBenchmarks.accentedArray, java.nio.charset.StandardCharsets.UTF_8 )
            . length
        }
