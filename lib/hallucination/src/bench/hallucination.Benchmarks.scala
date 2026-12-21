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
package hallucination

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import iridescence.*
import probably.*
import proscenium.*
import quantitative.*
import quantitative.Byte
import sedentary.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// The encoders which keep working tables as they go. A GIF is encoded by counting every colour
// of the raster, cutting the colours down to a palette of 256, and looking each pixel's index
// up again, so its row is two passes over a table keyed by colour. In the lossy WebP encoder,
// the boolean entropy coder writes every bit of a VP8 frame one at a time into a growing byte
// buffer, and a carry reaches back into bytes already written, so its row is the tight signal
// for that buffer; the whole-frame row shows what share of an encode it is. Each body is a
// method here, since the encoder's classes are private to the package and a staged body may
// only name what is public.
object Benchmarks extends Suite("raster-bench", m"Hallucination benchmarks"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  val side: Int = 256
  val bits: Int = 1 << 20

  lazy val source: Raster =
    Raster(side, side)((x, y) => Chroma((x*5 + y) & 255, (y*7) & 255, ((x + y)*3) & 255))

  // A million bits at mixed probabilities from a fixed generator: about 130 kB of output.
  def entropy(): Int =
    val encoder: Vp8BoolEncoder^ = Vp8BoolEncoder()
    var seed = 0x2545f491L
    var count = 0

    while count < bits do
      seed = seed*6364136223846793005L + 1442695040888963407L
      encoder.writeBool((seed >>> 40 & 1) == 1, 1 + ((seed >>> 48) & 0xff).toInt.min(254))
      count += 1

    encoder.bytes.length

  // The source has some tens of thousands of colours, so the palette is cut by median.
  def gif(): Int = GifCodec.encode(source).length

  def lossy(): Int = WebpCodec.encodeLossy(source, 75).length

  def run(): Unit =
    val bench = Bench()
    source

    suite(m"GIF"):
      bench(m"encode a 256 by 256 raster of many colours")
        ( target = 2*Second, operationSize = (side*side*3)*Byte ):
        '{ hallucination.Benchmarks.gif() }

    suite(m"Lossy WebP"):
      bench(m"write a million bits through the boolean encoder")
        ( target = 2*Second, operationSize = (bits/8)*Byte ):
        '{ hallucination.Benchmarks.entropy() }

      bench(m"encode a 256 by 256 raster at quality 75")
        ( target = 2*Second, operationSize = (side*side*3)*Byte ):
        '{ hallucination.Benchmarks.lossy() }
