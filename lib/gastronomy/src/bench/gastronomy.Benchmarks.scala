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
package gastronomy

import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import probably.*
import proscenium.*
import quantitative.*
import quantitative.Byte
import rudiments.*
import sedentary.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// BLAKE3 at the size of a key, a page and a file: the first is one block's compression and
// its finalization, the last is throughput.
object Benchmarks extends Suite("hashing-bench", m"BLAKE3 hashing"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  def bytes(size: Int): Data =
    Array.from(scala.Array.tabulate[Byte](size)(index => (index*31 + index/7).toByte).iterator)

  lazy val keyBytes: Data = bytes(64)
  lazy val pageBytes: Data = bytes(4096)
  lazy val fileBytes: Data = bytes(1 << 20)

  // One byte past a whole number of chunks, so that every chunk but the last may be compressed
  // together: two, four, eight, sixteen and thirty-two of them, then sixty-four.
  lazy val twoChunks: Data = bytes(2049)
  lazy val fourChunks: Data = bytes(4097)
  lazy val eightChunks: Data = bytes(8193)
  lazy val sixteenChunks: Data = bytes(16385)
  lazy val thirtyTwoChunks: Data = bytes(32769)
  lazy val tableBytes: Data = bytes(65537)

  def run(): Unit =
    val bench = Bench()

    val tuned = Blake3.hashOf(fileBytes)(using Blake3.Tuning.Simd)
    val plain = Blake3.hashOf(fileBytes)(using Blake3.Tuning.Scalar)

    assert
      ( java.util.Arrays.equals
          ( Universal.cast[scala.Array[Byte]](tuned), Universal.cast[scala.Array[Byte]](plain) ),
        "BLAKE3 tuned for vectors differs from the scalar hash" )

    // Compared at each size, to find where compressing chunks together starts to pay.
    suite(m"BLAKE3 tuned for vectors"):
      bench(m"Scalar  Blake3.hashOf, 3 KiB")
        ( target = 1*Second, operationSize = 2049*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.twoChunks)(using gastronomy.Blake3.Tuning.Scalar)
            . length }

      bench(m"Simd  Blake3.hashOf, 3 KiB")
        ( target = 1*Second, operationSize = 2049*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.twoChunks)(using gastronomy.Blake3.Tuning.Simd)
            . length }

      bench(m"Scalar  Blake3.hashOf, 5 KiB")
        ( target = 1*Second, operationSize = 4097*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.fourChunks)(using gastronomy.Blake3.Tuning.Scalar)
            . length }

      bench(m"Simd  Blake3.hashOf, 5 KiB")
        ( target = 1*Second, operationSize = 4097*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.fourChunks)(using gastronomy.Blake3.Tuning.Simd)
            . length }

      bench(m"Scalar  Blake3.hashOf, 9 KiB")
        ( target = 1*Second, operationSize = 8193*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.eightChunks)(using gastronomy.Blake3.Tuning.Scalar)
            . length }

      bench(m"Simd  Blake3.hashOf, 9 KiB")
        ( target = 1*Second, operationSize = 8193*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.eightChunks)(using gastronomy.Blake3.Tuning.Simd)
            . length }

      bench(m"Scalar  Blake3.hashOf, 17 KiB")
        ( target = 1*Second, operationSize = 16385*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.sixteenChunks)(using gastronomy.Blake3.Tuning.Scalar)
            . length }

      bench(m"Simd  Blake3.hashOf, 17 KiB")
        ( target = 1*Second, operationSize = 16385*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.sixteenChunks)(using gastronomy.Blake3.Tuning.Simd)
            . length }

      bench(m"Scalar  Blake3.hashOf, 33 KiB")
        ( target = 1*Second, operationSize = 32769*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.thirtyTwoChunks)(using gastronomy.Blake3.Tuning.Scalar)
            . length }

      bench(m"Simd  Blake3.hashOf, 33 KiB")
        ( target = 1*Second, operationSize = 32769*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.thirtyTwoChunks)(using gastronomy.Blake3.Tuning.Simd)
            . length }

      bench(m"Scalar  Blake3.hashOf, 65 KiB")
        ( target = 1*Second, operationSize = 65537*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.tableBytes)(using gastronomy.Blake3.Tuning.Scalar)
            . length }

      bench(m"Simd  Blake3.hashOf, 65 KiB")
        ( target = 1*Second, operationSize = 65537*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.tableBytes)(using gastronomy.Blake3.Tuning.Simd)
            . length }

      bench(m"Scalar  Blake3.hashOf, 1 MiB")
        ( target = 1*Second, operationSize = (1 << 20)*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.fileBytes)(using gastronomy.Blake3.Tuning.Scalar)
            . length }

      bench(m"Simd  Blake3.hashOf, 1 MiB")
        ( target = 1*Second, operationSize = (1 << 20)*Byte ):
        '{ gastronomy.Blake3
            . hashOf(gastronomy.Benchmarks.fileBytes)(using gastronomy.Blake3.Tuning.Simd)
            . length }

    suite(m"BLAKE3 by size"):
      bench(m"Soundness  Blake3.hashOf, 64 B")(target = 1*Second, operationSize = 64*Byte):
        '{ gastronomy.Blake3.hashOf(gastronomy.Benchmarks.keyBytes).length }

      bench(m"Soundness  Blake3.hashOf, 4 KiB")(target = 1*Second, operationSize = 4096*Byte):
        '{ gastronomy.Blake3.hashOf(gastronomy.Benchmarks.pageBytes).length }

      bench(m"Soundness  Blake3.hashOf, 1 MiB")(target = 1*Second, operationSize = (1 << 20)*Byte):
        '{ gastronomy.Blake3.hashOf(gastronomy.Benchmarks.fileBytes).length }
