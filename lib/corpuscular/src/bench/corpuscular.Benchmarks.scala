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
package corpuscular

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

// CRC-32 and Adler-32 over a PNG chunk's worth of bytes and over a megabyte, against the JDK's
// `java.util.zip` checksums: its CRC-32 is an intrinsic, its Adler-32 plain Java.
object Benchmarks extends Suite("checksum-bench", m"Checksums: Soundness vs java.util.zip"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  // Bytes which do not repeat for a long stretch, so no checksum can benefit from a pattern.
  def bytes(size: Int): Data =
    Array.from(scala.Array.tabulate[Byte](size)(index => (index*31 + index/7).toByte).iterator)

  // The immutable bytes, as the arrays the two `update` methods take.
  lazy val megabyte: scala.Array[Byte]^{} = Universal.cast[scala.Array[Byte]^{}](bytes(1 << 20))
  lazy val chunk: scala.Array[Byte]^{} = Universal.cast[scala.Array[Byte]^{}](bytes(8192))

  def run(): Unit =
    val bench = Bench()
    val megabyteSize: Quantity[Bytes[1]] = (1 << 20)*Byte
    val chunkSize: Quantity[Bytes[1]] = 8192*Byte

    suite(m"CRC-32"):
      bench(m"Soundness  Crc32, 8 KiB")(target = 1*Second, operationSize = chunkSize):
        '{
            val crc = corpuscular.Crc32()
            crc.update(corpuscular.Benchmarks.chunk, 0, 8192)
            crc.value
        }

      bench(m"JDK  java.util.zip.CRC32, 8 KiB")(target = 1*Second, operationSize = chunkSize):
        '{
            val crc = java.util.zip.CRC32()
            crc.update(corpuscular.Benchmarks.chunk, 0, 8192)
            crc.getValue
        }

      bench(m"Soundness  Crc32, 1 MiB")(target = 1*Second, operationSize = megabyteSize):
        '{
            val crc = corpuscular.Crc32()
            crc.update(corpuscular.Benchmarks.megabyte, 0, 1 << 20)
            crc.value
        }

      bench(m"JDK  java.util.zip.CRC32, 1 MiB")(target = 1*Second, operationSize = megabyteSize):
        '{
            val crc = java.util.zip.CRC32()
            crc.update(corpuscular.Benchmarks.megabyte, 0, 1 << 20)
            crc.getValue
        }

    suite(m"Adler-32"):
      bench(m"Soundness  Adler32, 8 KiB")(target = 1*Second, operationSize = chunkSize):
        '{
            val adler = corpuscular.Adler32()
            adler.update(corpuscular.Benchmarks.chunk, 0, 8192)
            adler.value
        }

      bench(m"JDK  java.util.zip.Adler32, 8 KiB")(target = 1*Second, operationSize = chunkSize):
        '{
            val adler = java.util.zip.Adler32()
            adler.update(corpuscular.Benchmarks.chunk, 0, 8192)
            adler.getValue
        }

      bench(m"Soundness  Adler32, 1 MiB")(target = 1*Second, operationSize = megabyteSize):
        '{
            val adler = corpuscular.Adler32()
            adler.update(corpuscular.Benchmarks.megabyte, 0, 1 << 20)
            adler.value
        }

      bench(m"JDK  java.util.zip.Adler32, 1 MiB")
        ( target = 1*Second, operationSize = megabyteSize ):
        '{
            val adler = java.util.zip.Adler32()
            adler.update(corpuscular.Benchmarks.megabyte, 0, 1 << 20)
            adler.getValue
        }

    // The JDK has no CRC-64 to set beside this one.
    suite(m"CRC-64"):
      bench(m"Soundness  Crc64, 8 KiB")(target = 1*Second, operationSize = chunkSize):
        '{
            val crc = corpuscular.Crc64()
            crc.update(corpuscular.Benchmarks.chunk, 0, 8192)
            crc.value
        }

      bench(m"Soundness  Crc64, 1 MiB")(target = 1*Second, operationSize = megabyteSize):
        '{
            val crc = corpuscular.Crc64()
            crc.update(corpuscular.Benchmarks.megabyte, 0, 1 << 20)
            crc.value
        }
