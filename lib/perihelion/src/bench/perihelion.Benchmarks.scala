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
package perihelion

import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import gossamer.*
import phalanx.*, simdBackends.adaptiveSimd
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

// Unmasking a payload, which is also how a client masks one, at 64 bytes, 4 KiB and 1 MiB.
// The byte loop beside it is the tidy scalar form: the key's four bytes in locals, no `%`.
object Benchmarks extends Suite("websocket-bench", m"WebSocket frame masking"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  def bytes(size: Int): Data =
    Array.from(scala.Array.tabulate[Byte](size)(index => (index*31 + index/7).toByte).iterator)

  lazy val maskKey: Data = Array.from(scala.Iterator(0x37, 0xfa, 0x21, 0x3d).map(_.toByte))
  lazy val message: Data = bytes(64)
  lazy val page: Data = bytes(4096)
  lazy val file: Data = bytes(1 << 20)

  def scalar(payload: Data, mask: Data): Data =
    val k0 = mask.readUnchecked(0)
    val k1 = mask.readUnchecked(1)
    val k2 = mask.readUnchecked(2)
    val k3 = mask.readUnchecked(3)

    Data.fill(payload.length): index =>
      val key = (index & 3) match
        case 0 => k0
        case 1 => k1
        case 2 => k2
        case _ => k3

      (payload.readUnchecked(index) ^ key).toByte

  // Spike: masking through Phalanx, to learn whether vectors beat the word loop. In byte lanes,
  // each byte is XOR-ed with the key's byte at its index modulo four, looked up in a table of
  // the key four times over, so there is no tail; in `Long` lanes, eight bytes at a time with the
  // key repeated twice, and the bytes after the last whole word one at a time.
  def lanes(payload: Data, mask: Data): Data =
    val table: Data = Data.fill(16)(index => mask.readUnchecked(index & 3))
    val out: Array[Byte]^ = Array.allocate[Byte](payload.length)

    payload.simd: byte =>
      out.simd: target =>
        target() = byte ^ byte.index.lookup(table)

    Array.freeze(out)

  def longLanes(payload: Data, mask: Data): Data =
    val key =
      (mask.readUnchecked(0) & 0xff) | ((mask.readUnchecked(1) & 0xff) << 8)
      | ((mask.readUnchecked(2) & 0xff) << 16) | ((mask.readUnchecked(3) & 0xff) << 24)

    val repeated = (key & 0xffffffffL) | (key.toLong << 32)
    val length = payload.length
    val out: Array[Byte]^ = Array.allocate[Byte](length)

    payload.simd: word =>
      out.simd: target =>
        target.littleEndian[Long]() = word.littleEndian[Long] ^ repeated

    var index = length & ~7

    while index < length do
      out(index) = (payload.readUnchecked(index) ^ (key >>> ((index & 3)*8))).toByte
      index += 1

    Array.freeze(out)

  def run(): Unit =
    // Pre-flight: the spike's variants must agree with `unmask` before they are timed. Plain
    // checks, since a benchmark run skips test rows.
    for size <- scala.List(0, 1, 7, 64, 4099, 1 << 20) do
      val payload = bytes(size)
      val expected = perihelion.Websocket.Frame.unmask(payload, maskKey)
      if !Array.same(lanes(payload, maskKey), expected) then throw IllegalStateException(s"lanes: $size")
      if !Array.same(longLanes(payload, maskKey), expected) then throw IllegalStateException(s"longs: $size")

    val bench = Bench()

    suite(m"Unmask a payload of 64 B"):
      bench(m"Soundness  Frame.unmask, 64 B")(target = 1*Second, operationSize = 64*Byte):
        '{
            perihelion.Websocket.Frame
            . unmask(perihelion.Benchmarks.message, perihelion.Benchmarks.maskKey)
            . length
        }

      bench(m"Phalanx byte lanes, 64 B")(target = 1*Second, operationSize = 64*Byte):
        '{ perihelion.Benchmarks.lanes(perihelion.Benchmarks.message, perihelion.Benchmarks.maskKey).length }

      bench(m"Phalanx Long lanes, 64 B")(target = 1*Second, operationSize = 64*Byte):
        '{
            perihelion.Benchmarks.longLanes(perihelion.Benchmarks.message, perihelion.Benchmarks.maskKey)
            . length
        }

      bench(m"Byte loop, key in locals, 64 B")(target = 1*Second, operationSize = 64*Byte):
        '{
            perihelion.Benchmarks.scalar(perihelion.Benchmarks.message, perihelion.Benchmarks.maskKey)
            . length
        }

    suite(m"Unmask a payload of 4 KiB"):
      bench(m"Soundness  Frame.unmask, 4 KiB")(target = 1*Second, operationSize = 4096*Byte):
        '{
            perihelion.Websocket.Frame
            . unmask(perihelion.Benchmarks.page, perihelion.Benchmarks.maskKey)
            . length
        }

      bench(m"Phalanx byte lanes, 4 KiB")(target = 1*Second, operationSize = 4096*Byte):
        '{ perihelion.Benchmarks.lanes(perihelion.Benchmarks.page, perihelion.Benchmarks.maskKey).length }

      bench(m"Phalanx Long lanes, 4 KiB")(target = 1*Second, operationSize = 4096*Byte):
        '{
            perihelion.Benchmarks.longLanes(perihelion.Benchmarks.page, perihelion.Benchmarks.maskKey)
            . length
        }

      bench(m"Byte loop, key in locals, 4 KiB")(target = 1*Second, operationSize = 4096*Byte):
        '{
            perihelion.Benchmarks.scalar(perihelion.Benchmarks.page, perihelion.Benchmarks.maskKey)
            . length
        }

    suite(m"Unmask a payload of 1 MiB"):
      bench(m"Soundness  Frame.unmask, 1 MiB")(target = 1*Second, operationSize = (1 << 20)*Byte):
        '{
            perihelion.Websocket.Frame
            . unmask(perihelion.Benchmarks.file, perihelion.Benchmarks.maskKey)
            . length
        }

      bench(m"Phalanx byte lanes, 1 MiB")(target = 1*Second, operationSize = (1 << 20)*Byte):
        '{ perihelion.Benchmarks.lanes(perihelion.Benchmarks.file, perihelion.Benchmarks.maskKey).length }

      bench(m"Phalanx Long lanes, 1 MiB")(target = 1*Second, operationSize = (1 << 20)*Byte):
        '{
            perihelion.Benchmarks.longLanes(perihelion.Benchmarks.file, perihelion.Benchmarks.maskKey)
            . length
        }

      bench(m"Byte loop, key in locals, 1 MiB")(target = 1*Second, operationSize = (1 << 20)*Byte):
        '{
            perihelion.Benchmarks.scalar(perihelion.Benchmarks.file, perihelion.Benchmarks.maskKey)
            . length
        }
