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
package zephyrine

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
import murmuration.to

object Benchmarks extends Suite("parsing-bench", m"Zephyrine benchmarks"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice
  given prefixes:    Prefixes        = Prefixes(List(Kilo, Mega, Giga, Tera))

  // ─── inputs ───────────────────────────────────────────────────────────────

  // A 10 KB single-block string of `'a'`s. Used to measure linear-iteration
  // throughput when the cursor never crosses a block boundary.
  lazy val text10k: Text = Text("a".repeat(10000).nn)

  // The same 10 KB total, split into 100 blocks of 100 chars. Forces the
  // cursor's slow path (`forward`) to fire 99 times per pass.
  lazy val text10kFragments: List[Text] =
    List.tabulate(100)(_ => Text("a".repeat(100).nn))

  // A 10 KB block of bytes (all 'A') for `Cursor[Data]` linear iteration.
  lazy val data10k: Data =
    val arr = new scala.Array[Byte](10000)
    var i = 0
    while i < arr.length do { arr(i) = 0x41.toByte; i += 1 }
    Array.unsafeFrozen(arr)

  // The same 10 KB of bytes as 100 × 100-byte blocks, pulled through a `Stream`
  // by the stream-backed cursor factory.
  lazy val data10kFragments: List[Data] =
    List.tabulate(100): _ =>
      val arr = new scala.Array[Byte](100)
      var i = 0
      while i < arr.length do { arr(i) = 0x41.toByte; i += 1 }
      Array.unsafeFrozen(arr)

  // A 10 KB string with a single space at offset 9000. Used to drive `seek`
  // through 9000 non-matching positions before returning.
  lazy val textWithSpace: Text =
    val sb = new _root_.java.lang.StringBuilder(10000)
    var i = 0; while i < 9000 do { sb.append('a'); i += 1 }
    sb.append(' ')
    i = 0; while i < 999 do { sb.append('a'); i += 1 }
    Text(Universal.toString(sb).nn)

  // 64 KiB of bytes with a space every `spacing` bytes, for seeking from one delimiter to the
  // next: at 10 bytes the cost is each call's setup, at 9000 it is the scan.
  def spaced(spacing: Int): Data =
    Array.from
      ( scala.Array.tabulate[Byte](65536)(index => if index%spacing == spacing - 1 then 32 else 97)
        . iterator )

  lazy val spaced10:   Data = spaced(10)
  lazy val spaced60:   Data = spaced(60)
  lazy val spaced600:  Data = spaced(600)
  lazy val spaced9000: Data = spaced(9000)

  // A short input whose first three chars match the literal "xml" used by
  // `Cursor.consume` — measures the inline `consume` macro on a hit.
  lazy val xmlInput: Text = Text("xml...........................................")

  // ─── benchmarks ───────────────────────────────────────────────────────────

  def run(): Unit =
    val bench = Bench()

    val text10kSize:        Quantity[Bytes[1]] = 10000*Byte
    val xmlInputSize:       Quantity[Bytes[1]] = 47*Byte
    val textWithSpaceSize:  Quantity[Bytes[1]] = 10000*Byte
    val spacedSize:         Quantity[Bytes[1]] = 65536*Byte

    suite(m"Linear iteration"):
      bench(m"java.lang.String charAt loop (baseline)")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val s = zephyrine.Benchmarks.text10k.s
            val n = s.length
            var i = 0
            var acc = 0
            while i < n do { acc ^= s.charAt(i); i += 1 }
            acc
        }

      bench(m"Cursor.next, single 10 KB block")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val c = Cursor(Iterator(zephyrine.Benchmarks.text10k))
            var n = 0
            while c.next() do n += 1
            n
        }

      bench(m"Cursor.next + linefeed tracking, single 10 KB block")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            import zephyrine.lineation.linefeedChar
            val c = Cursor(Iterator(zephyrine.Benchmarks.text10k))
            var n = 0
            while c.next() do n += 1
            n
        }

      bench(m"Cursor.next, 100 × 100-char fragmented blocks")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val c = Cursor(zephyrine.Benchmarks.text10kFragments.to[Chain])
            var n = 0
            while c.next() do n += 1
            n
        }

      bench(m"Cursor[Data].next, 10 KB single block")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.data10k))
            var n = 0
            while c.next() do n += 1
            n
        }

      // A cursor over a pull endpoint exercises the stream-backed factory's refill path (the
      // window is transferred into the cursor's buffer once per fill).
      bench(m"Cursor[Data].next over Stream, 100 × 100-byte blocks")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val c = Cursor[Data](Stream(zephyrine.Benchmarks.data10kFragments.to[Chain]))
            var n = 0
            while c.next() do n += 1
            n
        }

    suite(m"Hold and capture"):
      bench(m"empty hold {} × 1000 (Held alloc)")
        ( target = 1*Second ):
        '{
            val c = Cursor(Iterator(zephyrine.Benchmarks.text10k))
            var i = 0
            while i < 1000 do { c.hold(()); i += 1 }
            i
        }

      bench(m"hold + mark + grab 16 chars in-block × 100")
        (target = 1*Second):
        '{
            val c = Cursor(Iterator(zephyrine.Benchmarks.text10k))
            var acc = 0
            var i = 0

            while i < 100 do
              c.hold:
                val mk = c.mark
                var k = 0
                while k < 16 do { c.next(); k += 1 }
                acc = acc ^ c.grab(mk, c.mark).s.length

              i += 1

            acc
        }

      bench(m"hold + mark + grab cross-block (350 chars across 4 blocks)")
        (target = 1*Second):
        '{
            val c = Cursor(zephyrine.Benchmarks.text10kFragments.to[Chain])

            c.hold:
              val mk = c.mark
              var k = 0
              while k < 350 do { c.next(); k += 1 }
              c.grab(mk, c.mark).s.length
        }

    suite(m"Primitives"):
      bench(m"consume(\"xml\") match")
        ( target = 1*Second, operationSize = xmlInputSize ):
        '{
            val c: Cursor[Text, ?] = Cursor(Iterator(zephyrine.Benchmarks.xmlInput))
            var matched = 0
            c.consume({ matched = -1 })("xml")
            matched
        }

      bench(m"seek to delimiter at offset 9000")
        ( target = 1*Second, operationSize = textWithSpaceSize ):
        '{
            val c = Cursor(Iterator(zephyrine.Benchmarks.textWithSpace))
            c.seek(Universal.cast[c.addressable.Operand](' '))
        }

      bench(m"take(64)")(target = 1*Second):
        '{
            val c = Cursor(Iterator(zephyrine.Benchmarks.text10k))
            c.take(t"")(64).s.length
        }

    // Every delimiter in 64 KiB of bytes, found one call at a time, at four distances apart, by
    // `seek` and by `scan`.
    suite(m"Seek and scan by distance (64 KiB of bytes)"):
      bench(m"seek, a delimiter every 10 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced10))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.seek(space) do { count += 1; c.advance() }
            count
        }

      bench(m"seek, a delimiter every 60 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced60))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.seek(space) do { count += 1; c.advance() }
            count
        }

      bench(m"seek, a delimiter every 600 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced600))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.seek(space) do { count += 1; c.advance() }
            count
        }

      bench(m"seek, a delimiter every 9000 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced9000))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.seek(space) do { count += 1; c.advance() }
            count
        }

      bench(m"scan, a delimiter every 10 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced10))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.scan(space) do { count += 1; c.advance() }
            count
        }

      bench(m"scan, a delimiter every 60 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced60))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.scan(space) do { count += 1; c.advance() }
            count
        }

      bench(m"scan, a delimiter every 600 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced600))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.scan(space) do { count += 1; c.advance() }
            count
        }

      bench(m"scan, a delimiter every 9000 bytes")
        ( target = 1*Second, operationSize = spacedSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.spaced9000))
            val space = Universal.cast[c.addressable.Operand](32.toByte)
            var count = 0
            while c.scan(space) do { count += 1; c.advance() }
            count
        }

    // The safe `peek` extension against the hand-rolled `if finished then -1 else
    // unsafeDatum(using Unsafe) & 0xff` pattern; both should produce the same inner loop.
    suite(m"Safe peek"):
      bench(m"datum + manual sentinel loop, 10 KB bytes (baseline)")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.data10k))
            var acc = 0

            while !c.finished do
              val b = Universal.cast[Byte](c.unsafeDatum(using Unsafe)) & 0xff
              acc ^= b
              c.advance()

            acc
        }

      bench(m"peek loop, 10 KB bytes")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val c = Cursor[Data](Iterator(zephyrine.Benchmarks.data10k))
            var acc = 0
            while !c.finished do { acc ^= c.peek.asInt; c.advance() }
            acc
        }

      bench(m"peek loop, 10 KB chars")
        ( target = 1*Second, operationSize = text10kSize ):
        '{
            val c = Cursor[Text](Iterator(zephyrine.Benchmarks.text10k))
            var acc = 0
            while !c.finished do { acc ^= c.peek.asInt; c.advance() }
            acc
        }
