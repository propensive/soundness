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
package phalanx

import soundness.*

import strategies.throwUnsafely

// Every loop which runs on a device is checked against the same loop run one element at a
// time where the program is, by the sequential kernel of `simd`: the two are made from one
// reading of the lambda, and must agree to the last bit. Each is run at every length from
// none to a thousand, so that the loops which have nothing to do are covered too. Where
// OpenCL has no device, there is nothing to run them on, and the suite says so and passes.
object JvmTests extends Suite("simt", m"Phalanx tests of loops on a device"):
  import simdBackends.soundnessSimd
  import simtBackends.openCl

  val sizes: List[Int] = List(0, 1, 2, 7, 64, 1000)

  def bytes(seed: Int, size: Int): Array[Byte]^{} =
    Array.tabulate(size)(index => ((index*37 + seed*11)%256).toByte)

  def shorts(seed: Int, size: Int): Array[Short]^{} =
    Array.tabulate(size)(index => ((index + seed)*0x9e3779b9 >> 11).toShort)

  def ints(seed: Int, size: Int): Array[Int]^{} =
    Array.tabulate(size)(index => (index + seed)*0x9e3779b9)

  def longs(seed: Int, size: Int): Array[Long]^{} =
    Array.tabulate(size)(index => (index + seed)*0x9e3779b97f4a7c15L)

  // Among them, numbers too large for an `Int`, and one which is not a number.
  def floats(seed: Int, size: Int): Array[Float]^{} =
    Array.tabulate(size): index =>
      if index%17 == 5 then Float.NaN
      else if index%13 == 3 then (index - 6)*1.0e19f
      else (index*seed - 500)*0.37f

  def bits(floats: Array[Float]^{}): List[Int] =
    floats.to[List].map(java.lang.Float.floatToRawIntBits(_))

  def failures(check: Int => Boolean): List[Int] = sizes.filter(!check(_))

  def run(): Unit =
    if safely(Gpu.session(true)).absent then
      java.lang.System.out.nn.println:
        "Phalanx: OpenCL has no device; the loops on one are not tested."
    else
      suite(m"Stores"):
        test(m"A store into a lane rewrites its buffer in place"):
          failures: size =>
            val expected: Array[Byte]^ = Array.thaw(bytes(1, size))
            expected.simd(byte => byte() = byte*3 + 1)

            val made: List[Byte] = Gpu.session:
              val buffer = Gpu.Buffer(bytes(1, size))
              buffer.simt(byte => byte() = byte*3 + 1)
              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"A loop over three buffers stores what it makes of two into the third"):
          val seven: Int = 7

          failures: size =>
            val expected: Array[Int]^ = Array.allocate[Int](size)

            ints(1, size).simd: x =>
              ints(2, size).simd: y =>
                expected.simd: z =>
                  z() = x*y + seven

            val made: List[Int] = Gpu.session:
              val left = Gpu.Buffer(ints(1, size))
              val right = Gpu.Buffer(ints(2, size))
              val out = Gpu.Buffer[Int](size)

              left.simt: x =>
                right.simt: y =>
                  out.simt: z =>
                    z() = x*y + seven

              out.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"A store is made only where its condition holds"):
          failures: size =>
            val expected: Array[Byte]^ = Array.thaw(bytes(3, size))
            expected.simd(byte => if byte >= 'a' && byte <= 'z' then byte() = byte - 32)

            val made: List[Byte] = Gpu.session:
              val buffer = Gpu.Buffer(bytes(3, size))
              buffer.simt(byte => if byte >= 'a' && byte <= 'z' then byte() = byte - 32)
              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"A buffer which was never stored into is noughts"):
          Gpu.session(Gpu.Buffer[Long](5).array.to[List])
        . assert(_ == List(0L, 0L, 0L, 0L, 0L))

      suite(m"Arithmetic"):
        test(m"Floats are multiplied and added without being fused"):
          failures: size =>
            val expected: Array[Float]^ = Array.allocate[Float](size)

            floats(3, size).simd: x =>
              floats(5, size).simd: y =>
                expected.simd: z =>
                  z() = (x*y + 1.5f).min(y).abs/3.0f - x.max(y)

            val made: List[Int] = Gpu.session:
              val left = Gpu.Buffer(floats(3, size))
              val right = Gpu.Buffer(floats(5, size))
              val out = Gpu.Buffer[Float](size)

              left.simt: x =>
                right.simt: y =>
                  out.simt: z =>
                    z() = (x*y + 1.5f).min(y).abs/3.0f - x.max(y)

              bits(out.array)

            made == bits(Array.freeze(expected))
        . assert(_ == List())

        test(m"Bits are moved and turned round within the width of an int"):
          failures: size =>
            val expected: Array[Int]^ = Array.thaw(ints(4, size))

            expected.simd: x =>
              x() = (x ^ x.rotateLeft(3)) + (x >>> 4) - (x >> 9) + (x << 5).rotateRight(7)

            val made: List[Int] = Gpu.session:
              val buffer = Gpu.Buffer(ints(4, size))

              buffer.simt: x =>
                x() = (x ^ x.rotateLeft(3)) + (x >>> 4) - (x >> 9) + (x << 5).rotateRight(7)

              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"Bits are moved and turned round within the width of a byte"):
          failures: size =>
            val expected: Array[Byte]^ = Array.thaw(bytes(5, size))

            expected.simd: x =>
              x() = (x ^ x.rotateLeft(3)) + (x >>> 4) - (x >> 2) + (x << 5).rotateRight(7) + ~x

            val made: List[Byte] = Gpu.session:
              val buffer = Gpu.Buffer(bytes(5, size))

              buffer.simt: x =>
                x() = (x ^ x.rotateLeft(3)) + (x >>> 4) - (x >> 2) + (x << 5).rotateRight(7) + ~x

              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"Shorts saturate, and are ordered, as shorts"):
          failures: size =>
            val expected: Array[Short]^ = Array.allocate[Short](size)

            shorts(1, size).simd: x =>
              shorts(2, size).simd: y =>
                expected.simd: z =>
                  z() = x.saturatingAdd(y).max(y)*x - x.abs.saturatingSubtract(y).min(x) + -y

            val made: List[Short] = Gpu.session:
              val left = Gpu.Buffer(shorts(1, size))
              val right = Gpu.Buffer(shorts(2, size))
              val out = Gpu.Buffer[Short](size)

              left.simt: x =>
                right.simt: y =>
                  out.simt: z =>
                    z() = x.saturatingAdd(y).max(y)*x - x.abs.saturatingSubtract(y).min(x) + -y

              out.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"Longs are multiplied and turned round as longs"):
          failures: size =>
            val expected: Array[Long]^ = Array.thaw(longs(2, size))
            expected.simd(x => x() = (x*31L).rotateLeft(17) ^ (x >>> 33) ^ (x >> 5))

            val made: List[Long] = Gpu.session:
              val buffer = Gpu.Buffer(longs(2, size))
              buffer.simt(x => x() = (x*31L).rotateLeft(17) ^ (x >>> 33) ^ (x >> 5))
              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"A chain of named values is worked out once each"):
          failures: size =>
            val expected: Array[Int]^ = Array.thaw(ints(6, size))

            expected.simd: x =>
              val a1 = x + 1
              val a2 = (a1 ^ a1.rotateLeft(3)) + 2
              val a3 = (a2 ^ a2.rotateLeft(3)) + 3
              x() = a3 ^ a2

            val made: List[Int] = Gpu.session:
              val buffer = Gpu.Buffer(ints(6, size))

              buffer.simt: x =>
                val a1 = x + 1
                val a2 = (a1 ^ a1.rotateLeft(3)) + 2
                val a3 = (a2 ^ a2.rotateLeft(3)) + 3
                x() = a3 ^ a2

              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

      suite(m"Conversions"):
        test(m"Bytes take part in a loop of ints"):
          failures: size =>
            val expected: Array[Int]^ = Array.allocate[Int](size)

            bytes(2, size).simd: byte =>
              expected.simd: int =>
                int() = byte.int*1000 + 7

            val made: List[Int] = Gpu.session:
              val source = Gpu.Buffer(bytes(2, size))
              val out = Gpu.Buffer[Int](size)

              source.simt: byte =>
                out.simt: int =>
                  int() = byte.int*1000 + 7

              out.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"A float too large for an int, or not a number, is converted as the JVM does"):
          failures: size =>
            val expected: Array[Int]^ = Array.allocate[Int](size)

            floats(7, size).simd: float =>
              expected.simd: int =>
                int() = float.int

            val made: List[Int] = Gpu.session:
              val source = Gpu.Buffer(floats(7, size))
              val out = Gpu.Buffer[Int](size)

              source.simt: float =>
                out.simt: int =>
                  int() = float.int

              out.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"What a loop of ints makes is stored as bytes"):
          failures: size =>
            val expected: Array[Byte]^ = Array.allocate[Byte](size)

            ints(3, size).simd: int =>
              expected.simd: byte =>
                byte() = (int >>> 3).byte

            val made: List[Byte] = Gpu.session:
              val source = Gpu.Buffer(ints(3, size))
              val out = Gpu.Buffer[Byte](size)

              source.simt: int =>
                out.simt: byte =>
                  byte() = (int >>> 3).byte

              out.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

      suite(m"Positions"):
        test(m"The neighbors of an element are read, and are nought beyond the ends"):
          val span: Int = 2

          failures: size =>
            val expected: Array[Int]^ = Array.allocate[Int](size)

            ints(5, size).simd: x =>
              expected.simd: z =>
                z() = x.earlier(1) + x*2 + x.later(span)

            val made: List[Int] = Gpu.session:
              val source = Gpu.Buffer(ints(5, size))
              val out = Gpu.Buffer[Int](size)

              source.simt: x =>
                out.simt: z =>
                  z() = x.earlier(1) + x*2 + x.later(span)

              out.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"An element knows its position"):
          failures: size =>
            val expected: Array[Int]^ = Array.allocate[Int](size)
            expected.simd(x => x() = x.index*3 + 1)

            val made: List[Int] = Gpu.session:
              val buffer = Gpu.Buffer[Int](size)
              buffer.simt(x => x() = x.index*3 + 1)
              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"A buffer is taken in pairs"):
          failures: size =>
            val expected: Array[Int]^ = Array.allocate[Int](size)

            ints(8, size).simd: pair =>
              expected.simd: z =>
                z() = pair.every(2) - pair.every(2, 1)

            val made: List[Int] = Gpu.session:
              val source = Gpu.Buffer(ints(8, size))
              val out = Gpu.Buffer[Int](size)

              source.simt: pair =>
                out.simt: z =>
                  z() = pair.every(2) - pair.every(2, 1)

              out.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

      suite(m"Queues"):
        test(m"Loops which follow one another run in their order"):
          failures: size =>
            val expected: Array[Int]^ = Array.thaw(ints(9, size))
            expected.simd(x => x() = x*3 + 1)
            expected.simd(x => x() = x ^ (x >>> 7))
            expected.simd(x => x() = x*5 - 2)

            val made: List[Int] = Gpu.session:
              val buffer = Gpu.Buffer(ints(9, size))
              buffer.simt(x => x() = x*3 + 1)
              buffer.simt(x => x() = x ^ (x >>> 7))
              buffer.simt(x => x() = x*5 - 2)
              buffer.array.to[List]

            made == Array.freeze(expected).to[List]
        . assert(_ == List())

        test(m"A buffer whose neighbors are read cannot be stored into by another name"):
          capture[Gpu.Error]:
            Gpu.session[Unit]:
              val buffer = Gpu.Buffer(ints(1, 16))

              buffer.simt: x =>
                buffer.simt: y =>
                  y() = x.later(1)
        . assert(_.reason.number == Gpu.Error.Reason.Overlapping.number)

      // A refusal is the macro's error. The compiler goes on to report that the lambda of the
      // session, which it could not type, has no device, so the refusal is looked for among
      // what is reported.
      suite(m"Refusals"):
        test(m"A loop on a device gives nothing yet"):
          demilitarize:
            Gpu.session(Gpu.Buffer[Int](8).simt(_.total))
          . map(_.message.contains("cannot be reduced to a value yet"))
        . assert(_.exists(found => found))

        test(m"A refusal carries the code of its error"):
          demilitarize:
            Gpu.session(Gpu.Buffer[Int](8).simt(_.total))
          . map(_.message.contains("151.13"))
        . assert(_.exists(found => found))

        test(m"An array is not the collection of a loop on a device"):
          demilitarize:
            Gpu.session:
              Gpu.Buffer[Int](8).simt: x =>
                Array.allocate[Int](8).simd: y =>
                  y() = x
          . map(_.message.contains("is a buffer of the device the loop runs on"))
        . assert(_.exists(found => found))

        test(m"A buffer is not the collection of a loop of vector instructions"):
          demilitarize:
            Gpu.session(Gpu.Buffer[Int](8).simd(x => x() = x + 1))
          . map(_.message.contains("is not lent to a loop of vector instructions"))
        . assert(_.exists(found => found))
