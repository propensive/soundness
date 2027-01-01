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
package anticipation

import soundness.*

// The tests which need the JVM: `Shortest`, which makes the text of a number on Scala.js, is
// held to the text the JDK makes of the same number, and only the JDK has that to compare.
// Every platform compiles `Shortest`, so it is the code Scala.js runs which is checked here.
// Android has the class to compare with, but it writes a number by the rule Java had before
// Java 19, which is not always the fewest digits, so nothing is held to it there.
object JvmTests extends Suite("typeclasses-jvm", m"Anticipation tests against the JDK"):
  private def jdk: Boolean = java.lang.System.getProperty("java.vm.name", "").nn != "Dalvik"

  def run(): Unit = if jdk then
    suite(m"Numbers as the JDK writes them"):
      // How many of the numbers from `start`, at every `step`, fail a check.
      def failures(start: Long, end: Long, step: Long)(check: Long => Boolean): Int =
        def recur(next: Long, count: Int): Int =
          if next > end then count else recur(next + step, if check(next) then count else count + 1)

        recur(start, 0)

      def float(bits: Long): Boolean =
        val value: Float = java.lang.Float.intBitsToFloat(bits.toInt)
        Shortest.float(value) == String.valueOf(value).nn

      def double(bits: Long): Boolean =
        val value: Double = java.lang.Double.longBitsToDouble(bits)
        Shortest.double(value) == String.valueOf(value).nn

      test(m"Floats across their whole range are written as the JDK writes them"):
        failures(0L, 0xffffffffL, 4099L)(float(_))
      . assert(_ == 0)

      test(m"The least floats are written as the JDK writes them"):
        failures(0L, 0x10000L, 1L)(float(_))
      . assert(_ == 0)

      // A float which is a power of two is nearer the float below it than the one above
      test(m"The floats about every power of two are written as the JDK writes them"):
        failures(1L, 254L, 1L): exponent =>
          val bits: Long = exponent << 23
          float(bits - 2L) && float(bits - 1L) && float(bits) && float(bits + 1L) && float(bits + 2L)
      . assert(_ == 0)

      test(m"Doubles across their whole range are written as the JDK writes them"):
        failures(0L, 0x7ff0000000000000L, 0x7ff0000000000000L/400000L)(double(_)) +
          failures(Long.MinValue, Long.MinValue + 0x7ff0000000000000L, 0x7ff0000000000000L/400000L):
            double(_)
      . assert(_ == 0)

      test(m"The least doubles are written as the JDK writes them"):
        failures(0L, 0x10000L, 1L)(double(_))
      . assert(_ == 0)

    // `Transcoding` is what Scala.js and Scala Native read and write text with, and every platform
    // compiles it, so here it is held to the JDK's own character sets: over all the sequences of
    // bytes which lead with each byte, a great many of the bytes at the edges of UTF-8's ranges,
    // and of the characters at the edges of the surrogates'.
    suite(m"Text transcoded as the JDK transcodes it"):
      import java.nio.charset.StandardCharsets

      def edges: scala.Array[Int] =
        scala.Array(0x00, 0x41, 0x7f, 0x80, 0x8f, 0x90, 0x9f, 0xa0, 0xbf, 0xc0, 0xc1, 0xc2, 0xdf,
          0xe0, 0xe1, 0xec, 0xed, 0xee, 0xef, 0xf0, 0xf1, 0xf3, 0xf4, 0xf5, 0xf8, 0xff)

      def units: scala.Array[Int] =
        scala.Array(0x00, 0x41, 0x7f, 0x80, 0xff, 0x100, 0x7ff, 0x800, 0xd7ff, 0xd800, 0xdbff,
          0xdc00, 0xdfff, 0xe000, 0xfffd, 0xffff)

      // The number of the `count` sequences, each of up to `size` elements of `choices`, which
      // fail a check. They are the same sequences on every run.
      def fuzz(choices: scala.Array[Int], size: Int, count: Int)(check: scala.Array[Int] => Boolean)
      :   Int =

        val random = java.util.Random(2815)
        var failures = 0

        (0 until count).each: _ =>
          val sequence =
            scala.Array.fill(random.nextInt(size + 1))(choices(random.nextInt(choices.length)))

          if !check(sequence) then failures += 1

        failures

      def same(left: Data, right: scala.Array[Byte]): Boolean =
        java.util.Arrays.equals(Array.unsafeJvm(left), right)

      def utf8(ints: scala.Array[Int]): Boolean =
        val bytes = ints.map(_.toByte)
        val expected = new String(bytes, StandardCharsets.UTF_8)
        Transcoding.utf8(bytes, 0, bytes.length) == expected

      test(m"Every sequence of three bytes from the edges is decoded as UTF-8"):
        var failures = 0

        edges.foreach: first =>
          edges.foreach: second =>
            edges.foreach: third =>
              edges.foreach: fourth =>
                if !utf8(scala.Array(first, second, third, fourth)) then failures += 1

        failures
      . assert(_ == 0)

      test(m"Longer sequences of bytes are decoded as UTF-8"):
        fuzz(edges, 24, 200000)(utf8(_))
      . assert(_ == 0)

      test(m"Bytes are decoded as ASCII and as ISO-8859-1"):
        fuzz(edges, 24, 20000): ints =>
          val bytes = ints.map(_.toByte)
          val ascii = new String(bytes, StandardCharsets.US_ASCII)
          val latin = new String(bytes, StandardCharsets.ISO_8859_1)

          Transcoding.byte(bytes, 0, bytes.length, 0x7f) == ascii &&
            Transcoding.byte(bytes, 0, bytes.length, 0xff) == latin
      . assert(_ == 0)

      test(m"Characters are encoded as UTF-8, as ASCII and as ISO-8859-1"):
        fuzz(units, 12, 200000): ints =>
          val string = new String(ints.map(_.toChar))

          same
            ( Transcoding.utf8Bytes(string),
              Primitive.getBytes(string, StandardCharsets.UTF_8.nn) ) &&
            same
              ( Transcoding.byteBytes(string, 0x7f),
                Primitive.getBytes(string, StandardCharsets.US_ASCII.nn) ) &&
            same
              ( Transcoding.byteBytes(string, 0xff),
                Primitive.getBytes(string, StandardCharsets.ISO_8859_1.nn) )
      . assert(_ == 0)
