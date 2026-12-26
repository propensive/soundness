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

import soundness.*

import strategies.throwUnsafely
import errorDiagnostics.emptyDiagnostics
import codepages.utf8Codepage


object Tests extends Suite("checksum", m"Corpuscular tests"):
  // The published check values for each algorithm, plus the edge cases the donor
  // implementations in pneumatic, hallucination and zeppelin had to get right: the empty
  // input, a single byte, and a segmented input whose parts must accumulate as one stream.
  def run(): Unit =
    // The loops take eight, sixteen or thirty-two bytes a step, and finish what is left over a
    // byte at a time: every length across those steps, from every offset within a word, and
    // fed whole or in two parts, against the JDK's checksums of the same bytes.
    suite(m"Checksums against the JDK's"):
      def bytes(size: Int): scala.Array[Byte] =
        scala.Array.tabulate[Byte](size)(index => (index*31 + index/7 + 0x80).toByte)

      val sizes: List[Int] = ((0 to 300) ++ (5551 to 5553) ++ (11105 to 11105) ++ (70000 to 70000)).to(List)

      test(m"CRC-32 of every length and offset"):
        sizes.count: size =>
          (0 to 9).exists: offset =>
            val input = bytes(size + offset)
            val expected = java.util.zip.CRC32()
            expected.update(input, offset, size)
            val whole = Crc32()
            whole.update(input, offset, size)
            val parts = Crc32()
            parts.update(input, offset, size/3)
            parts.update(input, offset + size/3, size - size/3)
            whole.value != expected.getValue || parts.value != expected.getValue
      . assert(_ == 0)

      test(m"Adler-32 of every length and offset"):
        sizes.count: size =>
          (0 to 9).exists: offset =>
            val input = bytes(size + offset)
            val expected = java.util.zip.Adler32()

            // Scala Native's `Adler32` reads the first byte of a range before it asks whether
            // there is one, so it is not given an empty range at the end of the array
            if size > 0 then expected.update(input, offset, size)
            val whole = Adler32()
            whole.update(input, offset, size)
            val parts = Adler32()
            parts.update(input, offset, size/3)
            parts.update(input, offset + size/3, size - size/3)
            whole.value != expected.getValue || parts.value != expected.getValue
      . assert(_ == 0)

      // The most a step can add: every byte 255, over more than one run between reductions.
      test(m"Adler-32 of the largest bytes"):
        val input = scala.Array.fill[Byte](20000)(-1)
        val expected = java.util.zip.Adler32()
        expected.update(input, 0, input.length)
        val adler = Adler32()
        adler.update(input, 0, input.length)
        adler.value == expected.getValue
      . assert(_ == true)

      // The JDK has no CRC-64, so the loop is checked against the definition: a byte at a time,
      // through the first of the tables.
      test(m"CRC-64 of every length and offset"):
        sizes.count: size =>
          (0 to 9).exists: offset =>
            val input = bytes(size + offset)
            var register = -1L

            (offset until offset + size).foreach: index =>
              register =
                Crc64.table.readUnchecked(((register ^ input(index)) & 0xff).toInt)
                ^ (register >>> 8)

            val whole = Crc64()
            whole.update(input, offset, size)
            val parts = Crc64()
            parts.update(input, offset, size/3)
            parts.update(input, offset + size/3, size - size/3)
            whole.value != ~register || parts.value != ~register
      . assert(_ == 0)

    suite(m"CRC-32"):
      test(m"The empty input checksums to zero"):
        Crc32.checksum()
      . assert(_ == 0)

      test(m"The empty segment checksums to zero"):
        Crc32.checksum(t"".in[Data])
      . assert(_ == 0)

      // The standard check value: "123456789" has CRC-32 0xcbf43926.
      test(m"The standard check vector"):
        Crc32.checksum(t"123456789".in[Data])
      . assert(_ == 0xcbf43926)

      test(m"A single byte"):
        Crc32.checksum(t"a".in[Data])
      . assert(_ == 0xe8b7be43)

      // PNG chunks and ZIP entries checksum several segments as one stream.
      test(m"Segments accumulate as a single stream"):
        Crc32.checksum(t"1234".in[Data], t"56789".in[Data])
      . assert(_ == Crc32.checksum(t"123456789".in[Data]))

      test(m"The running form agrees with the one-shot form"):
        val bytes = t"123456789".in[Data]
        val crc = Crc32()
        crc.update(Array.unsafeJvm(bytes), 0, bytes.length)
        crc.value == (Crc32.checksum(bytes).toLong & 0xffffffffL)
      . assert(_ == true)

      test(m"The running form accumulates across updates"):
        val whole = t"123456789".in[Data]
        val first = t"1234".in[Data]
        val rest = t"56789".in[Data]
        val crc = Crc32()
        crc.update(Array.unsafeJvm(first), 0, first.length)
        crc.update(Array.unsafeJvm(rest), 0, rest.length)
        crc.value == (Crc32.checksum(whole).toLong & 0xffffffffL)
      . assert(_ == true)

      test(m"Reset returns the running form to its initial value"):
        val bytes = t"123456789".in[Data]
        val crc = Crc32()
        crc.update(Array.unsafeJvm(bytes), 0, bytes.length)
        crc.reset()
        crc.value
      . assert(_ == 0L)

    suite(m"CRC-64"):
      // The ECMA-182 check value for "123456789".
      test(m"The standard check vector"):
        val bytes = t"123456789".in[Data]
        val crc = Crc64()
        crc.update(Array.unsafeJvm(bytes), 0, bytes.length)
        crc.value
      . assert(_ == 0x995dc9bbdf1939faL)

      test(m"The empty input checksums to zero"):
        Crc64().value
      . assert(_ == 0L)

      // The sliced eight-byte path must agree with the bytewise definition on every alignment,
      // so a 1000-byte input is checked whole and in every prefix length under sixteen.
      test(m"The sliced path agrees with the bytewise definition"):
        val bytes: Data = Data.fill(1000)(i => ((i*131 + (i >> 3)) & 0xff).toByte)

        def bytewise(length: Int): Long =
          var c = -1L
          var i = 0

          while i < length do
            c = Crc64.table.readUnchecked(((c ^ bytes.readUnchecked(i)) & 0xff).toInt) ^ (c >>> 8) // i < length; the table has 256 entries
            i += 1

          ~c

        def sliced(length: Int): Long =
          val crc = Crc64()
          crc.update(Array.unsafeJvm(bytes), 0, length)
          crc.value

        (0 to 16).forall(n => sliced(n) == bytewise(n)) && sliced(1000) == bytewise(1000)
      . assert(_ == true)

      test(m"Segmented updates accumulate as one stream"):
        val bytes: Data = Data.fill(1000)(i => ((i*131 + (i >> 3)) & 0xff).toByte)
        val whole = Crc64()
        whole.update(Array.unsafeJvm(bytes), 0, 1000)
        val parts = Crc64()
        parts.update(Array.unsafeJvm(bytes), 0, 13)
        parts.update(Array.unsafeJvm(bytes), 13, 987)
        parts.value == whole.value
      . assert(_ == true)

    // Both running forms against the JDK's, over every length either side of a CRC word and
    // of Adler-32's 5552-byte run, each fed in two updates split at a third of its length.
    suite(m"Against java.util.zip"):
      def bytes(size: Int): scala.Array[Byte] =
        scala.Array.tabulate[Byte](size)(index => (index*131 + index/3).toByte)

      val lengths =
        (0 to 40).to(scala.List) ++ (5540 to 5560).to(scala.List) ++ scala.List(11104, 20000)

      test(m"CRC-32 agrees with the JDK at every length"):
        lengths.count: length =>
          val data = bytes(length)
          val third = length/3
          val crc = Crc32()
          crc.update(data, 0, third)
          crc.update(data, third, length - third)
          val jdk = java.util.zip.CRC32()
          jdk.update(data, 0, length)
          crc.value != jdk.getValue
      . assert(_ == 0)

      test(m"Adler-32 agrees with the JDK at every length"):
        lengths.count: length =>
          val data = bytes(length)
          val third = length/3
          val adler = Adler32()
          adler.update(data, 0, third)
          adler.update(data, third, length - third)
          val jdk = java.util.zip.Adler32()
          if length > 0 then jdk.update(data, 0, length) // as above, for Scala Native
          adler.value != jdk.getValue
      . assert(_ == 0)

    suite(m"Adler-32"):
      test(m"The empty input checksums to one"):
        Adler32().value
      . assert(_ == 1L)

      // The standard check value for "123456789".
      test(m"The standard check vector"):
        val bytes = t"123456789".in[Data]
        val adler = Adler32()
        adler.update(Array.unsafeJvm(bytes), 0, bytes.length)
        adler.value
      . assert(_ == 0x091e01deL)

      test(m"Accumulates across updates"):
        val first = t"1234".in[Data]
        val rest = t"56789".in[Data]
        val split = Adler32()
        split.update(Array.unsafeJvm(first), 0, first.length)
        split.update(Array.unsafeJvm(rest), 0, rest.length)
        val whole = t"123456789".in[Data]
        val once = Adler32()
        once.update(Array.unsafeJvm(whole), 0, whole.length)
        split.value == once.value
      . assert(_ == true)
