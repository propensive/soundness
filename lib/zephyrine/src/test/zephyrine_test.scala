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

import java.util.concurrent.atomic.{AtomicInteger, AtomicLong, AtomicReference}

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

import randomization.unseededRandomization

import threads.virtualThreads
import strategies.throwUnsafely
import probates.panicProbate

// Layouts for the fixed-layout suite: big-endian ones, as network formats are, and one
// little-endian twin, each fixed where it is derived.
object network:
  import byteOrders.bigEndianByteOrder

  case class Preamble(magic: Int, version: Short, flags: Byte) derives Discernible

  object Preamble:
    given structural: Preamble is Structural = Structural.derived

  case class Extent(left: Short, right: Short) derives Discernible

  object Extent:
    given structural: Extent is Structural = Structural.derived

  case class Envelope(preamble: Preamble, extent: Extent, tail: Byte) derives Discernible

  object Envelope:
    given structural: Envelope is Structural = Structural.derived

  case class Sized
    ( b8: B8, u8: U8, s8: S8, b16: B16, u16: U16, s16: S16, b32: B32, u32: U32, s32: S32, b64: B64,
      u64: U64, s64: S64, long: Long )

  object Sized:
    given structural: Sized is Structural = Structural.derived

object intel:
  import byteOrders.littleEndianByteOrder

  case class Preamble(magic: Int, version: Short, flags: Byte) derives Discernible

  object Preamble:
    given structural: Preamble is Structural = Structural.derived

  // Mixed order: a little-endian record holding a big-endian one.
  case class Mixed(count: U16, extent: network.Extent, total: U32) derives Discernible

  object Mixed:
    given structural: Mixed is Structural = Structural.derived

object Tests extends Suite("parsing", m"Zephyrine tests") uses soundness.threads:
  val bytes: Data = Data.fill(1000)(_.toByte)
  def run(): Unit = stochastic:

    suite(m"Producer tests"):
      test(m"mismatched block size"):
        supervise:
          val producer = Producer[Text](4, 20)
          producer.put("one")
          producer.put("two")
          producer.finish()
          producer.iterator.to[List]
      . check(_ == List("onet", "wo"))

      test(m"One block, exact size, ready immediately"):
        val producer = Producer[Text](4, 3)
        producer.put("zero")
        producer.iterator.option.getOrElse("")
      . assert(_ == "zero")

      test(m"Two blocks, exact size, ready immediately"):
        val producer = Producer[Text](4, 2)
        producer.put("zerofour")
        var out = ""
        producer.iterator.option.foreach(out += _)
        producer.iterator.option.foreach(out += _)
        out
      . assert(_ == "zerofour")

      test(m"More than two blocks, ready immediately"):
        val producer = Producer[Text](4, 2)
        producer.put("zerofoursix")
        var out = ""
        producer.iterator.option.foreach(out += _)
        producer.iterator.option.foreach(out += _)
        out
      . assert(_ == "zerofour")

      test(m"More than two blocks, fragmented, ready immediately"):
        val producer = Producer[Text](4, 2)
        producer.put("12")
        producer.put("3")
        producer.put("4")
        producer.put("5")
        producer.put("6")
        producer.put("7")
        producer.put("8")
        var out = ""
        producer.iterator.option.foreach(out += _)
        producer.iterator.option.foreach(out += _)
        out
      . assert(_ == "12345678")

      test(m"Single long message, with blocking"):
        supervise:
          val producer = Producer[Text](4, 2)
          val reader = producer.iterator

          val fiber = producer.transfer: (producer, _, _) ?=>
            producer().put("12345678901234567890")
            producer().finish()

          // Joined before the scope ends: the fiber finishes a moment after the reader does.
          val result = reader.to[List]
          fiber.await()
          result
      . check(_ == List("1234", "5678", "9012", "3456", "7890"))

      test(m"Single long message, with blocking; incomplete final block"):
        supervise:
          val producer = Producer[Text](4, 2)
          val reader = producer.iterator

          val fiber = producer.transfer: (producer, _, _) ?=>
            producer().put("123456789012345678")
            producer().finish()

          val result = reader.to[List]
          fiber.await()
          result
      . check(_ == List("1234", "5678", "9012", "3456", "78"))

      for i <- 0 to 30 do
        val string = (0 to i).map(_.tt).foldLeft("")(_ + _)
        test(m"String length $i, sent whole, async puts"):
          supervise:
            val producer = Producer[Text](5, 2)
            val reader = producer.iterator

            val fiber = producer.transfer: (producer, _, _) ?=>
              producer().put(string)
              producer().finish()

            val result = reader.fold("")(_ + _)
            fiber.await()
            result
        . check(_ == string)

        test(m"String length $i, sent unitarily, async puts"):
          supervise:
            val producer = Producer[Text](5, 2)
            val reader = producer.iterator

            val fiber = producer.transfer: (producer, _, _) ?=>
              string.chars.each: char =>
                producer().put(Universal.toString(char))
              producer().finish()

            val result = reader.fold("")(_ + _)
            fiber.await()
            result
        . check(_ == string)

        test(m"String length $i, sent whole, put from a task"):
          supervise:
            val producer = Producer[Text](5, 2)
            val reader = producer.iterator

            val fiber = producer.transfer: (producer, _, _) ?=>
              producer().put(string)
              producer().finish()

            val result = reader.fold("")(_ + _)
            fiber.await()
            result
        . check(_ == string)

        test(m"String length $i, sent unitarily, put from a task"):
          supervise:
            val producer = Producer[Text](5, 2)
            val reader = producer.iterator

            val fiber = producer.transfer: (producer, _, _) ?=>
              string.chars.each: char =>
                producer().put(Universal.toString(char))
              producer().finish()

            val result = reader.fold("")(_ + _)
            fiber.await()
            result
        . check(_ == string)

      test(m"Bytes producer copies a non-zero-offset put correctly"):
        supervise:
          // The second `put` lands at buffer index 3, exercising the bytes-path
          // `arraycopy` length (a regression here over-reads the source).
          val producer = Producer[Data](8)
          val reader = producer.iterator

          val fiber = producer.transfer: (producer, _, _) ?=>
            producer().put(Data.fill(3)(_.toByte))
            producer().put(Data.fill(5)(i => (i + 10).toByte))
            producer().finish()

          reader.to[List].flatMap(_.to[List])
      . check(_.map(_.toInt) == List(0, 1, 2, 10, 11, 12, 13, 14))

      test(m"Synchronous text collection joins puts"):
        Producer.collect[Text](4): producer =>
          producer.put("hello ")
          producer.put("world")
      . assert(_ == "hello world")

      test(m"Synchronous collection of a sub-range"):
        Producer.collect[Text](): producer =>
          producer.put("--hello--", 2.z, 5)
      . assert(_ == "hello")

      test(m"Synchronous bytes collection"):
        Producer.collect[Data](): producer =>
          producer.put(Data.fill(3)(_.toByte))
          producer.put(Data.fill(5)(i => (i + 10).toByte))
      . assert(_.to[List].map(_.toInt) == List(0, 1, 2, 10, 11, 12, 13, 14))

      test(m"Push bytes one at a time (synchronous)"):
        Producer.collect[Data](): producer =>
          var i = 0
          while i < 6 do
            producer.push((i*2).toByte)
            i += 1
      . assert(_.to[List].map(_.toInt) == List(0, 2, 4, 6, 8, 10))

      test(m"Push bytes across a block boundary (streaming)"):
        supervise:
          val producer = Producer[Data](4)
          val reader = producer.iterator

          val fiber = producer.transfer: (producer, _, _) ?=>
            var i = 0

            while i < 10 do
              producer().push(i.toByte)
              i += 1

            producer().finish()

          reader.to[List].flatMap(_.to[List])
      . check(_ == List.from((0 until 10).map(_.toByte)))

      test(m"Push chars (synchronous text)"):
        Producer.collect[Text](): producer =>
          producer.push('h')
          producer.push('i')
      . assert(_ == "hi")



    suite(m"Cursor tests"):
      def hello = Cursor("Hello world!".chars.to[List].map(_.show).to[Chain])
      def numbers = Cursor("0123456789abc".chars.to[List].map(_.show).to[Chain])

      test(m"Iterate over elements"):
        val cursor = hello
        val builder = java.lang.StringBuilder()
        while
          builder.append(cursor.unsafeDatum(using Unsafe))
          cursor.next()
        do ()

        Universal.toString(builder)
      . assert(_ == "Hello world!")

      test(m"region lends the readable window with branded indexes"):
        val cursor = hello
        val builder = java.lang.StringBuilder()

        while
          cursor.lend { region => range => region.visit(range) { index => builder.append(region(index)) } }
          val count = cursor.lend { _ => range => (range: Interval).size }
          cursor.unsafeAdvanceBy(count)(using Unsafe)
          cursor.more
        do ()

        Universal.toString(builder)
      . assert(_ == "Hello world!")

      test(m"Capture part of first block"):
        val cursor = hello
        val builder = java.lang.StringBuilder()
        cursor.next()

        cursor.hold:
          val mark = cursor.mark
          for i <- 1 to 2 do cursor.next()
          cursor.clone(mark, cursor.mark)(Universal.cast[cursor.addressable.Target](builder))

        Universal.toString(builder)
      . assert(_ == "el")

      test(m"Capture spanning block"):
        val cursor = hello
        val builder = java.lang.StringBuilder()
        for i <- 1 to 2 do cursor.next()

        cursor.hold:
          val mark = cursor.mark
          for i <- 1 to 3 do cursor.next()
          cursor.clone(mark, cursor.mark)(Universal.cast[cursor.addressable.Target](builder))

        Universal.toString(builder)
      . assert(_ == "llo")

      test(m"Capture multiply-spanning block"):
        val cursor = hello
        val builder = java.lang.StringBuilder()
        for i <- 1 to 3 do cursor.next()

        cursor.hold:
          val mark = cursor.mark
          for i <- 1 to 4 do cursor.next()
          cursor.clone(mark, cursor.mark)(Universal.cast[cursor.addressable.Target](builder))

        Universal.toString(builder)
      . assert(_ == "lo w")

      test(m"Capture multiply-spanning block with nesting"):
        val cursor = hello
        val builder = java.lang.StringBuilder()
        for i <- 1 to 3 do cursor.next()

        cursor.hold:
          val mark1 = cursor.mark
          for i <- 1 to 2 do cursor.next()
          val mark2 = cursor.mark
          cursor.clone(mark1, mark2)(Universal.cast[cursor.addressable.Target](builder))
          for i <- 1 to 2 do cursor.next()

        Universal.toString(builder)
      . assert(_ == "lo")

      test(m"Capture multiply-spanning block with nesting 2"):
        val cursor = hello
        val builder = java.lang.StringBuilder()
        for i <- 1 to 3 do cursor.next()

        cursor.hold:
          val mark1 = cursor.mark
          for i <- 1 to 2 do cursor.next()
          val mark2 = cursor.mark
          cursor.clone(mark1, mark2)(Universal.cast[cursor.addressable.Target](builder))
          for i <- 1 to 3 do cursor.next()
          cursor.clone(mark1, cursor.mark)(Universal.cast[cursor.addressable.Target](builder))

        Universal.toString(builder)
      . assert(_ == "lolo wo")

      test(m"Rewind, release and resume"):
        val iterator = Iterator[Text]("one", "two", "three", "four")
        val cursor = Cursor(iterator)
        val builder = new StringBuilder()
        builder.append(cursor.unsafeDatum(using Unsafe))
        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        cursor.hold:
          cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
          cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
          val mark = cursor.mark
          cursor.next()
          cursor.next()
          cursor.next()
          cursor.next()
          cursor.cue(mark)
          cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))

        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        cursor.next().also(builder.append(cursor.unsafeDatum(using Unsafe)))
        Universal.toString(builder)
      . assert(_ == "onetwothreef")

      test(m"Rewinding"):
        val cursor = numbers
        val builder = java.lang.StringBuilder()
        for i <- 1 to 3 do cursor.next()

        cursor.hold:
          val mark = cursor.mark
          for i <- 1 to 3 do cursor.next()
          cursor.cue(mark)

        cursor.unsafeDatum(using Unsafe)
      . assert:
          case datum: Char => datum == '3'
          case _           => false

      test(m"Rewinding and continuing"):
        val cursor = numbers
        val builder = java.lang.StringBuilder()
        for i <- 1 to 3 do cursor.next()

        cursor.hold:
          val mark = cursor.mark
          for i <- 1 to 3 do cursor.next()
          cursor.cue(mark)

        cursor.next()
        cursor.unsafeDatum(using Unsafe)
      . assert:
          case datum: Char => datum == '4'
          case _           => false

      test(m"Rewinding and continuing to next block"):
        val cursor = numbers
        val builder = java.lang.StringBuilder()
        for i <- 1 to 3 do cursor.next()

        cursor.hold:
          val mark = cursor.mark
          for i <- 1 to 3 do cursor.next()
          cursor.cue(mark)

        for i <- 1 to 2 do cursor.next()
        cursor.unsafeDatum(using Unsafe)
      . assert:
          case datum: Char => datum == '5'
          case _           => false

      test(m"Capture from start to end"):
        val cursor = hello
        val builder = java.lang.StringBuilder()

        cursor.hold:
          val mark = cursor.mark
          while cursor.next() do ()
          cursor.clone(mark, cursor.mark)(Universal.cast[cursor.addressable.Target](builder))

        Universal.toString(builder)
      . assert(_ == "Hello world!")

      for offset <- 0 to 8 do
        for length <- 1 to 4 do
          test(m"Spans, offset $offset, length $length"):
            val cursor = hello

            for j <- 0 until offset do cursor.next()
            cursor.hold:
              val start = cursor.mark
              for i <- 0 until length do cursor.next()
              cursor.grab(start, cursor.mark)

          . assert(_ == Primitive.substring("Hello world!", offset, offset + length))

      test(m"Grab spanning multi-character blocks"):
        val cursor = Cursor(Iterator[Text]("hello", "world"))
        for j <- 1 to 2 do cursor.next()
        cursor.hold:
          val start = cursor.mark
          for i <- 1 to 4 do cursor.next()
          cursor.grab(start, cursor.mark)

      . assert(_ == "llow")

      test(m"Grab spanning three multi-character blocks"):
        val cursor = Cursor(Iterator[Text]("one", "two", "three", "four"))
        cursor.hold:
          val start = cursor.mark
          for i <- 1 to 7 do cursor.next()
          cursor.grab(start, cursor.mark)

      . assert(_ == "onetwot")

    suite(m"Cursor[Data] tests"):
      // Shredded once, into a plain list: a lazily-shredded stream would close over the
      // suite's `Random`, and an assertion's body must be pure.
      given Distribution = Gamma.approximate(10.0, 10.0)
      val blocks: scala.List[Data] =
        Chain(bytes).shred(arbitrary[Double]().toInt).filter(!_.nil).to[List].stdlib
      def byteCursor = Cursor(Iterator.from(blocks.iterator))

      test(m"Cursor[Data] starts at first byte"):
        val cursor = byteCursor
        cursor.unsafeDatum(using Unsafe)

      . assert:

          case datum: Byte => datum == 0.toByte

          case _           => false

      test(m"Cursor[Data] second byte is 1"):
        val cursor = byteCursor
        cursor.next()
        cursor.unsafeDatum(using Unsafe)

      . assert:

          case datum: Byte => datum == 1.toByte

          case _           => false

      test(m"Cursor[Data] take first ten bytes"):
        val cursor = byteCursor
        cursor.take(Data())(10)

      . assert(_ === Data(0, 1, 2, 3, 4, 5, 6, 7, 8, 9))

      test(m"Cursor[Data] take second ten bytes"):
        val cursor = byteCursor
        for i <- 0 until 10 do cursor.next()
        cursor.take(Data())(10)

      . assert(_ === Data(10, 11, 12, 13, 14, 15, 16, 17, 18, 19))

      test(m"Cursor[Data] grab between marks across block boundary"):
        val cursor = byteCursor
        for i <- 0 until 5 do cursor.next()
        cursor.hold:
          val start = cursor.mark
          for i <- 0 until 10 do cursor.next()
          cursor.grab(start, cursor.mark)

      . assert(_ === Data(5, 6, 7, 8, 9, 10, 11, 12, 13, 14))

      test(m"Cursor[Data] seek finds byte"):
        val cursor = byteCursor
        cursor.seek(Universal.cast[cursor.addressable.Operand](15.toByte))
        cursor.unsafeDatum(using Unsafe)

      . assert:

          case datum: Byte => datum == 15.toByte

          case _           => false

      test(m"Cursor[Data] remainder from start equals full stream"):
        val blocks = Chain(Data(1, 2, 3), Data(4, 5), Data(6, 7))
        val cursor = Cursor(blocks)
        cursor.remainder.strict.flat.to[List]

      . assert(_.map(_.toInt) == List(1, 2, 3, 4, 5, 6, 7))

      test(m"Cursor[Data] remainder mid-block emits cross-block tail"):
        val blocks = Chain(Data(1, 2, 3, 4, 5), Data(6, 7, 8))
        val cursor = Cursor(blocks)
        for i <- 0 until 3 do cursor.next()
        cursor.remainder.strict.flat.to[List]

      . assert(_.map(_.toInt) == List(4, 5, 6, 7, 8))

      test(m"Cursor[Data] remainder inside hold still emits unconsumed tail"):
        val blocks = Chain(Data(1, 2, 3, 4, 5), Data(6, 7, 8))
        val cursor = Cursor(blocks)
        for i <- 0 until 3 do cursor.next()
        cursor.hold(cursor.remainder.strict.flat.to[List])

      . assert(_.map(_.toInt) == List(4, 5, 6, 7, 8))

    // `scan` and `seek`: the positions of every space, found one call at a time, whole and
    // split into chunks of several sizes, with the spaces near and far apart and at every offset
    // either side of the bytes which `scan` compares one at a time before it compares words.
    suite(m"scan tests"):
      def input(length: Int)(space: Int => Boolean): scala.Array[Byte] =
        scala.Array.tabulate[Byte](length)(index => if space(index) then 32 else 97)

      def found(bytes: scala.Array[Byte], chunk: Int, scanning: Boolean): scala.List[Ordinal] =
        val blocks: scala.List[Data] =
          if chunk == 0 then scala.List(Array.from(bytes.iterator))
          else bytes.grouped(chunk).map(block => Array.from(block.iterator)).to(scala.List)

        val cursor = Cursor(Iterator.from(blocks.iterator))
        val space = Universal.cast[cursor.addressable.Operand](32.toByte)
        var positions: scala.List[Ordinal] = scala.Nil

        while (if scanning then cursor.scan(space) else cursor.seek(space)) do
          positions = cursor.position :: positions
          cursor.advance()

        positions.reverse

      val chunks = scala.List(0, 1, 7, 8, 64, 100, 4096)

      // With `periodic`, a space every `value` bytes; otherwise one space, at offset `value`.
      def disagreements(length: Int, periodic: Boolean, values: scala.List[Int]): Int =
        values.flatMap: value =>
          def space(index: Int): Boolean =
            if periodic then index%value == value - 1 else index == value

          val expected = (0 until length).to(scala.List).filter(space).map(_.z)

          chunks.filter: chunk =>
            found(input(length)(space), chunk, true) != expected
            || found(input(length)(space), chunk, false) != expected
        . length

      test(m"scan and seek find one space at every offset"):
        disagreements(320, false, (0 to 300).to(scala.List))
      . assert(_ == 0)

      test(m"scan and seek find spaces at every spacing"):
        val spacings = scala.List(1, 2, 3, 7, 8, 9, 63, 64, 65, 70, 130, 600)
        disagreements(2000, true, spacings)
      . assert(_ == 0)

      test(m"scan finds nothing in bytes without a space"):
        chunks.map(found(input(500)(_ => false), _, true))
      . assert(_.forall(_.isEmpty))

      test(m"scan finds the last byte of a long input"):
        found(input(10000)(_ == 9999), 0, true)
      . assert(_ == scala.List(9999.z))

      test(m"scan keeps a held region across refills"):
        val bytes = input(3000)(_ == 2500)
        val cursor = Cursor(Iterator.from(bytes.grouped(100).map(block => Array.from(block.iterator))))
        cursor.hold:
          val start = cursor.mark
          cursor.scan(Universal.cast[cursor.addressable.Operand](32.toByte))
          cursor.grab(start, cursor.mark).length
      . assert(_ == 2500)

      test(m"scan finds a char target in text"):
        val cursor = Cursor(Iterator(Text(Primitive.repeat("a", 700)+" b")))
        cursor.scan(Universal.cast[cursor.addressable.Operand](' '))
        cursor.position
      . assert(_ == 700.z)

    suite(m"Datum tests"):
      test(m"Datum from ASCII byte equals same Byte literal"):
        Datum('-'.toByte) == '-'.toByte
      . assert(identity)

      test(m"Datum from char equals same Char literal"):
        Datum('-') == '-'
      . assert(identity)

      test(m"Datum from byte equals different byte is false"):
        Datum('a'.toByte) == 'b'.toByte
      . assert(_ == false)

      test(m"Datum from byte 0xFF round-trips as unsigned"):
        Datum(0xff.toByte).asInt
      . assert(_ == 255)

      test(m"Datum.End is not equal to any byte"):
        Datum.End == 0.toByte
      . assert(_ == false)

      test(m"Datum.End equals Datum.End"):
        Datum.End == Datum.End
      . assert(identity)

      test(m"Datum.End.isEnd is true"):
        Datum.End.isEnd
      . assert(identity)

      test(m"Datum from byte is not End"):
        Datum('-'.toByte).isEnd
      . assert(_ == false)

      test(m"Cursor[Data].peek returns Datum equal to next byte"):
        val cursor = Cursor(Iterator(Data('a'.toByte, 'b'.toByte)))
        cursor.peek == 'a'.toByte
      . assert(identity)

      test(m"Cursor[Text].peek returns Datum equal to next char"):
        val cursor = Cursor(Iterator("xy"))
        cursor.peek == 'x'
      . assert(identity)

      test(m"Cursor[Data].peek at end of stream is Datum.End"):
        val cursor = Cursor(Iterator(Data('a'.toByte)))
        cursor.next()
        cursor.peek == Datum.End
      . assert(identity)

    suite(m"expect tests"):
      import strategies.throwUnsafely
      case class Mismatch()(using Diagnostics) extends Error(m"mismatch")

      test(m"Cursor[Data].expect matching advances past the target"):
        val cursor = Cursor(Iterator(Data('a'.toByte, 'b'.toByte)))
        cursor.expect('a')(Mismatch())
        cursor.peek == 'b'
      . assert(identity)

      test(m"Cursor[Data].expect mismatching throws"):
        val cursor = Cursor(Iterator(Data('a'.toByte)))
        try { cursor.expect('z')(Mismatch()); false } catch case _: Mismatch => true
      . assert(identity)

      test(m"Cursor[Data].expect at EOF throws"):
        val cursor = Cursor(Iterator(Data()))
        try { cursor.expect('a')(Mismatch()); false } catch case _: Mismatch => true
      . assert(identity)

      test(m"Cursor[Text].expect matching advances past the target"):
        val cursor = Cursor(Iterator("ab"))
        cursor.expect('a')(Mismatch())
        cursor.peek == 'b'
      . assert(identity)

      // Simulates a live keep-alive stream: the source yields a whole
      // two-byte message in its first chunk, and the next chunk (a later,
      // independent message) would only arrive after we reply. Consuming
      // the final byte with `expect` must not pull that second chunk
      // (issue #1301) — on a real socket the pull would deadlock.
      test(m"Cursor[Data].expect on a message's final byte does not refill"):
        class Live() extends Iterator[Data]:
          var pulls: Int = 0
          update def advance(): Boolean = { pulls += 1; true }
          def current: Data = if pulls == 1 then Data('a'.toByte, 'b'.toByte) else Data('X'.toByte)

        val live = Live()
        val cursor = Cursor(live)
        cursor.expect('a')(Mismatch())
        cursor.expect('b')(Mismatch())
        live.pulls
      . assert(_ == 1)

    suite(m"lookahead tests"):
      test(m"lookahead returns result without advancing on success"):
        val cursor = Cursor(Iterator("abcd"))
        val ok = cursor.lookahead:
          cursor.next() && cursor.peek == 'b'

        (ok, cursor.peek == 'a')
      . assert(_ == ((true, true)))

      test(m"lookahead returns result without advancing on failure"):
        val cursor = Cursor(Iterator("abcd"))
        val ok = cursor.lookahead:
          cursor.next() && cursor.peek == 'z'

        (ok, cursor.peek == 'a')
      . assert(_ == ((false, true)))

      test(m"lookahead inside an outer hold preserves the outer marks"):
        val cursor = Cursor(Iterator("abcd"))
        cursor.hold:
          val outer = cursor.mark
          cursor.next()
          val inner = cursor.lookahead:
            cursor.next() && cursor.peek == 'c'

          (inner, cursor.grab(outer, cursor.mark))
      . assert(_ == ((true, "a")))

    suite(m"Utf8 tests"):
      def bytes(values: Int*): scala.Array[Byte] = scala.Array(values.map(_.toByte)*)

      test(m"An ASCII byte is its own code point"):
        zephyrine.Utf8.point(bytes('A'), 0, 1)
      . assert(_ == 'A'.toInt)

      test(m"A two-byte sequence decodes"):
        zephyrine.Utf8.point(bytes(0xc3, 0xa9), 0, 2)
      . assert(_ == 0xe9)

      test(m"A three-byte sequence decodes"):
        zephyrine.Utf8.point(bytes(0xe2, 0x82, 0xac), 0, 3)
      . assert(_ == 0x20ac)

      test(m"A four-byte sequence decodes"):
        zephyrine.Utf8.point(bytes(0xf0, 0x9f, 0x98, 0x80), 0, 4)
      . assert(_ == 0x1f600)

      test(m"An overlong two-byte form is malformed"):
        zephyrine.Utf8.point(bytes(0xc0, 0xaf), 0, 2)
      . assert(_ == zephyrine.Utf8.Malformed)

      test(m"An overlong three-byte form is malformed"):
        zephyrine.Utf8.point(bytes(0xe0, 0x80, 0xaf), 0, 3)
      . assert(_ == zephyrine.Utf8.Malformed)

      test(m"An overlong four-byte form is malformed"):
        zephyrine.Utf8.point(bytes(0xf0, 0x80, 0x80, 0x80), 0, 4)
      . assert(_ == zephyrine.Utf8.Malformed)

      test(m"An encoded surrogate is malformed"):
        zephyrine.Utf8.point(bytes(0xed, 0xa0, 0x80), 0, 3)
      . assert(_ == zephyrine.Utf8.Malformed)

      test(m"A value above U+10FFFF is malformed"):
        zephyrine.Utf8.point(bytes(0xf4, 0x90, 0x80, 0x80), 0, 4)
      . assert(_ == zephyrine.Utf8.Malformed)

      test(m"A stray continuation byte is malformed"):
        zephyrine.Utf8.point(bytes(0x80, 'a'), 0, 2)
      . assert(_ == zephyrine.Utf8.Malformed)

      test(m"A missing continuation byte is malformed"):
        zephyrine.Utf8.point(bytes(0xc3, 'a'), 0, 2)
      . assert(_ == zephyrine.Utf8.Malformed)

      test(m"A sequence cut short by the end is incomplete"):
        zephyrine.Utf8.point(bytes(0xf0, 0x9f, 0x98, 0x80), 0, 3)
      . assert(_ == zephyrine.Utf8.Incomplete)

      test(m"Lead widths"):
        List(0x41, 0xc3, 0xe2, 0xf0, 0x80, 0xc1, 0xf5).map(zephyrine.Utf8.width(_))
      . assert(_ == List(1, 2, 3, 4, 0, 0, 0))

      test(m"decode widens ASCII"):
        zephyrine.Utf8.decode(bytes('a', 'b', 'c'), 0, 3)
      . assert(_ == "abc")

      test(m"decode of a sub-range"):
        zephyrine.Utf8.decode(bytes('x', 0xc3, 0xa9, 'y'), 1, 2)
      . assert(_ == "é")

      test(m"decode makes a surrogate pair"):
        zephyrine.Utf8.decode(bytes('a', 0xf0, 0x9f, 0x98, 0x80, 'b'), 0, 6)
      . assert(_ == "a😀b")

      test(m"decode rejects malformed input"):
        zephyrine.Utf8.decode(bytes('a', 0xc3, '('), 0, 3)
      . assert(_ == Unset)

      test(m"decode rejects a truncated tail"):
        zephyrine.Utf8.decode(bytes('a', 0xc3), 0, 2)
      . assert(_ == Unset)

      test(m"append adds the decoded text to a builder"):
        val builder = java.lang.StringBuilder("<")
        val ok = zephyrine.Utf8.append(bytes(0xc3, 0xa9, '!'), 0, 3, builder)
        (ok, Universal.toString(builder))
      . assert(_ == (true, "<é!"))

      test(m"append leaves the builder alone on malformed input"):
        val builder = java.lang.StringBuilder("<")
        val ok = zephyrine.Utf8.append(bytes(0xc3, '!'), 0, 2, builder)
        (ok, Universal.toString(builder))
      . assert(_ == (false, "<"))

      test(m"asciiEnd finds the first high byte beyond a word"):
        zephyrine.Utf8.asciiEnd(bytes('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 0xc3, 0xa9), 0, 11)
      . assert(_ == 9)

      test(m"asciiEnd finds a high byte within the first word"):
        zephyrine.Utf8.asciiEnd(bytes('a', 0xc3, 0xa9, 'd', 'e', 'f', 'g', 'h', 'i'), 0, 9)
      . assert(_ == 1)

      test(m"asciiEnd is the end for pure ASCII"):
        zephyrine.Utf8.asciiEnd(bytes('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j'), 2, 10)
      . assert(_ == 10)

    suite(m"Words tests"):
      def bytes(values: Int*): scala.Array[Byte] = scala.Array(values.map(_.toByte)*)

      test(m"load is little-endian"):
        zephyrine.Words.load(bytes(1, 2, 3, 4, 5, 6, 7, 8), 0)
      . assert(_ == 0x0807060504030201L)

      test(m"matches flags the lane holding the byte"):
        val word = zephyrine.Words.load(bytes('a', 'b', 'c', '<', 'e', 'f', 'g', 'h'), 0)
        zephyrine.Words.first(zephyrine.Words.matches(word, zephyrine.Words.replicate('<')))
      . assert(_ == 3)

      test(m"matches is zero without the byte"):
        val word = zephyrine.Words.load(bytes('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'), 0)
        zephyrine.Words.matches(word, zephyrine.Words.replicate('<'))
      . assert(_ == 0L)

      test(m"zeroes flags a zero lane"):
        val word = zephyrine.Words.load(bytes('a', 'b', 0, 'd', 'e', 'f', 'g', 'h'), 0)
        zephyrine.Words.first(zephyrine.Words.zeroes(word))
      . assert(_ == 2)

      test(m"below flags the first lane under the bound"):
        val word = zephyrine.Words.load(bytes('a', 'b', 'c', 'd', 0x1f, 'f', 0x01, 'h'), 0)
        zephyrine.Words.first(zephyrine.Words.below(word, zephyrine.Words.replicate(0x20)))
      . assert(_ == 4)

      test(m"nonAscii flags the first high byte"):
        val word = zephyrine.Words.load(bytes('a', 'b', 'c', 'd', 'e', 0xc3, 0xa9, 'h'), 0)
        zephyrine.Words.first(zephyrine.Words.nonAscii(word))
      . assert(_ == 5)

      test(m"a word at an offset"):
        zephyrine.Words.load(bytes(9, 9, 1, 2, 3, 4, 5, 6, 7, 8), 2)
      . assert(_ == 0x0807060504030201L)

    suite(m"A view of data as mapped memory"):
      // f1 f2 f3 … fc, as below: every byte has its high bit set.
      val sample: Data = Data.fill(12)(index => (index + 0xf1).toByte)
      val view: Offheap = Offheap(sample)

      test(m"the view is as large as the data"):
        view.size
      . assert(_ == 12L)

      test(m"loads are little-endian, as from the data"):
        (view.u8(2L), view.u16(0L), view.u32(1L), view.i32(1L), view.u64(4L))
      . assert(_ == (0xf3, 0xf2f1, 0xf5f4f3f2L, 0xf5f4f3f2, 0xfcfbfaf9f8f7f6f5L))

      test(m"a slice is addressed from its own start"):
        val slice = view.slice(4L, 4L)
        (slice.size, slice.u8(0L), slice.u16(2L))
      . assert(_ == (4L, 0xf5, 0xf8f7))

      test(m"a load beyond the end of a slice is refused"):
        try view.slice(4L, 4L).u32(2L) catch case _: IndexOutOfBoundsException => -1L
      . assert(_ == -1L)

      test(m"a copy is the bytes it covers"):
        view.read(10L, 2).u16(0)
      . assert(_ == 0xfcfb)

      test(m"bytes are compared with data for equality"):
        (view.same(10L, view.read(10L, 2)), view.same(9L, view.read(10L, 2)), view.same(11L, sample))
      . assert(_ == (true, false, false))

      test(m"bytes are ordered against data, unsigned"):
        val low: Data = Data.fill(2)(index => 0x7f.toByte)
        (view.compare(0L, 2L, view.read(0L, 2)), view.compare(0L, 2L, low).sign, view.compare(0L, 2L, view.read(1L, 2)).sign)
      . assert(_ == (0, 1, -1))

      test(m"a proper prefix sorts before what it is a prefix of"):
        (view.compare(0L, 2L, view.read(0L, 3)).sign, view.compare(0L, 3L, view.read(0L, 2)).sign)
      . assert(_ == (-1, 1))

    suite(m"Integer loads from data"):
      // f1 f2 f3 … fc: every byte has its high bit set, so a stray sign extension shows.
      val sample: Data = Data.fill(12)(index => (index + 0xf1).toByte)

      test(m"u8 loads an unsigned byte"):
        sample.u8(2)
      . assert(_ == 0xf3)

      test(m"u16 is little-endian"):
        sample.u16(0)
      . assert(_ == 0xf2f1)

      test(m"u16be is big-endian"):
        sample.u16be(0)
      . assert(_ == 0xf1f2)

      test(m"u32 is little-endian and unsigned"):
        sample.u32(1)
      . assert(_ == 0xf5f4f3f2L)

      test(m"i32 is the same word, signed"):
        sample.i32(1)
      . assert(_ == 0xf5f4f3f2)

      test(m"u32be is big-endian and unsigned"):
        sample.u32be(1)
      . assert(_ == 0xf2f3f4f5L)

      test(m"i32be is the same word, signed"):
        sample.i32be(1)
      . assert(_ == 0xf2f3f4f5)

      test(m"u64 is little-endian"):
        sample.u64(3)
      . assert(_ == 0xfbfaf9f8f7f6f5f4L)

      test(m"u64be is big-endian"):
        sample.u64be(3)
      . assert(_ == 0xf4f5f6f7f8f9fafbL)

      test(m"u64 agrees with the SWAR word load"):
        val raw = scala.Array.tabulate[Byte](12)(index => (index + 0xf1).toByte)
        sample.u64(4) == zephyrine.Words.load(raw, 4)
      . assert(_ == true)

    suite(m"Fixed layout tests"):
      import network.{Envelope, Extent, Sized}

      val preamble = Data(0, 0, 1, 0, 0, 3, 7)
      val envelope = Data(0, 0, 1, 0, 0, 3, 7, 0, 1, 0, 2, 9)

      // f1 f2 f3 …: every byte has its high bit set, so a stray sign extension shows.
      val sample: Data = Data.fill(53)(index => (index + 0xf1).toByte)

      test(m"a layout's width is the sum of its fields' widths"):
        Structural.width[network.Preamble]
      . assert(_ == 7)

      test(m"a nested layout's width includes the layouts it holds"):
        Structural.width[Envelope]
      . assert(_ == 12)

      test(m"every sized integer contributes its width"):
        Structural.width[Sized]
      . assert(_ == 53)

      test(m"a big-endian record is unpacked in declaration order"):
        preamble.unpack[network.Preamble](0)
      . assert(_ == network.Preamble(256, 3.toShort, 7.toByte))

      test(m"the same bytes unpack differently in little-endian order"):
        preamble.unpack[intel.Preamble](0)
      . assert(_ == intel.Preamble(0x10000, 0x300.toShort, 7.toByte))

      test(m"a record is unpacked from an offset"):
        envelope.unpack[Extent](7)
      . assert(_ == Extent(1.toShort, 2.toShort))

      test(m"a nested record is unpacked, and the field after it"):
        envelope.unpack[Envelope](0)
      . assert: value =>
          value == Envelope(network.Preamble(256, 3.toShort, 7.toByte), Extent(1, 2), 9.toByte)

      test(m"a record keeps its own byte order inside another's"):
        Data(1, 0, 0, 1, 0, 2, 4, 0, 0, 0).unpack[intel.Mixed](0)
      . assert(_ == intel.Mixed(1.toShort.bits.u16, Extent(1, 2), 4.bits.u32))

      test(m"sized integers are unsigned, signed or raw as declared"):
        val sized = sample.unpack[Sized](0)
        (sized.u8.int, sized.s8.int, sized.u16.int, sized.s16.int, sized.u32.long, sized.s32.int)
      . assert(_ == (0xf2, 0xf3 - 0x100, 0xf6f7, 0xf8f9 - 0x10000, 0xfeff0001L, 0x02030405))

      test(m"a 64-bit field is loaded whole"):
        sample.unpack[Sized](0).long
      . assert(_ == 0x1e1f202122232425L)

      test(m"a repeated section is unpacked by its count"):
        Data(0, 1, 0, 2, 0, 3, 0, 4).unpack[Extent](0, 2).to[List]
      . assert(_ == List(Extent(1, 2), Extent(3, 4)))

      test(m"an empty section is unpacked from the end of the data"):
        Data(0, 1).unpack[Extent](2, 0).length
      . assert(_ == 0)

      test(m"a record which runs off the end of the data is an error"):
        try Universal.toString(preamble.unpack[Envelope](0))
        catch case error: Structural.Error => t"${error.offset}/${error.width}/${error.size}"
      . assert(_ == "0/12/7")

      test(m"a negative offset is an error"):
        try Universal.toString(preamble.unpack[Extent](-1))
        catch case error: Structural.Error => "refused"
      . assert(_ == "refused")

      test(m"a section longer than the data is an error"):
        try Data(0, 1, 0, 2).unpack[Extent](0, 3).length.show
        catch case error: Structural.Error => "refused"
      . assert(_ == "refused")

      test(m"a record is packed into exactly its width"):
        network.Preamble(256, 3.toShort, 7.toByte).pack.to[List]
      . assert(_ == preamble.to[List])

      test(m"a little-endian record is packed low byte first"):
        intel.Preamble(256, 3.toShort, 7.toByte).pack.to[List]
      . assert(_ == Data(0, 1, 0, 0, 3, 0, 7).to[List])

      test(m"a nested record is packed at its offset"):
        Envelope(network.Preamble(256, 3.toShort, 7.toByte), Extent(1, 2), 9.toByte).pack.to[List]
      . assert(_ == envelope.to[List])

      test(m"packing every sized integer restores the bytes it was unpacked from"):
        sample.unpack[Sized](0).pack.to[List]
      . assert(_ == sample.to[List])

      test(m"a mixed-order record survives a round trip"):
        val bytes = Data(1, 0, 0, 1, 0, 2, 4, 0, 0, 0)
        bytes.unpack[intel.Mixed](0).pack.to[List]
      . assert(_ == Data(1, 0, 0, 1, 0, 2, 4, 0, 0, 0).to[List])

      test(m"a record is unpacked from a view of mapped memory"):
        Offheap(envelope).unpack[Extent](7L)
      . assert(_ == Extent(1.toShort, 2.toShort))

      test(m"a record beyond the end of a view is an error"):
        try Universal.toString(Offheap(envelope).unpack[Extent](11L))
        catch case error: Structural.Error => "refused"
      . assert(_ == "refused")

      test(m"a field with no layout is named in the record's own words"):
        demilitarize:
          import byteOrders.bigEndianByteOrder
          case class Entry(name: Text, size: Int)
          Structural.derived[Entry]

        . map(_.message)
      . assert:
          _ == List:
            "the field name of Entry has no fixed layout: its type, Text, is not a sized integer "+
              "and is not Structural"

    suite(m"Region tests"):
      def sample(size: Int): scala.Array[Byte]^ =
        val buffer = Array.scratch[Byte](size)
        var index = 0

        while index < size do
          buffer(index) = index.toByte
          index += 1

        buffer

      test(m"visit sums a clamped window"):
        val buffer = sample(10)
        var total = 0

        Region.over[Data, Unit](buffer, 1, 9): region =>
          range => region.visit(range) { index => total += region(index).toInt }

        total
      . assert(_ == 36)

      test(m"over clamps an oversized window to the storage"):
        val buffer = sample(4)
        var count = 0

        Region.over[Data, Unit](buffer, 0, 100): region =>
          range => region.visit(range) { _ => count += 1 }

        count
      . assert(_ == 4)

      test(m"visit8 takes the unrolled path and mops up the tail"):
        val buffer = sample(19)
        var whole = 0
        var rest = 0

        Region.over[Data, Unit](buffer, 0, 19): region =>
          range =>
            region.visit8(range)
             ( (i0, i1, i2, i3, i4, i5, i6, i7) =>
                 whole += region(i0) + region(i1) + region(i2) + region(i3)
                   + region(i4) + region(i5) + region(i6) + region(i7) )
             ( index => rest += region(index).toInt )

        (whole, rest)
      . assert(_ == ((120, 51)))

      test(m"capped narrows a window, preserving its brand"):
        val buffer = sample(10)
        var count = 0

        Region.over[Data, Unit](buffer, 2, 10): region =>
          range => region.visit(range.capped(3)) { _ => count += 1 }

        count
      . assert(_ == 3)

      test(m"materialize copies exactly the window"):
        val buffer = sample(10)

        Region.over[Data, Data](buffer, 2, 5): region =>
          range => region.materialize(range)
      . assert(_.to[List].map(_.toInt) == List(2, 3, 4))

      test(m"transfer copies no more than the slate's space"):
        val source = sample(10)
        val target = Array.scratch[Byte](4)

        val copied = Region.over[Data, Int](source, 5, 10): region =>
          range =>
            Slate.over[Data, Int](target, 0, 4): slate =>
              space => region.transfer(range)(slate)(space)

        (copied, target(0), target(3))
      . assert(_ == ((4, 5.toByte, 8.toByte)))

      test(m"slate update writes through branded ordinals"):
        val target = Array.scratch[Byte](6)

        Slate.over[Data, Unit](target, 2, 5): slate =>
          space => slate.visit(space) { index => slate(index) = 7.toByte }

        (target(1), target(2), target(4),
         target(5))
      . assert(_ == ((0.toByte, 7.toByte, 7.toByte, 0.toByte)))

    suite(m"Streaming kernel tests"):
      val small = Array[Byte](1, 2, 3, 4, 5)

      test(m"pump transfers a single-chunk stream"):
        Gather().ingest(bytes.stream).data.to[List]
      . assert(_ == bytes.to[List])

      test(m"iterator stream transfers all chunks in order"):
        val gathered = Gather().ingest:
          Stream(Iterator(Array[Byte](1, 2, 3), Array[Byte](), Array[Byte](4, 5)))
        gathered.data.to[List]
      . assert(_.to[List].map(_.toInt) == List(1, 2, 3, 4, 5))

      test(m"through doubles each byte"):
        val gathered = Gather().ingest(small.stream.viaDuct(Doubler()))
        gathered.data.to[List]
      . assert(_ == (small.to[List]: List[Byte]).flatMap { byte => proscenium.List(byte, byte) })

      test(m"a duct translates downstream demand for its upstream"):
        val demands: Atomic.Ref[List[Long]] = Atomic.Ref(Nil)
        val gather = Gather()
        gather.credit = 10
        Recorder(small.stream, demands).viaDuct(Doubler()).pump(gather)
        demands().last
      . assert(_ == 5L)

      test(m"accepting reports translated demand"):
        val gather = Gather()
        gather.credit = 10
        gather.acceptingDuct(Doubler()).demand.count
      . assert(_ == 5L)

      test(m"accepting transforms pushed data"):
        val gathered: Atomic.Ref[Data] = Atomic.Ref(Array[Byte]())
        val intake = Gather(gathered).acceptingDuct(Doubler())
        intake.put(small)
        intake.finish()
        gathered().to[List]
      . assert(_ == (small.to[List]: List[Byte]).flatMap { byte => proscenium.List(byte, byte) })

      test(m"duct flush emits terminal state on finish"):
        val gathered: Atomic.Ref[Data] = Atomic.Ref(Array[Byte]())
        val intake = Gather(gathered).acceptingDuct(Trailer())
        intake.put(Array[Byte](1, 2))
        intake.finish()
        gathered().to[List]
      . assert(_.map(_.toInt) == List(1, 2, 99))

      test(m"duct flush emits terminal state at end of a pulled stream"):
        val gathered = Gather().ingest(Stream(Array[Byte](1, 2)).viaDuct(Trailer()))
        gathered.data.to[List]
      . assert(_.map(_.toInt) == List(1, 2, 99))

      test(m"conduit transfers data across threads"):
        supervise:
          Conduit[Data]() match
           case (intake, stream) =>
            val task = stream.transfer: (stream, _, _) ?=>
              val gathered = Gather().ingest(stream.unsafeRelease()(using Unsafe))
              gathered.data.to[List]

            intake.put(bytes)
            intake.finish()
            unsafely(task.await())
      . check(_ == bytes.to[List])

      val big: Data = Array.tabulate[Byte](10000)(index => (index%251).toByte)

      test(m"conduit passes a large chunk through after a buffered partial block"):
        supervise:
          Conduit[Data]() match
           case (intake, stream) =>
            val task = stream.transfer: (stream, _, _) ?=>
              val gathered = Gather().ingest(stream.unsafeRelease()(using Unsafe))
              gathered.data.to[List]

            intake.put(Data(9))
            intake.put(big)
            intake.finish()
            unsafely(task.await())
      . check(_ == 9.toByte +: big.to[List])

      // Pump a payload many times the transfer-block size across the conduit,
      // so the reader drains and returns ceiling-sized blocks that the writer
      // reuses from the pool: the data must survive the recycling intact.
      test(m"conduit recycles transfer blocks across many hand-offs"):
        supervise:
          val payload: Data = Array.tabulate[Byte](1000000)(index => (index%251).toByte)
          Conduit[Data]() match
           case (intake, stream) =>
            val task = stream.transfer: (stream, _, _) ?=>
              val gathered = Gather().ingest(stream.unsafeRelease()(using Unsafe))
              gathered.data.to[List]

            payload.stream.pump(intake)
            unsafely(task.await()) == payload.to[List]
      . check(identity)

      // A chunk passed through by reference is the caller's immutable data, so
      // the reader must never return its backing to the pool: were it recycled,
      // the ceiling-sized blocks minted for `extra` would overwrite `original`.
      test(m"conduit never recycles a passed-through backing"):
        supervise:
          val original: Data = Array.tabulate[Byte](80000)(index => (index%251).toByte)
          val extra: Data = Array.tabulate[Byte](300000)(index => ((index + 1)%251).toByte)
          Conduit[Data]() match
           case (intake, stream) =>
            val task = stream.transfer: (stream, _, _) ?=>
              val gathered = Gather().ingest(stream.unsafeRelease()(using Unsafe))
              gathered.data.to[List]

            intake.put(original)
            extra.stream.pump(intake)
            unsafely(task.await())
            original.to[List] == Array.tabulate[Byte](80000)(index => (index%251).toByte).to[List]
      . check(identity)

      test(m"conduit demand reflects buffered data"):
        Conduit[Data]() match
         case (intake, stream) =>
          val before = intake.demand.count
          intake.put(Array[Byte](1, 2, 3))
          val after = intake.demand.count
          before - after
      . assert(_ == 3L)

      test(m"conduit rethrows producer failure at the reader"):
        Conduit[Data]() match
         case (intake, stream) =>
          intake.fail(RuntimeException("boom"))

          try
            stream.refill(Credit(1))
            false
          catch case _: RuntimeException => true
      . assert(identity)

      test(m"credit grant clamps to Int range and zero"):
        val regulation = summon[Credit is Regulation]

        ( regulation.grant(Credit(-5)),
          regulation.grant(Credit(3)),
          regulation.grant(Credit(Long.MaxValue)) )
      . assert(_ == ((0, 3, Int.MaxValue)))

      test(m"credit encode/decode roundtrip"):
        val regulation = summon[Credit is Regulation]
        regulation.decode(regulation.encode(Credit(3456))).count
      . assert(_ == 3456L)

      test(m"cursor over a stream sees all elements across chunk boundaries"):
        val cursor = Cursor(Stream[Text](Iterator("ab", "cd")))
        var out: String = ""

        while !cursor.finished do
          out += cursor.peek.asInt.toChar
          cursor.next()

        out
      . assert(_ == "abcd")

      import charsets.utf8Charset, codepages.utf8Codepage, textSanitizers.skipSanitizer

      val exotic = "héllo → 🎉 fin"

      test(m"char decoder duct reassembles multi-byte characters split across refills"):
        val chunks = Primitive.getBytes(exotic, "UTF-8").toSeq.map { byte => Array[Byte](byte) }
        val stream = Iterator.from(chunks.iterator).stream.via(summon[Charset])
        val builder = StringBuilder()

        def recur(stream: (Stream[Text] over Credit)^): Unit = stream.refill(Credit(8)) match
          case count: Int =>
            val window = Universal.cast[scala.Array[Char]](unsafely(stream.unsafeStorage))
            builder.append(String(window, stream.start, count))
            stream.skip(count)
            recur(stream)

          case _ => ()

        recur(stream)
        Universal.toString(builder)
      . assert(_ == exotic)

      // Each ASCII run is tested eight bytes at a time: a multi-byte character at every offset
      // either side of a word, in chunks and windows of several sizes.
      test(m"char decoder duct decodes every offset of a multi-byte character"):
        def decoded(text: String, chunk: Int, credit: Int): String =
          val bytes = Primitive.getBytes(text, "UTF-8")
          val chunks = bytes.grouped(chunk).map(block => Array.from(block.iterator)).to(scala.List)
          val stream = Iterator.from(chunks.iterator).stream.via(summon[Charset])
          val builder = StringBuilder()

          def recur(stream: (Stream[Text] over Credit)^): Unit =
            stream.refill(Credit(credit)) match
              case count: Int =>
                val window = Universal.cast[scala.Array[Char]](unsafely(stream.unsafeStorage))
                builder.append(String(window, stream.start, count))
                stream.skip(count)
                recur(stream)

              case _ => ()

          recur(stream)
          Universal.toString(builder)

        val texts = (0 to 40).to(scala.List).flatMap: offset =>
          scala.List("é", "→", "🎉").map: character =>
            Primitive.repeat("a", offset)+character+Primitive.repeat("b", 17)+character+Primitive.repeat("c", offset%9)

        texts.flatMap: text =>
          scala.List((1, 8), (7, 64), (9, 3), (4096, 4096)).filter: (chunk, credit) =>
            decoded(text, chunk, credit) != text
        . length
      . assert(_ == 0)

      // A long ASCII run is handed to the JDK's decoder once it has gone on for a while, and
      // taken back where the run ends: runs of lengths either side of where that happens,
      // ended by a multi-byte character, by a malformed byte, by the end of a chunk and by
      // the end of the window, must decode as the whole value does.
      //
      // Android is left out of this test and of the test of malformed input below. Its
      // decoders are ICU's, which keep the bytes they have read of a character and count
      // the malformed ones otherwise than the JDK's, for which the duct was written: what
      // the duct makes of malformed input there is not yet what the whole value decodes to
      // (#2918).
      val icu: Boolean = java.lang.System.getProperty("java.vm.name", "").nn == "Dalvik"

      test(m"char decoder duct decodes long ASCII runs of every length"):
        val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
        val latin1 = java.nio.charset.StandardCharsets.ISO_8859_1.nn

        // Each input is carried as a string with a character for each of its bytes.
        def bytewise(text: String): String = String(Primitive.getBytes(text, utf8), latin1)

        def decoded(input: String, chunk: Int, credit: Int): String =
          val bytes = Primitive.getBytes(input, latin1)
          val chunks = bytes.grouped(chunk).map(block => Array.from(block.iterator)).to(scala.List)
          val stream = Iterator.from(chunks.iterator).stream.via(summon[Charset])
          val builder = StringBuilder()

          def recur(stream: (Stream[Text] over Credit)^): Unit =
            stream.refill(Credit(credit)) match
              case count: Int =>
                val window = Universal.cast[scala.Array[Char]](unsafely(stream.unsafeStorage))
                builder.append(String(window, stream.start, count))
                stream.skip(count)
                recur(stream)

              case _ => ()

          recur(stream)
          Universal.toString(builder)

        val lengths = scala.List(0, 7, 120, 127, 128, 129, 135, 136, 137, 255, 256, 257, 511, 640, 5000)

        val inputs: scala.List[String] = lengths.flatMap: length =>
          val run = Primitive.repeat("a", length)

          scala.List("é", "→", "🎉").flatMap: character =>
            scala.List
              ( bytewise(run+character+run+character),
                bytewise(character+run),
                run+"\u0080"+run )

        inputs.flatMap: input =>
          // The skipping sanitizer drops a malformed byte, as the JDK's decoder set to ignore does.
          val expected =
            Universal.toString:
              utf8.newDecoder().nn.onMalformedInput(java.nio.charset.CodingErrorAction.IGNORE).nn
              . decode(java.nio.ByteBuffer.wrap(Primitive.getBytes(input, latin1))).nn

          scala.List((1, 8), (300, 200), (1000, 129), (4096, 4096), (65536, 65536)).filter:
            (chunk, credit) => !icu && decoded(input, chunk, credit) != expected
        . length
      . assert(_ == 0)

      test(m"char encoder duct emits UTF-8 for supplementary characters"):
        val gathered = Gather().ingest(exotic.stream.via(summon[Codepage]))
        gathered.data.to[List]
      . assert(_ == Array.unsafeFrozen(Primitive.getBytes(exotic, "UTF-8")).to[List])

      // Malformed input — a stray continuation, an overlong lead, a
      // truncated sequence mid-stream and a bad continuation — must decode
      // through the duct exactly as the whole-value decoder sanitizes it.
      val malformed = Array[Byte](
        'a'.toByte, 0x80.toByte, 'b'.toByte,                              // stray continuation
        0xc0.toByte, 0xaf.toByte, 'c'.toByte,                             // overlong lead
        0xe4.toByte, 0xb8.toByte, 'd'.toByte,                             // truncated 3-byte
        0xf0.toByte, 0x9f.toByte, 0x8e.toByte, 0x89.toByte, 'e'.toByte,  // valid 🎉
        0xc3.toByte)                                                      // truncated at end

      // `Transduction` has the ducts of the platforms which do without the JDK's character sets.
      // They are run here in fragments and windows of every small size, and on the JVM the
      // whole-value decoder and encoder they are held to are the JDK's.
      test(m"the portable decoder duct agrees with whole-value decoding"):
        import textSanitizers.substituteSanitizer
        val charset: Charset = charsets.utf8Charset
        val whole = exotic.in[Data].stdlib ++ malformed.stdlib ++ exotic.in[Data].stdlib
        val expected = charset.decoded(Array.from(whole))

        (1 to 7).flatMap: chunk =>
          (2 to 6).map: credit =>
            val chunks = whole.grouped(chunk).map(block => Array.from(block)).to(scala.List)
            val source = Iterator.from(chunks.iterator).stream
            val stream = source.viaDuct(Transduction.decoder(charset))
            val builder = StringBuilder()

            def recur(stream: (Stream[Text] over Credit)^): Unit =
              stream.refill(Credit(credit)) match
                case count: Int =>
                  val window = Universal.cast[scala.Array[Char]](unsafely(stream.unsafeStorage))
                  builder.append(String(window, stream.start, count))
                  stream.skip(count)
                  recur(stream)

                case _ => ()

            recur(stream)
            Universal.toString(builder) == expected

        . forall(identity(_))
      . assert(icu || _)

      test(m"the portable encoder duct agrees with whole-value encoding"):
        val lone = String(scala.Array('a', 0xd83c.toChar, 'b', 0xdf89.toChar, 0xd83c.toChar))
        val whole = t"$exotic$lone"
        val expected = codepages.utf8Codepage.encoded(whole)

        (1 to 7).forall: chunk =>
          val chunks = whole.stdlib.grouped(chunk).to(scala.List)
          val codepage: Codepage = codepages.utf8Codepage
          val stream = Iterator.from(chunks.iterator).stream.viaDuct(Transduction.encoder(codepage))
          val out = java.io.ByteArrayOutputStream()

          def recur(stream: (Stream[Data] over Credit)^): Unit =
            stream.refill(Credit(5)) match
              case count: Int =>
                val window = Universal.cast[scala.Array[Byte]](unsafely(stream.unsafeStorage))
                out.write(window, stream.start, count)
                stream.skip(count)
                recur(stream)

              case _ => ()

          recur(stream)
          java.util.Arrays.equals(out.toByteArray, Array.unsafeJvm(expected))
      . assert(_ == true)

      test(m"char decoder duct sanitizes malformed input like whole-value decoding"):
        val stream = malformed.stream.via(summon[Charset])
        val builder = StringBuilder()

        def recur(stream: (Stream[Text] over Credit)^): Unit = stream.refill(Credit(8)) match
          case count: Int =>
            val window = Universal.cast[scala.Array[Char]](unsafely(stream.unsafeStorage))
            builder.append(String(window, stream.start, count))
            stream.skip(count)
            recur(stream)

          case _ => ()

        recur(stream)
        Universal.toString(builder)
      . assert(icu || _ == summon[Charset].decoded(malformed))

      test(m"charset ducts roundtrip through both directions"):
        val gathered = Gather().ingest(exotic.stream.via(summon[Codepage]))
        val decoded = gathered.data.stream.via(summon[Charset])
        val builder = StringBuilder()

        def recur(decoded: (Stream[Text] over Credit)^): Unit = decoded.refill(Credit(4)) match
          case count: Int =>
            val window = Universal.cast[scala.Array[Char]](unsafely(decoded.unsafeStorage))
            builder.append(String(window, decoded.start, count))
            decoded.skip(count)
            recur(decoded)

          case _ => ()

        recur(decoded)
        Universal.toString(builder)
      . assert(_ == exotic)

      test(m"record streams carry heap objects with credit counted in records"):
        val records = Array.from((1 to 100).map { index => s"record-$index" })
        val stream = Stream[Array[String]^{}](records)
        var collected: List[String] = Nil

        def recur(stream: (Stream[Array[String]^{}] over Credit)^): Unit = stream.refill(Credit(7)) match
          case count: Int =>
            val window = Universal.cast[scala.Array[AnyRef]](unsafely(stream.unsafeStorage))

            for index <- 0 until count
            do collected = Universal.cast[String](window(stream.start + index)) :: collected

            stream.skip(count)
            recur(stream)

          case _ => ()

        recur(stream)
        collected.reverse
      . assert(_ == List.from((1 to 100).map { index => s"record-$index" }))

      test(m"flow grants nothing when halted"):
        val regulation = summon[Pace is Regulation]

        ( regulation.grant(Pace.Halted),
          regulation.grant(Pace.Free) > 0,
          regulation.measured(Pace.Measured) )
      . assert(_ == ((0, true, true)))

      test(m"sweep visits every element in order across chunks"):
        var collected: List[Byte] = Nil

        Stream(Iterator(Array[Byte](1, 2, 3), Array[Byte](), Array[Byte](4, 5)))
        . drain: region =>
            range => region.visit(range) { index => collected = region(index) :: collected }

        collected.reverse
      . assert(_.to[List].map(_.toInt) == List(1, 2, 3, 4, 5))

      test(m"memoize drains a byte stream into a single immutable value"):
        Stream(Iterator(Array[Byte](1, 2, 3), Array[Byte](4, 5))).memoize.to[List]
      . assert(_.to[List].map(_.toInt) == List(1, 2, 3, 4, 5))

      test(m"a spring made from an expression gives a fresh stream each time"):
        val spring = Stream.Source[Data, {}](small.stream)
        (spring().memoize.to[List], spring().memoize.to[List])
      . assert(_ == (small.to[List], small.to[List]))

      test(m"memoize of an empty stream yields an empty value"):
        Iterator.empty[Data].stream.memoize.to[List]
      . assert(_ == List())

      test(m"memoize reassembles a transformed pipeline"):
        small.stream.viaDuct(Doubler()).memoize.to[List]
      . assert(_ == (small.to[List]: List[Byte]).flatMap { byte => proscenium.List(byte, byte) })

      test(m"memoize of a single-region stream returns that region's copy"):
        Stream(Iterator(Array[Byte](7, 8, 9))).memoize.to[List]
      . assert(_ == List(7.toByte, 8.toByte, 9.toByte))

      test(m"memoize assembles many regions in order at their total length"):
        val value = Stream(Iterator.tabulate(50) { i => Array.fill[Byte](1000 + i)(i.toByte) }).memoize
        (value.length, value.readUnchecked(0), value.readUnchecked(value.length - 1))
      . assert(_ == (50*1000 + 49*50/2, 0.toByte, 49.toByte))

      test(m"memoize of a boxed stream assembles through the default path"):
        Stream(Iterator(Array[Text]("a", "b"), Array[Text]("c"))).memoize.to[List]
      . assert(_ == List("a", "b", "c"))

      test(m"memoize drains a text stream into a single text value"):
        Stream(Iterator("ab", "cd", "e")).memoize
      . assert(_ == "abcde")

      test(m"truncate limits a stream to its first elements"):
        small.stream.truncate(3).memoize.to[List]
      . assert(_.map(_.toInt) == List(1, 2, 3))

      test(m"truncate across chunk boundaries"):
        Stream(Iterator(Array[Byte](1, 2, 3), Array[Byte](4, 5, 6)))
        . truncate(4).memoize.to[List]
      . assert(_.to[List].map(_.toInt) == List(1, 2, 3, 4))

      test(m"truncate to more than the stream holds yields the whole stream"):
        small.stream.truncate(100).memoize.to[List]
      . assert(_ == small.to[List])

      test(m"truncate to zero yields an empty stream"):
        small.stream.truncate(0).memoize.to[List]
      . assert(_ == List())

      test(m"discard skips a stream's first elements"):
        small.stream.discard(2).memoize.to[List]
      . assert(_.to[List].map(_.toInt) == List(3, 4, 5))

      test(m"discard across chunk boundaries"):
        Stream(Iterator(Array[Byte](1, 2, 3), Array[Byte](4, 5, 6)))
        . discard(4).memoize.to[List]
      . assert(_.to[List].map(_.toInt) == List(5, 6))

      test(m"discard of more than the stream holds yields an empty stream"):
        small.stream.discard(100).memoize.to[List]
      . assert(_ == List())

      test(m"truncate and discard compose to a slice"):
        Stream(Data.fill(20)(_.toByte): Data).discard(5).truncate(5).memoize.to[List]
      . assert(_.to[List].map(_.toInt) == List(5, 6, 7, 8, 9))

      test(m"truncate composes with a duct"):
        small.stream.truncate(3).viaDuct(Doubler()).memoize.to[List]
      . assert(_.to[List].map(_.toInt) == List(1, 1, 2, 2, 3, 3))

      test(m"gather reduces over regions without boxing"):
        bytes.stream.gather(0L): region =>
          (total, range) =>
            var sum = total
            region.visit(range) { index => sum += (region(index) & 0xff) }
            sum
      . assert(_ == bytes.to[List].map(_ & 0xff).total.toLong)

      test(m"chain yields the stream's chunks in order"):
        val chunks: List[Data] = Stream(Iterator(Array[Byte](1, 2, 3), Array[Byte](4, 5))).chain.to[List]
        chunks.map(_.to[List].map(_.toInt))
      . assert(_ == List(List(1, 2, 3), List(4, 5)))

      test(m"chain of an empty stream is empty"):
        Iterator.empty[Data].stream.chain.to[List]
      . assert(_ == List())

      test(m"chain construction pulls nothing"):
        val pulled = Atomic.Int(0)

        val list = Iterator(Array[Byte](1.toByte), Array[Byte](2.toByte)).map { chunk =>
          pulled() = pulled() + 1
          chunk }.stream.chain
        pulled()
      . assert(_ == 0)

      test(m"chain pulls chunks only as cells are forced"):
        val pulled = Atomic.Int(0)

        val list = Iterator(Array[Byte](1.toByte), Array[Byte](2.toByte)).map { chunk =>
          pulled() = pulled() + 1
          chunk }.stream.chain
        list.head
        pulled()
      . assert(_ == 1)

      test(m"chain reassembles a transformed pipeline"):
        val text = Stream(Iterator(Array[Byte](104, 105))).via(summon[Charset]).chain
        text.to[List].join
      . assert(_ == "hi")

      test(m"records iterates across chunks in order"):
        Stream(Iterator(Array(Row(1), Row(2)), Array(Row(3)))).records.to[List]
      . assert(_ == List(Row(1), Row(2), Row(3)))

      test(m"records of an empty record stream is empty"):
        Iterator.empty[Array[Row]^{}].stream.records.to[List]
      . assert(_ == List())

      test(m"memoize materializes a record stream into one frozen array"):
        val rows: Array[Row]^{} = Stream(Iterator(Array(Row(1), Row(2)), Array(Row(3)))).memoize
        rows.to[List]
      . assert(_ == List(Row(1), Row(2), Row(3)))

      test(m"records composes with truncate"):
        Stream(Iterator(Array(Row(1), Row(2)), Array(Row(3), Row(4)))).truncate(3).records.to[List]
      . assert(_ == List(Row(1), Row(2), Row(3)))

      test(m"streamOf lends a bounded sub-stream of a cursor"):
        val cursor = Cursor(Data.fill(10)(_.toByte): Data)
        // [pump-overlap] read after a consuming pump, lend or duct
        scala.caps.unsafe.unsafeAssumeSeparate(streamOf(cursor, 4).memoize.to[List])
      . assert(_.to[List].map(_.toInt) == List(0, 1, 2, 3))

      test(m"the lent cursor resumes at the boundary"):
        val cursor = Cursor(Data.fill(10)(_.toByte): Data)
        // [pump-overlap] read after a consuming pump, lend or duct
        scala.caps.unsafe.unsafeAssumeSeparate(streamOf(cursor, 4).memoize)
        val remainder: List[Data] = cursor.remainder.strict.to[List]
        remainder.bind(_.to[List])
      . assert(_.map(_.toInt) == List(4, 5, 6, 7, 8, 9))

      test(m"streamOf without a length lends the whole remainder"):
        val cursor = Cursor(Data.fill(6)(_.toByte): Data)
        // [pump-overlap] read after a consuming pump, lend or duct
        scala.caps.unsafe.unsafeAssumeSeparate(streamOf(cursor).memoize.to[List])
      . assert(_.to[List].map(_.toInt) == List(0, 1, 2, 3, 4, 5))

      test(m"streamOf spans cursor refills"):
        val cursor = Cursor(Iterator(Array[Byte](0, 1, 2), Array[Byte](3, 4, 5), Array[Byte](6.toByte)))
        // [pump-overlap] read after a consuming pump, lend or duct
        scala.caps.unsafe.unsafeAssumeSeparate(streamOf(cursor, 5).memoize.to[List])
      . assert(_.to[List].map(_.toInt) == List(0, 1, 2, 3, 4))

      test(m"a lent sub-stream and the resumed cursor partition the input"):
        val cursor = Cursor(Iterator(Array[Byte](0, 1, 2), Array[Byte](3, 4, 5), Array[Byte](6.toByte)))
        // [pump-overlap] read after a consuming pump, lend or duct
        val lent = scala.caps.unsafe.unsafeAssumeSeparate(streamOf(cursor, 5).memoize.to[List])
        val remainder: List[Data] = cursor.remainder.strict.to[List]
        val rest = remainder.bind(_.to[List])
        (lent, rest)
      . assert { v => (v(0).map(_.toInt), v(1).map(_.toInt)) == (List(0, 1, 2, 3, 4), List(5, 6)) }

      // The ring holds `Integer.highestOneBit(depth.max(2)*2 - 1)` blocks — two, at
      // depth 2 — so publishing exactly that many staging blocks single-threadedly
      // fills it without ever blocking, and demand must then be exactly zero: the
      // state in which the next hand-off would park the writer.
      test(m"demand reaches zero exactly when a hand-off would park"):
        given Buffering = probeBuffering(16, 2)

        Conduit[Data]() match
         case (intake, stream) =>
          for _ <- 1 to 2 do
            intake.reserve(16)
            intake.commit(16)

          intake.demand.count
      . assert(_ == 0L)

      // The reader adopts the ring's whole buffered burst in one step, so the
      // first refill frees every occupied slot at once and demand recovers in
      // full, not block-by-block.
      test(m"demand recovers in a burst as the reader adopts the ring"):
        given Buffering = probeBuffering(16, 2)

        Conduit[Data]() match
         case (intake, stream) =>
          for _ <- 1 to 2 do
            intake.reserve(16)
            intake.commit(16)

          def drain(): Long =
            stream.refill(Credit(16)) match
              case count: Int => stream.skip(count)
              case _          => ()

            intake.demand.count

          (drain(), drain())
      . assert(_ == ((32L, 32L)))

      // Each block-sized `put` is one ring hand-off: the third parks the writer, so
      // its progress counter freezes at two. A refill adopts the ring's whole
      // burst, so it releases both occupied slots at once: the writer lands two
      // more hand-offs before parking again on the next full ring.
      test(m"a writer parks on a full conduit and resumes when drained"):
        given Buffering = probeBuffering(16, 2)

        Conduit[Data]() match
         case (intake, stream) =>
          val chunk: Data = Data.fill(16)(_.toByte)
          val written = AtomicInteger(0)

          val writer = onThread: () =>
            for _ <- 1 to 8 do
              intake.put(chunk)
              written.incrementAndGet()

            intake.finish()

          awaitProgress(2, written)
          val parked = awaitParked(writer)
          val frozen = written.get()

          stream.refill(Credit(16)) match
            case count: Int => stream.skip(count)
            case _          => ()

          // The unpark is asynchronous, so wait for the released hand-off to land
          // before observing the writer parked again on the next full ring.
          awaitProgress(4, written)
          val reparked = awaitParked(writer)
          val advanced = written.get()

          var rest = 0
          var draining = true

          while draining do stream.refill(Credit(16)) match
            case count: Int =>
              stream.skip(count)
              rest += count

            case _ => draining = false

          writer.join(10000)
          (parked, frozen, reparked, advanced, 16 + rest)
      . assert(_ == ((true, 2, true, 4, 128)))

      // Committed-but-unconsumed data can occupy at most the ring (two blocks), the
      // reader's adoption buffer (two more, since a burst adoption frees the ring
      // for the writer to refill), the writer's staging block and one sub-block
      // chunk mid-copy: sampling after every drained window must never observe
      // more, however the threads interleave. An unbounded hand-off would exceed
      // this by orders of magnitude.
      test(m"in-flight conduit data never exceeds the configured bound"):
        given Buffering = probeBuffering(16, 2)

        Conduit[Data]() match
         case (intake, stream) =>
          val chunk: Data = Data.fill(8)(_.toByte)
          val produced = AtomicLong(0)

          val writer = onThread: () =>
            for _ <- 1 to 2048 do
              intake.put(chunk)
              produced.addAndGet(8)

            intake.finish()

          var consumed: Long = 0
          var worst: Long = 0

          var looping = true

          while looping do stream.refill(Credit(64)) match
            case count: Int =>
              stream.skip(count)
              consumed += count
              worst = worst.max(produced.get() - consumed)

            case _ => looping = false

          writer.join(10000)
          (consumed, worst <= 96L)
      . assert(_ == ((16384L, true)))

      // With the ring full, the intake's demand is zero: the pump's refill is
      // granted nothing, it falls into the `reserve(1)` branch, and the writer
      // parks handing off the next block. Draining the reader side releases it and
      // the transfer completes.
      test(m"a pump into a full conduit parks and completes after draining"):
        given Buffering = probeBuffering(16, 2)

        Conduit[Data]() match
         case (intake, stream) =>
          for _ <- 1 to 2 do
            intake.reserve(16)
            intake.commit(16)

          val payload: Data = Data.fill(64)(_.toByte)

          // [test-harness] a raw thread driving the intake, to exercise the conduit
          val writer = scala.caps.unsafe.unsafeAssumeSeparate:
            onThread(() => payload.stream.pump(intake))

          val parked = awaitParked(writer)

          var total = 0
          var draining = true

          while draining do stream.refill(Credit(1000)) match
            case count: Int =>
              stream.skip(count)
              total += count

            case _ => draining = false

          writer.join(10000)
          (parked, total)
      . assert(_ == ((true, 96)))

      test(m"a two-stage duct chain compounds demand translation"):
        val demands: Atomic.Ref[List[Long]] = Atomic.Ref(Nil)
        val gather = Gather()
        gather.credit = 20
        Recorder(small.stream, demands).viaDuct(Doubler()).viaDuct(Doubler()).pump(gather)
        demands().last
      . assert(_ == 5L)

      test(m"a terminal sweep demands the transfer credit from its source"):
        val demands: Atomic.Ref[List[Long]] = Atomic.Ref(Nil)

        Recorder(small.stream, demands).drain: region =>
          range => ()

        demands().last
      . assert(_ == summon[Buffering].transfer(Substrate.Bytes).toLong)

    suite(m"Handoff backpressure tests"):
      test(m"offer parks only when the ring is full"):
        val handoff = Handoff(2)
        handoff.offer("a")
        handoff.offer("b")
        val producer = onThread(() => handoff.offer("c"))
        val parked = awaitParked(producer)
        handoff.take()
        producer.join(10000)
        (parked, producer.isAlive)
      . assert(_ == ((true, false)))

      test(m"take parks on an empty ring until an offer"):
        val handoff = Handoff(2)
        val received = AtomicReference[AnyRef | Null](null)
        val consumer = onThread(() => received.set(handoff.take()))
        val parked = awaitParked(consumer)
        handoff.offer("x")
        consumer.join(10000)
        val value = received.get() match
          case text: String => text
          case _            => ""

        (parked, value)
      . assert(_ == ((true, "x")))

      test(m"interrupting a parked producer raises InterruptedException"):
        val handoff = Handoff(2)
        handoff.offer("a")
        handoff.offer("b")
        val caught = AtomicReference[Throwable | Null](null)

        val producer = onThread: () =>
          try handoff.offer("c") catch case error: InterruptedException => caught.set(error)

        val parked = awaitParked(producer)
        producer.interrupt()
        producer.join(10000)
        (parked, caught.get() != null)
      . assert(_ == ((true, true)))

      test(m"interrupting a parked consumer raises InterruptedException"):
        val handoff = Handoff(2)
        val caught = AtomicReference[Throwable | Null](null)

        val consumer = onThread: () =>
          try handoff.take() catch case error: InterruptedException => caught.set(error)

        val parked = awaitParked(consumer)
        consumer.interrupt()
        consumer.join(10000)
        (parked, caught.get() != null)
      . assert(_ == ((true, true)))

      test(m"close releases a parked producer and discards later offers"):
        val handoff = Handoff(2)
        handoff.offer("a")
        handoff.offer("b")
        val producer = onThread(() => handoff.offer("c"))
        val parked = awaitParked(producer)
        handoff.close()
        producer.join(10000)
        handoff.offer("d")
        (parked, producer.isAlive, handoff.size)
      . assert(_ == ((true, false, 0)))

      test(m"free tracks occupancy across offers and takes"):
        val handoff = Handoff(4)
        val initial = handoff.free
        handoff.offer("a")
        val one = handoff.free
        handoff.offer("b")
        val two = handoff.free
        handoff.take()
        val three = handoff.free
        handoff.take()
        val four = handoff.free
        (initial, one, two, three, four)
      . assert(_ == ((4, 3, 2, 3, 4)))


  // A reference-typed record for the boxed-medium (record stream) tests.
  case class Row(id: Int) derives Discernible

  // A byte intake that gathers everything written to it, with a configurable
  // reported demand, for asserting demand translation.
  // An intake which keeps what is put to it. A test which gives the intake up, to a duct which
  // accepts for it, reads what it gathered from `finished`, where the intake puts it as it
  // finishes: the cell is the test's own, and is no part of the intake it gave up.
  class Gather(finished: Optional[Atomic.Ref[Data]] = Unset) extends Intake[Data]:
    type Transport = Credit

    private val block: Int = 16
    private val storage: addressable.Storage = Universal.cast[addressable.Storage]
      ( addressable.allocate(block) )
    private val target: addressable.Target = addressable.blank(64)
    private var mark1: Int = 0
    var credit: Long = Long.MaxValue

    def demand: Credit = Credit(credit)
    protected def buffer0: AnyRef = Universal.cast[AnyRef](storage)
    def mark: Int = mark1

    update def reserve(min: Int): Int =
      val free = block - mark1

      if free >= min then free else
        drain()
        block

    update def commit(count: Int): Unit =
      mark1 += count
      if mark1 == block then drain()

    update def finish(): Unit =
      drain()
      finished.let: cell => cell() = addressable.build(target)

    update def data: Data =
      drain()
      addressable.build(target)

    private update def drain(): Unit =
      if mark1 > 0 then
        addressable.cloneStorage(storage, 0, mark1)(target)
        mark1 = 0

  // Doubles each byte, like hexadecimal serialization: 1024 elements of
  // downstream demand translate to 512 elements of upstream demand.
  class Doubler() extends Duct[Data, Data]:
    type Transport = Credit
    type Upstream = Credit

    def regulation: Credit is Regulation = summon[Credit is Regulation]

    // Ceiling division, written to avoid overflow when the demand is unbounded
    // (`Long.MaxValue`).
    def translate(demand: Credit): Credit = Credit(demand.count - demand.count/2)

    override def quantum: Int = 2

    def step(source: Region[Data]^{scala.caps.any.rd})(range: Interval in source.type)
      ( target: Slate[Data] )(space: Interval in target.type)
    :   Duct.Progress =

      val sourceInterval: Interval = range
      val sourceOffset = sourceInterval.start.n0
      val sourceLength = sourceInterval.size
      val targetInterval: Interval = space
      val targetOffset = targetInterval.start.n0
      val targetSpace = targetInterval.size
      val bytes = unsafely(source.unsafeRaw)

      val out: scala.Array[Byte]^ =
        Universal.cast[scala.Array[Byte]^]
          ( unsafely(target.unsafeRaw) )

      var consumed: Int = 0
      var produced: Int = 0

      while consumed < sourceLength && produced + 2 <= targetSpace do
        val byte = bytes(sourceOffset + consumed)
        out(targetOffset + produced) = byte
        out(targetOffset + produced + 1) = byte
        consumed += 1
        produced += 2

      Duct.Progress(consumed, produced)

  // The identity transformation, plus a single trailing `99` byte at
  // end-of-stream, exercising the `flush` path.
  class Trailer() extends Duct[Data, Data]:
    type Transport = Credit
    type Upstream = Credit

    private var emitted: Boolean = false

    def regulation: Credit is Regulation = summon[Credit is Regulation]
    def translate(demand: Credit): Credit = demand

    update def step(source: Region[Data]^{scala.caps.any.rd})(range: Interval in source.type)
      ( target: Slate[Data] )(space: Interval in target.type)
    :   Duct.Progress =

      val count = source.transfer(range)(target)(space)
      Duct.Progress(count, count)

    override update def flush(target: Slate[Data])(space: Interval in target.type): Int =
      if emitted then 0 else
        emitted = true
        var written = 0

        target.visit(space.capped(1)): ordinal =>
          target(ordinal) = 99.toByte
          written = 1

        written

  // Passes refills through unchanged, recording each demand it receives.
  // A stream which notes each demand made of it in `demands`, latest first: a cell of the
  // test's own, which it reads after the stream has been consumed by what it was pumped into.
  class Recorder(consume underlying0: (Stream[Data] over Credit)^, demands: Atomic.Ref[List[Long]])
  extends Stream[Data]:
    type Transport = Credit

    // The adopted stream is held through a neutral carrier: Stream is deliberately not
    // Unscoped, so an exclusive field would be read-only; the accessor re-asserts the
    // ownership this wrapper took at construction.
    private val held: AnyRef = Universal.cast[AnyRef](underlying0)
    private def underlying: (Stream[Data] over Credit)^ =
      Universal.cast[(Stream[Data] over Credit)^](held)

    update def refill(demand: Credit): Optional[Int] =
      demands.since(demand.count :: _).unit
      underlying.refill(demand)

    protected def storage0: AnyRef =
      val current = underlying
      Universal.cast[AnyRef](unsafely(current.unsafeStorage))
    def start: Int = underlying.start
    def limit: Int = underlying.limit
    update def skip(count: Int): Unit = underlying.skip(count)

  // A tiny buffering policy for the backpressure tests: staging, transfer and
  // hand-off blocks all collapse to `block` and recycling is off, so blocking
  // states are reached with a few tens of bytes and the block arithmetic in
  // assertions is exact.
  def probeBuffering(block: Int, depth0: Int): Buffering = new Buffering:
    def capacity(substrate: Substrate): Int = block
    def depth: Int = depth0
    override def transfer(substrate: Substrate): Int = block
    override def recycle: Boolean = false

  // A platform thread running `action`: the park-observation tests inspect the
  // thread's state, which a virtual thread does not report as `WAITING`.
  // It is started as a thread always could be, since `Thread.ofPlatform` is Java 21's, and
  // Android has not got it.
  def onThread(action: () => Unit): Thread =
    val runnable: Runnable^{action} = () => action()
    val thread = new Thread(runnable)
    thread.start()
    thread

  // Poll (bounded) until `counter` reaches `expected`; a counter frozen short of it
  // fails the caller's assertion. Only ever used to await progress the test has made
  // inevitable: the bound is the test's patience, not synchronization.
  def awaitProgress(expected: Int, counter: AtomicInteger): Unit =
    var attempts: Int = 0

    while counter.get() < expected && attempts < 5000 do
      attempts += 1
      Thread.sleep(1)

  // Poll (bounded) until `thread` is parked. Only ever used to await a state the
  // test has made inevitable: the bound is the test's patience, not synchronization.
  def awaitParked(thread: Thread): Boolean =
    var attempts: Int = 0

    while thread.getState != Thread.State.WAITING && attempts < 5000 do
      attempts += 1
      Thread.sleep(1)

    thread.getState == Thread.State.WAITING
