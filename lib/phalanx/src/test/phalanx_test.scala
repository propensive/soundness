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

import zephyrine.{Holding, Offheap, Region, Slate}

// Every loop is checked against the same computation made one element at a time from the
// function which generated the data, and at every length from none to several vectors' worth,
// so that the whole vectors, the elements left over, and the loops which have neither are all
// covered. Whether the vector kernels ran is reported, since a JVM started without
// `jdk.incubator.vector` runs only the sequential ones, and passes: `etc/ci/fume-run.sh` asks
// for the module unless `SOUNDNESS_SEQUENTIAL_SIMD` is set.
object Tests extends Suite("simd", m"Phalanx tests"):
  import simdBackends.adaptiveSimd

  def element(seed: Int)(index: Int): Byte = ((index*37 + seed*11)%256).toByte
  def data(seed: Int, size: Int): Data = Array.tabulate(size)(element(seed))
  def fresh(seed: Int, size: Int): Array[Byte]^ = Array.thaw(data(seed, size))

  def expected(size: Int)(lambda: Int => Int): List[Byte] =
    Array.tabulate(size)(index => lambda(index).toByte).to[List]

  def tally(size: Int)(predicate: Int => Boolean): Int =
    def recur(index: Int, total: Int): Int =
      if index >= size then total
      else recur(index + 1, if predicate(index) then total + 1 else total)

    recur(0, 0)

  def earliest(size: Int)(predicate: Int => Boolean): Optional[Ordinal] =
    def recur(index: Int): Optional[Ordinal] =
      if index >= size then Unset else if predicate(index) then index.z else recur(index + 1)

    recur(0)

  def latest(size: Int)(predicate: Int => Boolean): Optional[Ordinal] =
    def recur(index: Int): Optional[Ordinal] =
      if index < 0 then Unset else if predicate(index) then index.z else recur(index - 1)

    recur(size - 1)

  def extreme(size: Int)(choose: (Int, Int) => Int)(lambda: Int => Int): Optional[Byte] =
    def recur(index: Int, best: Int): Int =
      if index >= size then best else recur(index + 1, choose(best, lambda(index)))

    if size == 0 then Unset else recur(1, lambda(0)).toByte

  // The sum of what a function gives of each position.
  def sum(size: Int)(lambda: Int => Int): Int =
    def recur(index: Int, total: Int): Int =
      if index >= size then total else recur(index + 1, total + lambda(index))

    recur(0, 0)

  // The positions at which a predicate holds, in order.
  def folded(size: Int, start: Long)(combine: (Long, Long) => Long)(lambda: Int => Long): Long =
    def recur(index: Int, bits: Long): Long =
      if index >= size then bits else recur(index + 1, combine(bits, lambda(index)))

    recur(0, start)

  def places(size: Int)(predicate: Int => Boolean): List[Ordinal] =
    def recur(index: Int): List[Ordinal] =
      if index >= size then List()
      else if predicate(index) then index.z :: recur(index + 1) else recur(index + 1)

    recur(0)

  val sizes: List[Int] =
    List(0, 1, 2, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129, 200, 513)

  // The same elements as `data` gives, `part` at a time.
  def chunks(seed: Int, size: Int, part: Int): Chain[Data] =
    def recur(start: Int): List[Data] =
      if start >= size then List() else
        val length = part.min(size - start)
        val next: Data = Array.tabulate(length)(index => element(seed)(start + index))
        next :: recur(start + part)

    recur(0).to[Chain]

  def cursor(seed: Int, size: Int, part: Int): Cursor[Data, {}]^ = Cursor(chunks(seed, size, part))

  val parts: List[Int] = List(1, 7, 16, 33, 100, 1000)

  // The lengths, and the sizes of part, at which a loop disagrees with its expectation.
  def partwise(check: (Int, Int) => Boolean): List[(Int, Int)] =
    sizes.bind(size => parts.map(part => (size, part))).filter((size, part) => !check(size, part))

  // The lengths at which a loop disagrees with its expectation.
  def failures(check: Int => Boolean): List[Int] = sizes.filter(!check(_))

  def run(): Unit =
    java.lang.System.out.nn.println:
      if Engine.vectorized then "Phalanx: the vector kernels are running."
      else "Phalanx: no Vector API was found; only the sequential kernels are running."

    val one = element(1)
    val two = element(2)

    suite(m"Transformations"):
      test(m"A store into a lane rewrites its collection in place"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => byte() = byte*3 + 1)
          Array.freeze(bytes).to[List] == expected(size)(one(_)*3 + 1)
      . assert(_ == List())

      // Each value is used twice by the next, so written out in full the last would be the
      // first sixteen million times over: a name is worked out once, and read where it is used.
      test(m"A chain of named values, each used twice, is worked out once each"):
        failures: size =>
          val ints: Array[Int]^{} = Array.tabulate(size)(index => index*0x9e3779b9)

          def mixed(start: Int): Int =
            def recur(step: Int, value: Int): Int =
              if step > 24 then value
              else recur(step + 1, (value ^ Integer.rotateLeft(value, 3)) + step)

            recur(2, start + 1)

          val found = ints.simd: x =>
            val a1 = x + 1
            val a2 = (a1 ^ a1.rotateLeft(3)) + 2
            val a3 = (a2 ^ a2.rotateLeft(3)) + 3
            val a4 = (a3 ^ a3.rotateLeft(3)) + 4
            val a5 = (a4 ^ a4.rotateLeft(3)) + 5
            val a6 = (a5 ^ a5.rotateLeft(3)) + 6
            val a7 = (a6 ^ a6.rotateLeft(3)) + 7
            val a8 = (a7 ^ a7.rotateLeft(3)) + 8
            val a9 = (a8 ^ a8.rotateLeft(3)) + 9
            val a10 = (a9 ^ a9.rotateLeft(3)) + 10
            val a11 = (a10 ^ a10.rotateLeft(3)) + 11
            val a12 = (a11 ^ a11.rotateLeft(3)) + 12
            val a13 = (a12 ^ a12.rotateLeft(3)) + 13
            val a14 = (a13 ^ a13.rotateLeft(3)) + 14
            val a15 = (a14 ^ a14.rotateLeft(3)) + 15
            val a16 = (a15 ^ a15.rotateLeft(3)) + 16
            val a17 = (a16 ^ a16.rotateLeft(3)) + 17
            val a18 = (a17 ^ a17.rotateLeft(3)) + 18
            val a19 = (a18 ^ a18.rotateLeft(3)) + 19
            val a20 = (a19 ^ a19.rotateLeft(3)) + 20
            val a21 = (a20 ^ a20.rotateLeft(3)) + 21
            val a22 = (a21 ^ a21.rotateLeft(3)) + 22
            val a23 = (a22 ^ a22.rotateLeft(3)) + 23
            val a24 = (a23 ^ a23.rotateLeft(3)) + 24
            a24.sweep

          found.to[List] == Array.tabulate(size)(index => mixed(index*0x9e3779b9)).to[List]
      . assert(_ == List())

      test(m"Two collections may be stored into the first"):
        failures: size =>
          val left: Array[Byte]^ = fresh(1, size)
          val right: Data = data(2, size)

          left.simd: x =>
            right.simd: y =>
              x() = x + y

          Array.freeze(left).to[List] == expected(size)(index => one(index) + two(index))
      . assert(_ == List())

      test(m"Two collections may be stored into the second"):
        failures: size =>
          val left: Data = data(1, size)
          val right: Array[Byte]^ = fresh(2, size)

          left.simd: x =>
            right.simd: y =>
              y() = x - y

          Array.freeze(right).to[List] == expected(size)(index => one(index) - two(index))
      . assert(_ == List())

      test(m"Two collections may be stored into a third"):
        failures: size =>
          val left: Data = data(1, size)
          val right: Data = data(2, size)
          val third: Array[Byte]^ = fresh(3, size)

          left.simd: x =>
            right.simd: y =>
              third.simd: z =>
                z() = x*y

          Array.freeze(third).to[List] == expected(size)(index => one(index)*two(index))
      . assert(_ == List())

      test(m"A lane read after its store is still the element loaded"):
        failures: size =>
          val left: Array[Byte]^ = fresh(1, size)
          val right: Array[Byte]^ = fresh(2, size)

          left.simd: x =>
            right.simd: y =>
              x() = x + y
              y() = x - y

          Array.freeze(left).to[List] == expected(size)(index => one(index) + two(index)) &&
            Array.freeze(right).to[List] == expected(size)(index => one(index) - two(index))
      . assert(_ == List())

      test(m"A conditional store leaves the other elements alone"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          bytes.simd: byte =>
            if byte < 0 then byte() = 0

          Array.freeze(bytes).to[List] ==
            expected(size)(index => if one(index) < 0 then 0 else one(index))
      . assert(_ == List())

      test(m"A conditional value chooses lane by lane"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => byte() = if byte < 0 then -byte else byte)

          Array.freeze(bytes).to[List] ==
            expected(size)(index => if one(index) < 0 then -one(index) else one(index))
      . assert(_ == List())

      test(m"An operand from outside the loop is the same in every lane"):
        failures: size =>
          val gain: Byte = 5
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => byte() = byte*gain - 7)
          Array.freeze(bytes).to[List] == expected(size)(one(_)*5 - 7)
      . assert(_ == List())

      test(m"Bitwise operations work lane by lane"):
        failures: size =>
          val left: Array[Byte]^ = fresh(1, size)
          val right: Data = data(2, size)

          left.simd: x =>
            right.simd: y =>
              x() = ((x & 0x0f) | 0x30) ^ ~y

          Array.freeze(left).to[List] ==
            expected(size)(index => ((one(index) & 0x0f) | 0x30) ^ ~two(index))
      . assert(_ == List())

      test(m"A value defined in the loop may be used more than once"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          bytes.simd: byte =>
            val doubled = byte*2
            byte() = doubled + doubled

          Array.freeze(bytes).to[List] == expected(size)(one(_)*4)
      . assert(_ == List())

      test(m"A loop runs over the shorter of two collections"):
        failures: size =>
          val left: Array[Byte]^ = fresh(1, size + 9)
          val right: Data = data(2, size)

          left.simd: x =>
            right.simd: y =>
              x() = x + y

          Array.freeze(left).to[List] == expected(size + 9): index =>
            if index < size then one(index) + two(index) else one(index)
      . assert(_ == List())

      test(m"A lane may be swept into a collection of its own"):
        failures: size =>
          val left: Data = data(1, size + 3)
          val right: Data = data(2, size)
          val both: Data = left.simd(x => right.simd(y => (x + y).sweep))
          both.to[List] == expected(size)(index => one(index) + two(index))
      . assert(_ == List())

      test(m"An array which may be written elsewhere may be read by a loop"):
        failures: size =>
          val left: Array[Byte]^ = fresh(1, size)
          val right: Array[Byte]^ = fresh(2, size)

          left.simd: x =>
            right.simd: y =>
              x() = x + y

          Array.freeze(left).to[List] == expected(size)(index => one(index) + two(index))
      . assert(_ == List())

      // Nothing refuses this, though the plan for the library expected separation checking to.
      // It is well defined while a loop reads and writes only the element at one position,
      // each loaded before it is stored; a loop which reads its neighbors could not allow it.
      test(m"A collection read and stored into in one loop is each element with itself"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          bytes.simd: x =>
            bytes.simd: y =>
              x() = x + y

          Array.freeze(bytes).to[List] == expected(size)(one(_)*2)
      . assert(_ == List())

    suite(m"Reductions"):
      test(m"The sum of the elements wraps as a byte"):
        failures: size =>
          def recur(index: Int, total: Int): Int =
            if index >= size then total else recur(index + 1, total + one(index))

          data(1, size).simd(_.total) == recur(0, 0).toByte
      . assert(_ == List())

      test(m"The sum of products of two collections"):
        failures: size =>
          def recur(index: Int, total: Int): Int =
            if index >= size then total else recur(index + 1, total + one(index)*two(index))

          val left = data(1, size)
          val right = data(2, size)
          left.simd(x => right.simd(y => (x*y).total)) == recur(0, 0).toByte
      . assert(_ == List())

      test(m"The least and greatest elements in one pass"):
        failures: size =>
          val bytes = data(1, size)
          val (least, greatest) = bytes.simd(byte => (byte.minimum, byte.maximum))

          least == extreme(size)(_.min(_))(one(_)) && greatest == extreme(size)(_.max(_))(one(_))
      . assert(_ == List())

      test(m"The bitwise conjunction, disjunction and exclusion of bytes"):
        failures: size =>
          def fold(combine: (Long, Long) => Long, start: Long): Byte =
            folded(size, start)(combine)(one(_)).toByte

          val (all, any, odd) =
            data(1, size).simd(byte => (byte.conjunction, byte.disjunction, byte.exclusion))

          all == fold(_ & _, -1) && any == fold(_ | _, 0) && odd == fold(_ ^ _, 0)
      . assert(_ == List())

      test(m"The bitwise reductions of ints, of a computed lane"):
        failures: size =>
          def int(index: Int): Int = index*0x9e3779b9 + 0x1234567
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          def fold(combine: (Long, Long) => Long, start: Long): Int =
            folded(size, start)(combine)(int(_) | 1 << 30).toInt

          val (all, any, odd) = ints.simd: x =>
            val y = x | 1 << 30
            (y.conjunction, y.disjunction, y.exclusion)

          all == fold(_ & _, -1) && any == fold(_ | _, 0) && odd == fold(_ ^ _, 0)
      . assert(_ == List())

      test(m"The bitwise reductions of unsigned bytes and of longs"):
        failures: size =>
          def number(index: Int): Int = (index*37 + 11)%256
          def long(index: Int): Long = index*0x9e3779b97f4a7c15L - 1
          val octets: Array[U8]^{} = Array.tabulate(size)(index => U8(number(index).toByte.bits))
          val longs: Array[Long]^{} = Array.tabulate(size)(long(_))

          Integer.parseInt(octets.simd(_.disjunction).text) == folded(size, 0)(_ | _)(number(_)) &&
            longs.simd(_.exclusion) == folded(size, 0)(_ ^ _)(long(_))
      . assert(_ == List())

      test(m"A bitwise reduction of only the elements which satisfy a condition"):
        failures: size =>
          def fold(combine: (Long, Long) => Long, start: Long): Byte =
            // An element which is not there contributes the identity, `start`.
            folded(size, start)(combine)(index => if one(index) > 50 then one(index) else start)
            . toByte

          val (all, any) =
            data(1, size).simd: byte =>
              (byte.filter(byte > 50).conjunction, byte.filter(byte > 50).disjunction)

          all == fold(_ & _, -1) && any == fold(_ | _, 0)
      . assert(_ == List())

      test(m"A bitwise reduction is carried from one part of a source to the next"):
        partwise: (size, part) =>
          cursor(1, size, part).simd(byte => (byte.exclusion, byte.conjunction)) ==
            ( folded(size, 0)(_ ^ _)(one(_)).toByte,
              folded(size, -1)(_ & _)(one(_)).toByte )
      . assert(_ == List())

      test(m"The number of elements which satisfy a condition"):
        failures: size =>
          data(1, size).simd(byte => (byte > 40 && byte != 77).count) ==
            tally(size)(index => one(index) > 40 && one(index) != 77)
      . assert(_ == List())

      test(m"Whether any element satisfies a condition"):
        failures: size =>
          data(1, size).simd(byte => (byte == 100).exists) ==
            (tally(size)(index => one(index) == 100) > 0)
      . assert(_ == List())

      test(m"Whether every element satisfies a condition"):
        failures: size =>
          data(1, size).simd(byte => (byte != 100).all) ==
            (tally(size)(index => one(index) == 100) == 0)
      . assert(_ == List())

      test(m"A reduction may follow a store"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          val negatives: Int = bytes.simd: byte =>
            if byte < 0 then byte() = 0
            (byte < 0).count

          negatives == tally(size)(one(_) < 0) &&
            Array.freeze(bytes).to[List] ==
              expected(size)(index => if one(index) < 0 then 0 else one(index))
      . assert(_ == List())

    suite(m"Searches"):
      test(m"The first element which satisfies a condition"):
        failures: size =>
          data(1, size).simd(byte => (byte == 'x' || byte < -120).first) ==
            earliest(size)(index => one(index) == 'x'.toByte || one(index) < -120)
      . assert(_ == List())

      test(m"The last element which satisfies a condition"):
        failures: size =>
          data(1, size).simd(byte => (byte >= 121).last) == latest(size)(one(_) >= 121)
      . assert(_ == List())

      test(m"A condition which no element satisfies is not found"):
        failures: size =>
          val bytes = data(1, size)
          bytes.simd(byte => (byte != byte).first).absent &&
            bytes.simd(byte => (!(byte == byte)).last).absent
      . assert(_ == List())

      test(m"The first place at which two collections differ"):
        failures: size =>
          val left: Data = data(1, size)
          val changed: Array[Byte]^ = fresh(1, size)
          val place = size*2/3
          if size > 0 then changed(place) = (one(place) + 1).toByte
          val right: Data = Array.freeze(changed)

          left.simd(x => right.simd(y => (x != y).first)) ==
            (if size == 0 then Unset else place.z)
      . assert(_ == List())

      test(m"A search for an element below a bound, whatever the bound"):
        failures: size =>
          val bounds: List[Byte] = List(-128, -100, -1, 0, 1, 2, 31, 32, 100, 126, 127)

          bounds.filter: bound =>
            val limit: Int = bound.toInt

            data(1, size).simd(byte => (byte < bound).first) != earliest(size)(one(_) < limit) ||
              data(2, size).simd(byte => (byte <= bound).first) !=
                earliest(size)(two(_) <= limit)

          . to[List] == List()
      . assert(_ == List())

      test(m"A search for an element which is one of several"):
        failures: size =>
          val targets: List[Byte] = List(-128, -1, 0, 1, 77, 127)

          targets.filter: target =>
            val sought: Int = target.toInt

            data(1, size).simd(byte => (byte == target || byte == 13).first) !=
              earliest(size)(index => one(index) == sought || one(index) == 13) ||
              data(1, size).simd(byte => (byte == target).exists) !=
                earliest(size)(one(_) == sought).present

          . to[List] == List()
      . assert(_ == List())

      test(m"A search for an element which satisfies both of two conditions"):
        failures: size =>
          data(1, size).simd(byte => (byte < 64 && byte <= 3).first) ==
            earliest(size)(one(_) <= 3) &&
            data(1, size).simd(byte => (byte < 0 && byte == -5).first) ==
              earliest(size)(one(_) == -5)
      . assert(_ == List())

      test(m"A search and a count in one pass"):
        failures: size =>
          val (found, total) = data(1, size).simd: byte =>
            ((byte == 100).first, (byte > 0).count)

          found == earliest(size)(one(_) == 100) && total == tally(size)(one(_) > 0)
      . assert(_ == List())

    suite(m"Positions"):
      test(m"The position of every element which satisfies a condition"):
        failures: size =>
          val found: Array[Ordinal]^{} = data(1, size).simd(byte => (byte > 40).positions)
          found.to[List] == places(size)(one(_) > 40)
      . assert(_ == List())

      test(m"The positions of elements which are few and far between"):
        failures: size =>
          val found: Array[Ordinal]^{} = data(1, size).simd(byte => (byte == 100).positions)
          found.to[List] == places(size)(one(_) == 100)
      . assert(_ == List())

      test(m"Every position, and none"):
        failures: size =>
          val bytes: Data = data(1, size)
          val every: Array[Ordinal]^{} = bytes.simd(byte => (byte == byte).positions)
          val none: Array[Ordinal]^{} = bytes.simd(byte => (byte != byte).positions)

          every.to[List] == places(size)(_ => true) && none.length == 0
      . assert(_ == List())

      test(m"The positions at which two collections differ"):
        failures: size =>
          val left: Data = data(1, size)
          val right: Data = Array.tabulate(size)(index => if index%5 == 0 then 0 else one(index))

          val found: Array[Ordinal]^{} =
            left.simd(x => right.simd(y => (x != y).positions))

          found.to[List] == places(size)(index => index%5 == 0 && one(index) != 0)
      . assert(_ == List())

      test(m"The positions in a collection of ints"):
        failures: size =>
          val ints: Array[Int]^{} = Array.tabulate(size)(index => (index*7919)%1000)
          val found: Array[Ordinal]^{} = ints.simd(x => (x > 900).positions)
          found.to[List] == places(size)(index => (index*7919)%1000 > 900)
      . assert(_ == List())

      test(m"The positions in a collection of doubles"):
        failures: size =>
          val doubles: Array[Double]^{} = Array.tabulate(size)(index => (index%7)*0.5)
          val found: Array[Ordinal]^{} = doubles.simd(x => (x >= 2.5).positions)
          found.to[List] == places(size)(index => (index%7)*0.5 >= 2.5)
      . assert(_ == List())

    suite(m"Shifts and bitmaps"):
      test(m"The bits of a byte are shifted within the byte"):
        failures: size =>
          val up: Array[Byte]^ = fresh(1, size)
          val down: Array[Byte]^ = fresh(1, size)
          val signed: Array[Byte]^ = fresh(1, size)
          up.simd(byte => byte() = byte << 2)
          down.simd(byte => byte() = byte >>> 4)
          signed.simd(byte => byte() = byte >> 3)

          Array.freeze(up).to[List] == expected(size)(one(_) << 2) &&
            Array.freeze(down).to[List] == expected(size)(index => (one(index) & 0xff) >>> 4) &&
            Array.freeze(signed).to[List] == expected(size)(one(_) >> 3)
      . assert(_ == List())

      test(m"The bits of an int are shifted as an int's are"):
        failures: size =>
          def int(index: Int): Int = index*0x9e3779b9 - 7
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          ints.simd(x => ((x >>> 5) ^ (x >> 7) ^ (x << 3)).sweep).to[List] ==
            Array.tabulate(size)(index => (int(index) >>> 5) ^ (int(index) >> 7) ^ (int(index) << 3))
            . to[List]
      . assert(_ == List())

      test(m"A pattern of bits is shifted"):
        failures: size =>
          val patterns: Array[B8]^{} = Array.tabulate(size)(index => one(index).bits)

          patterns.simd(x => ((x >>> 4) == 0x0f).count) ==
            tally(size)(index => ((one(index) & 0xff) >>> 4) == 0x0f)
      . assert(_ == List())

      test(m"The bitmap of the elements which satisfy a condition"):
        failures: size =>
          val bits: Array[B64]^{} = data(1, size).simd(byte => (byte > 40).bitmap)

          def word(start: Int, index: Int, bits: Long): Long =
            if index >= 64 || start + index >= size then bits
            else word(start, index + 1, if one(start + index) > 40 then bits | (1L << index) else bits)

          bits.to[List] == Array.tabulate((size + 63)/64)(index => B64(word(index*64, 0, 0L))).to[List]
      . assert(_ == List())

      test(m"The bitmap of every element, and of none"):
        failures: size =>
          val every: Array[B64]^{} = data(1, size).simd(byte => (byte == byte).bitmap)
          val none: Array[B64]^{} = data(1, size).simd(byte => (byte != byte).bitmap)

          def full(index: Int): Long =
            val left: Int = size - index*64
            if left >= 64 then -1L else (1L << left) - 1L

          every.to[List] == Array.tabulate((size + 63)/64)(index => B64(full(index))).to[List] &&
            none.to[List] == Array.tabulate((size + 63)/64)(index => B64(0L)).to[List]
      . assert(_ == List())

    suite(m"Rotations, extremes and saturation"):
      def int(index: Int): Int = index*0x9e3779b9 - 7
      def long(index: Int): Long = index*0x9e3779b97f4a7c15L + 3
      def short(index: Int): Short = (index*1237 + 5).toShort
      def number(index: Int): Int = (index*37 + 11)%256
      def u8(value: Int): U8 = U8(value.toByte.bits)
      def shown(value: U8): Int = Integer.parseInt(value.text)

      // Each of these is in reach of the overflows: a sum of two bytes from `one` and `two` is
      // outside a byte's range for a fifth of the positions.
      def clamped(low: Long, high: Long, value: Long): Long = value.max(low).min(high)

      def longSum(left: Long, right: Long): Long =
        try Math.addExact(left, right)
        catch case _: ArithmeticException => if left < 0 then Long.MinValue else Long.MaxValue

      test(m"The bits of an int are rotated as an int's are"):
        failures: size =>
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          ints.simd(x => (x.rotateLeft(7) ^ x.rotateRight(16) ^ x.rotateLeft(0)).sweep).to[List] ==
            Array.tabulate(size): index =>
              Integer.rotateLeft(int(index), 7) ^ Integer.rotateRight(int(index), 16) ^ int(index)
            . to[List]
      . assert(_ == List())

      test(m"The bits of a byte are rotated within the byte"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => byte() = byte.rotateLeft(3) ^ byte.rotateRight(1))

          Array.freeze(bytes).to[List] == expected(size): index =>
            val bits = one(index) & 0xff
            (((bits << 3) | (bits >>> 5)) ^ ((bits >>> 1) | (bits << 7)))
      . assert(_ == List())

      test(m"The bits of shorts and longs are rotated within their widths"):
        failures: size =>
          val shorts: Array[Short]^{} = Array.tabulate(size)(short(_))
          val longs: Array[Long]^{} = Array.tabulate(size)(long(_))

          def rotated(value: Short): Short =
            val bits = value & 0xffff
            ((bits << 5) | (bits >>> 11)).toShort

          shorts.simd(x => x.rotateLeft(5).sweep).to[List] ==
            Array.tabulate(size)(index => rotated(short(index))).to[List] &&
            longs.simd(x => x.rotateRight(13).sweep).to[List] ==
              Array.tabulate(size)(index => java.lang.Long.rotateRight(long(index), 13)).to[List]
      . assert(_ == List())

      test(m"The lesser and greater of two lanes of bytes"):
        failures: size =>
          val (least, greatest) =
            ( data(1, size).simd(x => data(2, size).simd(y => x.min(y).sweep)),
              data(1, size).simd(x => data(2, size).simd(y => x.max(y).sweep)) )

          least.to[List] == expected(size)(index => one(index).min(two(index))) &&
            greatest.to[List] == expected(size)(index => one(index).max(two(index)))
      . assert(_ == List())

      test(m"The lesser and greater of a lane and an operand"):
        failures: size =>
          val limit: Byte = 20

          data(1, size).simd(x => x.max(-30).min(limit).sweep).to[List] ==
            expected(size)(index => one(index).toInt.max(-30).min(20))
      . assert(_ == List())

      test(m"The lesser and greater of unsigned bytes are as unsigned numbers"):
        failures: size =>
          val octets: Array[U8]^{} = Array.tabulate(size)(index => u8(number(index)))
          val others: Array[U8]^{} = Array.tabulate(size)(index => u8(number(index + 70)))

          octets.simd(x => others.simd(y => x.min(y).sweep)).to[List].map(shown(_)) ==
            Array.tabulate(size)(index => number(index).min(number(index + 70))).to[List] &&
            octets.simd(x => others.simd(y => x.max(y).sweep)).to[List].map(shown(_)) ==
              Array.tabulate(size)(index => number(index).max(number(index + 70))).to[List]
      . assert(_ == List())

      test(m"The size of bytes and ints, and of the most negative byte"):
        failures: size =>
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          data(1, size).simd(x => x.abs.sweep).to[List] ==
            expected(size)(index => Math.abs(one(index).toInt)) &&
            ints.simd(x => x.abs.sweep).to[List] ==
              Array.tabulate(size)(index => Math.abs(int(index))).to[List] &&
            Array.same
              ( Array[Byte](-128, -1, 0, 127).simd(x => x.abs.sweep),
                Array[Byte](-128, 1, 0, 127) )
      . assert(_ == List())

      test(m"The extremes and size of floats"):
        failures: size =>
          def float(index: Int): Float = (index*7919%1000 - 500)/8.0f
          val floats: Array[Float]^{} = Array.tabulate(size)(float(_))

          floats.simd(x => (x.abs.max(10.5f) + x.min(0.0f)).sweep).to[List] ==
            Array.tabulate(size): index =>
              Math.max(Math.abs(float(index)), 10.5f) + Math.min(float(index), 0.0f)
            . to[List]
      . assert(_ == List())

      test(m"Bytes are added and subtracted with saturation"):
        failures: size =>
          val sums: Data = data(1, size).simd(x => data(2, size).simd(y => x.saturatingAdd(y).sweep))

          val differences: Data =
            data(1, size).simd(x => data(2, size).simd(y => x.saturatingSubtract(y).sweep))

          sums.to[List] == expected(size)(i => clamped(-128, 127, one(i) + two(i)).toInt) &&
            differences.to[List] == expected(size)(i => clamped(-128, 127, one(i) - two(i)).toInt)
      . assert(_ == List())

      test(m"Unsigned bytes saturate at nought and 255"):
        failures: size =>
          val octets: Array[U8]^{} = Array.tabulate(size)(index => u8(number(index)))
          val others: Array[U8]^{} = Array.tabulate(size)(index => u8(number(index + 70)))

          octets.simd(x => others.simd(y => x.saturatingAdd(y).sweep)).to[List].map(shown(_)) ==
            Array.tabulate(size)(index => (number(index) + number(index + 70)).min(255))
            . to[List] &&
            octets.simd(x => others.simd(y => x.saturatingSubtract(y).sweep)).to[List]
            . map(shown(_)) ==
              Array.tabulate(size)(index => (number(index) - number(index + 70)).max(0)).to[List]
      . assert(_ == List())

      test(m"Shorts, ints and longs are added with saturation"):
        failures: size =>
          val shorts: Array[Short]^{} = Array.tabulate(size)(index => (short(index)*7).toShort)
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))
          val longs: Array[Long]^{} = Array.tabulate(size)(long(_))

          shorts.simd(x => x.saturatingAdd(x).sweep).to[List] ==
            Array.tabulate(size): index =>
              clamped(-32768, 32767, 2L*(short(index)*7).toShort).toShort
            . to[List] &&
            ints.simd(x => x.saturatingSubtract(1500000000).sweep).to[List] ==
              Array.tabulate(size): index =>
                clamped(Int.MinValue, Int.MaxValue, int(index).toLong - 1500000000L).toInt
              . to[List] &&
            longs.simd(x => x.saturatingAdd(x).sweep).to[List] ==
              Array.tabulate(size)(index => longSum(long(index), long(index))).to[List]
      . assert(_ == List())

    suite(m"Lookup tables"):
      // The hexadecimal digit of a number from nought to fifteen.
      val digits: Data =
        Array.tabulate(16)(index => Primitive.charAt("0123456789abcdef", index).toByte)

      def digit(nibble: Int): Byte = Primitive.charAt("0123456789abcdef", nibble & 15).toByte

      test(m"Each element is looked up by its low four bits"):
        failures: size =>
          data(1, size).simd(byte => byte.lookup(digits).sweep).to[List] ==
            expected(size)(index => digit(one(index)))
      . assert(_ == List())

      test(m"The upper half of each byte is looked up once it is shifted down"):
        failures: size =>
          val upper: Array[Byte]^ = Array.allocate[Byte](size)
          val lower: Array[Byte]^ = Array.allocate[Byte](size)

          data(1, size).simd: byte =>
            upper.simd: high =>
              lower.simd: low =>
                high() = (byte >>> 4).lookup(digits)
                low() = byte.lookup(digits)

          Array.freeze(upper).to[List] == expected(size)(index => digit((one(index) & 0xff) >>> 4)) &&
            Array.freeze(lower).to[List] == expected(size)(index => digit(one(index)))
      . assert(_ == List())

      test(m"A table of fewer than sixteen entries is nought beyond its end"):
        failures: size =>
          val short: Data = Array.tabulate(5)(index => (index + 65).toByte)

          data(1, size).simd(byte => (byte.lookup(short) == 0).count) ==
            tally(size)(index => (one(index) & 15) >= 5)
      . assert(_ == List())

      test(m"What is looked up is an operand like any other"):
        failures: size =>
          val weights: Data = Array.tabulate(16)(index => (index*index).toByte)
          def weight(index: Int): Int = (one(index) & 15)*(one(index) & 15)

          data(1, size).simd(byte => (byte.lookup(weights) + 1).total) ==
            sum(size)(index => weight(index) + 1).toByte
      . assert(_ == List())

      test(m"A table of patterns of bits"):
        failures: size =>
          val patterns: Array[B8]^{} = Array.tabulate(size)(index => one(index).bits)
          val reversed: Array[B8]^{} = Array.tabulate(16)(index => (15 - index).toByte.bits)

          patterns.simd(x => (x.lookup(reversed) == 0x0f).count) ==
            tally(size)(index => (one(index) & 15) == 0)
      . assert(_ == List())

      // The Base64 digit of a number from nought to sixty-three.
      def letter(number: Int): Byte =
        val sextet = number & 63

        if sextet < 26 then ('A' + sextet).toByte
        else if sextet < 52 then ('a' + sextet - 26).toByte
        else if sextet < 62 then ('0' + sextet - 52).toByte
        else if sextet == 62 then '+'.toByte
        else '/'.toByte

      val alphabet: Data = Array.tabulate(64)(letter(_))

      test(m"Each element is looked up in a table of 64 by its low six bits"):
        failures: size =>
          data(1, size).simd(byte => byte.lookup(alphabet, 6).sweep).to[List] ==
            expected(size)(index => letter(one(index)))
      . assert(_ == List())

      test(m"Tables of two, eight and thirty-two entries take as many bits"):
        failures: size =>
          val squares: Data = Array.tabulate(32)(index => (index*index + 1).toByte)

          data(1, size).simd: byte =>
            (byte.lookup(squares, 1) + byte.lookup(squares, 3) + byte.lookup(squares, 5)).sweep
          . to[List] ==
            expected(size): index =>
              def square(bits: Int): Int = (one(index) & bits)*(one(index) & bits) + 1
              square(1) + square(7) + square(31)
      . assert(_ == List())

      test(m"Tables of sixteen and sixty-four entries are looked up in one loop"):
        failures: size =>
          data(1, size).simd(byte => (byte.lookup(digits) ^ byte.lookup(alphabet, 6)).sweep)
          . to[List] ==
            expected(size)(index => digit(one(index)) ^ letter(one(index)))
      . assert(_ == List())

      test(m"A table of 64 with fewer entries is nought beyond its end"):
        failures: size =>
          val short: Data = Array.tabulate(40)(index => (index + 1).toByte)

          data(1, size).simd(byte => (byte.lookup(short, 6) == 0).count) ==
            tally(size)(index => (one(index) & 63) >= 40)
      . assert(_ == List())

      test(m"Each three bytes become the four Base64 digits of their bits"):
        failures: size =>
          val groups: Int = size/3
          val target: Array[Byte]^ = Array.allocate[Byte](4*groups)

          data(1, size).simd: byte =>
            target.simd: digit =>
              val first = byte.every(3)
              val second = byte.every(3, 1)
              val third = byte.every(3, 2)
              digit.every(4)() = (first >>> 2).lookup(alphabet, 6)
              digit.every(4, 1)() = ((first << 4) | (second >>> 4)).lookup(alphabet, 6)
              digit.every(4, 2)() = ((second << 2) | (third >>> 6)).lookup(alphabet, 6)
              digit.every(4, 3)() = third.lookup(alphabet, 6)

          Array.freeze(target).to[List] == expected(4*groups): index =>
            val start = index/4*3
            def octet(place: Int): Int = one(start + place) & 0xff
            val bits = (octet(0) << 16) | (octet(1) << 8) | octet(2)
            letter(bits >>> (18 - 6*(index%4)))
      . assert(_ == List())

    suite(m"Running totals"):
      def int(index: Int): Int = (index*7919)%1000 - 300
      def ints(size: Int): Array[Int]^{} = Array.tabulate(size)(int(_))
      def running(size: Int)(lambda: Int => Int): List[Int] =
        Array.tabulate(size)(index => sum(index + 1)(lambda)).to[List]

      test(m"A running total is the total of the elements so far"):
        failures: size =>
          ints(size).simd(_.totals.sweep).to[List] == running(size)(int(_))
      . assert(_ == List())

      test(m"A running total of bytes wraps as a byte does"):
        failures: size =>
          data(1, size).simd(_.totals.sweep).to[List] == running(size)(one(_)).map(_.toByte)
      . assert(_ == List())

      test(m"A running total is stored in place of its elements"):
        failures: size =>
          val target: Array[Int]^ = Array.thaw(ints(size))
          target.simd(x => x() = x.totals)
          Array.freeze(target).to[List] == running(size)(int(_))
      . assert(_ == List())

      test(m"A running total is taken of any lane, and is an operand like any other"):
        failures: size =>
          def each(index: Int): Int = sum(index + 1)(int(_)*2 + 1) - int(index)
          ints(size).simd(x => ((x*2 + 1).totals - x).sweep).to[List] ==
            Array.tabulate(size)(each(_)).to[List]
      . assert(_ == List())

      test(m"The first element at which a running total passes a bound is found"):
        failures: size =>
          ints(size).simd(x => ((if x < 0 then -x else x).totals > 5000).first) ==
            earliest(size)(index => sum(index + 1)(int(_).abs) > 5000)
      . assert(_ == List())

      test(m"Two running totals are kept in one loop"):
        failures: size =>
          ints(size).simd(x => (x.totals + (x*x).totals).sweep).to[List] ==
            running(size)(index => int(index) + int(index)*int(index))
      . assert(_ == List())

      test(m"A running total of longs"):
        failures: size =>
          val longs: Array[Long]^{} = Array.tabulate(size)(index => int(index).toLong << 33)

          longs.simd(_.totals.sweep).to[List] ==
            running(size)(int(_)).map(_.toLong << 33)
      . assert(_ == List())

      test(m"A running total of doubles, with reassociation permitted"):
        import simdPermits.permitReassociation

        failures: size =>
          val doubles: Array[Double]^{} = Array.tabulate(size)(index => int(index).toDouble)
          doubles.simd(_.totals.sweep).to[List] == running(size)(int(_)).map(_.toDouble)
      . assert(_ == List())

      test(m"A running total is carried from one part of a source to the next"):
        partwise: (size, part) =>
          cursor(1, size, part).simd(byte => (byte.totals == 0).count) ==
            tally(size)(index => sum(index + 1)(one(_)).toByte == 0)
      . assert(_ == List())

      test(m"The Vector API keeps the running totals which one element at a time gives"):
        if !Engine.vectorized then List()
        else partwise((size, part) => Carried.vector(size, part) == Carried.reference(size))
      . assert(_ == List())

    suite(m"Groups of elements"):
      val digits: Data =
        Array.tabulate(16)(index => Primitive.charAt("0123456789abcdef", index).toByte)

      def digit(nibble: Int): Byte = Primitive.charAt("0123456789abcdef", nibble & 15).toByte

      // The two hexadecimal digits of each byte, the upper first.
      def letter(index: Int): Byte =
        if index%2 == 0 then digit((one(index/2) & 0xff) >>> 4) else digit(one(index/2))

      def written(size: Int): Data = Array.tabulate(2*size)(letter(_))

      test(m"Two digits of each pair become one byte"):
        failures: size =>
          val bytes: Data = written(size).simd: digit =>
            val high = digit.every(2)
            val low = digit.every(2, 1)
            ((((high & 15) + (high >>> 6)*9) << 4) | ((low & 15) + (low >>> 6)*9)).sweep

          bytes.to[List] == data(1, size).to[List]
      . assert(_ == List())

      test(m"One byte becomes the two digits of a pair"):
        failures: size =>
          val text: Array[Byte]^ = Array.allocate[Byte](2*size)

          data(1, size).simd: byte =>
            text.simd: digit =>
              digit.every(2)() = (byte >>> 4).lookup(digits)
              digit.every(2, 1)() = byte.lookup(digits)

          Array.freeze(text).to[List] == written(size).to[List]
      . assert(_ == List())

      test(m"The elements of each pair change places, and one left over is left"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          bytes.simd: byte =>
            byte.every(2)() = byte.every(2, 1)
            byte.every(2, 1)() = byte.every(2)

          Array.freeze(bytes).to[List] == expected(size): index =>
            if index == size - 1 && size%2 == 1 then one(index)
            else if index%2 == 0 then one(index + 1)
            else one(index - 1)
      . assert(_ == List())

      test(m"The elements of each three move round in place"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          bytes.simd: byte =>
            byte.every(3)() = byte.every(3, 1)
            byte.every(3, 1)() = byte.every(3, 2)
            byte.every(3, 2)() = byte.every(3)

          Array.freeze(bytes).to[List] == expected(size): index =>
            if index >= size/3*3 then one(index)
            else if index%3 == 2 then one(index - 2)
            else one(index + 1)
      . assert(_ == List())

      test(m"Each three bytes become four, a group of three to a group of four"):
        failures: size =>
          val groups: Int = size/3
          val target: Array[Byte]^ = Array.allocate[Byte](4*groups)

          data(1, size).simd: byte =>
            target.simd: quad =>
              quad.every(4)() = byte.every(3, 2)
              quad.every(4, 1)() = byte.every(3) + byte.every(3, 1)
              quad.every(4, 2)() = byte.every(3)
              quad.every(4, 3)() = byte.every(3, 1) ^ 0x5a

          Array.freeze(target).to[List] == expected(4*groups): index =>
            val start = index/4*3

            index%4 match
              case 0 => one(start + 2)
              case 1 => one(start) + one(start + 1)
              case 2 => one(start)
              case _ => one(start + 1) ^ 0x5a
      . assert(_ == List())

      test(m"A later store into a place in a group is the one which is kept"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          bytes.simd: byte =>
            if byte.every(2) < 0 then byte.every(2)() = 1
            byte.every(2)() = byte.every(2, 1)
            byte.every(2, 1)() = 7
            if byte.every(2) > 50 then byte.every(2, 1)() = 9

          Array.freeze(bytes).to[List] == expected(size): index =>
            if index >= size/2*2 then one(index)
            else if index%2 == 0 then one(index + 1)
            else if one(index - 1) > 50 then 9
            else 7
      . assert(_ == List())

      test(m"The elements of each three are totaled as ints"):
        failures: size =>
          val totals: Array[Int]^{} = data(1, size).simd: byte =>
            (byte.every(3).int + byte.every(3, 1).int + byte.every(3, 2).int).sweep

          totals.to[List] ==
            Array.tabulate(size/3)(index => one(3*index) + one(3*index + 1) + one(3*index + 2))
            . to[List]
      . assert(_ == List())

      test(m"A search of groups gives the position of a group"):
        failures: size =>
          data(1, size).simd(byte => (byte.every(4, 3) > byte.every(4)).first) ==
            earliest(size/4)(index => one(4*index + 3) > one(4*index))
      . assert(_ == List())

      test(m"The pairs whose elements are alike are counted"):
        failures: size =>
          def pair(index: Int): Byte = (one(index/2*2 + index%3%2) & 3).toByte
          val pairs: Data = Array.tabulate(size)(pair(_))

          pairs.simd(byte => (byte.every(2) == byte.every(2, 1)).count) ==
            tally(size/2)(index => pair(2*index) == pair(2*index + 1))
      . assert(_ == List())

      test(m"A store into one of each group leaves the rest of the group"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => byte.every(4, 2)() = 0)

          Array.freeze(bytes).to[List] == expected(size): index =>
            if index%4 == 2 && index < size/4*4 then 0 else one(index)
      . assert(_ == List())

      test(m"A store into one of each group is made where its condition holds"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => if byte.every(2) < 0 then byte.every(2, 1)() = byte.every(2))

          Array.freeze(bytes).to[List] == expected(size): index =>
            if index%2 == 1 && one(index - 1) < 0 then one(index - 1) else one(index)
      . assert(_ == List())

      test(m"Pairs of ints are each the sum of two squares"):
        failures: size =>
          def int(index: Int): Int = (index*7919)%1000 - 300
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          val squares: Array[Int]^{} = ints.simd: x =>
            (x.every(2)*x.every(2) + x.every(2, 1)*x.every(2, 1)).sweep

          def square(index: Int): Int = int(index)*int(index)

          squares.to[List] ==
            Array.tabulate(size/2)(index => square(2*index) + square(2*index + 1)).to[List]
      . assert(_ == List())

      test(m"Each byte is stored as the first of a pair of ints"):
        failures: size =>
          val ints: Array[Int]^ = Array.allocate[Int](2*size)

          data(1, size).simd: byte =>
            ints.simd: pair =>
              pair.every(2)() = byte.int*3

          Array.freeze(ints).to[List] ==
            Array.tabulate(2*size)(index => if index%2 == 0 then one(index/2)*3 else 0).to[List]
      . assert(_ == List())

      test(m"A collection in groups and one which is not share a loop"):
        failures: size =>
          val halves: Data = data(2, size/2)

          val total: Byte = written(size/2).simd: digit =>
            halves.simd: half =>
              (digit.every(2) + digit.every(2, 1) + half).total

          total == sum(size/2)(index => letter(2*index) + letter(2*index + 1) + two(index)).toByte
      . assert(_ == List())

    suite(m"Bytes as elements of other types"):
      def int(index: Int): Int = (index*2654435761L).toInt
      def bits(index: Int): Long = index*0x9e3779b97f4a7c15L + 12345

      // The bytes of each of some numbers, the least significant first, or the most.
      def packed(count: Int, width: Int, big: Boolean)(number: Int => Long): Data =
        Array.tabulate(count*width): index =>
          val place: Int = if big then width - 1 - index%width else index%width
          (number(index/width) >>> (8*place)).toByte

      test(m"Bytes are totaled as the ints they hold, least significant byte first"):
        failures: size =>
          packed(size, 4, false)(int(_)).simd(_.littleEndian[Int].total) == sum(size)(int(_))
      . assert(_ == List())

      test(m"Bytes are totaled as the ints they hold, most significant byte first"):
        failures: size =>
          packed(size, 4, true)(int(_)).simd(_.bigEndian[Int].total) == sum(size)(int(_))
      . assert(_ == List())

      test(m"A packet of bytes is read as the numbers it holds"):
        val packet: Data = Array[Byte](0, 0, 1, 0, 0, 0, 0, 2, 0, 0, 3, 0)

        ( packet.simd(_.bigEndian[Int].sweep).to[List],
          packet.simd(_.littleEndian[Short].int.total) )
      . assert(_ == (List(256, 2, 768), 516))

      test(m"Hexadecimal digits are read as the text they spell"):
        def bytes(text: String): Data =
          Array.tabulate(text.length)(Primitive.charAt(text, _).toByte)

        val written: Data = bytes("546f2062652c206f72206e6f7420746f206265")

        val decoded: Data = written.simd: digit =>
          val high = digit.every(2)
          val low = digit.every(2, 1)
          ((((high & 15) + (high >>> 6)*9) << 4) | ((low & 15) + (low >>> 6)*9)).sweep

        decoded.to[List] == bytes("To be, or not to be").to[List]
      . assert(_ == true)

      test(m"Bytes which do not make up a whole element are left over"):
        failures: size =>
          data(1, size).simd(_.littleEndian[Int].sweep).length == size/4
      . assert(_ == List())

      test(m"Bytes are swept as the shorts they hold"):
        failures: size =>
          packed(size, 2, true)(int(_)).simd(_.bigEndian[Short].sweep).to[List] ==
            Array.tabulate(size)(int(_).toShort).to[List]
      . assert(_ == List())

      test(m"Bytes are swept as the longs they hold"):
        failures: size =>
          packed(size, 8, false)(bits(_)).simd(_.littleEndian[Long].sweep).to[List] ==
            Array.tabulate(size)(bits(_)).to[List] &&
            packed(size, 8, true)(bits(_)).simd(_.bigEndian[Long].sweep).to[List] ==
            Array.tabulate(size)(bits(_)).to[List]
      . assert(_ == List())

      test(m"Bytes are swept as the floats and the doubles they hold"):
        failures: size =>
          def float(index: Int): Float = int(index)/7.0f
          def double(index: Int): Double = int(index)/7.0

          def floats(index: Int): Long = java.lang.Float.floatToRawIntBits(float(index)).toLong
          def doubles(index: Int): Long = java.lang.Double.doubleToRawLongBits(double(index))

          packed(size, 4, true)(floats(_)).simd(_.bigEndian[Float].sweep).to[List] ==
            Array.tabulate(size)(float(_)).to[List] &&
            packed(size, 8, false)(doubles(_)).simd(_.littleEndian[Double].sweep).to[List] ==
            Array.tabulate(size)(double(_)).to[List]
      . assert(_ == List())

      test(m"An element which bytes hold is converted as it is loaded"):
        failures: size =>
          packed(size, 2, false)(int(_)).simd(_.littleEndian[Short].int.total) ==
            sum(size)(int(_).toShort.toInt)
      . assert(_ == List())

      test(m"Bytes hold elements of a type which is unsigned"):
        failures: size =>
          packed(size, 2, true)(int(_)).simd(_.bigEndian[U16].int.total) ==
            sum(size)(int(_) & 0xffff)
      . assert(_ == List())

      test(m"Ints are stored as their bytes, least significant first, or most"):
        failures: size =>
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))
          val little: Array[Byte]^ = Array.allocate[Byte](4*size)
          val big: Array[Byte]^ = Array.allocate[Byte](4*size)

          ints.simd: x =>
            little.simd: low =>
              big.simd: high =>
                low.littleEndian[Int]() = x
                high.bigEndian[Int]() = x

          Array.freeze(little).to[List] == packed(size, 4, false)(int(_)).to[List] &&
            Array.freeze(big).to[List] == packed(size, 4, true)(int(_)).to[List]
      . assert(_ == List())

      test(m"The order of the bytes of each short is turned about in place"):
        failures: size =>
          val bytes: Array[Byte]^ = Array.thaw(packed(size, 2, false)(int(_)))
          bytes.simd(byte => byte.bigEndian[Short]() = byte.littleEndian[Short])
          Array.freeze(bytes).to[List] == packed(size, 2, true)(int(_)).to[List]
      . assert(_ == List())

      test(m"The bytes of an element are stored where a condition holds"):
        failures: size =>
          val bytes: Array[Byte]^ = Array.thaw(packed(size, 4, false)(int(_)))
          bytes.simd(byte => if byte.littleEndian[Int] < 0 then byte.littleEndian[Int]() = 7)

          Array.freeze(bytes).to[List] ==
            packed(size, 4, false)(index => if int(index) < 0 then 7 else int(index)).to[List]
      . assert(_ == List())

      test(m"What is stored as bytes is converted to their type as it is stored"):
        failures: size =>
          val shorts: Array[Byte]^ = Array.allocate[Byte](2*size)

          data(1, size).simd: byte =>
            shorts.simd: pair =>
              pair.bigEndian[Short]() = (byte.int*300).short

          Array.freeze(shorts).to[List] == packed(size, 2, true)(one(_)*300).to[List]
      . assert(_ == List())

      test(m"The bytes of an element and one of them share a loop"):
        failures: size =>
          packed(size, 4, false)(int(_)).simd: byte =>
            (byte.littleEndian[Int] + byte.every(4, 3).int).total
          . ==(sum(size)(index => int(index) + (int(index) >> 24)))
      . assert(_ == List())

    suite(m"Bytes which are not on the heap"):
      // A holding of memory outside the heap which holds what `data` gives, for as long as a
      // lambda runs. It gives its memory, so a loop over it runs its vector instructions.
      def native[result](seed: Int, size: Int)(lambda: Holding => result): result =
        val arena: java.lang.foreign.Arena = java.lang.foreign.Arena.ofConfined().nn

        try
          val whole: java.lang.foreign.MemorySegment = arena.allocate(Math.max(size, 1).toLong).nn
          val holding: Holding = Outside(whole.asSlice(0L, size.toLong).nn)

          def fill(index: Int): Unit =
            if index < size then
              holding.set8(index.toLong, element(seed)(index).toInt)
              fill(index + 1)

          fill(0)
          lambda(holding)
        finally arena.close()

      // A holding on the heap with the same bytes, which gives no memory: a loop over it takes
      // one element at a time.
      def heaped(seed: Int, size: Int): Holding = Holding(data(seed, size))

      def held(view: Offheap): List[Byte] =
        Array.tabulate(view.size.toInt)(index => view.u8(index.toLong).toByte).to[List]

      // What a check gives of a holding outside the heap and of one on it.
      def both(seed: Int, size: Int)(check: Holding => Boolean): Boolean =
        native(seed, size)(check) && check(heaped(seed, size))

      test(m"The bytes of an offheap are counted, searched and totaled"):
        failures: size =>
          both(1, size): view =>
            view.simd(byte => (byte > 40).count) == tally(size)(one(_) > 40) &&
              view.simd(byte => (byte == 100).first) == earliest(size)(one(_) == 100) &&
              view.simd(byte => byte.int.total) == sum(size)(one(_).toInt)
      . assert(_ == List())

      test(m"An offheap which is only read is taken into a loop"):
        failures: size =>
          val view: Offheap = Offheap(data(1, size))
          view.simd(byte => (byte > 40).count) == tally(size)(one(_) > 40)
      . assert(_ == List())

      test(m"A holding is stored into in place"):
        failures: size =>
          both(1, size): holding =>
            holding.simd(byte => byte() = byte ^ 0x5a)
            held(holding) == expected(size)(one(_) ^ 0x5a)
      . assert(_ == List())

      test(m"A holding is stored into where a condition holds"):
        failures: size =>
          both(1, size): holding =>
            holding.simd(byte => if byte < 0 then byte() = -byte)

            held(holding) == expected(size): index =>
              if one(index) < 0 then -one(index) else one(index)
      . assert(_ == List())

      test(m"A holding and an array share a loop"):
        failures: size =>
          both(1, size): holding =>
            data(2, size).simd(left => holding.simd(right => right() = left + right))
            held(holding) == expected(size)(index => one(index) + two(index))
      . assert(_ == List())

      test(m"What a loop makes of an offheap is swept onto the heap"):
        failures: size =>
          both(1, size): view =>
            view.simd(byte => (byte - byte.earlier(1)).sweep).to[List] ==
              expected(size)(index => one(index) - (if index == 0 then 0 else one(index - 1)))
      . assert(_ == List())

      test(m"The bytes of an offheap are taken as the ints they hold"):
        failures: size =>
          def int(index: Int): Int =
            (one(4*index) & 0xff) | ((one(4*index + 1) & 0xff) << 8) |
              ((one(4*index + 2) & 0xff) << 16) | (one(4*index + 3) << 24)

          both(1, size): view =>
            view.simd(_.littleEndian[Int].total) == sum(size/4)(int(_)) &&
              view.simd(_.bigEndian[Int].total) ==
              sum(size/4)(index => java.lang.Integer.reverseBytes(int(index)))
      . assert(_ == List())

      test(m"Ints are stored into a holding as their bytes"):
        failures: size =>
          def int(index: Int): Int = (index*2654435761L).toInt
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          both(1, 4*size): holding =>
            ints.simd(x => holding.simd(byte => byte.bigEndian[Int]() = x))

            held(holding) == Array.tabulate(4*size): index =>
              (int(index/4) >>> (8*(3 - index%4))).toByte
            . to[List]
      . assert(_ == List())

      test(m"Each byte of an array becomes two digits in a holding"):
        val digits: Data =
          Array.tabulate(16)(index => Primitive.charAt("0123456789abcdef", index).toByte)

        def digit(nibble: Int): Byte = Primitive.charAt("0123456789abcdef", nibble & 15).toByte

        failures: size =>
          both(1, 2*size): holding =>
            data(1, size).simd: byte =>
              holding.simd: letter =>
                letter.every(2)() = (byte >>> 4).lookup(digits)
                letter.every(2, 1)() = byte.lookup(digits)

            held(holding) == expected(2*size): index =>
              if index%2 == 0 then digit((one(index/2) & 0xff) >>> 4) else digit(one(index/2))
      . assert(_ == List())

      test(m"The sequential backend reads and writes a holding"):
        failures: size =>
          def short(index: Int): Int =
            ((one(2*index) & 0xff) | (one(2*index + 1) << 8)).toShort.toInt

          both(1, size): holding =>
            Segments.sequential(holding) == sum(size/2)(short(_)) &&
              held(holding) == expected(size)(one(_) ^ 0x5a)
      . assert(_ == List())

    suite(m"Index lanes"):
      test(m"The index numbers the elements of a collection"):
        failures: size =>
          val ints: Array[Int]^ = Array.allocate[Int](size)
          ints.simd(x => x() = x.index)
          Array.freeze(ints).to[List] == Array.tabulate(size)(index => index).to[List]
      . assert(_ == List())

      test(m"The index is an operand like any other lane"):
        failures: size =>
          def int(index: Int): Int = (index*7919)%1000
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          def weighted(index: Int, total: Int): Int =
            if index >= size then total else weighted(index + 1, total + int(index)*index)

          ints.simd(x => (x*x.index).total) == weighted(0, 0)
      . assert(_ == List())

      test(m"The index of a lane of bytes wraps as a byte does"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => byte() = byte.index + 1)
          Array.freeze(bytes).to[List] == expected(size)(_ + 1)
      . assert(_ == List())

      test(m"The index of a lane of doubles is a double"):
        failures: size =>
          val doubles: Array[Double]^ = Array.allocate[Double](size)
          doubles.simd(x => x() = x.index*0.5)
          Array.freeze(doubles).to[List] == Array.tabulate(size)(_*0.5).to[List]
      . assert(_ == List())

      test(m"The indices of the elements which satisfy a condition may be swept"):
        failures: size =>
          def int(index: Int): Int = (index*7919)%1000
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))
          val found: Array[Int]^{} = ints.simd(x => x.index.filter(x > 900).sweep)

          found.to[List] == places(size)(index => int(index) > 900).map(_.n0)
      . assert(_ == List())

      test(m"The index of a source which arrives in parts is counted across its parts"):
        partwise: (size, part) =>
          cursor(1, size, part).simd(byte => (byte == byte.index).count) ==
            tally(size)(index => one(index) == index.toByte)
      . assert(_ == List())

    suite(m"Neighbors"):
      // An element which is outside the loop, as its neighbors are nought.
      def at(size: Int)(index: Int): Int = if index < 0 || index >= size then 0 else one(index)

      test(m"The difference of each element from the one before it"):
        failures: size =>
          val source: Data = data(1, size)
          val deltas: Array[Byte]^ = Array.allocate[Byte](size)

          source.simd: x =>
            deltas.simd: delta =>
              delta() = x - x.earlier(1)

          Array.freeze(deltas).to[List] ==
            expected(size)(index => at(size)(index) - at(size)(index - 1))
      . assert(_ == List())

      test(m"Each element with the ones on either side of it"):
        failures: size =>
          val source: Data = data(1, size)
          val sums: Array[Byte]^ = Array.allocate[Byte](size)

          source.simd: x =>
            sums.simd: sum =>
              sum() = x.earlier(1) + x + x.later(1)

          Array.freeze(sums).to[List] == expected(size): index =>
            at(size)(index - 1) + at(size)(index) + at(size)(index + 1)
      . assert(_ == List())

      test(m"A neighbor at a distance which is found when the loop runs"):
        failures: size =>
          List(0, 3, 16, 40, 700).all: distance =>
            val source: Data = data(1, size)
            val copy: Array[Byte]^ = Array.allocate[Byte](size)

            source.simd: x =>
              copy.simd: y =>
                y() = x.later(distance) - x.earlier(distance*2)

            Array.freeze(copy).to[List] == expected(size): index =>
              at(size)(index + distance) - at(size)(index - distance*2)
      . assert(_ == List())

      test(m"A reduction over neighbors"):
        failures: size =>
          def int(index: Int): Int = if index < 0 || index >= size then 0 else (index*7919)%1000
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          ints.simd(x => (x > x.earlier(1)).count) ==
            tally(size)(index => int(index) > int(index - 1))
      . assert(_ == List())

      test(m"The neighbors of two collections"):
        failures: size =>
          val left: Data = data(1, size)
          val right: Data = data(2, size)

          def other(index: Int): Int = if index < 0 || index >= size then 0 else two(index)

          left.simd(x => right.simd(y => (x.earlier(2) == y.later(3)).count)) ==
            tally(size)(index => at(size)(index - 2).toByte == other(index + 3).toByte)
      . assert(_ == List())

      test(m"The neighbors of doubles"):
        failures: size =>
          def double(index: Int): Double = if index < 0 || index >= size then 0.0 else index*0.5
          val doubles: Array[Double]^{} = Array.tabulate(size)(double(_))
          val slopes: Array[Double]^ = Array.allocate[Double](size)

          doubles.simd: x =>
            slopes.simd: slope =>
              slope() = (x.later(1) - x.earlier(1))/2

          Array.freeze(slopes).to[List] ==
            Array.tabulate(size)(index => (double(index + 1) - double(index - 1))/2).to[List]
      . assert(_ == List())

      test(m"A collection stored into under another name gives the neighbors it had"):
        failures: size =>
          val shared: Array[Byte]^ = fresh(1, size)

          shared.simd: x =>
            shared.simd: y =>
              y() = x.earlier(1) + x.later(1)

          Array.freeze(shared).to[List] ==
            expected(size)(index => at(size)(index - 1) + at(size)(index + 1))
      . assert(_ == List())

      test(m"A neighbor and the index in one loop"):
        failures: size =>
          def int(index: Int): Int = if index < 0 || index >= size then 0 else (index*7919)%1000
          val ints: Array[Int]^{} = Array.tabulate(size)(int(_))

          def weighted(index: Int, total: Int): Int =
            if index >= size then total
            else weighted(index + 1, total + (int(index) - int(index - 1))*index)

          ints.simd(x => ((x - x.earlier(1))*x.index).total) == weighted(0, 0)
      . assert(_ == List())

    suite(m"Lanes of other types"):
      test(m"Lanes of shorts wrap as shorts do"):
        failures: size =>
          def short(index: Int): Short = (index*1237 + 5).toShort
          val shorts: Array[Short]^ = Array.thaw(Array.tabulate(size)(short))
          shorts.simd(x => x() = x*3 + 1000)

          Array.freeze(shorts).to[List] ==
            Array.tabulate(size)(index => (short(index)*3 + 1000).toShort).to[List]
      . assert(_ == List())

      test(m"Lanes of ints are stored under a condition"):
        failures: size =>
          def int(index: Int): Int = index*1000003 - 40000000
          val left: Array[Int]^ = Array.thaw(Array.tabulate(size)(int))
          val right: Array[Int]^{} = Array.tabulate(size)(index => index - 30)

          left.simd: x =>
            right.simd: y =>
              if x < 0 && y != 7 then x() = (x ^ y) - 1

          Array.freeze(left).to[List] == Array.tabulate(size): index =>
            if int(index) < 0 && index - 30 != 7 then (int(index) ^ (index - 30)) - 1
            else int(index)
          . to[List]
      . assert(_ == List())

      test(m"Lanes of ints are reduced and searched"):
        failures: size =>
          def int(index: Int): Int = (index*7919)%1000 - 500
          val ints: Array[Int]^{} = Array.tabulate(size)(int)
          val threshold: Int = 400

          def fold(index: Int, sum: Int, least: Int, greatest: Int): (Int, Int, Int) =
            if index >= size then (sum, least, greatest) else
              fold(index + 1, sum + int(index), least.min(int(index)), greatest.max(int(index)))

          val (sum, least, greatest) = ints.simd(x => (x.total, x.minimum, x.maximum))
          val expectation = fold(0, 0, Int.MaxValue, Int.MinValue)

          sum == expectation(0) && least == (if size == 0 then Unset else expectation(1)) &&
            greatest == (if size == 0 then Unset else expectation(2)) &&
            ints.simd(x => (x > threshold).count) == tally(size)(int(_) > 400) &&
            ints.simd(x => (x == -493).first) == earliest(size)(int(_) == -493) &&
            ints.simd(x => (x > threshold).last) == latest(size)(int(_) > 400)
      . assert(_ == List())

      test(m"Lanes of longs are multiplied and summed"):
        failures: size =>
          def long(index: Int): Long = index*10000000019L - 5
          val longs: Array[Long]^{} = Array.tabulate(size)(long)

          def total(index: Int, sum: Long): Long =
            if index >= size then sum else total(index + 1, sum + long(index)*3 - 1)

          val tripled: Array[Long]^{} = longs.simd(x => (x*3 - 1).sweep)

          longs.simd(x => (x*3 - 1).total) == total(0, 0L) &&
            tripled.to[List] == Array.tabulate(size)(index => long(index)*3 - 1).to[List]
      . assert(_ == List())

      test(m"Lanes of floats are scaled, divided and compared"):
        failures: size =>
          def float(index: Int): Float = index*0.75f - 20.0f
          val floats: Array[Float]^ = Array.thaw(Array.tabulate(size)(float))
          val divisor: Float = 3.0f

          floats.simd: x =>
            if x >= 0 then x() = x*0.5 + 1 else x() = -x/divisor

          Array.freeze(floats).to[List] == Array.tabulate(size): index =>
            if float(index) >= 0 then float(index)*0.5f + 1 else -float(index)/3.0f
          . to[List]
      . assert(_ == List())

      test(m"The least and greatest of lanes of doubles"):
        failures: size =>
          def double(index: Int): Double = ((index*7919)%1000)*0.001 - 0.5
          val doubles: Array[Double]^{} = Array.tabulate(size)(double)

          def fold(index: Int, least: Double, greatest: Double): (Double, Double) =
            if index >= size then (least, greatest)
            else fold(index + 1, least.min(double(index)), greatest.max(double(index)))

          val (least, greatest) = doubles.simd(x => (x.minimum, x.maximum))
          val expectation = fold(0, Double.PositiveInfinity, Double.NegativeInfinity)

          least == (if size == 0 then Unset else expectation(0)) &&
            greatest == (if size == 0 then Unset else expectation(1))
      . assert(_ == List())

      test(m"An array made with a literal length is taken into a loop"):
        val squares = Array.tabulate(100)(index => index*index)
        val doubled = Array.thaw(squares)
        doubled.simd(x => x() = x*2)
        (squares.simd(x => (x > 9000).count), Array.freeze(doubled).simd(_.maximum))
      . assert(_ == (5, 19602))

      test(m"A sum of doubles is permitted by an import"):
        failures: size =>
          import simdPermits.permitReassociation
          val doubles: Array[Double]^{} = Array.tabulate(size)(index => (index%7).toDouble)

          def total(index: Int, sum: Double): Double =
            if index >= size then sum else total(index + 1, sum + index%7)

          doubles.simd(_.total).coincides(total(0, 0.0))
      . assert(_ == List())

    suite(m"Elements which are primitives underneath"):
      // The numbers which the unsigned bytes of these tests stand for.
      def number(index: Int): Int = (index*37 + 11)%256
      def u8(value: Int): U8 = U8(value.toByte.bits)
      def octets(size: Int): Array[U8]^{} = Array.tabulate(size)(index => u8(number(index)))
      def shown(value: U8): Int = Integer.parseInt(value.text)

      def bound(size: Int)(choose: (Int, Int) => Int): Int =
        def recur(index: Int, best: Int): Int =
          if index >= size then best else recur(index + 1, choose(best, number(index)))

        if size == 0 then -1 else recur(1, number(0))

      test(m"Unsigned bytes are compared as the numbers they stand for"):
        failures: size =>
          octets(size).simd(x => (x > 200).count) == tally(size)(number(_) > 200) &&
            octets(size).simd(x => (x <= 127).count) == tally(size)(number(_) <= 127)
      . assert(_ == List())

      test(m"The least and greatest of unsigned bytes"):
        failures: size =>
          val (least, greatest) = octets(size).simd(x => (x.minimum, x.maximum))

          least.lay(-1)(shown(_)) == bound(size)(_.min(_)) &&
            greatest.lay(-1)(shown(_)) == bound(size)(_.max(_))
      . assert(_ == List())

      test(m"An operand of the elements' own type"):
        failures: size =>
          val limit: U8 = u8(180)
          octets(size).simd(x => (x >= limit).count) == tally(size)(number(_) >= 180)
      . assert(_ == List())

      test(m"Unsigned bytes are stored, and their arithmetic wraps"):
        failures: size =>
          val bytes: Array[U8]^ = Array.thaw(octets(size))
          bytes.simd(x => if x > 100 then x() = x + 200)
          val stored: Array[U8]^{} = Array.freeze(bytes)

          stored.to[List].map(shown(_)) == Array.tabulate(size): index =>
            if number(index) > 100 then (number(index) + 200)%256 else number(index)
          . to[List]
      . assert(_ == List())

      test(m"A sweep of unsigned bytes is an array of them"):
        failures: size =>
          val kept: Array[U8]^{} = octets(size).simd(x => x.filter(x > 128).sweep)

          kept.to[List].map(shown(_)) ==
            Array.tabulate(size)(number(_)).to[List].filter(_ > 128)
      . assert(_ == List())

      test(m"A search of unsigned bytes"):
        failures: size =>
          octets(size).simd(x => (x > 250).first) == earliest(size)(number(_) > 250) &&
            octets(size).simd(x => (x > 250).positions).to[List] == places(size)(number(_) > 250)
      . assert(_ == List())

      test(m"The total of unsigned bytes wraps as a byte does"):
        failures: size =>
          def sum(index: Int, total: Int): Int =
            if index >= size then total else sum(index + 1, (total + number(index))%256)

          shown(octets(size).simd(_.total)) == sum(0, 0)
      . assert(_ == List())

      test(m"Unsigned ints above the sign bit are the greater"):
        failures: size =>
          def word(index: Int): Long = (index*0x1f3d5b79L)&0xffffffffL
          val words: Array[U32]^{} = Array.tabulate(size)(index => U32(word(index).toInt.bits))
          val (least, greatest) = words.simd(x => (x.minimum, x.maximum))

          def extreme(choose: (Long, Long) => Long): Long =
            def recur(index: Int, best: Long): Long =
              if index >= size then best else recur(index + 1, choose(best, word(index)))

            if size == 0 then -1L else recur(1, word(0))

          words.simd(x => (x >= 0x80000000L).count) == tally(size)(word(_) >= 0x80000000L) &&
            least.lay(-1L)(value => java.lang.Long.parseLong(value.text)) == extreme(_.min(_)) &&
            greatest.lay(-1L)(value => java.lang.Long.parseLong(value.text)) == extreme(_.max(_))
      . assert(_ == List())

      test(m"Unsigned longs above the sign bit are the greater"):
        failures: size =>
          def quad(index: Int): Long = index*0x9e3779b97f4a7c15L
          val quads: Array[U64]^{} = Array.tabulate(size)(index => U64(quad(index).bits))

          def below(left: Long, right: Long): Boolean =
            java.lang.Long.compareUnsigned(left, right) < 0

          def extreme(greatest: Boolean): Optional[Long] =
            def recur(index: Int, best: Long): Long =
              if index >= size then best
              else if below(best, quad(index)) == greatest then recur(index + 1, quad(index))
              else recur(index + 1, best)

            if size == 0 then Unset else recur(1, quad(0))

          val (least, greatest) = quads.simd(x => (x.minimum, x.maximum))

          least.let(_.bits) == extreme(false).let(_.bits) &&
            greatest.let(_.bits) == extreme(true).let(_.bits)
      . assert(_ == List())

      test(m"Unsigned shorts"):
        failures: size =>
          def short(index: Int): Int = (index*7919 + 40000)%65536
          val shorts: Array[U16]^{} = Array.tabulate(size)(index => U16(short(index).toShort.bits))

          shorts.simd(x => (x > 40000).count) == tally(size)(short(_) > 40000)
      . assert(_ == List())

      test(m"Patterns of bits have the bitwise operations and equality"):
        failures: size =>
          val patterns: Array[B8]^{} = Array.tabulate(size)(index => one(index).bits)
          val masked: Array[B8]^ = Array.allocate[B8](size)

          patterns.simd: x =>
            masked.simd: y =>
              y() = (x & 0x0f) | ~x ^ 0x30

          Array.freeze(masked).to[List] ==
            expected(size)(index => (one(index) & 0x0f) | ~one(index) ^ 0x30).map(_.bits) &&
            patterns.simd(x => (x == 0x41).count) == tally(size)(one(_) == 0x41) &&
            patterns.simd(x => (x != 0x41).first) == earliest(size)(one(_) != 0x41)
      . assert(_ == List())

      test(m"Patterns of bits are swept, and stored under a condition"):
        failures: size =>
          val patterns: Array[B8]^{} = Array.tabulate(size)(index => one(index).bits)
          val kept: Array[B8]^{} = patterns.simd(x => x.filter((x & 1) == 1).sweep)

          kept.to[List] == expected(size)(one(_)).filter(byte => (byte & 1) == 1).map(_.bits)
      . assert(_ == List())

      test(m"Signed bytes of a type of their own are ordered as bytes are"):
        failures: size =>
          val bytes: Array[S8]^{} = Array.tabulate(size)(index => S8(one(index).bits))
          bytes.simd(x => (x < 0).count) == tally(size)(one(_) < 0)
      . assert(_ == List())

      test(m"Doubles of a type of their own"):
        failures: size =>
          val doubles: Array[F64]^{} = Array.tabulate(size)(index => F64((index%7)*0.5))
          val (count, greatest) = doubles.simd(x => ((x >= 2.5).count, x.maximum))

          count == tally(size)(index => (index%7)*0.5 >= 2.5) &&
            greatest.lay(-1.0)(_.double).coincides:
              if size == 0 then -1.0 else if size < 7 then (size - 1)*0.5 else 3.0
      . assert(_ == List())

      test(m"The neighbors of unsigned bytes"):
        failures: size =>
          val rises: Int = octets(size).simd(x => (x > x.earlier(1)).count)
          rises == tally(size)(index => number(index) > (if index == 0 then 0 else number(index - 1)))
      . assert(_ == List())

    suite(m"Conversions"):
      def int(index: Int): Int = (index*7919)%100000 - 50000
      def number(index: Int): Int = (index*37 + 11)%256
      def ints(size: Int): Array[Int]^{} = Array.tabulate(size)(int(_))

      def summed(size: Int)(lambda: Int => Long): Long =
        def recur(index: Int, total: Long): Long =
          if index >= size then total else recur(index + 1, total + lambda(index))

        recur(0, 0L)

      test(m"The total of bytes as ints does not wrap"):
        failures: size =>
          data(1, size).simd(byte => byte.int.total) == summed(size)(one(_).toLong).toInt
      . assert(_ == List())

      test(m"Bytes are widened into a collection of ints"):
        failures: size =>
          val wide: Array[Int]^ = Array.allocate[Int](size)

          data(1, size).simd: byte =>
            wide.simd: int =>
              int() = byte.int*300

          Array.freeze(wide).to[List] == Array.tabulate(size)(index => one(index)*300).to[List]
      . assert(_ == List())

      test(m"What a loop stores is narrowed as it is stored"):
        failures: size =>
          val narrow: Array[Byte]^ = Array.allocate[Byte](size)

          ints(size).simd: int =>
            narrow.simd: byte =>
              byte() = (int*3 + 1).byte

          Array.freeze(narrow).to[List] == expected(size)(index => int(index)*3 + 1)
      . assert(_ == List())

      test(m"Ints are narrowed to bytes as they are loaded"):
        failures: size =>
          ints(size).simd(int => (int.byte > 100).count) ==
            tally(size)(index => int(index).toByte > 100)
      . assert(_ == List())

      test(m"Unsigned bytes are widened as the numbers they stand for"):
        failures: size =>
          val octets: Array[U8]^{} = Array.tabulate(size)(index => U8(number(index).toByte.bits))

          octets.simd(x => x.int.total) == summed(size)(number(_).toLong).toInt &&
            octets.simd(x => (x.long*x.long).total) ==
              summed(size)(index => number(index).toLong*number(index))
      . assert(_ == List())

      test(m"The product of two collections of shorts, summed as longs"):
        failures: size =>
          def short(index: Int): Short = (index*7919).toShort
          val left: Array[Short]^{} = Array.tabulate(size)(short(_))
          val right: Array[Short]^{} = Array.tabulate(size)(index => short(index + 3))

          left.simd(x => right.simd(y => (x.long*y.long).total)) ==
            summed(size)(index => short(index).toLong*short(index + 3))
      . assert(_ == List())

      test(m"Ints are made doubles, and doubles ints"):
        failures: size =>
          val halves: Array[Double]^ = Array.allocate[Double](size)
          val whole: Array[Int]^ = Array.allocate[Int](size)

          ints(size).simd: int =>
            halves.simd: half =>
              half() = int.double/2

          val halved: Array[Double]^{} = Array.freeze(halves)

          halved.simd: half =>
            whole.simd: int =>
              int() = (half*3).int

          halved.to[List] == Array.tabulate(size)(int(_).toDouble/2).to[List] &&
            Array.freeze(whole).to[List] ==
              Array.tabulate(size)(index => (int(index).toDouble/2*3).toInt).to[List]
      . assert(_ == List())

      test(m"Floats which are too great for a byte are narrowed as a conversion narrows them"):
        failures: size =>
          def float(index: Int): Float = (index - 5)*37.5f
          val floats: Array[Float]^{} = Array.tabulate(size)(float(_))
          val bytes: Array[Byte]^ = Array.allocate[Byte](size)

          floats.simd: float =>
            bytes.simd: byte =>
              byte() = float.byte

          Array.freeze(bytes).to[List] == Array.tabulate(size)(float(_).toInt.toByte).to[List]
      . assert(_ == List())

      test(m"Unsigned ints and longs are made floats and doubles"):
        failures: size =>
          def word(index: Int): Int = index*0x1f3d5b79
          def quad(index: Int): Long = index*0x9e3779b97f4a7c15L
          val words: Array[U32]^{} = Array.tabulate(size)(index => U32(word(index).bits))
          val quads: Array[U64]^{} = Array.tabulate(size)(index => U64(quad(index).bits))

          def float(int: Int): Float = if int < 0 then int.toFloat + 4294967296.0f else int.toFloat

          def double(long: Long): Double =
            if long < 0L then long.toDouble + 18446744073709551616.0 else long.toDouble

          def greatest[value](lambda: Int => value)(choose: (value, value) => value)
          :   Optional[value] =

            def recur(index: Int, best: value): value =
              if index >= size then best else recur(index + 1, choose(best, lambda(index)))

            if size == 0 then Unset else recur(1, lambda(0))

          words.simd(x => x.float.maximum) == greatest(index => float(word(index)))(_.max(_)) &&
            quads.simd(x => x.double.maximum) ==
              greatest(index => double(quad(index)))(_.max(_))
      . assert(_ == List())

      test(m"A neighbor and a position are converted as an element is"):
        failures: size =>
          val bytes: Data = data(1, size)

          bytes.simd(byte => (byte.int - byte.earlier(1).int).total) ==
            (if size == 0 then 0 else one(size - 1).toInt) &&
            bytes.simd(byte => byte.index.int.filter(byte.int > 100).sweep).to[List] ==
              places(size)(one(_) > 100).map(_.n0)
      . assert(_ == List())

      test(m"What unsigned bytes make is widened as it is stored"):
        failures: size =>
          val octets: Array[U8]^{} = Array.tabulate(size)(index => U8(number(index).toByte.bits))
          val wide: Array[Int]^ = Array.allocate[Int](size)

          octets.simd: x =>
            wide.simd: int =>
              int() = (x + x).int

          Array.freeze(wide).to[List] ==
            Array.tabulate(size)(index => (number(index)*2)%256).to[List]
      . assert(_ == List())

      test(m"The bytes of a cursor are totaled as ints"):
        partwise: (size, part) =>
          cursor(1, size, part).simd(byte => byte.int.total) ==
            summed(size)(one(_).toLong).toInt
      . assert(_ == List())

    suite(m"Filtered lanes"):
      test(m"The sum, the least and the greatest of the elements which satisfy a condition"):
        failures: size =>
          def int(index: Int): Int = (index*7919)%1000 - 500
          val ints: Array[Int]^{} = Array.tabulate(size)(int)

          def fold(index: Int, sum: Int, least: Optional[Int], greatest: Optional[Int])
          :   (Int, Optional[Int], Optional[Int]) =

            if index >= size then (sum, least, greatest)
            else if int(index)%3 != 0 then fold(index + 1, sum, least, greatest)
            else
              val value = int(index)

              fold
                ( index + 1, sum + value, least.lay(value)(_.min(value)),
                  greatest.lay(value)(_.max(value)) )

          val third: Array[Int]^{} = Array.tabulate(size)(index => int(index)%3)

          val found = ints.simd: x =>
            third.simd: y =>
              val kept = x.filter(y == 0)
              (kept.total, kept.minimum, kept.maximum)

          found == fold(0, 0, Unset, Unset)
      . assert(_ == List())

      test(m"The elements which satisfy a condition are swept next to one another"):
        failures: size =>
          def recur(index: Int): List[Byte] =
            if index >= size then List()
            else if one(index) > 20 then (one(index)*2).toByte :: recur(index + 1)
            else recur(index + 1)

          val kept: Data = data(1, size).simd(byte => (byte*2).filter(byte > 20).sweep)
          kept.to[List] == recur(0)
      . assert(_ == List())

      test(m"The kept elements of each kind are swept, one at a time"):
        failures(Sweeps.sequential(_))
      . assert(_ == List())

      test(m"The kept elements of each kind are swept by the adaptive backend"):
        failures(Sweeps.adaptive(_))
      . assert(_ == List())

      test(m"The kept elements of each kind are swept in vectors"):
        if !Engine.vectorized then List() else failures(Sweeps.vector(_))
      . assert(_ == List())

      test(m"No elements, or all of them, may satisfy the condition"):
        failures: size =>
          val bytes: Data = data(1, size)

          bytes.simd(byte => byte.filter(byte != byte).sweep).length == 0 &&
            bytes.simd(byte => byte.filter(byte == byte).sweep).to[List] == bytes.to[List] &&
            bytes.simd(byte => byte.filter(byte != byte).minimum).absent
      . assert(_ == List())

      test(m"A filtered lane is stored where its condition holds"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)
          bytes.simd(byte => byte() = (byte + 1).filter(byte < 0))

          Array.freeze(bytes).to[List] ==
            expected(size)(index => if one(index) < 0 then one(index) + 1 else one(index))
      . assert(_ == List())

      test(m"The least of the elements of a cursor which satisfy a condition"):
        partwise: (size, part) =>
          def recur(index: Int, least: Optional[Byte]): Optional[Byte] =
            if index >= size then least
            else if one(index) <= 50 then recur(index + 1, least)
            else recur(index + 1, least.lay(one(index))(_.min(one(index)).toByte))

          cursor(1, size, part).simd(byte => byte.filter(byte > 50).minimum) == recur(0, Unset)
      . assert(_ == List())

    suite(m"Sources which arrive in parts"):
      test(m"A count is carried from one part of a cursor to the next"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)
          source.simd(byte => (byte > 40).count) == tally(size)(one(_) > 40) && source.finished
      . assert(_ == List())

      test(m"A search leaves a cursor at the element it found"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)
          val found: Optional[Ordinal] = source.simd(byte => (byte == 100 || byte < -120).first)
          val expectation = earliest(size)(index => one(index) == 100 || one(index) < -120)

          found == expectation &&
            found.lay(source.finished)(place => source.position == place && source.more)
      . assert(_ == List())

      test(m"A second search goes on from where the first stopped"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)
          val first: Optional[Ordinal] = source.simd(byte => (byte > 100).first)

          first.lay(true): place =>
            source.advance()
            val second: Optional[Ordinal] = source.simd(byte => (byte > 100).first)

            def recur(index: Int): Optional[Ordinal] =
              if index >= size then Unset
              else if one(index) > 100 then (index - place.n0 - 1).z else recur(index + 1)

            second == recur(place.n0 + 1)
      . assert(_ == List())

      test(m"Whether any element satisfies a condition stops at the first which does"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)
          val found: Boolean = source.simd(byte => (byte == 77).exists)
          val expectation = earliest(size)(one(_) == 77)

          found == expectation.present &&
            expectation.lay(source.finished)(place => source.position == place)
      . assert(_ == List())

      test(m"Whether every element satisfies a condition stops at the first which does not"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)
          val held: Boolean = source.simd(byte => (byte != 77).all)
          val expectation = earliest(size)(one(_) == 77)

          held == expectation.absent &&
            expectation.lay(source.finished)(place => source.position == place)
      . assert(_ == List())

      test(m"The last element which satisfies a condition, across parts"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)
          source.simd(byte => (byte >= 121).last) == latest(size)(one(_) >= 121) && source.finished
      . assert(_ == List())

      test(m"The sum, the least and the greatest, across parts"):
        partwise: (size, part) =>
          def total(index: Int, sum: Int): Int =
            if index >= size then sum else total(index + 1, sum + one(index))

          val (sum, least, greatest) =
            cursor(1, size, part).simd(byte => (byte.total, byte.minimum, byte.maximum))

          sum == total(0, 0).toByte && least == extreme(size)(_.min(_))(one(_)) &&
            greatest == extreme(size)(_.max(_))(one(_))
      . assert(_ == List())

      test(m"A search and a count in one pass read every part"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)
          val (found, total) = source.simd(byte => ((byte == 100).first, (byte > 0).count))

          found == earliest(size)(one(_) == 100) && total == tally(size)(one(_) > 0) &&
            source.finished
      . assert(_ == List())

      test(m"A count over a stream is carried from one refill to the next"):
        partwise: (size, part) =>
          val source = Stream(chunks(1, size, part))
          source.simd(byte => (byte > 40).count) == tally(size)(one(_) > 40)
      . assert(_ == List())

      test(m"A search of a stream leaves it open at the element it found"):
        partwise: (size, part) =>
          val source = Stream(chunks(1, size, part))
          val found: Optional[Ordinal] = source.simd(byte => (byte == 100).first)
          val rest: Int = source.simd(byte => (byte == byte).count)

          found == earliest(size)(one(_) == 100) && rest == found.lay(0)(size - _.n0)
      . assert(_ == List())

    suite(m"Windows"):
      test(m"A loop over a region which was lent with its interval"):
        failures: size =>
          Region.spanning[Byte, Int](data(1, size)): region =>
            range => region.simd(range)(byte => (byte > 40).count)
          . ==(tally(size)(one(_) > 40))
      . assert(_ == List())

      test(m"A search of the window which a cursor lends"):
        partwise: (size, part) =>
          val source = cursor(1, size, part)

          val found: Optional[Ordinal] =
            if !source.more then Unset else source.lend[Optional[Ordinal]]: region =>
              range => region.simd(range)(byte => (byte == 100).first)

          // Only the first part is searched, which is what the cursor has when it is asked.
          found == earliest(size.min(part))(one(_) == 100)
      . assert(_ == List())

      test(m"A region is read into a slate"):
        failures: size =>
          val copy: Array[Byte]^ = Array.allocate[Byte](size)

          Region.spanning[Byte, Unit](data(1, size)): region =>
            range =>
              Slate.spanning[Byte, Unit](copy): slate =>
                space => region.simd(range)(x => slate.simd(space)(y => y() = x*2 + 1))

          Array.freeze(copy).to[List] == expected(size)(one(_)*2 + 1)
      . assert(_ == List())

      test(m"A slate may be read as well as stored into"):
        failures: size =>
          val bytes: Array[Byte]^ = fresh(1, size)

          Slate.spanning[Byte, Unit](bytes): slate =>
            space => slate.simd(space)(byte => if byte < 0 then byte() = -byte)

          Array.freeze(bytes).to[List] ==
            expected(size)(index => if one(index) < 0 then -one(index) else one(index))
      . assert(_ == List())

      // A stretch of an array of numbers, as a row of a matrix which is held as one array.
      def number(index: Int): Double = ((index*37 + 11)%64).toDouble

      test(m"A loop over a stretch of an array of doubles"):
        failures: size =>
          import simdPermits.permitReassociation
          val doubles: Array[Double]^{} = Array.tabulate(size + 10)(number(_))

          def total(index: Int, sum: Double): Double =
            if index >= size + 3 then sum else total(index + 1, sum + number(index))

          Region.spanning[Double, Double](doubles, 3, size + 3): region =>
            range => region.simd(range)(_.total)
          . coincides(total(3, 0.0))
      . assert(_ == List())

      test(m"Two rows of one array are multiplied together"):
        failures: size =>
          import simdPermits.permitReassociation
          val doubles: Array[Double]^{} = Array.tabulate(size*2)(number(_))

          def total(index: Int, sum: Double): Double =
            if index >= size then sum
            else total(index + 1, sum + number(index)*number(size + index))

          Region.spanning[Double, Double](doubles, 0, size): first =>
            left =>
              Region.spanning[Double, Double](doubles, size, size*2): second =>
                right => first.simd(left)(x => second.simd(right)(y => (x*y).total))
          . coincides(total(0, 0.0))
      . assert(_ == List())

      test(m"A stretch which is asked for past the end of its array is cut short"):
        failures: size =>
          val ints: Array[Int]^{} = Array.tabulate(size)(index => index%5)

          Region.spanning[Int, Int](ints, -4, size + 9): region =>
            range => region.simd(range)(int => (int == int).count)
          . ==(size)
      . assert(_ == List())

      test(m"A loop stores into a stretch of an array of doubles and no more of it"):
        failures: size =>
          val doubles: Array[Double]^ = Array.allocate[Double](size + 6)
          val source: Array[Double]^{} = Array.tabulate(size)(number(_))

          Slate.spanning[Double, Unit](doubles, 2, size + 2): slate =>
            space => source.simd(x => slate.simd(space)(y => y() = x*2.0 + 1.0))

          def stored(index: Int): Double =
            if index < 2 || index >= size + 2 then 0.0 else number(index - 2)*2.0 + 1.0

          Array.freeze(doubles).to[List] == Array.tabulate(size + 6)(stored(_)).to[List]
      . assert(_ == List())

    suite(m"Ducts"):
      test(m"A duct made from a lambda transforms every element of a stream"):
        partwise: (size, part) =>
          val output: Data =
            Stream(chunks(1, size, part)).viaDuct(Duct.simd[Byte](byte => byte*3 + 1)).memoize

          output.to[List] == expected(size)(one(_)*3 + 1)
      . assert(_ == List())

      test(m"A duct may choose each element by a condition"):
        partwise: (size, part) =>
          val stage = Duct.simd[Byte](byte => if byte < 0 then -byte else byte)
          val output: Data = Stream(chunks(1, size, part)).viaDuct(stage).memoize

          output.to[List] ==
            expected(size)(index => if one(index) < 0 then -one(index) else one(index))
      . assert(_ == List())

      test(m"A duct uses a value from outside its lambda"):
        failures: size =>
          val key: Byte = 0x5a
          val output: Data = Duct.feed(data(1, size), Duct.simd[Byte](byte => byte ^ key))
          output.to[List] == expected(size)(one(_) ^ 0x5a)
      . assert(_ == List())

      test(m"Two ducts in one pipeline"):
        failures: size =>
          val output: Data =
            data(1, size).stream.viaDuct(Duct.simd[Byte](_ + 1)).viaDuct(Duct.simd[Byte](_*2))
            . memoize

          output.to[List] == expected(size)(index => (one(index) + 1)*2)
      . assert(_ == List())

    suite(m"Backends"):
      test(m"The sequential backend gives what a loop of one element at a time gives"):
        partwise((size, part) => Backends.sequential(size, part) == Backends.reference(size))
      . assert(_ == List())

      test(m"The adaptive backend gives what a loop of one element at a time gives"):
        partwise((size, part) => Backends.adaptive(size, part) == Backends.reference(size))
      . assert(_ == List())

      // Its loops cannot be linked on a JVM which has no Vector API, so they are not run there.
      test(m"The Vector API backend gives what a loop of one element at a time gives"):
        if !Engine.vectorized then List()
        else partwise((size, part) => Backends.vector(size, part) == Backends.reference(size))
      . assert(_ == List())

      test(m"A loop is not compiled where no backend is in scope"):
        Ungated.refusals.map(_.message.contains("simdBackends.adaptiveSimd"))
      . assert(_ == List(true))

      test(m"A backend must be known where its loop is written"):
        def late(using backend: Simd.Backend): List[Boolean] =
          demilitarize:
            data(1, 8).simd(byte => (byte == 0).count)
          . map(_.message.contains("known only when the loop runs"))

        late
      . assert(_ == List(true))

    suite(m"Refusals"):
      test(m"A lane cannot be what a loop gives"):
        demilitarize:
          data(1, 8).simd(byte => byte + 1)
        . map(_.message.contains("a lane cannot leave its loop"))
      . assert(_ == List(true))

      test(m"A refusal carries the code of its error"):
        demilitarize:
          data(1, 8).simd(byte => byte + 1)
        . map(_.message.contains("151.2"))
      . assert(_ == List(true))

      test(m"A lane cannot be stored into twice"):
        demilitarize:
          val bytes: Array[Byte]^ = fresh(1, 8)

          bytes.simd: byte =>
            byte() = 1
            byte() = 2
        . map(_.message.contains("has already been stored into"))
      . assert(_ == List(true))

      test(m"An operand must fit in a lane"):
        demilitarize:
          data(1, 8).simd(byte => (byte == 1000).count)
        . map(_.message.contains("does not fit in a lane of bytes"))
      . assert(_ == List(true))

      test(m"An operand of another type is not a byte in every lane"):
        demilitarize:
          val limit: Int = 100
          data(1, 8).simd(byte => (byte < limit).count)
        . map(_.message.contains("must be of type"))
      . assert(_ == List(true))

      test(m"An expression outside the vocabulary of lanes cannot be read"):
        demilitarize:
          data(1, 8).simd(byte => Universal.hashCode(byte))
        . map(_.message.contains("cannot be compiled into a loop over lanes"))
      . assert(_ == List(true))

      test(m"A tuple of results must hold only reductions"):
        demilitarize:
          data(1, 8).simd(byte => (byte.total, 7))
        . map(_.message.contains("must be a reduction"))
      . assert(_ == List(true))

      test(m"A source which arrives in parts is the only collection of its loop"):
        demilitarize:
          cursor(1, 8, 4).simd(x => data(1, 8).simd(y => (x == y).count))
        . map(_.message.contains("must be the only collection of its loop"))
      . assert(_ == List(true))

      test(m"A source which arrives in parts cannot be stored into"):
        demilitarize:
          cursor(1, 8, 4).simd(byte => byte() = 0)
        . map(_.message.contains("cannot be stored into"))
      . assert(_ == List(true))

      test(m"A rotation is by a number of places within the width"):
        demilitarize:
          Array.tabulate(8)(index => index).simd(x => x.rotateLeft(32).sweep)
        . map(_.message.contains("shifted or rotated by a number of places"))
      . assert(_ == List(true))

      test(m"Lanes of floats are not rotated"):
        demilitarize:
          Array.tabulate(8)(index => index.toFloat).simd(x => x.rotateLeft(3).sweep)
        . map(_.message.contains("no bitwise operations"))
      . assert(_ == List(true))

      test(m"Lanes of floats have no bitwise reductions"):
        demilitarize:
          Array.tabulate(8)(index => index.toFloat).simd(_.disjunction)
        . map(_.message.contains("no bitwise operations"))
      . assert(_ == List(true))

      test(m"A table is numbered by one to six bits, written in the loop"):
        demilitarize:
          val table: Data = Array.tabulate(64)(_.toByte)
          val bits: Int = 6
          Array.tabulate(8)(_.toByte).simd(x => x.lookup(table, 7).sweep)
          Array.tabulate(8)(_.toByte).simd(x => x.lookup(table, bits).sweep)
        . map(_.message.contains("from one to six"))
      . assert(_ == List(true, true))

      test(m"Lanes of floats have no saturating additions"):
        demilitarize:
          Array.tabulate(8)(index => index.toFloat).simd(x => x.saturatingAdd(x).sweep)
        . map(_.message.contains("saturating"))
      . assert(_ == List(true))

      test(m"Lanes of an unsigned type have no size"):
        demilitarize:
          Array.tabulate(8)(index => U8(index.toByte.bits)).simd(x => x.abs.sweep)
        . map(_.message.contains("is its own size"))
      . assert(_ == List(true))

      test(m"A region cannot be stored into"):
        demilitarize:
          Region.spanning[Byte, Unit](data(1, 8)): region =>
            range => region.simd(range)(byte => byte() = 0)
        . map(_.message.contains("cannot be stored into"))
      . assert(_ == List(true))

      test(m"A collection which is only vectorizable can be read by a loop"):
        failures: size =>
          Folio(data(1, size)).simd(byte => (byte > 40).count) == tally(size)(one(_) > 40)
      . assert(_ == List())

      test(m"A collection which is not updatable cannot be stored into"):
        demilitarize:
          Folio(data(1, 8)).simd(byte => byte() = 0)
        . map(_.message.contains("cannot be stored into"))
      . assert(_ == List(true))

      test(m"A collection which is not updatable may share a loop with one which is stored"):
        failures: size =>
          val copy: Array[Byte]^ = Array.allocate[Byte](size)

          Folio(data(1, size)).simd: x =>
            copy.simd: y =>
              y() = x + 1

          Array.freeze(copy).to[List] == expected(size)(one(_) + 1)
      . assert(_ == List())

      test(m"The elements of a source which arrives in parts cannot be swept"):
        demilitarize:
          cursor(1, 8, 4).simd(byte => (byte + 1).sweep)
        . map(_.message.contains("cannot be swept"))
      . assert(_ == List(true))

      test(m"The positions in a source which arrives in parts are not made into an array"):
        demilitarize:
          cursor(1, 8, 4).simd(byte => (byte == 0).positions)
        . map(_.message.contains("cannot be made into an array"))
      . assert(_ == List(true))

      test(m"Positions are the whole of what a loop gives"):
        demilitarize:
          data(1, 8).simd(byte => ((byte == 0).count, (byte == 0).positions))
        . map(_.message.contains("must be a reduction"))
      . assert(_ == List(true))

      test(m"A collection whose neighbors are read is not stored into by the same loop"):
        demilitarize:
          fresh(1, 8).simd(byte => byte() = byte - byte.earlier(1))
        . map(_.message.contains("cannot be stored into by the same loop"))
      . assert(_ == List(true))

      test(m"A source which arrives in parts has no neighbors to read"):
        demilitarize:
          cursor(1, 8, 4).simd(byte => (byte == byte.earlier(1)).count)
        . map(_.message.contains("does not have the neighbors"))
      . assert(_ == List(true))

      test(m"Only an element of a collection has neighbors"):
        demilitarize:
          data(1, 8).simd(byte => ((byte + 1).earlier(1) == 0).count)
        . map(_.message.contains("only an element of a collection has neighbors"))
      . assert(_ == List(true))

      test(m"The distance to a neighbor is the same for every element"):
        demilitarize:
          val ints: Array[Int]^{} = Array.tabulate(8)(index => index)
          ints.simd(x => (x.earlier(if x > 0 then 1 else 2) == 0).count)
        . map(_.message.contains("must be the same for every element"))
      . assert(_ == List(true))

      test(m"The lambda of a duct cannot use neighbors"):
        demilitarize:
          Duct.simd[Byte](byte => byte - byte.earlier(1))
        . map(_.message.contains("cannot use the neighbors of an element"))
      . assert(_ == List(true))

      test(m"An unsigned lane has no negative operand"):
        demilitarize:
          val octets: Array[U8]^{} = Array.tabulate(8)(index => U8(index.toByte.bits))
          octets.simd(x => (x > -1).count)
        . map(_.message.contains("does not fit in a lane"))
      . assert(_ == List(true))

      test(m"An operand of an unsigned lane is of its type, not of the primitive it is"):
        demilitarize:
          val octets: Array[U8]^{} = Array.tabulate(8)(index => U8(index.toByte.bits))
          val limit: Byte = 3
          octets.simd(x => (x > limit).count)
        . map(_.message.contains("must be of type"))
      . assert(_ == List(true))

      test(m"Lanes of a type and of the primitive it is do not share a loop"):
        demilitarize:
          val octets: Array[U8]^{} = Array.tabulate(8)(index => U8(index.toByte.bits))
          octets.simd(x => data(1, 8).simd(y => ((x == 0).count, (y == 0).count)))
        . map(_.message.contains("must all be of the same type"))
      . assert(_ == List(true))

      test(m"Only an element is converted, or what is stored"):
        demilitarize:
          data(1, 8).simd(byte => (byte + byte).int.total)
        . map(_.message.contains("only an element of a collection can be converted"))
      . assert(_ == List(true))

      test(m"A collection of another type takes part in a loop only by conversion"):
        demilitarize:
          val ints: Array[Int]^{} = Array.tabulate(8)(index => index)
          ints.simd(int => data(1, 8).simd(byte => ((int > 0).count, (byte > 0).count)))
        . map(_.message.contains("must all be of the same type"))
      . assert(_ == List(true))

      test(m"Patterns of bits are not added to"):
        demilitarize:
          val patterns: Array[B8]^{} = Array.tabulate(8)(index => index.toByte.bits)
          patterns.simd(x => ((x + 1) == 0).count)
        . map(_.message.contains("a pattern of bits is not a number"))
      . assert(_ == List(true))

      test(m"Patterns of bits are not ordered"):
        demilitarize:
          val patterns: Array[B8]^{} = Array.tabulate(8)(index => index.toByte.bits)
          patterns.simd(x => (x < 3).count)
        . map(_.message.contains("a pattern of bits is not a number"))
      . assert(_ == List(true))

      test(m"Patterns of bits have no total, least or greatest"):
        demilitarize:
          val patterns: Array[B8]^{} = Array.tabulate(8)(index => index.toByte.bits)
          patterns.simd(x => (x.total, x.maximum))
        . map(_.message.contains("a pattern of bits is not a number"))
      . assert(_ == List(true))

      test(m"Patterns of bits are not converted to numbers"):
        demilitarize:
          val patterns: Array[B8]^{} = Array.tabulate(8)(index => index.toByte.bits)
          patterns.simd(x => x.int.total)
        . map(_.message.contains("a pattern of bits is not a number"))
      . assert(_ == List(true))

      test(m"Patterns of bits have no index"):
        demilitarize:
          val patterns: Array[B8]^{} = Array.tabulate(8)(index => index.toByte.bits)
          patterns.simd(x => (x == x.index).count)
        . map(_.message.contains("a pattern of bits is not a number"))
      . assert(_ == List(true))

      test(m"A lane is shifted by a number written in the loop, within its width"):
        demilitarize:
          val places: Int = 3
          data(1, 8).simd(byte => ((byte << 9) == 0).count)
          data(1, 8).simd(byte => ((byte << places) == 0).count)
        . map(_.message.contains("from nought to 7"))
      . assert(_ == List(true, true))

      test(m"The bitmap of a source which arrives in parts is not made"):
        demilitarize:
          cursor(1, 8, 4).simd(byte => (byte == 0).bitmap)
        . map(_.message.contains("cannot be made into an array"))
      . assert(_ == List(true))

      test(m"Only bytes are looked up in a table"):
        demilitarize:
          val ints: Array[Int]^{} = Array.tabulate(8)(index => index)
          ints.simd(x => x.lookup(ints).total)
        . map(_.message.contains("only lanes of bytes are looked up"))
      . assert(_ == List(true))

      test(m"Patterns of bits have no running total"):
        demilitarize:
          val patterns: Array[B8]^{} = Array.tabulate(8)(index => index.toByte.bits)
          patterns.simd(x => (x.totals == 0).count)
        . map(_.message.contains("a pattern of bits is not a number"))
      . assert(_ == List(true))

      test(m"A running total of doubles needs the permit which their total does"):
        demilitarize:
          val doubles: Array[Double]^{} = Array.tabulate(8)(index => index.toDouble)
          doubles.simd(x => (x.totals > 10.0).count)
        . map(_.message.contains("permitReassociation"))
      . assert(_ == List(true))

      test(m"A collection which is taken in groups is not read as a whole"):
        demilitarize:
          data(1, 8).simd(byte => (byte.every(2) + byte).total)
        . map(_.message.contains("is taken in groups of 2"))
      . assert(_ == List(true))

      test(m"A collection which is taken in groups is not stored into as a whole"):
        demilitarize:
          val bytes: Array[Byte]^ = fresh(1, 8)
          bytes.simd(byte => byte() = byte.every(2))
        . map(_.message.contains("is taken in groups of 2"))
      . assert(_ == List(true))

      test(m"A collection is taken in groups of one size"):
        demilitarize:
          data(1, 8).simd(byte => (byte.every(2) + byte.every(3)).total)
        . map(_.message.contains("groups of one size"))
      . assert(_ == List(true))

      test(m"The size of a group and a place in it are written in the loop"):
        demilitarize:
          val size: Int = 2
          data(1, 8).simd(byte => byte.every(size).total)
          data(1, 8).simd(byte => byte.every(9).total)
          data(1, 8).simd(byte => byte.every(2, 2).total)
        . map(_.message.contains("written in the loop"))
      . assert(_ == List(true, true, true))

      test(m"Only bytes are taken as elements of another type"):
        demilitarize:
          val ints: Array[Int]^{} = Array.tabulate(8)(index => index)
          ints.simd(_.littleEndian[Long].total)
          data(1, 8).simd(_.littleEndian[Byte].total)
        . map(_.message.contains("which has more than one"))
      . assert(_ == List(true, true))

      test(m"A collection is not stored into both as bytes and as elements"):
        demilitarize:
          val bytes: Array[Byte]^ = fresh(1, 8)

          bytes.simd: byte =>
            byte.littleEndian[Short]() = 1
            byte.every(2, 1)() = 0
        . map(_.message.contains("and not as both in one loop"))
      . assert(_ == List(true))

      test(m"The bytes of a source which arrives in parts are not taken as elements"):
        demilitarize:
          cursor(1, 8, 4).simd(_.littleEndian[Int].total)
        . map(_.message.contains("cannot be taken in groups"))
      . assert(_ == List(true))

      test(m"A loop which reads the neighbors of an offheap's bytes stores into nothing"):
        demilitarize:
          val view: Offheap = Offheap(data(1, 8))
          val bytes: Array[Byte]^ = fresh(1, 8)
          view.simd(left => bytes.simd(right => right() = left.earlier(1)))
        . map(_.message.contains("stores into nothing"))
      . assert(_ == List(true))

      test(m"An offheap which is not a holding is not stored into"):
        demilitarize:
          val view: Offheap = Offheap(data(1, 8))
          view.simd(byte => byte() = 0)
        . map(_.message.contains("is stored into"))
      . assert(_ == List(true))

      test(m"A source which arrives in parts is not taken in groups"):
        demilitarize:
          cursor(1, 8, 4).simd(byte => byte.every(2).total)
        . map(_.message.contains("cannot be taken in groups"))
      . assert(_ == List(true))

      test(m"The lambda of a duct cannot take its elements in groups"):
        demilitarize:
          Duct.simd[Byte](byte => byte.every(2))
        . map(_.message.contains("cannot take its elements in groups"))
      . assert(_ == List(true))

      test(m"The lambda of a duct cannot keep a running total"):
        demilitarize:
          Duct.simd[Byte](byte => byte.totals)
        . map(_.message.contains("cannot keep a running total"))
      . assert(_ == List(true))

      test(m"The lambda of a duct cannot use the index"):
        demilitarize:
          Duct.simd[Byte](byte => byte + byte.index)
        . map(_.message.contains("cannot use the position of an element"))
      . assert(_ == List(true))

      test(m"The lambda of a duct must give a lane"):
        demilitarize:
          Duct.simd[Byte](byte => (byte == 0).count)
        . map(_.message.contains("Lane"))
        . to[Set]
      . assert(_ == Set(true))

      test(m"A sum of floats is refused without the permit"):
        demilitarize:
          val floats: Array[Float]^{} = Array.tabulate(8)(_.toFloat)
          floats.simd(_.total)
        . map(_.message.contains("permitReassociation"))
      . assert(_ == List(true))

      test(m"The lanes of one loop are all of the same type"):
        demilitarize:
          val ints: Array[Int]^{} = Array.tabulate(8)(index => index)
          val longs: Array[Long]^{} = Array.tabulate(8)(_.toLong)
          ints.simd(x => longs.simd(y => (x.maximum, y.maximum)))
        . map(_.message.contains("must all be of the same type"))
      . assert(_ == List(true))

      test(m"Lanes of ints are not divided"):
        demilitarize:
          val ints: Array[Int]^{} = Array.tabulate(8)(index => index)
          ints.simd(x => (x/2).maximum)
        . map(_.message.contains("only lanes of floats and doubles can be divided"))
      . assert(_ == List(true))

      test(m"Lanes of doubles have no bitwise operations"):
        demilitarize:
          val doubles: Array[Double]^{} = Array.tabulate(8)(_.toDouble)
          doubles.simd(x => (x & 1).maximum)
        . map(_.message.contains("have no bitwise operations"))
      . assert(_ == List(true))

      test(m"A lane of ints cannot hold a number with a fraction"):
        demilitarize:
          val ints: Array[Int]^{} = Array.tabulate(8)(index => index)
          ints.simd(x => (x == 1.5).count)
        . map(_.message.contains("cannot hold a number with a fraction"))
      . assert(_ == List(true))

      test(m"A filtered lane is not an operand"):
        demilitarize:
          data(1, 8).simd(byte => (byte.filter(byte > 0) + 1).total)
        . map(_.message.contains("can only be reduced, swept or stored"))
      . assert(_ == List(true))

      test(m"A frozen collection cannot be stored into"):
        demilitarize:
          data(1, 8).simd(byte => byte() = byte*2)
        . map(_.message.contains("is an exclusive capture set"))
        . filter(_ == true)
        . to[Set]
      . assert(_ == Set(true))

// The same loops for each backend. A loop is compiled for the backend which is in scope where
// it is written, so each of these is a different compilation of the same lambdas: a count, a
// search, a reduction, a filtered sweep, a conditional store, a loop over a cursor, and a duct.
object Backends:
  import Tests.{cursor, data, earliest, expected, extreme, fresh, tally}

  type Results =
    ( Int, Optional[Ordinal], Optional[Byte], List[Byte], List[Byte], Int, List[Byte],
      List[Ordinal], Int, Int, List[Byte] )

  private def one(index: Int): Byte = Tests.element(1)(index)

  def reference(size: Int): Results =
    ( tally(size)(one(_) > 40),
      earliest(size)(one(_) == 100),
      extreme(size)(_.max(_))(one(_)),
      expected(size)(one(_)).filter(_ > 20),
      expected(size)(index => if one(index) < 0 then -one(index) else one(index)),
      tally(size)(one(_) > 40),
      expected(size)(one(_) ^ 0x5a),
      Tests.places(size)(one(_) > 100),
      tally(size)(index => one(index) > (if index + 3 < size then one(index + 3) else 0)),
      Tests.sum(size)(one(_).toInt),
      expected(size)(one(_)*300 + 7) )

  def sequential(size: Int, part: Int): Results =
    import simdBackends.soundnessSimd

    val bytes: Data = data(1, size)
    val copy: Array[Byte]^ = fresh(1, size)
    copy.simd(byte => if byte < 0 then byte() = -byte)
    val stored: Data = Array.freeze(copy)
    val kept: Data = bytes.simd(byte => byte.filter(byte > 20).sweep)
    val output: Data = Duct.feed(bytes, Duct.simd[Byte](byte => byte ^ 0x5a))
    val found: Array[Ordinal]^{} = bytes.simd(byte => (byte > 100).positions)
    val narrow: Array[Byte]^ = fresh(1, size)
    bytes.simd(byte => narrow.simd(low => low() = (byte.int*300 + 7).byte))
    val narrowed: Data = Array.freeze(narrow)

    ( bytes.simd(byte => (byte > 40).count),
      bytes.simd(byte => (byte == 100).first),
      bytes.simd(_.maximum),
      kept.to[List],
      stored.to[List],
      cursor(1, size, part).simd(byte => (byte > 40).count),
      output.to[List],
      found.to[List],
      bytes.simd(byte => (byte > byte.later(3)).count),
      bytes.simd(byte => byte.int.total),
      narrowed.to[List] )

  def adaptive(size: Int, part: Int): Results =
    import simdBackends.adaptiveSimd

    val bytes: Data = data(1, size)
    val copy: Array[Byte]^ = fresh(1, size)
    copy.simd(byte => if byte < 0 then byte() = -byte)
    val stored: Data = Array.freeze(copy)
    val kept: Data = bytes.simd(byte => byte.filter(byte > 20).sweep)
    val output: Data = Duct.feed(bytes, Duct.simd[Byte](byte => byte ^ 0x5a))
    val found: Array[Ordinal]^{} = bytes.simd(byte => (byte > 100).positions)
    val narrow: Array[Byte]^ = fresh(1, size)
    bytes.simd(byte => narrow.simd(low => low() = (byte.int*300 + 7).byte))
    val narrowed: Data = Array.freeze(narrow)

    ( bytes.simd(byte => (byte > 40).count),
      bytes.simd(byte => (byte == 100).first),
      bytes.simd(_.maximum),
      kept.to[List],
      stored.to[List],
      cursor(1, size, part).simd(byte => (byte > 40).count),
      output.to[List],
      found.to[List],
      bytes.simd(byte => (byte > byte.later(3)).count),
      bytes.simd(byte => byte.int.total),
      narrowed.to[List] )

  def vector(size: Int, part: Int): Results =
    import simdBackends.jdkIncubatorVector

    val bytes: Data = data(1, size)
    val copy: Array[Byte]^ = fresh(1, size)
    copy.simd(byte => if byte < 0 then byte() = -byte)
    val stored: Data = Array.freeze(copy)
    val kept: Data = bytes.simd(byte => byte.filter(byte > 20).sweep)
    val output: Data = Duct.feed(bytes, Duct.simd[Byte](byte => byte ^ 0x5a))
    val found: Array[Ordinal]^{} = bytes.simd(byte => (byte > 100).positions)
    val narrow: Array[Byte]^ = fresh(1, size)
    bytes.simd(byte => narrow.simd(low => low() = (byte.int*300 + 7).byte))
    val narrowed: Data = Array.freeze(narrow)

    ( bytes.simd(byte => (byte > 40).count),
      bytes.simd(byte => (byte == 100).first),
      bytes.simd(_.maximum),
      kept.to[List],
      stored.to[List],
      cursor(1, size, part).simd(byte => (byte > 40).count),
      output.to[List],
      found.to[List],
      bytes.simd(byte => (byte > byte.later(3)).count),
      bytes.simd(byte => byte.int.total),
      narrowed.to[List] )

// Filtered sweeps of every kind of element but a byte, which `Backends` has, under each backend:
// a vector's kept lanes are brought together by a shuffle looked up for its mask where there is
// one for it, and each kind of vector has shuffles of its own.
object Sweeps:
  def sequential(size: Int): Boolean =
    import simdBackends.soundnessSimd

    def number(index: Int): Int = (index*7919)%1000 - 300
    val all: List[Int] = Array.tabulate(size)(number(_)).to[List]
    val shorts: Array[Short]^{} = Array.tabulate(size)(number(_).toShort)
    val ints: Array[Int]^{} = Array.tabulate(size)(number(_))
    val longs: Array[Long]^{} = Array.tabulate(size)(number(_).toLong)
    val floats: Array[Float]^{} = Array.tabulate(size)(number(_).toFloat)
    val doubles: Array[Double]^{} = Array.tabulate(size)(number(_).toDouble)

    shorts.simd(x => x.filter(x > 100).sweep).to[List] == all.filter(_ > 100).map(_.toShort) &&
      ints.simd(x => x.filter(x > 100).sweep).to[List] == all.filter(_ > 100) &&
      ints.simd(x => x.filter(x < -200).sweep).to[List] == all.filter(_ < -200) &&
      ints.simd(x => (x*3).filter(x < 600).sweep).to[List] == all.filter(_ < 600).map(_*3) &&
      longs.simd(x => x.filter(x > 100L).sweep).to[List] == all.filter(_ > 100).map(_.toLong) &&
      floats.simd(x => x.filter(x > 100.0f).sweep).to[List]
      == all.filter(_ > 100).map(_.toFloat) &&
      doubles.simd(x => x.filter(x > 100.0).sweep).to[List]
      == all.filter(_ > 100).map(_.toDouble)

  def adaptive(size: Int): Boolean =
    import simdBackends.adaptiveSimd

    def number(index: Int): Int = (index*7919)%1000 - 300
    val all: List[Int] = Array.tabulate(size)(number(_)).to[List]
    val shorts: Array[Short]^{} = Array.tabulate(size)(number(_).toShort)
    val ints: Array[Int]^{} = Array.tabulate(size)(number(_))
    val longs: Array[Long]^{} = Array.tabulate(size)(number(_).toLong)
    val floats: Array[Float]^{} = Array.tabulate(size)(number(_).toFloat)
    val doubles: Array[Double]^{} = Array.tabulate(size)(number(_).toDouble)

    shorts.simd(x => x.filter(x > 100).sweep).to[List] == all.filter(_ > 100).map(_.toShort) &&
      ints.simd(x => x.filter(x > 100).sweep).to[List] == all.filter(_ > 100) &&
      ints.simd(x => x.filter(x < -200).sweep).to[List] == all.filter(_ < -200) &&
      ints.simd(x => (x*3).filter(x < 600).sweep).to[List] == all.filter(_ < 600).map(_*3) &&
      longs.simd(x => x.filter(x > 100L).sweep).to[List] == all.filter(_ > 100).map(_.toLong) &&
      floats.simd(x => x.filter(x > 100.0f).sweep).to[List]
      == all.filter(_ > 100).map(_.toFloat) &&
      doubles.simd(x => x.filter(x > 100.0).sweep).to[List]
      == all.filter(_ > 100).map(_.toDouble)

  def vector(size: Int): Boolean =
    import simdBackends.jdkIncubatorVector

    def number(index: Int): Int = (index*7919)%1000 - 300
    val all: List[Int] = Array.tabulate(size)(number(_)).to[List]
    val shorts: Array[Short]^{} = Array.tabulate(size)(number(_).toShort)
    val ints: Array[Int]^{} = Array.tabulate(size)(number(_))
    val longs: Array[Long]^{} = Array.tabulate(size)(number(_).toLong)
    val floats: Array[Float]^{} = Array.tabulate(size)(number(_).toFloat)
    val doubles: Array[Double]^{} = Array.tabulate(size)(number(_).toDouble)

    shorts.simd(x => x.filter(x > 100).sweep).to[List] == all.filter(_ > 100).map(_.toShort) &&
      ints.simd(x => x.filter(x > 100).sweep).to[List] == all.filter(_ > 100) &&
      ints.simd(x => x.filter(x < -200).sweep).to[List] == all.filter(_ < -200) &&
      ints.simd(x => (x*3).filter(x < 600).sweep).to[List] == all.filter(_ < 600).map(_*3) &&
      longs.simd(x => x.filter(x > 100L).sweep).to[List] == all.filter(_ > 100).map(_.toLong) &&
      floats.simd(x => x.filter(x > 100.0f).sweep).to[List]
      == all.filter(_ > 100).map(_.toFloat) &&
      doubles.simd(x => x.filter(x > 100.0).sweep).to[List]
      == all.filter(_ > 100).map(_.toDouble)

// A holding under the backend which takes one element at a time.
object Segments:
  import simdBackends.soundnessSimd

  def sequential(holding: Holding): Int =
    val total: Int = holding.simd(_.littleEndian[Short].int.total)
    holding.simd(byte => byte() = byte ^ 0x5a)
    total

// A holding over a segment of memory outside the heap, which gives that memory: what a file
// mapped into memory is, without the file.
class Outside(segment: java.lang.foreign.MemorySegment) extends Holding:
  import java.lang.foreign.ValueLayout

  private val order = java.nio.ByteOrder.LITTLE_ENDIAN.nn
  private val byte = ValueLayout.JAVA_BYTE.nn
  private val short = ValueLayout.JAVA_SHORT_UNALIGNED.nn.withOrder(order).nn
  private val int = ValueLayout.JAVA_INT_UNALIGNED.nn.withOrder(order).nn
  private val long = ValueLayout.JAVA_LONG_UNALIGNED.nn.withOrder(order).nn

  def size: Long = segment.byteSize()

  override def memory: Optional[zephyrine.Segment] = segment

  def u8(offset: Long): Int = segment.get(byte, offset) & 0xff
  def u16(offset: Long): Int = segment.get(short, offset) & 0xffff
  def u32(offset: Long): Long = segment.get(int, offset) & 0xffffffffL
  def u64(offset: Long): Long = segment.get(long, offset)
  def i32(offset: Long): Int = segment.get(int, offset)
  def slice(offset: Long, length: Long): Offheap = Outside(segment.asSlice(offset, length).nn)
  def read(offset: Long, length: Int): Data = Array.tabulate(length)(index => u8(offset + index).toByte)
  def same(offset: Long, data: Data): Boolean = read(offset, data.length).to[List] == data.to[List]
  def compare(offset: Long, length: Long, data: Data): Int = 0
  def set8(offset: Long, value: Int): Unit = segment.set(byte, offset, value.toByte)
  def set16(offset: Long, value: Int): Unit = segment.set(short, offset, value.toShort)
  def set32(offset: Long, value: Long): Unit = segment.set(int, offset, value.toInt)
  def set64(offset: Long, value: Long): Unit = segment.set(long, offset, value)
  def write(offset: Long, data: Data): Unit = ()
  def zero(offset: Long, length: Long): Unit = ()
  def move(from: Long, to: Long, length: Long): Unit = ()
  def expand(size: Long): Unit = ()
  def flush(): Unit = ()

// Running totals, which the backend which adapts keeps one element at a time: only a loop
// compiled for the Vector API keeps them a vector at a time, and it is not linked on a JVM
// which has none.
object Carried:
  import simdBackends.jdkIncubatorVector
  import simdPermits.permitReassociation

  def reading(index: Int): Int = (index*7919)%1000 - 300

  type Results = (List[Int], List[Byte], Optional[Ordinal], List[Long], List[Double], Int)

  def reference(size: Int): Results =
    def total(index: Int): Int = Tests.sum(index + 1)(reading(_))

    ( Array.tabulate(size)(total(_)).to[List],
      Array.tabulate(size)(index => Tests.sum(index + 1)(Tests.element(1)(_)).toByte).to[List],
      Tests.earliest(size)(index => Tests.sum(index + 1)(reading(_).abs) > 5000),
      Array.tabulate(size)(index => total(index).toLong << 33).to[List],
      Array.tabulate(size)(index => total(index).toDouble).to[List],
      Tests.tally(size)(index => Tests.sum(index + 1)(Tests.element(1)(_)).toByte == 0) )

  def vector(size: Int, part: Int): Results =
    val ints: Array[Int]^{} = Array.tabulate(size)(reading(_))
    val longs: Array[Long]^{} = Array.tabulate(size)(index => reading(index).toLong << 33)
    val doubles: Array[Double]^{} = Array.tabulate(size)(index => reading(index).toDouble)

    ( ints.simd(_.totals.sweep).to[List],
      Tests.data(1, size).simd(_.totals.sweep).to[List],
      ints.simd(x => ((if x < 0 then -x else x).totals > 5000).first),
      longs.simd(_.totals.sweep).to[List],
      doubles.simd(_.totals.sweep).to[List],
      Tests.cursor(1, size, part).simd(byte => (byte.totals == 0).count) )

// A collection which a loop can read, and cannot store into: it is `Vectorizable`, and has no
// `Updatable`.
case class Folio(data: Data)

object Folio:
  given vectorizable: Folio is Vectorizable.Contiguous:
    type Operand = Byte

    def lend[result](folio: Folio^{scala.caps.any.rd})
      ( lambda: (scala.Array[Byte], Int, Int) => result )
    :   result =

      Vectorizable.primitives[Byte].lend[result](folio.data)(lambda)

// A loop where no backend has been imported: what the compiler says of it.
object Ungated:
  def refusals: List[Subcompiler.Diagnostic] =
    demilitarize:
      Tests.data(1, 8).simd(byte => (byte == 0).count)
