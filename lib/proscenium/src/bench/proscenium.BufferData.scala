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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package proscenium

import scala.collection.mutable as scm

// The buffer a parser keeps and fills again for every row or every array it reads, three ways:
// a `Buffer`, the standard library's `ArrayBuffer`, and an array with a count beside it,
// doubled when it is full, which is the least such a buffer can be. `FlatInts` and `FlatTexts`
// are that array, written out for each kind of element as a parser would write it.

final class FlatInts extends scala.caps.Mutable:
  private var store: scala.Array[Int]^ = new scala.Array[Int](16)
  private var count: Int = 0

  def size: Int = count

  update def add(value: Int): Unit =
    if count == store.length then
      val larger: scala.Array[Int]^ = new scala.Array[Int](count << 1)
      java.lang.System.arraycopy(store, 0, larger, 0, count)
      store = larger

    store(count) = value
    count += 1

  def read(index: Int): Int =
    if index < 0 || index >= count then throw new java.lang.IndexOutOfBoundsException(index)
    store(index)

  update def clear(): Unit =
    count = 0

  def array(): scala.Array[Int]^ =
    val exact: scala.Array[Int]^ = new scala.Array[Int](count)
    java.lang.System.arraycopy(store, 0, exact, 0, count)
    exact

final class FlatTexts extends scala.caps.Mutable:
  private var store: scala.Array[String | Null]^ = new scala.Array[String | Null](16)
  private var count: Int = 0

  def size: Int = count

  update def add(value: String): Unit =
    if count == store.length then
      val larger: scala.Array[String | Null]^ = new scala.Array[String | Null](count << 1)
      java.lang.System.arraycopy(store, 0, larger, 0, count)
      store = larger

    store(count) = value
    count += 1

  def read(index: Int): String =
    if index < 0 || index >= count then throw new java.lang.IndexOutOfBoundsException(index)
    store(index).nn

  update def clear(): Unit =
    // What it held is let go, as the other two let theirs go.
    var index = 0

    // Bounded by the count.
    while index < count do
      store(index) = null
      index += 1

    count = 0

  def array(): scala.Array[String | Null]^ =
    val exact: scala.Array[String | Null]^ = new scala.Array[String | Null](count)
    java.lang.System.arraycopy(store, 0, exact, 0, count)
    exact

// Each row is a method for each of the three, over integers and over strings, giving a number
// which says what it did, so that the suite can check that they agree before it times them. A
// class which held a buffer would be a capability itself, so each row makes its own: `fresh`
// is the making and one filling, and the others do their work sixteen times over so that the
// making is little of what is measured.
final class BufferData(val size: Int):
  val values: Array[Int]^{} = Array.tabulate(size) { index => index*7919 + 13 }

  val words: Array[String]^{} =
    Array.tabulate(size) { index => java.lang.Integer.toString(index*7919 + 13).nn }

  def freshIntsBuffer(): Long =
    val buffer = Buffer[Int]()(using Sequence.Shape.ints)
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(values(index))
      index += 1

    buffer.size.toLong + buffer.read(size - 1)

  def refillIntsBuffer(): Long =
    val buffer = Buffer[Int]()(using Sequence.Shape.ints)
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      buffer.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        buffer.add(values(index))
        index += 1

      round += 1

    buffer.size.toLong + buffer.read(size - 1)

  def readIntsBuffer(): Long =
    val buffer = Buffer[Int]()(using Sequence.Shape.ints)
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(values(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      index = 0

      // Bounded by the size.
      while index < size do
        total += buffer.read(index)
        index += 1

      round += 1

    total

  def copyIntsBuffer(): Long =
    val buffer = Buffer[Int]()(using Sequence.Shape.ints)
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(values(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      val array = buffer.array()
      total += array(size - 1) + array.length
      round += 1

    total

  def freshIntsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[Int]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(values(index))
      index += 1

    buffer.length.toLong + buffer.apply(size - 1)

  def refillIntsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[Int]()
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      buffer.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        buffer.addOne(values(index))
        index += 1

      round += 1

    buffer.length.toLong + buffer.apply(size - 1)

  def readIntsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[Int]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(values(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      index = 0

      // Bounded by the size.
      while index < size do
        total += buffer.apply(index)
        index += 1

      round += 1

    total

  def copyIntsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[Int]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(values(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      val array = buffer.toArray
      total += array(size - 1) + array.length
      round += 1

    total

  def freshIntsFlat(): Long =
    val buffer = new FlatInts()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(values(index))
      index += 1

    buffer.size.toLong + buffer.read(size - 1)

  def refillIntsFlat(): Long =
    val buffer = new FlatInts()
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      buffer.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        buffer.add(values(index))
        index += 1

      round += 1

    buffer.size.toLong + buffer.read(size - 1)

  def readIntsFlat(): Long =
    val buffer = new FlatInts()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(values(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      index = 0

      // Bounded by the size.
      while index < size do
        total += buffer.read(index)
        index += 1

      round += 1

    total

  def copyIntsFlat(): Long =
    val buffer = new FlatInts()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(values(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      val array = buffer.array()
      total += array(size - 1) + array.length
      round += 1

    total

  def freshTextsBuffer(): Long =
    val buffer = Buffer[String]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(words(index))
      index += 1

    buffer.size.toLong + Primitive.length(buffer.read(size - 1))

  def refillTextsBuffer(): Long =
    val buffer = Buffer[String]()
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      buffer.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        buffer.add(words(index))
        index += 1

      round += 1

    buffer.size.toLong + Primitive.length(buffer.read(size - 1))

  def readTextsBuffer(): Long =
    val buffer = Buffer[String]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(words(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      index = 0

      // Bounded by the size.
      while index < size do
        total += Primitive.length(buffer.read(index))
        index += 1

      round += 1

    total

  def copyTextsBuffer(): Long =
    val buffer = Buffer[String]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(words(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      val array = buffer.array()
      total += Primitive.length(array(size - 1).nn) + array.length
      round += 1

    total

  def freshTextsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[String]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(words(index))
      index += 1

    buffer.length.toLong + Primitive.length(buffer.apply(size - 1))

  def refillTextsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[String]()
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      buffer.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        buffer.addOne(words(index))
        index += 1

      round += 1

    buffer.length.toLong + Primitive.length(buffer.apply(size - 1))

  def readTextsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[String]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(words(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      index = 0

      // Bounded by the size.
      while index < size do
        total += Primitive.length(buffer.apply(index))
        index += 1

      round += 1

    total

  def copyTextsArrayBuffer(): Long =
    val buffer = new scm.ArrayBuffer[String]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(words(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      val array = buffer.toArray
      total += Primitive.length(array(size - 1).nn) + array.length
      round += 1

    total

  def freshTextsFlat(): Long =
    val buffer = new FlatTexts()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(words(index))
      index += 1

    buffer.size.toLong + Primitive.length(buffer.read(size - 1))

  def refillTextsFlat(): Long =
    val buffer = new FlatTexts()
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      buffer.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        buffer.add(words(index))
        index += 1

      round += 1

    buffer.size.toLong + Primitive.length(buffer.read(size - 1))

  def readTextsFlat(): Long =
    val buffer = new FlatTexts()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(words(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      index = 0

      // Bounded by the size.
      while index < size do
        total += Primitive.length(buffer.read(index))
        index += 1

      round += 1

    total

  def copyTextsFlat(): Long =
    val buffer = new FlatTexts()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.add(words(index))
      index += 1

    var total = 0L
    var round = 0

    // Sixteen rounds.
    while round < 16 do
      val array = buffer.array()
      total += Primitive.length(array(size - 1).nn) + array.length
      round += 1

    total

  def rows: scala.List[(String, () -> Long, () -> Long, () -> Long)] =
    scala.List
      ( ("ints.fresh", () => freshIntsBuffer(), () => freshIntsArrayBuffer(), () => freshIntsFlat()),
      ("ints.refill", () => refillIntsBuffer(), () => refillIntsArrayBuffer(), () => refillIntsFlat()),
      ("ints.read", () => readIntsBuffer(), () => readIntsArrayBuffer(), () => readIntsFlat()),
      ("ints.copy", () => copyIntsBuffer(), () => copyIntsArrayBuffer(), () => copyIntsFlat()),
      ("texts.fresh", () => freshTextsBuffer(), () => freshTextsArrayBuffer(), () => freshTextsFlat()),
      ("texts.refill", () => refillTextsBuffer(), () => refillTextsArrayBuffer(), () => refillTextsFlat()),
      ("texts.read", () => readTextsBuffer(), () => readTextsArrayBuffer(), () => readTextsFlat()),
      ("texts.copy", () => copyTextsBuffer(), () => copyTextsArrayBuffer(), () => copyTextsFlat()) )

  def unsound: scala.List[String] =
    rows.collect:
      case (name, buffer, standard, flat) if buffer() != standard() || flat() != standard() => name

// A quick look at every row, without the suite: the least time each way takes, of several
// trials, and how the buffer and the array stand to the standard library's.
object BufferTiming:
  def main(arguments: scala.Array[String]): Unit =
    val sizes =
      if arguments.length > 0
      then Primitive.split(arguments(0), ",").map(value => Integer.parseInt(value.nn)).toList
      else scala.List(8, 32, 1024)

    val budget =
      (if arguments.length > 1 then java.lang.Long.parseLong(arguments(1)) else 1500L)*1000000L

    val only = if arguments.length > 2 then arguments(2) else ""

    sizes.foreach: size =>
      val data = new BufferData(size)
      java.lang.System.out.nn.println("size "+size+" unsound "+data.unsound)

      data.rows.filter { row => only == "" || Primitive.split(only, ",").contains(row(0)) }.foreach:
        (name, buffer, standard, flat) =>

        // Each warmed, in turn, before any is measured.
        SequenceTiming.least(buffer, budget/3)
        SequenceTiming.least(standard, budget/3)
        SequenceTiming.least(flat, budget/3)
        val base = SequenceTiming.least(standard, budget)
        val first = SequenceTiming.least(buffer, budget)
        val second = SequenceTiming.least(flat, budget)

        java.lang.System.out.nn.println
          ( java.lang.String.format
              ( "%-13s standard %10.1f ns  buffer %10.1f (%5.2fx)  array %10.1f (%5.2fx)", name,
                base, first, first/base, second, second/base ) )
