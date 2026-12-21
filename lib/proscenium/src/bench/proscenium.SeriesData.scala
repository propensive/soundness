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

import scala.collection.immutable as sci
import scala.collection.mutable as scm

// The elements, and three sequences of them, for one size: a `Series` whose leaves are arrays
// of `Int`, a `Series` of the same integers boxed, which is what code that knows its elements
// only as a type parameter makes, and the standard library's `Vector`. Every operation is a
// method for each of the three, giving a number which says what it did, so that the suite can
// check that they agree before it times them.
final class SeriesData(val size: Int):
  private given boxes: Series.Shape[Int] = Series.Shape.boxed[Int]

  val values: Array[Int]^{} = Array.tabulate(size) { index => index*7919 + 13 }

  // The positions shuffled, to be read in that order: one after another is what a prefetcher
  // follows, and a real workload does not always offer.
  val sought: Array[Int]^{} =
    val shuffled: Array[Int]^ = Array.allocate[Int](size)
    val random = new java.util.Random(2718281828L)
    var index = 0

    // Bounded by the size.
    while index < size do
      shuffled(index) = index
      index += 1

    // Bounded by the size: Fisher and Yates' shuffle.
    while index > 1 do
      val other = random.nextInt(index)
      index -= 1
      val held = shuffled(index)
      shuffled(index) = shuffled(other)
      shuffled(other) = held

    Array.freeze(shuffled)

  // Built through each one's own builder.
  def buildUnboxed(): Series[Int] =
    Series.build[Int] { sequence =>
      var index = 0

      // Bounded by the size.
      while index < size do
        sequence.add(values(index))
        index += 1
    } (using Series.Shape.ints)

  // A series of references is built of them, as the standard library's builder is given
  // its numbers in their boxes.
  def buildBoxed(): Series[Int] =
    Universal.cast[Series[Int]]:
      Series.build[java.lang.Integer]: sequence =>
        var index = 0

        // Bounded by the size.
        while index < size do
          sequence.add(java.lang.Integer.valueOf(values(index)).nn)
          index += 1

  def buildStdlib(): sci.Vector[Int] =
    val builder = sci.Vector.newBuilder[Int]
    var index = 0

    // Bounded by the size.
    while index < size do
      builder.addOne(values(index))
      index += 1

    builder.result()

  val unboxed: Series[Int] = buildUnboxed()
  val boxed: Series[Int] = buildBoxed()
  val stdlib: sci.Vector[Int] = buildStdlib()

  // Equal to the three above, and not the same objects, so that a comparison of references
  // settles nothing.
  val unboxed2: Series[Int] = buildUnboxed()
  val boxed2: Series[Int] = buildBoxed()
  val stdlib2: sci.Vector[Int] = buildStdlib()

  def builtUnboxed(): Long = Series.size(buildUnboxed())
  def builtBoxed(): Long = Series.size(buildBoxed())
  def builtStdlib(): Long = buildStdlib().length

  // Grown one element at a time, each step a new immutable value.
  def append(start: Series[Int]): Series[Int] =
    var series = start
    var index = 0

    // Bounded by the size.
    while index < size do
      series = Series.append(series, values(index))
      index += 1

    series

  def appendUnboxed(): Long = Series.size(append(Series.empty[Int](using Series.Shape.ints)))
  def appendBoxed(): Long = Series.size(append(Series.empty[Int]))

  def appendStdlib(): Long =
    var vector = sci.Vector.empty[Int]
    var index = 0

    // Bounded by the size.
    while index < size do
      vector = vector :+ values(index)
      index += 1

    vector.length

  def prepend(start: Series[Int]): Series[Int] =
    var series = start
    var index = 0

    // Bounded by the size.
    while index < size do
      series = Series.prepend(series, values(index))
      index += 1

    series

  def prependUnboxed(): Long = Series.size(prepend(Series.empty[Int](using Series.Shape.ints)))
  def prependBoxed(): Long = Series.size(prepend(Series.empty[Int]))

  def prependStdlib(): Long =
    var vector = sci.Vector.empty[Int]
    var index = 0

    // Bounded by the size.
    while index < size do
      vector = values(index) +: vector
      index += 1

    vector.length

  // The sum of what `read` gives at each of `count` positions. It is expanded where it is
  // used, so that each arm is a loop of its own, compiled for the one collection it reads:
  // a loop shared between them would be compiled for all of them at once, and would time
  // the sharing.
  private inline def summed(count: Int)(inline read: Int => Int): Long =
    var total = 0L
    var index = 0

    // Bounded by the count.
    while index < count do
      total += read(index)
      index += 1

    total

  // A series of references is read as one, as the standard library's vector is, and the
  // number taken out of its box by the reader.
  private def references(series: Series[Int]): Series[java.lang.Integer] =
    Universal.cast[Series[java.lang.Integer]](series)

  // Every position read, one after another.

  def scanUnboxed(): Long =
    val series = unboxed
    summed(size)(Series.at(series, _))

  def scanBoxed(): Long =
    val series = references(boxed)
    summed(size)(Series.at(series, _).intValue)

  def scanStdlib(): Long =
    val vector = stdlib
    summed(size)(vector(_))

  // Every position read, in the shuffled order.
  def seekUnboxed(): Long =
    val series = unboxed
    summed(size) { index => Series.at(series, sought(index)) }

  def seekBoxed(): Long =
    val series = references(boxed)
    summed(size) { index => Series.at(series, sought(index)).intValue }

  def seekStdlib(): Long =
    val vector = stdlib
    summed(size) { index => vector(sought(index)) }

  val frontedUnboxed: Series[Int] = prepend(Series.empty[Int](using Series.Shape.ints))
  val frontedBoxed: Series[Int] = prepend(Series.empty[Int])

  val frontedStdlib: sci.Vector[Int] =
    var vector = sci.Vector.empty[Int]
    var index = 0

    // Bounded by the size.
    while index < size do
      vector = values(index) +: vector
      index += 1

    vector

  def seekFrontedUnboxed(): Long =
    val series = frontedUnboxed
    val length = Series.size(series)
    summed(size) { index => Series.at(series, sought(index)%length) }

  def seekFrontedBoxed(): Long =
    val series = references(frontedBoxed)
    val length = Series.size(series)
    summed(size) { index => Series.at(series, sought(index)%length).intValue }

  def seekFrontedStdlib(): Long =
    val vector = frontedStdlib
    val length = vector.length
    summed(size) { index => vector(sought(index)%length) }

  val middleUnboxed: Series[Int] = Series.slice(unboxed, size/4, size - size/4)
  val middleBoxed: Series[Int] = Series.slice(boxed, size/4, size - size/4)
  val middleStdlib: sci.Vector[Int] = stdlib.slice(size/4, size - size/4)

  def seekMiddleUnboxed(): Long =
    val series = middleUnboxed
    val length = Series.size(series)
    summed(size) { index => Series.at(series, sought(index)%length) }

  def seekMiddleBoxed(): Long =
    val series = references(middleBoxed)
    val length = Series.size(series)
    summed(size) { index => Series.at(series, sought(index)%length).intValue }

  def seekMiddleStdlib(): Long =
    val vector = middleStdlib
    val length = vector.length
    summed(size) { index => vector(sought(index)%length) }

  val joinedUnboxed: Series[Int] =
    Series.concat(Series.slice(unboxed, 0, size/2), Series.slice(unboxed, size/2, size))

  val joinedBoxed: Series[Int] =
    Series.concat(Series.slice(boxed, 0, size/2), Series.slice(boxed, size/2, size))

  val joinedStdlib: sci.Vector[Int] = stdlib.slice(0, size/2) ++ stdlib.slice(size/2, size)

  def seekJoinedUnboxed(): Long =
    val series = joinedUnboxed
    val length = Series.size(series)
    summed(size) { index => Series.at(series, sought(index)%length) }

  def seekJoinedBoxed(): Long =
    val series = references(joinedBoxed)
    val length = Series.size(series)
    summed(size) { index => Series.at(series, sought(index)%length).intValue }

  def seekJoinedStdlib(): Long =
    val vector = joinedStdlib
    val length = vector.length
    summed(size) { index => vector(sought(index)%length) }

  // One position in sixteen given a new element, each a new immutable value, and then read.
  def defineUnboxed(): Long =
    var series = unboxed
    var index = 0

    // Bounded by the size.
    while index < size do
      series = Series.define(series, sought(index), index)
      index += 16

    val result = series
    summed(size/16) { index => Series.at(result, sought(index*16)) }

  def defineBoxed(): Long =
    var series = references(boxed)
    var index = 0

    // Bounded by the size.
    while index < size do
      series = Series.define(series, sought(index), index)
      index += 16

    val result = series
    summed(size/16) { index => Series.at(result, sought(index*16)).intValue }

  def defineStdlib(): Long =
    var vector = stdlib
    var index = 0

    // Bounded by the size.
    while index < size do
      vector = vector.updated(sought(index), index)
      index += 16

    val result = vector
    summed(size/16) { index => result(sought(index*16)) }

  // Every element handed to a function.
  def each(series: Series[Int]): Long =
    var total = 0L
    Series.visit(series) { element => total += element }
    total

  def eachUnboxed(): Long = each(unboxed)
  def eachBoxed(): Long = each(boxed)

  def eachStdlib(): Long =
    var total = 0L
    stdlib.foreach { element => total += element }
    total

  // Every element drawn from an iterator.
  def iterate(series: Series[Int]): Long =
    val iterator = Series.iterator(series)
    var total = 0L

    // Terminated by the iterator's end.
    while iterator.hasNext do total += iterator.next()
    total

  def iterateUnboxed(): Long = iterate(unboxed)
  def iterateBoxed(): Long = iterate(boxed)

  def iterateStdlib(): Long =
    val iterator = stdlib.iterator
    var total = 0L

    // Terminated by the iterator's end.
    while iterator.hasNext do total += iterator.next()
    total

  // A series of the same length, of each element changed.
  def mapUnboxed(): Long =
    Series.size(Series.map[Int, Int](unboxed, _ + 1)(using Series.Shape.ints))

  def mapBoxed(): Long = Series.size(Series.map[Int, Int](boxed, _ + 1))
  def mapStdlib(): Long = stdlib.map(_ + 1).length

  // Two series of the same size joined.
  def joinUnboxed(): Long = Series.size(Series.concat(unboxed, unboxed2))
  def joinBoxed(): Long = Series.size(Series.concat(boxed, boxed2))
  def joinStdlib(): Long = (stdlib ++ stdlib2).length

  // A few elements joined to the end of the series.
  val fewUnboxed: Series[Int] = Series.slice(unboxed, 0, 5)
  val fewBoxed: Series[Int] = Series.slice(boxed, 0, 5)
  val fewStdlib: sci.Vector[Int] = stdlib.slice(0, 5)

  def extendUnboxed(): Long = Series.size(Series.concat(unboxed, fewUnboxed))
  def extendBoxed(): Long = Series.size(Series.concat(boxed, fewBoxed))
  def extendStdlib(): Long = (stdlib ++ fewStdlib).length

  // An element put into the middle of the series, by taking it apart and joining it.
  def insert(series: Series[Int], one: Series[Int]): Long =
    val half = size/2

    Series.size:
      Series.concat(Series.concat(Series.slice(series, 0, half), one), Series.drop(series, half))

  val oneUnboxed: Series[Int] = Series.slice(unboxed, 0, 1)
  val oneBoxed: Series[Int] = Series.slice(boxed, 0, 1)

  def insertUnboxed(): Long = insert(unboxed, oneUnboxed)
  def insertBoxed(): Long = insert(boxed, oneBoxed)

  def insertStdlib(): Long =
    val half = size/2
    stdlib.patch(half, sci.List(13), 0).length

  // The middle half of the series.
  def slice(series: Series[Int]): Long =
    val part = Series.slice(series, size/4, size - size/4)
    Series.size(part) + Series.at(part, 0)

  def sliceUnboxed(): Long = slice(unboxed)
  def sliceBoxed(): Long = slice(boxed)

  def sliceStdlib(): Long =
    val part = stdlib.slice(size/4, size - size/4)
    part.length + part(0)

  // The first element taken away until there is none: `tail`, as a list would be read.
  def tails(start: Series[Int]): Long =
    var series = start
    var total = 0L

    // Terminated by the series's end.
    while !Series.nil(series) do
      total += Series.head(series)
      series = Series.tail(series)

    total

  def tailsUnboxed(): Long = tails(unboxed)
  def tailsBoxed(): Long = tails(boxed)

  def tailsStdlib(): Long =
    var vector = stdlib
    var total = 0L

    // Terminated by the vector's end.
    while !vector.isEmpty do
      total += vector.head
      vector = vector.tail

    total

  // The last element taken away until there is none.
  def leads(start: Series[Int]): Long =
    var series = start
    var total = 0L

    // Terminated by the series's end.
    while !Series.nil(series) do
      total += Series.last(series)
      series = Series.lead(series)

    total

  def leadsUnboxed(): Long = leads(unboxed)
  def leadsBoxed(): Long = leads(boxed)

  def leadsStdlib(): Long =
    var vector = stdlib
    var total = 0L

    // Terminated by the vector's end.
    while !vector.isEmpty do
      total += vector.last
      vector = vector.init

    total

  // Whether the series has an element which it does not have: every element is compared.
  def hasUnboxed(): Long = if Series.has(unboxed, -1) then 1L else 0L
  def hasBoxed(): Long = if Series.has(boxed, -1) then 1L else 0L
  def hasStdlib(): Long = if stdlib.contains(-1) then 1L else 0L

  // Whether two series which are equal are so, and what one hashes to.
  def equalUnboxed(): Long = if Universal.equal(unboxed, unboxed2) then 1L else 0L
  def equalBoxed(): Long = if Universal.equal(boxed, boxed2) then 1L else 0L
  def equalStdlib(): Long = if Universal.equal(stdlib, stdlib2) then 1L else 0L

  def hashUnboxed(): Long = Universal.hash(unboxed)
  def hashBoxed(): Long = Universal.hash(boxed)
  def hashStdlib(): Long = Universal.hash(stdlib)

  // The series in the opposite order.
  def invertUnboxed(): Long = Series.at[Int](Series.invert(unboxed), 0)
  def invertBoxed(): Long = Series.at[Int](Series.invert(boxed), 0)
  def invertStdlib(): Long = stdlib.reverse(0)

  // The mutable form beside the standard library's buffer: filled, read at every position in
  // the shuffled order, and written at every position in that order.
  def fillSequence(): Sequence[Int]^ =
    val sequence = Sequence[Int]()(using Series.Shape.ints)
    var index = 0

    // Bounded by the size.
    while index < size do
      sequence.add(values(index))
      index += 1

    sequence

  def fillBuffer(): scm.ArrayBuffer[Int] =
    val buffer = new scm.ArrayBuffer[Int]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(values(index))
      index += 1

    buffer

  def filledSequence(): Long = fillSequence().size
  def filledBuffer(): Long = fillBuffer().length

  def writeSequence(): Long =
    val sequence = fillSequence()
    var index = 0

    // Bounded by the size.
    while index < size do
      sequence(sought(index)) = index
      index += 1

    var total = 0L
    index = 0

    // Bounded by the size.
    while index < size do
      total += sequence.read(sought(index))
      index += 1

    total

  def writeBuffer(): Long =
    val buffer = fillBuffer()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer(sought(index)) = index
      index += 1

    var total = 0L
    index = 0

    // Bounded by the size.
    while index < size do
      total += buffer(sought(index))
      index += 1

    total

  // What a growable buffer is used for besides filling it: taken from the end until it is
  // empty, emptied and filled again, copied out to an array, filled from one, and sorted.

  def popSequence(): Long =
    val sequence = fillSequence()
    var total = 0L

    // Bounded by the size.
    while sequence.size > 0 do total += sequence.pull()

    total

  def popBuffer(): Long =
    val buffer = fillBuffer()
    var total = 0L

    // Bounded by the size.
    while buffer.nonEmpty do total += buffer.remove(buffer.length - 1)

    total

  def refillSequence(): Long =
    val sequence = fillSequence()
    var round = 0

    // Four rounds.
    while round < 4 do
      sequence.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        sequence.add(values(index))
        index += 1

      round += 1

    sequence.size

  def refillBuffer(): Long =
    val buffer = fillBuffer()
    var round = 0

    // Four rounds.
    while round < 4 do
      buffer.clear()
      var index = 0

      // Bounded by the size.
      while index < size do
        buffer.addOne(values(index))
        index += 1

      round += 1

    buffer.length

  // Each is filled first, since a class which held one would be a capability itself: the
  // time of the row is the filling and the copying.
  def arraySequence(): Long =
    val array = fillSequence().array()
    array(0).toLong + array(size - 1) + array.length

  def arrayBuffer(): Long =
    val array = fillBuffer().toArray
    array(0).toLong + array(size - 1) + array.length

  def bulkSequence(): Long =
    val raw: scala.Array[Int]^ = new scala.Array[Int](size)
    val sequence = Sequence[Int]()(using Series.Shape.ints)
    sequence.extend(raw, 0, size)
    sequence.extend(raw, 0, size)
    sequence.size.toLong + sequence.read(size)

  def bulkBuffer(): Long =
    val raw: scala.Array[Int] = new scala.Array[Int](size)
    val buffer = new scm.ArrayBuffer[Int]()
    buffer.addAll(raw)
    buffer.addAll(raw)
    buffer.length.toLong + buffer(size)

  def sortSequence(): Long =
    val sequence = Sequence[Int]()(using Series.Shape.ints)
    var index = 0

    // Bounded by the size.
    while index < size do
      sequence.add(sought(index))
      index += 1

    sequence.rearrange { array => java.util.Arrays.sort(scala.Universal.cast[scala.Array[AnyRef | Null]](array)) }
    sequence.read(0).toLong + sequence.read(size - 1) + sequence.read(size/2)

  def sortBuffer(): Long =
    val buffer = new scm.ArrayBuffer[Int]()
    var index = 0

    // Bounded by the size.
    while index < size do
      buffer.addOne(sought(index))
      index += 1

    buffer.sortInPlace()
    buffer(0).toLong + buffer(size - 1) + buffer(size/2)

  // A series edited at one position in sixteen: thawed, written in place and frozen, beside a
  // vector updated as many times.
  def editSequence(): Long =
    val sequence = Series.thaw(unboxed)
    var index = 0

    // Bounded by the size.
    while index < size do
      sequence(sought(index)) = index
      index += 16

    val result = Series.freeze(sequence)
    summed(size/16) { index => Series.at(result, sought(index*16)) }

  // The names of the rows, and the three ways of each, for the suite and for a quick look.
  val rows: scala.List[(String, () -> Long, () -> Long, () -> Long)] = scala.List
    ( ("build", () => builtUnboxed(), () => builtBoxed(), () => builtStdlib()),
      ("append", () => appendUnboxed(), () => appendBoxed(), () => appendStdlib()),
      ("prepend", () => prependUnboxed(), () => prependBoxed(), () => prependStdlib()),
      ("scan", () => scanUnboxed(), () => scanBoxed(), () => scanStdlib()),
      ("seek", () => seekUnboxed(), () => seekBoxed(), () => seekStdlib()),
      ("fronted", () => seekFrontedUnboxed(), () => seekFrontedBoxed(), () => seekFrontedStdlib()),
      ("middle", () => seekMiddleUnboxed(), () => seekMiddleBoxed(), () => seekMiddleStdlib()),
      ("joined", () => seekJoinedUnboxed(), () => seekJoinedBoxed(), () => seekJoinedStdlib()),
      ("define", () => defineUnboxed(), () => defineBoxed(), () => defineStdlib()),
      ("each", () => eachUnboxed(), () => eachBoxed(), () => eachStdlib()),
      ("iterate", () => iterateUnboxed(), () => iterateBoxed(), () => iterateStdlib()),
      ("map", () => mapUnboxed(), () => mapBoxed(), () => mapStdlib()),
      ("join", () => joinUnboxed(), () => joinBoxed(), () => joinStdlib()),
      ("extend", () => extendUnboxed(), () => extendBoxed(), () => extendStdlib()),
      ("insert", () => insertUnboxed(), () => insertBoxed(), () => insertStdlib()),
      ("slice", () => sliceUnboxed(), () => sliceBoxed(), () => sliceStdlib()),
      ("tails", () => tailsUnboxed(), () => tailsBoxed(), () => tailsStdlib()),
      ("leads", () => leadsUnboxed(), () => leadsBoxed(), () => leadsStdlib()),
      ("has", () => hasUnboxed(), () => hasBoxed(), () => hasStdlib()),
      ("equal", () => equalUnboxed(), () => equalBoxed(), () => equalStdlib()),
      ("hash", () => hashUnboxed(), () => hashBoxed(), () => hashStdlib()),
      ("invert", () => invertUnboxed(), () => invertBoxed(), () => invertStdlib()),
      ("fill", () => filledSequence(), () => filledSequence(), () => filledBuffer()),
      ("write", () => writeSequence(), () => writeSequence(), () => writeBuffer()),
      ("edit", () => editSequence(), () => editSequence(), () => defineStdlib()),
      ("pop", () => popSequence(), () => popSequence(), () => popBuffer()),
      ("refill", () => refillSequence(), () => refillSequence(), () => refillBuffer()),
      ("array", () => arraySequence(), () => arraySequence(), () => arrayBuffer()),
      ("bulk", () => bulkSequence(), () => bulkSequence(), () => bulkBuffer()),
      ("sort", () => sortSequence(), () => sortSequence(), () => sortBuffer()) )

  // The rows whose three ways do not give the same number. A hash is left aside: a series
  // need not hash as a vector does, only as another series equal to it does.
  def unsound: scala.List[String] =
    rows.collect:
      case (name, unboxed, boxed, stdlib)
        if (if name == "hash" then unboxed() != boxed() else unboxed() != stdlib() || boxed() != stdlib()) =>

        name

// A quick look at every row, without the suite: the least time each way takes, of several
// trials, and how the two series stand to the vector.
object SeriesTiming:
  def least(body: () -> Long, budget: Long): Double =
    var sink = 0L
    var calls = 1
    var best = scala.Double.MaxValue
    val end = java.lang.System.nanoTime + budget

    // Terminated by the clock.
    while java.lang.System.nanoTime < end do
      val start = java.lang.System.nanoTime
      var call = 0

      // Bounded by the calls.
      while call < calls do
        sink += body()
        call += 1

      val taken = java.lang.System.nanoTime - start
      if taken < 2000000L then calls *= 2 else best = scala.math.min(best, taken.toDouble/calls)

    if sink == 42L then java.lang.System.out.nn.println("") // keeps `sink` alive
    best

  def main(arguments: scala.Array[String]): Unit =
    val sizes = if arguments.length > 0 then arguments(0).split(",").nn.map(_.nn.toInt).toList else scala.List(8, 32, 1024, 1 << 20)
    val only = if arguments.length > 1 then arguments(1) else ""
    val budget = (if arguments.length > 2 then arguments(2).toLong else 1500L)*1000000L

    sizes.foreach: size =>
      val data = new SeriesData(size)
      java.lang.System.out.nn.println("size "+size+" unsound "+data.unsound)

      data.rows.foreach: (name, unboxed, boxed, stdlib) =>
        if only == "" || only.split(",").nn.contains(name) then
          // Each warmed, in turn, before any is measured.
          least(unboxed, budget/3)
          least(boxed, budget/3)
          least(stdlib, budget/3)
          val base = least(stdlib, budget)
          val first = least(unboxed, budget)
          val second = least(boxed, budget)

          java.lang.System.out.nn.println
            ( java.lang.String.format("%-8s %12.1f ns  unboxed %12.1f (%5.2fx)  boxed %12.1f (%5.2fx)", name,
                base, first, first/base, second, second/base) )
