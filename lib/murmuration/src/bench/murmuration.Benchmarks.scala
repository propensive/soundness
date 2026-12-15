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
package murmuration

import java.util as ju

import scala.collection.mutable as scm
import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import gossamer.*
import hypotenuse.*
import hellenism.*, classloaders.threadContextClassloader
import probably.*
import proscenium.*
import quantitative.*
import rudiments.*
import sedentary.*
import superlunary.embeddings.automaticEmbedding
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// The shape of the input, which is the axis that tells the adaptive algorithms apart: an
// algorithm that exploits existing order can only show it on input that has some.
enum Shape:
  case Shuffled, Ascending, Descending, NearlyOrdered, Runs, FewDistinct

object Algorithm:
  // Not the phantom types themselves: those are type-level, and an axis needs values.
  enum Choice:
    case Timsort, Powersort, Quicksort, Heapsort, InsertionSort, BubbleSort

// An element type that is a reference, so that an array of them is an array of references —
// which is the arrangement the algorithms already sort, and so the case in which sorting in
// place copies nothing at all. An array of a primitive is not that: in its standard order it is
// sorted by the JDK's sort of the primitive, and in any other its elements are boxed.
case class Ticket(number: Int)

object Ticket:
  given comparable: Ticket is Comparable = Comparable.int.on(_.number)

object Benchmarks extends Suite("collections-bench", m"Murmuration benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  // ─── input data ───────────────────────────────────────────────────────────

  // Datasets are built once per (shape, size) and cached, so that what each measurement
  // times is the sort and not the construction of its input. The cache lookup happens
  // inside the timed region — a few tens of nanoseconds against sorts measured in
  // microseconds and up.
  private val cache: scm.HashMap[(Int, Int), List[Int]] = scm.HashMap()

  // The shape arrives as its ordinal rather than as itself: a benchmark body's values are
  // carried into the staged code as JSON, and an `Int` needs no codec of its own.
  //
  // Unsynchronized: a measurement runs one body in one thread, and every entry but the
  // first is a plain read. That read is inside the timed region — some tens of nanoseconds
  // against a smallest measurement of about a microsecond, and identical for every
  // algorithm, so it shifts every cell of a column by the same amount.
  def data(shape: Int, size: Int): List[Int] =
    cache.getOrElseUpdate((shape, size), build(Shape.fromOrdinal(shape), size))

  // A fixed multiplier rather than a random source: every run of the benchmark sorts
  // exactly the same values, so results are comparable between runs and between machines.
  private def build(shape: Shape, size: Int): List[Int] =
    val array = new scala.Array[Int](size)
    var index = 0

    while index < size do
      array(index) = shape match
        case Shape.Shuffled      => (index*2654435761L % size).toInt
        case Shape.Ascending     => index
        case Shape.Descending    => size - index
        case Shape.FewDistinct   => index%8

        // Ascending, with every hundredth element displaced far from its place: the case
        // for which "nearly sorted" is usually claimed.
        case Shape.NearlyOrdered => if index%100 == 0 then (index + size/2)%size else index

        // Eight ascending runs laid end to end. Timsort and Powersort should find them and
        // merge, rather than sorting from scratch.
        case Shape.Runs          => (index%(size/8 + 1))*8

      index += 1

    List.from(array)

  // The same data as a `Sequence`, for the question of whether the receiver's shape matters.
  private val sequences: scm.HashMap[(Int, Int), Sequence[Int]] = scm.HashMap()

  def sequence(shape: Int, size: Int): Sequence[Int] =
    sequences.getOrElseUpdate((shape, size), Sequence.from(data(shape, size).stdlib))

  // The same, over elements that are references rather than primitives.
  private val tickets: scm.HashMap[(Int, Int), List[Ticket]] = scm.HashMap()

  def ticketData(shape: Int, size: Int): List[Ticket] =
    tickets.getOrElseUpdate((shape, size), data(shape, size).map(Ticket(_)))


  // What the inline comparison operators are worth. `Memory` is opaque over `Long` and has both
  // an inline `Orderable` — through which `<` expands to a primitive comparison — and a runtime
  // `Comparable`, so the same comparison can be made both ways over the same data. An
  // `Array[Memory]` is a `long[]`, so the operator path never leaves the stack, while the
  // typeclass path boxes both operands and answers with a `Comparison`.
  val sizes0: scala.Array[Memory] =
    val array = new scala.Array[Memory](10000)
    var state = 12345L
    var index = 0

    while index < 10000 do
      state = state*6364136223846793005L + 1442695040888963407L
      array(index) = Memory(state >>> 33)
      index += 1

    array

  // ─── key layouts for `order` ─────────────────────────────────────────────

  // Kept as methods rather than written in the staged bodies, since `run` checks that they
  // agree with one another and with the library before any of them is timed.
  //
  // Three layouts for what `order` has to do — carry each element's key beside it while the
  // elements are permuted — sorted by one and the same quicksort, so that only the layout
  // differs. The elements are references and the keys primitive, which is the shape `order` is
  // usually asked for: sort these records by that field.
  //
  // The library's own `order` is measured beside them as the anchor; it uses the library's
  // quicksort rather than this one, so it answers "is this worth changing" while the three
  // answer "which layout is fastest".

  // 1. As it is today: one object per element, holding the key (boxed, being a field of type
  //    `Any`) and the element.
  private class Pair(val key: Any, val element: Any)

  def orderByPairs(data: List[Ticket]): List[Ticket] =
    val elements = data.stdlib
    val array = new scala.Array[AnyRef](elements.length)
    var index = 0
    var rest = elements

    while index < array.length do
      val ticket = rest.head
      array(index) = Pair(ticket.number, ticket)
      rest = rest.tail
      index += 1

    quicksortPairs(array, 0, array.length)
    List.from(array.iterator.map(value => Universal.cast[Ticket](Universal.cast[Pair](value).element)))

  // 2. One array of twice the length, the key in the even cell and the element in the odd one,
  //    moved together. No object per element, but the key is still boxed to live in an
  //    `Object[]`.
  def orderByInterleaving(data: List[Ticket]): List[Ticket] =
    val elements = data.stdlib
    val count = elements.length
    val array = new scala.Array[AnyRef](count*2)
    var index = 0
    var rest = elements

    while index < count do
      val ticket = rest.head
      array(index*2) = Universal.cast[AnyRef](ticket.number)
      array(index*2 + 1) = ticket
      rest = rest.tail
      index += 1

    quicksortInterleaved(array, 0, count)

    List.from:
      scala.collection.immutable.Range(0, count).iterator.map: index =>
        Universal.cast[Ticket](array(index*2 + 1))

  // 3. Two arrays, the keys in a primitive one, permuted in step. Nothing is boxed and nothing
  //    is allocated per element.
  def orderByParallel(data: List[Ticket]): List[Ticket] =
    val elements = data.stdlib
    val keys = new scala.Array[Int](elements.length)
    val values = new scala.Array[AnyRef](elements.length)
    var index = 0
    var rest = elements

    while index < keys.length do
      val ticket = rest.head
      keys(index) = ticket.number
      values(index) = ticket
      rest = rest.tail
      index += 1

    quicksortParallel(keys, values, 0, keys.length)
    List.from(values.iterator.map(Universal.cast[Ticket](_)))

  // 4. No keys carried at all: the projection is applied inside the comparison instead, twice
  //    per comparison rather than once per element. Nothing is allocated and no algorithm needs
  //    to know anything — but a costly projection would be evaluated n log n times over.
  def orderByRecomputing(data: List[Ticket]): List[Ticket] =
    val elements = data.stdlib
    val count = elements.length
    val array = new scala.Array[AnyRef](count)
    var index = 0
    var rest = elements

    while index < count do
      array(index) = rest.head
      rest = rest.tail
      index += 1

    quicksortRecomputing(array, 0, count)
    List.from(array.iterator.map(Universal.cast[Ticket](_)))

  private def quicksortRecomputing(array: scala.Array[AnyRef], from: Int, to: Int): Unit =
    inline def key(index: Int): Int = Universal.cast[Ticket](array(index)).number

    def swap(left: Int, right: Int): Unit =
      val value = array(left)
      array(left) = array(right)
      array(right) = value

    if to - from < 12 then
      var index = from + 1

      while index < to do
        val element = array(index)
        val elementKey = Universal.cast[Ticket](element).number
        var hole = index

        while hole > from && key(hole - 1) > elementKey do
          array(hole) = array(hole - 1)
          hole -= 1

        array(hole) = element
        index += 1
    else
      val pivot = key(from + (to - from)/2)
      var left = from
      var right = to - 1

      while left <= right do
        while key(left) < pivot do left += 1
        while key(right) > pivot do right -= 1

        if left <= right then
          swap(left, right)
          left += 1
          right -= 1

      quicksortRecomputing(array, from, right + 1)
      quicksortRecomputing(array, left, to)

  // The library's `order`, for scale.
  def orderByLibrary(data: List[Ticket]): List[Ticket] =
    import sortingAlgorithms.quicksort
    data.order(_.number)

  private def quicksortPairs(array: scala.Array[AnyRef], from: Int, to: Int): Unit =
    inline def key(index: Int): Int = Universal.cast[Int](Universal.cast[Pair](array(index)).key)

    def swap(left: Int, right: Int): Unit =
      val value = array(left)
      array(left) = array(right)
      array(right) = value

    if to - from < 12 then
      var index = from + 1

      while index < to do
        val element = array(index)
        val elementKey = Universal.cast[Int](Universal.cast[Pair](element).key)
        var hole = index

        while hole > from && key(hole - 1) > elementKey do
          array(hole) = array(hole - 1)
          hole -= 1

        array(hole) = element
        index += 1
    else
      val pivot = key(from + (to - from)/2)
      var left = from
      var right = to - 1

      while left <= right do
        while key(left) < pivot do left += 1
        while key(right) > pivot do right -= 1

        if left <= right then
          swap(left, right)
          left += 1
          right -= 1

      quicksortPairs(array, from, right + 1)
      quicksortPairs(array, left, to)

  private def quicksortInterleaved(array: scala.Array[AnyRef], from: Int, to: Int): Unit =
    inline def key(index: Int): Int = Universal.cast[Int](array(index*2))

    def swap(left: Int, right: Int): Unit =
      val leftKey = array(left*2)
      val leftValue = array(left*2 + 1)
      array(left*2) = array(right*2)
      array(left*2 + 1) = array(right*2 + 1)
      array(right*2) = leftKey
      array(right*2 + 1) = leftValue

    if to - from < 12 then
      var index = from + 1

      while index < to do
        val elementKey = array(index*2)
        val element = array(index*2 + 1)
        var hole = index

        while hole > from && key(hole - 1) > Universal.cast[Int](elementKey) do
          array(hole*2) = array((hole - 1)*2)
          array(hole*2 + 1) = array((hole - 1)*2 + 1)
          hole -= 1

        array(hole*2) = elementKey
        array(hole*2 + 1) = element
        index += 1
    else
      val pivot = key(from + (to - from)/2)
      var left = from
      var right = to - 1

      while left <= right do
        while key(left) < pivot do left += 1
        while key(right) > pivot do right -= 1

        if left <= right then
          swap(left, right)
          left += 1
          right -= 1

      quicksortInterleaved(array, from, right + 1)
      quicksortInterleaved(array, left, to)

  private def quicksortParallel
    (keys: scala.Array[Int], values: scala.Array[AnyRef], from: Int, to: Int)
  :   Unit =

    def swap(left: Int, right: Int): Unit =
      val key = keys(left)
      keys(left) = keys(right)
      keys(right) = key
      val value = values(left)
      values(left) = values(right)
      values(right) = value

    if to - from < 12 then
      var index = from + 1

      while index < to do
        val elementKey = keys(index)
        val element = values(index)
        var hole = index

        while hole > from && keys(hole - 1) > elementKey do
          keys(hole) = keys(hole - 1)
          values(hole) = values(hole - 1)
          hole -= 1

        keys(hole) = elementKey
        values(hole) = element
        index += 1
    else
      val pivot = keys(from + (to - from)/2)
      var left = from
      var right = to - 1

      while left <= right do
        while keys(left) < pivot do left += 1
        while keys(right) > pivot do right -= 1

        if left <= right then
          swap(left, right)
          left += 1
          right -= 1

      quicksortParallel(keys, values, from, right + 1)
      quicksortParallel(keys, values, left, to)

  // ─── benchmarks ───────────────────────────────────────────────────────────

  // The sizes each algorithm is measured at. The quadratic sorts are omitted above a
  // thousand elements: at ten thousand a bubble sort is a hundred million comparisons, and
  // the cell would cost minutes to say what the smaller cells already say.
  private val sizes = scala.Seq(100, 1000, 10000, 100000)
  private val quadraticLimit = 1000

  def run(): Unit =
    // The three layouts are only worth timing if they agree, and with the library's `order`.
    val sample = ticketData(0, 5000)
    val byLibrary = orderByLibrary(sample)

    val agree =
      orderByPairs(sample) == byLibrary && orderByInterleaving(sample) == byLibrary
      && orderByParallel(sample) == byLibrary && orderByRecomputing(sample) == byLibrary

    // Through the system stdio, so a host running this suite in-process can catch the line.
    import turbulence.stdios.javaLangSystemStdio
    import termcapDefinitions.basicTermcap
    turbulence.Out.println(s"layouts agree with the library: $agree".tt)

    val bench = Bench()

    // Each suite fixes one input shape and crosstabs algorithm against size, so reading
    // down a column shows how an algorithm scales, and reading the same cell across suites
    // shows what the input's existing order is worth to it. Each body imports its own
    // algorithm, so the staged tree it compiles contains nothing but the sort.
    def sweep(shape: Shape, name: Message): Unit =
      val kind = shape.ordinal

      bench(name)(target = 250*Milli(Second), baseline = Algorithm.Choice.Timsort)
      . over(Axis(Algorithm.Choice), Axis(t"size")(sizes*)):
          case (Algorithm.Choice.Timsort, size) =>
            '{
                import sortingAlgorithms.timsort
                murmuration.Benchmarks.data($kind, $size).sort
            }

          case (Algorithm.Choice.Powersort, size) =>
            '{
                import sortingAlgorithms.powersort
                murmuration.Benchmarks.data($kind, $size).sort
            }

          case (Algorithm.Choice.Quicksort, size) =>
            '{
                import sortingAlgorithms.quicksort
                murmuration.Benchmarks.data($kind, $size).sort
            }

          case (Algorithm.Choice.Heapsort, size) =>
            '{
                import sortingAlgorithms.heapsort
                murmuration.Benchmarks.data($kind, $size).sort
            }

          case (Algorithm.Choice.InsertionSort, size) if size <= quadraticLimit =>
            '{
                import sortingAlgorithms.insertionSort
                murmuration.Benchmarks.data($kind, $size).sort
            }

          case (Algorithm.Choice.BubbleSort, size) if size <= quadraticLimit =>
            '{
                import sortingAlgorithms.bubbleSort
                murmuration.Benchmarks.data($kind, $size).sort
            }

    // What `Map.build` is worth. Read each suite down a column — one size — against its
    // baseline; the contenders are described on the enumerations in `MapBench`. A read cell is
    // 1,024 lookups; a build cell is one map of that many entries; a derive cell is one
    // persistent update.
    val mapSizes = scala.Seq(1, 4, 5, 16, 256, 4096, 100000)
    val missSizes = scala.Seq(0, 1, 4, 5, 16, 256, 4096, 100000)

    val mapsAgree =
      missSizes.forall { size => MapBench.agree(0, size) && MapBench.agree(1, size) }

    turbulence.Out.println(s"built maps agree with the standard library's: $mapsAgree".tt)

    def lookups(name: Message, kind: Int, flag: Int, sizes: scala.Seq[Int]): Unit =
      bench(name)(target = 250*Milli(Second), baseline = MapBench.Lookup.Tree)
      . over(Axis(MapBench.Lookup), Axis(t"size")(sizes*)):
          case (MapBench.Lookup.Tree, size) =>
            '{ murmuration.MapBench.lookupTree($kind, $size, $flag == 1) }

          case (MapBench.Lookup.Built, size) =>
            '{ murmuration.MapBench.lookupBuilt($kind, $size, $flag == 1) }

          case (MapBench.Lookup.TreeOnce, size) =>
            '{ murmuration.MapBench.lookupTreeOnce($kind, $size, $flag == 1) }

          case (MapBench.Lookup.BuiltOnce, size) =>
            '{ murmuration.MapBench.lookupBuiltOnce($kind, $size, $flag == 1) }

          case (MapBench.Lookup.Optimized, size) =>
            '{ murmuration.MapBench.lookupOptimized($kind, $size, $flag == 1) }

          case (MapBench.Lookup.OptimizedOnce, size) =>
            '{ murmuration.MapBench.lookupOptimizedOnce($kind, $size, $flag == 1) }

          case (MapBench.Lookup.JavaHashMap, size) =>
            '{ murmuration.MapBench.lookupJavaHashMap($kind, $size, $flag == 1) }

    def builds(name: Message, kind: Int): Unit =
      bench(name)(target = 250*Milli(Second), baseline = MapBench.Build.StdlibBuilder)
      . over(Axis(MapBench.Build), Axis(t"size")(mapSizes*)):
          case (MapBench.Build.DefineLoop, size) =>
            '{ murmuration.MapBench.buildDefineLoop($kind, $size) }

          case (MapBench.Build.StdlibBuilder, size) =>
            '{ murmuration.MapBench.buildStdlibBuilder($kind, $size) }

          case (MapBench.Build.MapBuild, size) =>
            '{ murmuration.MapBench.buildMapBuild($kind, $size) }

          case (MapBench.Build.JavaHashMap, size) =>
            '{ murmuration.MapBench.buildJavaHashMap($kind, $size) }

    def derivations(name: Message, kind: Int): Unit =
      bench(name)(target = 250*Milli(Second), baseline = MapBench.Derive.Tree)
      . over(Axis(MapBench.Derive), Axis(t"size")(mapSizes*)):
          case (MapBench.Derive.Tree, size) =>
            '{ murmuration.MapBench.deriveTree($kind, $size) }

          case (MapBench.Derive.Built, size) =>
            '{ murmuration.MapBench.deriveBuilt($kind, $size) }

          case (MapBench.Derive.FreshTree, size) =>
            '{ murmuration.MapBench.deriveFreshTree($kind, $size) }

          case (MapBench.Derive.FreshBuilt, size) =>
            '{ murmuration.MapBench.deriveFreshBuilt($kind, $size) }

    suite(m"Map lookup"):
      lookups(m"Map lookup: text keys, found", 0, 1, mapSizes)
      lookups(m"Map lookup: text keys, absent", 0, 0, missSizes)
      lookups(m"Map lookup: integer keys, found", 1, 1, mapSizes)
      lookups(m"Map lookup: integer keys, absent", 1, 0, missSizes)

    suite(m"Map build"):
      builds(m"Map build: text keys", 0)
      builds(m"Map build: integer keys", 1)

    suite(m"Map derive"):
      derivations(m"Map derive: text keys", 0)

    // The tables behind `Map`, `Set` and `Ledger` beside the collections they replace. Read
    // each suite down a column — one size — against the standard library's persistent map.
    val tableSizes = scala.Seq(4, 32, 1000, 100000)
    val editSizes = scala.Seq(4, 32, 1000)
    val kinds = scala.List((0, t"Int"), (1, t"Text"), (2, t"record"))

    val tablesAgree = scala.Seq(4, 32, 1000).forall(TableBench.agree(_))
    turbulence.Out.println(s"tables agree with their rivals: $tablesAgree".tt)

    val optimizable = tableSizes.filter(_ > 4).forall(TableBench.perfect(_).forall(identity))
    turbulence.Out.println(s"optimized tables are perfect for every kind: $optimizable".tt)

    // The benchmarks are made where each suite is, and not in a method which the suites
    // share: one made in a method has no name of its own to be selected by.
    val operations = scala.List
      ( (2, t"lookup, found", tableSizes),
        (3, t"lookup, absent", tableSizes),
        (4, t"iterate", tableSizes),
        (5, t"one edit", tableSizes),
        (6, t"edits, one for each entry", editSizes),
        (7, t"equality", tableSizes) )

    suite(m"Table maps"):
      kinds.foreach: (kind, label) =>
        bench(m"Map build: $label keys")
          ( target = 250*Milli(Second), baseline = TableBench.Making.ImmutableBuilder )
        . over(Axis(TableBench.Making), Axis(t"size")(tableSizes*)):
            case (making, size) =>
              val operation: Int = making.ordinal%2

              val rival: Int = making.ordinal match
                case 0 | 1 => 0
                case 2 | 3 => 1
                case 4     => 2
                case _     => 3

              '{ murmuration.TableBench.map($kind, $operation, $rival, $size) }

        scala.List((true, t"found"), (false, t"absent")).foreach: (hit, outcome) =>
          bench(m"Map lookup in an optimized map, $outcome: $label keys")
            ( target = 250*Milli(Second), baseline = TableBench.Read.Built )
          . over(Axis(TableBench.Read), Axis(t"size")(tableSizes*)):
              case (read, size) =>
                val ordinal: Int = read.ordinal
                '{ murmuration.TableBench.read($kind, $hit, $ordinal, $size) }

        operations.foreach: (operation, verb, sizes) =>
          bench(m"Map $verb: $label keys")
            ( target = 250*Milli(Second), baseline = TableBench.Rival.Immutable )
          . over(Axis(TableBench.Rival), Axis(t"size")(sizes*)):
              case (rival, size) if operation < 5 || operation == 7 || rival.ordinal < 2 =>
                val ordinal: Int = rival.ordinal
                '{ murmuration.TableBench.map($kind, $operation, $ordinal, $size) }

    suite(m"Table sets"):
      kinds.foreach: (kind, label) =>
        bench(m"Set build: $label keys")
          ( target = 250*Milli(Second), baseline = TableBench.Making.ImmutableBuilder )
        . over(Axis(TableBench.Making), Axis(t"size")(tableSizes*)):
            case (making, size) =>
              val operation: Int = making.ordinal%2

              val rival: Int = making.ordinal match
                case 0 | 1 => 0
                case 2 | 3 => 1
                case 4     => 2
                case _     => 3

              '{ murmuration.TableBench.set($kind, $operation, $rival, $size) }

        operations.foreach: (operation, verb, sizes) =>
          bench(m"Set $verb: $label keys")
            ( target = 250*Milli(Second), baseline = TableBench.Rival.Immutable )
          . over(Axis(TableBench.Rival), Axis(t"size")(sizes*)):
              case (rival, size) if operation < 5 || operation == 7 || rival.ordinal < 2 =>
                val ordinal: Int = rival.ordinal
                '{ murmuration.TableBench.set($kind, $operation, $ordinal, $size) }

    suite(m"Table ledgers"):
      scala.List((0, t"Int"), (1, t"Text")).foreach: (kind, label) =>
        scala.List((1, t"build"), (2, t"lookup"), (4, t"iterate")).foreach: (operation, verb) =>
          bench(m"Ledger $verb: $label keys")
            ( target = 250*Milli(Second), baseline = TableBench.Ordered.VectorMap )
          . over(Axis(TableBench.Ordered), Axis(t"size")(tableSizes*)):
              case (ordered, size) =>
                val rival: Int = ordered.ordinal
                '{ murmuration.TableBench.ledger($kind, $operation, $rival, $size) }

    suite(m"Table shared cells"):
      scala.List((0, t"read"), (1, t"write")).foreach: (operation, verb) =>
        bench(m"Shared registry $verb, one thread")
          ( target = 250*Milli(Second), baseline = TableBench.Cell.ConcurrentHashMap )
        . over(Axis(TableBench.Cell), Axis(t"size")(tableSizes*)):
            case (cell, size) =>
              val rival: Int = cell.ordinal
              '{ murmuration.TableBench.shared($operation, $rival, $size) }

    suite(m"Sorting by input shape"):
      sweep(Shape.Shuffled, m"shuffled")
      sweep(Shape.Ascending, m"already in order")
      sweep(Shape.Descending, m"in reverse order")
      sweep(Shape.NearlyOrdered, m"nearly in order")
      sweep(Shape.Runs, m"eight ascending runs")
      sweep(Shape.FewDistinct, m"eight distinct values")

    // Every generic instance traverses its receiver into a scratch array and rebuilds the
    // result from it, so the receiver's shape ought to cost only that traversal and rebuild,
    // not anything about the sort itself. These two pairs measure whether that is so, and what
    // the one shape-specialized instance is worth.
    suite(m"Receiver shape"):
      bench(m"Timsort over a List")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              murmuration.Benchmarks.data(0, $size).sort
          }

      bench(m"Timsort over a Sequence")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              murmuration.Benchmarks.sequence(0, $size).sort
          }

      // Sorting an array in place: no copy into scratch, no rebuild afterwards, and no
      // decoration of elements with their keys — the whole of what a collection's sort pays
      // extra for. The fresh copy is the measurement's own cost, since sorting in place
      // consumes its input: the next benchmark measures that copy alone, so the difference
      // between them is the sort.
      bench(m"Timsort over an array, in place")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              val list = murmuration.Benchmarks.data(0, $size)
              val array = Array.allocate[Int](list.stdlib.length)
              val iterator = list.stdlib.iterator
              var index = 0

              while iterator.hasNext do
                array(index) = iterator.next()
                index += 1

              array.sort()
              array.length
          }

      bench(m"the copy that in-place sorting consumes")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val list = murmuration.Benchmarks.data(0, $size)
              val array = Array.allocate[Int](list.stdlib.length)
              val iterator = list.stdlib.iterator
              var index = 0

              while iterator.hasNext do
                array(index) = iterator.next()
                index += 1

              array.length
          }

      // The same three over elements that are references: here sorting in place really is the
      // algorithm and nothing else, with no boxing, no scratch array and no rebuild.
      bench(m"Timsort over a List of references")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              murmuration.Benchmarks.ticketData(0, $size).sort
          }

      bench(m"Timsort over an array of references, in place")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              val list = murmuration.Benchmarks.ticketData(0, $size)
              val array = Array.allocate[Ticket](list.stdlib.length)
              val iterator = list.stdlib.iterator
              var index = 0

              while iterator.hasNext do
                array(index) = iterator.next()
                index += 1

              array.sort()
              array.length
          }

      bench(m"the copy that consumes, for references")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val list = murmuration.Benchmarks.ticketData(0, $size)
              val array = Array.allocate[Ticket](list.stdlib.length)
              val iterator = list.stdlib.iterator
              var index = 0

              while iterator.hasNext do
                array(index) = iterator.next()
                index += 1

              array.length
          }

    // What the typeclass machinery costs over calling the standard library directly, on the
    // algorithm the standard library uses.
    // The iterator against the standard library's: the same list walked by `each`, by `fold`,
    // by the moving `pull` loop and by a `while hasNext/next` loop. Allocation is the column to
    // read: a step of the native iterator mints nothing, and the pull loop's `Cursor` is the
    // iterator reference itself, so none of the four should allocate beyond the walk's setup.
    suite(m"Iteration"):
      bench(m"stdlib while hasNext/next over a List")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val iterator = murmuration.Benchmarks.data(0, $size).stdlib.iterator
              var total = 0
              while iterator.hasNext do total += iterator.next()
              total
          }

      bench(m"Iterator.each over a List")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              var total = 0
              murmuration.Benchmarks.data(0, $size).iterator.each(total += _)
              total
          }

      bench(m"Iterator.fold over a List")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{ murmuration.Benchmarks.data(0, $size).iterator.fold(0)(_ + _) }

      bench(m"pull loop over a List")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              def recur(pull: Iterator.Pull[Int], total: Int): Int = pull match
                case Iterator.Exhausted             => total
                case cursor: Iterator.Cursor[Int] =>
                  val value = cursor.value
                  recur(cursor.pull, total + value)

              recur(murmuration.Benchmarks.data(0, $size).iterator.pull, 0)
          }

      bench(m"Iterator.each over a frozen array")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val array: Array[Int] = murmuration.Benchmarks.data(0, $size).to[Array]
              var total = 0
              array.iterator.each(total += _)
              total
          }

      bench(m"stdlib while over a frozen array's elements")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val array: Array[Int] = murmuration.Benchmarks.data(0, $size).to[Array]
              val iterator = array.stdlib.iterator
              var total = 0
              while iterator.hasNext do total += iterator.next()
              total
          }

    suite(m"Against the standard library"):
      bench(m"Timsort through Sortable")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              murmuration.Benchmarks.data(0, $size).sort
          }

      // The same sort with the `List`'s `Countable` available — it is gated behind
      // `linearSize`, counting a list being a traversal of it — so the scratch array is
      // allocated once at the right size rather than grown by a builder.
      bench(m"Timsort through Sortable, counting first")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              import proscenium.dysasymptotics.linearSize
              murmuration.Benchmarks.data(0, $size).sort
          }

      // The same algorithm as `Timsort` (the JDK's object sort), so the difference between
      // them is the cost of Soundness's typeclass machinery, not of sorting.
      bench(m"the standard library's own sort")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{ murmuration.Benchmarks.data(0, $size).stdlib.sorted }

      bench(m"ten thousand comparisons through the inline operator")(target = 250*Milli(Second)):
        '{
            val sizes = murmuration.Benchmarks.sizes0
            var count = 0
            var index = 1

            while index < sizes.length do
              if sizes(index - 1) < sizes(index) then count += 1
              index += 1

            count
        }

      bench(m"ten thousand comparisons through Comparable")(target = 250*Milli(Second)):
        '{
            val sizes = murmuration.Benchmarks.sizes0
            val comparable = summon[Memory is Comparable]
            var count = 0
            var index = 1

            while index < sizes.length do
              if comparable.less(sizes(index - 1), sizes(index)) then count += 1
              index += 1

            count
        }

      // What boxing costs, and what is saved by not doing it. An array of a primitive in its
      // standard order is sorted where it lies by the JDK's sort of that primitive, whichever
      // algorithm was chosen; in any other order every element is boxed into the scratch the
      // algorithms work on and unboxed back afterwards, since one algorithm body serves every
      // element type. The JDK's own primitive sort, called directly, is the bound for both — a
      // different algorithm (dual-pivot quicksort), so ours is the quicksort here too.
      bench(m"an Int array sorted in place")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.quicksort
              val list = murmuration.Benchmarks.data(0, $size)
              val array = Array.allocate[Int](list.stdlib.length)
              val iterator = list.stdlib.iterator
              var index = 0

              while iterator.hasNext do
                array(index) = iterator.next()
                index += 1

              array.sort()
              array.length
          }

      bench(m"an Int array sorted in place in another order, boxing into scratch")
        ( target = 250*Milli(Second) )
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.quicksort

              given descending: Int is Comparable =
                (left, right) => Comparison(java.lang.Integer.compare(right, left))

              val list = murmuration.Benchmarks.data(0, $size)
              val array = Array.allocate[Int](list.stdlib.length)
              val iterator = list.stdlib.iterator
              var index = 0

              while iterator.hasNext do
                array(index) = iterator.next()
                index += 1

              array.sort()
              array.length
          }

      bench(m"the JDK's primitive sort, boxing nothing")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val list = murmuration.Benchmarks.data(0, $size)
              val array = Array.allocate[Int](list.stdlib.length)
              val iterator = list.stdlib.iterator
              var index = 0

              while iterator.hasNext do
                array(index) = iterator.next()
                index += 1

              java.util.Arrays.sort(array.raw)
              array.length
          }

      // And what the decoration costs: `order` pairs each element with its key in an `Entry`,
      // which `sort` does not, since there an element is its own key.
      bench(m"sorting by the elements themselves")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              murmuration.Benchmarks.data(0, $size).sort
          }

      bench(m"ordering by a projection, which decorates")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              import sortingAlgorithms.timsort
              murmuration.Benchmarks.data(0, $size).order(x => x)
          }

      // How `order` might carry its keys.
      bench(m"keys in an object beside each element")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{ murmuration.Benchmarks.orderByPairs(murmuration.Benchmarks.ticketData(0, $size)) }

      bench(m"keys interleaved with the elements")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              murmuration.Benchmarks.orderByInterleaving
                ( murmuration.Benchmarks.ticketData(0, $size) )
          }

      bench(m"keys in a primitive array beside the elements")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{ murmuration.Benchmarks.orderByParallel(murmuration.Benchmarks.ticketData(0, $size)) }

      bench(m"no keys carried, the projection recomputed")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              murmuration.Benchmarks.orderByRecomputing
                ( murmuration.Benchmarks.ticketData(0, $size) )
          }

      bench(m"the library's order, for scale")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{ murmuration.Benchmarks.orderByLibrary(murmuration.Benchmarks.ticketData(0, $size)) }

      // Everything but the sort, on each side, so that the sort can be had by subtraction:
      // the library's path drains the traversal into a scratch array and rebuilds a `List`
      // from it; the standard library's `sorted` knows how many elements are coming, so it
      // makes one allocation of exactly the right size, filled by `copyToArray`, and tells
      // its builder the size.
      bench(m"the library's path without the sort")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val array =
                murmuration.Benchmarks.data(0, $size).stdlib.iterator.map(Universal.cast[AnyRef](_))
                . toArray(using scala.reflect.ClassTag.AnyRef)

              List.from(array.iterator.map(Universal.cast[Int](_))).stdlib.length
          }

      bench(m"the standard library's path without the sort")(target = 250*Milli(Second))
      . over(Axis(t"size")(sizes*)): size =>
          '{
              val list = murmuration.Benchmarks.data(0, $size).stdlib
              val array = new scala.Array[AnyRef](list.length)
              Universal.cast[scala.collection.immutable.List[AnyRef]](list).copyToArray(array)
              val builder = scala.collection.immutable.List.newBuilder[Int]
              builder.sizeHint(array.length)
              var index = 0

              while index < array.length do
                builder += Universal.cast[Int](array(index))
                index += 1

              builder.result().length
          }
