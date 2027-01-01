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

// A `Queue` beside `java.util.ArrayDeque`, which the libraries used where they needed one: a
// queue whose array is of `Int`, one of the same integers as `Integer` objects, which is how a
// queue holds anything which is not primitive, and the deque. Each row is a method for each of
// the three, giving a number which says what it did, so that the suite can check that they
// agree before it times them.
final class QueueData(val size: Int):
  // A queue which holds `size` elements while four times as many pass through it.
  def churnUnboxed(): Long =
    val queue = Queue[Int]()(using Sequence.Shape.ints)
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.add(index)
      index += 1

    // Bounded by four times the size.
    while index < size*5 do
      queue.add(index)
      total += queue.take()
      index += 1

    total + queue.size

  def churnBoxed(): Long =
    val queue = Queue[java.lang.Integer]()
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.add(java.lang.Integer.valueOf(index).nn)
      index += 1

    // Bounded by four times the size.
    while index < size*5 do
      queue.add(java.lang.Integer.valueOf(index).nn)
      total += queue.take().intValue
      index += 1

    total + queue.size

  def churnDeque(): Long =
    val queue = new java.util.ArrayDeque[java.lang.Integer]()
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.add(index)
      index += 1

    // Bounded by four times the size.
    while index < size*5 do
      queue.add(index)
      total += queue.poll().nn.intValue
      index += 1

    total + queue.size

  // A queue filled from empty, and emptied.
  def drainUnboxed(): Long =
    val queue = Queue[Int]()(using Sequence.Shape.ints)
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.add(index)
      index += 1

    // Bounded by the size.
    while queue.size > 0 do total += queue.take()
    total

  def drainBoxed(): Long =
    val queue = Queue[java.lang.Integer]()
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.add(java.lang.Integer.valueOf(index).nn)
      index += 1

    // Bounded by the size.
    while queue.size > 0 do total += queue.take().intValue
    total

  def drainDeque(): Long =
    val queue = new java.util.ArrayDeque[java.lang.Integer]()
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.add(index)
      index += 1

    // Bounded by the size.
    while !queue.isEmpty do total += queue.poll().nn.intValue
    total

  // A queue used from both its ends: filled at the front, and emptied from the back.
  def endsUnboxed(): Long =
    val queue = Queue[Int]()(using Sequence.Shape.ints)
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.prepend(index)
      index += 1

    // Bounded by the size.
    while queue.size > 1 do total += queue.pull()
    total + queue(0)

  def endsBoxed(): Long =
    val queue = Queue[java.lang.Integer]()
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.prepend(java.lang.Integer.valueOf(index).nn)
      index += 1

    // Bounded by the size.
    while queue.size > 1 do total += queue.pull().intValue
    total + queue(0).intValue

  def endsDeque(): Long =
    val queue = new java.util.ArrayDeque[java.lang.Integer]()
    var total = 0L
    var index = 0

    // Bounded by the size.
    while index < size do
      queue.addFirst(index)
      index += 1

    // Bounded by the size.
    while queue.size > 1 do total += queue.pollLast().nn.intValue
    total + queue.peekFirst().nn.intValue

  // The names of the rows, and the three ways of each, for the suite and for a quick look.
  val rows: scala.List[(String, () -> Long, () -> Long, () -> Long)] = scala.List
    ( ("churn", () => churnUnboxed(), () => churnBoxed(), () => churnDeque()),
      ("drain", () => drainUnboxed(), () => drainBoxed(), () => drainDeque()),
      ("ends", () => endsUnboxed(), () => endsBoxed(), () => endsDeque()) )

  // The rows whose three ways do not give the same number.
  def unsound: scala.List[String] =
    rows.collect:
      case (name, unboxed, boxed, deque) if unboxed() != deque() || boxed() != deque() => name

// A quick look at every row, without the suite: the least time each way takes, of several
// trials, and how the two queues stand to the deque.
object QueueTiming:
  def main(arguments: scala.Array[String]): Unit =
    val sizes =
      if arguments.length > 0
      then Primitive.split(arguments(0), ",").map(value => Integer.parseInt(value.nn)).toList
      else scala.List(8, 1024, 1 << 20)

    val budget =
      (if arguments.length > 1 then java.lang.Long.parseLong(arguments(1)) else 1500L)*1000000L

    val only = if arguments.length > 2 then arguments(2) else ""

    sizes.foreach: size =>
      val data = new QueueData(size)
      val unsound = if only == "" then data.unsound else scala.Nil
      java.lang.System.out.nn.println("size "+size+" unsound "+unsound)

      data.rows.filter { row => only == "" || Primitive.split(only, ",").contains(row(0)) }.foreach:
        (name, unboxed, boxed, deque) =>

        // Each warmed, in turn, before any is measured.
        SequenceTiming.least(unboxed, budget/3)
        SequenceTiming.least(boxed, budget/3)
        SequenceTiming.least(deque, budget/3)
        val base = SequenceTiming.least(deque, budget)
        val first = SequenceTiming.least(unboxed, budget)
        val second = SequenceTiming.least(boxed, budget)

        java.lang.System.out.nn.println
          ( java.lang.String.format
              ( "%-8s %12.1f ns  unboxed %12.1f (%5.2fx)  boxed %12.1f (%5.2fx)", name, base,
                first, first/base, second, second/base ) )
