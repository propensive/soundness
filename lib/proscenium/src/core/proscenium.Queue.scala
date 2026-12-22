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

import scala.caps

// A queue with two ends: elements are added at the back and taken from the front, in the order
// they were added, and may as cheaply be put at the front or taken from the back. It is one
// array, used as a ring: the oldest element is at `start`, and the rest follow it, going round
// from the array's end to its beginning, as far as `end`, which is the place the next will be
// written. The array's length is a power of two, so that a place is found with a mask, and it
// doubles when it is full, so one place is always free; it never shrinks.
//
// The two ends are two fields, and there is no count: an element added writes only `end`, and
// one taken only `start`, so a queue which is added to and taken from in turn does not wait,
// at each, for what the other wrote.
//
// The array is of the elements' own kind (see `Sequence.Shape`), so a queue of integers holds
// them unboxed, and an `Int` or a `Long` which is known to be one where it is written is
// neither boxed nor unboxed at either end.
//
// A queue is mutable and exclusive: only a reference which is not shared may write it.
final class Queue[element] private[proscenium] (kind: Int) extends caps.Mutable:
  private var store: AnyRef = Leaf.allocate(kind, Queue.Least)
  private var mask: Int = Queue.Least - 1
  private var start: Int = 0
  private var end: Int = 0

  def size: Int = (end - start) & mask

  // Twice the room, for a queue whose every place is written, with the elements in order from
  // the new array's beginning.
  private update def grow(): Unit =
    val capacity = mask + 1
    val larger = Leaf.allocate(kind, capacity << 1)
    val ahead = capacity - start
    Leaf.move(store, start, larger, 0, ahead)
    Leaf.move(store, 0, larger, ahead, start)
    store = larger
    mask = (capacity << 1) - 1
    start = 0
    end = capacity

  // Adds `element` at the back.
  inline update def add(element: element): Unit =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => addInt(Universal.cast[Int](element))
      case _: Long => addLong(Universal.cast[Long](element))
      case _       => append(element)

  private[proscenium] update def append(element: element): Unit =
    val place = end

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      Universal.cast[Leaf.Slots^](store)(place) = Universal.cast[AnyRef | Null](element)
    else Leaf.write(store, kind, place, element)

    end = (place + 1) & mask
    if end == start then grow()

  private[proscenium] update def addInt(value: Int): Unit =
    if kind == Leaf.Ints then
      val place = end
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Int]^](store)(place) = value
      end = (place + 1) & mask
      if end == start then grow()
    else append(Universal.cast[element](value))

  private[proscenium] update def addLong(value: Long): Unit =
    if kind == Leaf.Longs then
      val place = end
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Long]^](store)(place) = value
      end = (place + 1) & mask
      if end == start then grow()
    else append(Universal.cast[element](value))

  // Puts `element` at the front: it is the next to be taken.
  inline update def prepend(element: element): Unit =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => prependInt(Universal.cast[Int](element))
      case _: Long => prependLong(Universal.cast[Long](element))
      case _       => precede(element)

  private[proscenium] update def precede(element: element): Unit =
    val place = (start - 1) & mask

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      Universal.cast[Leaf.Slots^](store)(place) = Universal.cast[AnyRef | Null](element)
    else Leaf.write(store, kind, place, element)

    start = place
    if place == end then grow()

  private[proscenium] update def prependInt(value: Int): Unit =
    if kind == Leaf.Ints then
      val place = (start - 1) & mask
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Int]^](store)(place) = value
      start = place
      if place == end then grow()
    else precede(Universal.cast[element](value))

  private[proscenium] update def prependLong(value: Long): Unit =
    if kind == Leaf.Longs then
      val place = (start - 1) & mask
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Long]^](store)(place) = value
      start = place
      if place == end then grow()
    else precede(Universal.cast[element](value))

  // Takes the element at the front, the oldest, and gives it back: the queue has one.
  inline update def take(): element =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => Universal.cast[element](takeInt())
      case _: Long => Universal.cast[element](takeLong())
      case _       => remove()

  private[proscenium] update def remove(): element =
    val place = start
    if place == end then throw new java.util.NoSuchElementException("take from an empty queue")
    start = (place + 1) & mask

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      val slots = Universal.cast[Leaf.Slots^](store)
      val value = slots(place)
      slots(place) = null
      Universal.cast[element](value)
    else Universal.cast[element](Leaf.read(store, kind, place))

  private[proscenium] update def takeInt(): Int =
    if kind == Leaf.Ints then
      val place = start
      if place == end then throw new java.util.NoSuchElementException("take from an empty queue")
      start = (place + 1) & mask
      Universal.cast[scala.Array[Int]](store)(place)
    else Universal.cast[Int](remove())

  private[proscenium] update def takeLong(): Long =
    if kind == Leaf.Longs then
      val place = start
      if place == end then throw new java.util.NoSuchElementException("take from an empty queue")
      start = (place + 1) & mask
      Universal.cast[scala.Array[Long]](store)(place)
    else Universal.cast[Long](remove())

  // Takes the element at the back, the newest, and gives it back: the queue has one.
  inline update def pull(): element =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => Universal.cast[element](pullInt())
      case _: Long => Universal.cast[element](pullLong())
      case _       => retract()

  private[proscenium] update def retract(): element =
    if start == end then throw new java.util.NoSuchElementException("pull from an empty queue")
    val place = (end - 1) & mask
    end = place

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      val slots = Universal.cast[Leaf.Slots^](store)
      val value = slots(place)
      slots(place) = null
      Universal.cast[element](value)
    else Universal.cast[element](Leaf.read(store, kind, place))

  private[proscenium] update def pullInt(): Int =
    if kind == Leaf.Ints then
      if start == end then throw new java.util.NoSuchElementException("pull from an empty queue")
      val place = (end - 1) & mask
      end = place
      Universal.cast[scala.Array[Int]](store)(place)
    else Universal.cast[Int](retract())

  private[proscenium] update def pullLong(): Long =
    if kind == Leaf.Longs then
      if start == end then throw new java.util.NoSuchElementException("pull from an empty queue")
      val place = (end - 1) & mask
      end = place
      Universal.cast[scala.Array[Long]](store)(place)
    else Universal.cast[Long](retract())

  // The element `index` places behind the front, which stays where it is.
  def apply(index: Int): element =
    if index < 0 || index >= size then throw new java.lang.IndexOutOfBoundsException(index)
    Universal.cast[element](Leaf.read(store, kind, (start + index) & mask))

  // The element `index` places behind the front, or `absent` if the queue has none there: the
  // total read, which the `head` and `last` extensions in rudiments call with `Unset`.
  def probe[absent](index: Int, absent: absent): element | absent =
    if index < 0 || index >= size then absent
    else Universal.cast[element](Leaf.read(store, kind, (start + index) & mask))

  // Every element in turn, from the front.
  def each(lambda: element => Unit): Unit =
    val visit = Universal.cast[Any => Unit](lambda)
    val count = size
    val capacity = mask + 1
    val ahead = if count < capacity - start then count else capacity - start
    Leaf.each(store, kind, start, ahead, visit)
    if ahead < count then Leaf.each(store, kind, 0, count - ahead, visit)

  // Empties the queue, which keeps its array: one which is filled and emptied over and over
  // makes no more arrays than it needed the first time.
  update def clear(): Unit =
    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      java.util.Arrays.fill(Universal.cast[Leaf.Slots^](store), null)

    start = 0
    end = 0

object Queue:
  private[proscenium] inline val Least = 16

  // A new, empty queue, to hold and to write.
  def apply[element]()(using shape: Sequence.Shape[element]): Queue[element]^ =
    new Queue[element](shape.kind)
