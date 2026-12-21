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
// from the array's end to its beginning. The array's length is a power of two, so that a place
// is found with a mask, and it doubles when it is full; it never shrinks.
//
// The array is of the elements' own kind (see `Series.Shape`), so a queue of integers holds
// them unboxed, and `add` and `take` of an `Int` or a `Long` which is known to be one where it
// is written neither box nor unbox.
//
// A queue is mutable and exclusive: only a reference which is not shared may write it.
final class Queue[element] private[proscenium] (kind: Int) extends caps.Mutable:
  private var store: AnyRef = Leaf.allocate(kind, Queue.Least)
  private var mask: Int = Queue.Least - 1
  private var start: Int = 0
  private var count: Int = 0

  def size: Int = count

  // Twice the room, with the elements in order from the new array's beginning.
  private update def grow(): Unit =
    val capacity = mask + 1
    val larger = Leaf.allocate(kind, capacity << 1)
    val ahead = capacity - start
    Leaf.move(store, start, larger, 0, ahead)
    Leaf.move(store, 0, larger, ahead, start)
    store = larger
    mask = (capacity << 1) - 1
    start = 0

  // Adds `element` at the back.
  inline update def add(element: element): Unit =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => addInt(Universal.cast[Int](element))
      case _: Long => addLong(Universal.cast[Long](element))
      case _       => append(element)

  private[proscenium] update def append(element: element): Unit =
    if count > mask then grow()

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      val slots = Universal.cast[Leaf.Slots^](store)
      slots((start + count) & mask) = Universal.cast[AnyRef | Null](element)
    else Leaf.write(store, kind, (start + count) & mask, element)

    count += 1

  private[proscenium] update def addInt(value: Int): Unit =
    if kind == Leaf.Ints then
      if count > mask then grow()
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Int]^](store)((start + count) & mask) = value
      count += 1
    else append(Universal.cast[element](value))

  private[proscenium] update def addLong(value: Long): Unit =
    if kind == Leaf.Longs then
      if count > mask then grow()
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Long]^](store)((start + count) & mask) = value
      count += 1
    else append(Universal.cast[element](value))

  // Puts `element` at the front: it is the next to be taken.
  inline update def prepend(element: element): Unit =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => prependInt(Universal.cast[Int](element))
      case _: Long => prependLong(Universal.cast[Long](element))
      case _       => precede(element)

  private[proscenium] update def precede(element: element): Unit =
    if count > mask then grow()
    start = (start - 1) & mask

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      Universal.cast[Leaf.Slots^](store)(start) = Universal.cast[AnyRef | Null](element)
    else Leaf.write(store, kind, start, element)

    count += 1

  private[proscenium] update def prependInt(value: Int): Unit =
    if kind == Leaf.Ints then
      if count > mask then grow()
      start = (start - 1) & mask
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Int]^](store)(start) = value
      count += 1
    else precede(Universal.cast[element](value))

  private[proscenium] update def prependLong(value: Long): Unit =
    if kind == Leaf.Longs then
      if count > mask then grow()
      start = (start - 1) & mask
      // [ownership] the array of a queue is its own
      Universal.cast[scala.Array[Long]^](store)(start) = value
      count += 1
    else precede(Universal.cast[element](value))

  // Takes the element at the front, the oldest, and gives it back: the queue has one.
  inline update def take(): element =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => Universal.cast[element](takeInt())
      case _: Long => Universal.cast[element](takeLong())
      case _       => remove()

  private[proscenium] update def remove(): element =
    if count == 0 then throw new java.util.NoSuchElementException("take from an empty queue")
    val place = start
    start = (place + 1) & mask
    count -= 1

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      val slots = Universal.cast[Leaf.Slots^](store)
      val value = slots(place)
      slots(place) = null
      Universal.cast[element](value)
    else Universal.cast[element](Leaf.read(store, kind, place))

  private[proscenium] update def takeInt(): Int =
    if kind == Leaf.Ints then
      if count == 0 then throw new java.util.NoSuchElementException("take from an empty queue")
      val value = Universal.cast[scala.Array[Int]](store)(start)
      start = (start + 1) & mask
      count -= 1
      value
    else Universal.cast[Int](remove())

  private[proscenium] update def takeLong(): Long =
    if kind == Leaf.Longs then
      if count == 0 then throw new java.util.NoSuchElementException("take from an empty queue")
      val value = Universal.cast[scala.Array[Long]](store)(start)
      start = (start + 1) & mask
      count -= 1
      value
    else Universal.cast[Long](remove())

  // Takes the element at the back, the newest, and gives it back: the queue has one.
  inline update def pull(): element =
    inline scala.compiletime.erasedValue[element] match
      case _: Int  => Universal.cast[element](pullInt())
      case _: Long => Universal.cast[element](pullLong())
      case _       => retract()

  private[proscenium] update def retract(): element =
    if count == 0 then throw new java.util.NoSuchElementException("pull from an empty queue")
    count -= 1
    val place = (start + count) & mask

    if kind == Leaf.References then
      // [ownership] the array of a queue is its own
      val slots = Universal.cast[Leaf.Slots^](store)
      val value = slots(place)
      slots(place) = null
      Universal.cast[element](value)
    else Universal.cast[element](Leaf.read(store, kind, place))

  private[proscenium] update def pullInt(): Int =
    if kind == Leaf.Ints then
      if count == 0 then throw new java.util.NoSuchElementException("pull from an empty queue")
      count -= 1
      Universal.cast[scala.Array[Int]](store)((start + count) & mask)
    else Universal.cast[Int](retract())

  private[proscenium] update def pullLong(): Long =
    if kind == Leaf.Longs then
      if count == 0 then throw new java.util.NoSuchElementException("pull from an empty queue")
      count -= 1
      Universal.cast[scala.Array[Long]](store)((start + count) & mask)
    else Universal.cast[Long](retract())

  // The element `index` places behind the front, which stays where it is.
  def apply(index: Int): element =
    if index < 0 || index >= count then throw new java.lang.IndexOutOfBoundsException(index)
    Universal.cast[element](Leaf.read(store, kind, (start + index) & mask))

  // The element `index` places behind the front, or `absent` if the queue has none there: the
  // total read, which the `front` and `back` extensions in rudiments call with `Unset`.
  def probe[absent](index: Int, absent: absent): element | absent =
    if index < 0 || index >= count then absent
    else Universal.cast[element](Leaf.read(store, kind, (start + index) & mask))

  // Every element in turn, from the front.
  def each(lambda: element => Unit): Unit =
    val visit = Universal.cast[Any => Unit](lambda)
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
    count = 0

object Queue:
  private[proscenium] inline val Least = 16

  // A new, empty queue, to hold and to write.
  def apply[element]()(using shape: Series.Shape[element]): Queue[element]^ =
    new Queue[element](shape.kind)
