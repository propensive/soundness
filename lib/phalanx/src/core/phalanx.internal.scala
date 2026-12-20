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

import anticipation.*
import denominative.*
import hypotenuse.*
import prepositional.*
import rudiments.*
import vacuous.*
import zephyrine.*

object internal:
  // What a binder's lambda supplies to the binders inside it, which is how each of them knows
  // that it is not the outermost.
  final class Scope private[phalanx] ()

  // The body of everything which is read by the macro and so is never run.
  def phantom: Nothing =
    throw java.lang.IllegalStateException("phalanx: a lane was used outside a loop")

  // A vector kernel is the body of a `Kernel`, and so is compiled into a class of its own. A
  // class which holds a loop therefore names nothing of the Vector API itself, and still loads
  // and verifies on a JVM which was started without `jdk.incubator.vector`.
  trait Kernel[+result]:
    def run(): result

  // The loop of a duct: `length` elements of `input`, from `origin`, each made into the
  // element at the same place of `output`, from `destination`.
  trait Loop:
    def run
      ( input:       scala.Array[Byte],
        origin:      Int,
        output:      scala.Array[Byte]^,
        destination: Int,
        length:      Int )
    :   Unit

  // As `sweep`, for a loop which keeps only some of its elements, and says how many: the
  // array is as long as that.
  def gather[element](length: Int, tag: scala.reflect.ClassTag[element])
    ( fill: scala.Array[element]^ => Int )
  :   Swept[element] =

    given scala.reflect.ClassTag[element] = tag
    val array: Array[element]^ = Array.allocate[element](length)
    val kept: Int = fill(array.raw)
    val whole: Array[element]^{} = Array.freeze(array)
    Swept(if kept == length then whole else whole.segment(Prim till kept.z))

  // A duct made from a lambda. Each step is one run of its loop, over as many elements as
  // the input holds and the output has room for. Each element of the input is one of the
  // output, so the demand downstream is the demand upstream.
  final class Stage(loop: Loop) extends Duct[Data, Data]:
    type Transport = Credit
    type Upstream = Credit

    def regulation: Credit is Regulation = Regulation.credit
    def translate(demand: Credit): Credit = demand

    def step
      ( source: Region[Data]^{scala.caps.any.rd} )
      ( range: Interval in source.type )
      ( target: Slate[Data] )
      ( space: Interval in target.type )
    :   Duct.Progress =

      source.borrow[Duct.Progress](range): (input, origin, available) =>
        target.borrow[Duct.Progress](space): (output, destination, room) =>
          val length: Int = available.min(room)
          loop.run(input, origin, output, destination, length)
          Duct.Progress(length, length)

  // What a loop does with the permit it needed: nothing, but the loop has named it.
  inline def permitted(permit: Reassociation): Unit = ()

  // How a swept lane leaves its loop: see `protointernal.loop`.
  final class Swept[element](val array: Array[element]^{})

  // An array for a loop to fill with what it sweeps, frozen once the loop has filled it.
  def sweep[element](length: Int, tag: scala.reflect.ClassTag[element])
    ( fill: scala.Array[element]^ => Unit )
  :   Swept[element] =

    val array: Array[element]^ = Array.allocate[element](length)(using tag)
    fill(array.raw)
    Swept(Array.freeze(array))

  // How the positions which a loop found leave it, as a swept lane does.
  final class Located(val array: Array[Ordinal]^{})

  // An array of `count` positions for a loop to fill, frozen once the loop has filled it.
  def locate(count: Int)(fill: scala.Array[Ordinal]^ => Unit): Located =
    val array: Array[Ordinal]^ = Array.allocate[Ordinal](count)
    fill(array.raw)
    Located(Array.freeze(array))

  // The positions of the elements of one vector which satisfy a condition, from the bits of
  // its mask: the lowest bit is the element at `origin`. They are written into `target` from
  // `count` on, in order.
  @tailrec
  def scatter(bits: Long, origin: Int, target: scala.Array[Ordinal]^, count: Int): Unit =
    if bits != 0L then
      target(count) = Ordinal.zerary(origin + java.lang.Long.numberOfTrailingZeros(bits))
      scatter(bits & (bits - 1L), origin, target, count + 1)

  // Lends an `Offheap` to a loop which reads it, and a `Holding` to one which stores into it.
  def viewed[result](view: Offheap^)(lambda: Offheap^{view} => result): result = lambda(view)
  def held[result](holding: Holding^)(lambda: Holding^{holding} => result): result = lambda(holding)

  // What `load8`, `store8` and the rest below are for an array, for bytes which lie wherever
  // an `Offheap` has them: the loops which take one element at a time read and write through
  // the `Offheap` itself, whose whole numbers have their least significant byte first.
  object offheap:
    inline def load8(view: Offheap^, place: Int): Byte = view.u8(place.toLong).toByte
    inline def load16(view: Offheap^, place: Int): Short = view.u16(place.toLong).toShort
    inline def load32(view: Offheap^, place: Int): Int = view.i32(place.toLong)
    inline def load64(view: Offheap^, place: Int): Long = view.u64(place.toLong)

    inline def store8(holding: Holding^, place: Int, value: Byte): Unit =
      holding.set8(place.toLong, value.toInt)

    inline def store16(holding: Holding^, place: Int, value: Short): Unit =
      holding.set16(place.toLong, value.toInt)

    inline def store32(holding: Holding^, place: Int, value: Int): Unit =
      holding.set32(place.toLong, value.toLong)

    inline def store64(holding: Holding^, place: Int, value: Long): Unit =
      holding.set64(place.toLong, value)

  inline def load8(bytes: scala.Array[Byte], place: Int): Byte = bytes(place)
  inline def store8(bytes: scala.Array[Byte]^, place: Int, value: Byte): Unit = bytes(place) = value

  // The two, four or eight bytes of an array from `place` on, as one whole number, the least
  // significant byte first; and the bytes of such a number, stored there.
  inline def load16(bytes: scala.Array[Byte], place: Int): Short =
    ((bytes(place) & 0xff) | (bytes(place + 1) << 8)).toShort

  inline def load32(bytes: scala.Array[Byte], place: Int): Int =
    (bytes(place) & 0xff) | ((bytes(place + 1) & 0xff) << 8) | ((bytes(place + 2) & 0xff) << 16) |
      (bytes(place + 3) << 24)

  inline def load64(bytes: scala.Array[Byte], place: Int): Long =
    (load32(bytes, place) & 0xffffffffL) | (load32(bytes, place + 4).toLong << 32)

  inline def store16(bytes: scala.Array[Byte]^, place: Int, value: Short): Unit =
    bytes(place) = value.toByte
    bytes(place + 1) = (value >> 8).toByte

  inline def store32(bytes: scala.Array[Byte]^, place: Int, value: Int): Unit =
    bytes(place) = value.toByte
    bytes(place + 1) = (value >> 8).toByte
    bytes(place + 2) = (value >> 16).toByte
    bytes(place + 3) = (value >> 24).toByte

  inline def store64(bytes: scala.Array[Byte]^, place: Int, value: Long): Unit =
    store32(bytes, place, value.toInt)
    store32(bytes, place + 4, (value >>> 32).toInt)

  // For a store into a collection which a loop takes in groups of `size`: the number, for
  // each lane of a vector of whole groups, of the group it is in, which is the lane of a
  // vector of one of each group which goes there.
  def spread(lanes: Int, size: Int): scala.Array[Int]^ =
    val places: scala.Array[Int]^ = new scala.Array[Int](lanes)
    number(places, 0, size)
    places

  @tailrec
  private def number(places: scala.Array[Int]^, lane: Int, size: Int): Unit =
    if lane < places.length then
      places(lane) = lane/size
      number(places, lane + 1, size)

  // For the bytes of elements whose most significant byte is first: the number, for each
  // lane of a vector of bytes in groups of `size`, of the lane which is as far from the end
  // of its group as that one is from the start.
  def mirrored(lanes: Int, size: Int): scala.Array[Int]^ =
    val places: scala.Array[Int]^ = new scala.Array[Int](lanes)
    reverse(places, 0, size)
    places

  @tailrec
  private def reverse(places: scala.Array[Int]^, lane: Int, size: Int): Unit =
    if lane < places.length then
      places(lane) = Math.min(lane/size*size + size - 1 - lane%size, places.length - 1)
      reverse(places, lane + 1, size)

  // The lanes of a vector of whole groups of `size` which are the place `phase` in each of
  // the first `groups` of them, as the bits of a mask.
  def phased(groups: Int, size: Int, phase: Int): Long =
    @tailrec
    def recur(group: Int, bits: Long): Long =
      if group >= groups then bits else recur(group + 1, bits | (1L << (group*size + phase)))

    recur(0, 0L)

  // The first `2^bits` entries of a table, nought where the table has no entry, in an array
  // long enough to be loaded as a vector of any width, or for a table of more than sixteen
  // entries, as four of them.
  def padded[element <: AnyVal]
    ( table: Array[element]^{}, tag: scala.reflect.ClassTag[element], bits: Int )
  :   Array[element]^{} =

    val buffer: Array[element]^ = Array.allocate[element](if bits <= 4 then 64 else 256)(using tag)

    Vectorizable.primitives[element].lend[Unit](table): (source, offset, length) =>
      java.lang.System.arraycopy(source, offset, buffer.raw, 0, Math.min(1 << bits, length))

    Array.freeze(buffer)

  // The array which `Vectorizable.primitives` lends, whole, to be read; and the one which
  // `Updatable.primitives` entrusts, to be written. A loop over arrays takes them through
  // these instead, which are ordinary calls, so the rest of the loop is not a closure for
  // each of its collections, made and called every time the loop runs. The second takes its
  // collection as an exclusive reference, as `entrust` does, so a frozen array is refused.
  def readable[element <: AnyVal](collection: Array[element]^{scala.caps.any.rd})
  :   scala.Array[element] =

    Universal.cast[scala.Array[element]](collection)

  def writable[element <: AnyVal](collection: Array[element]^): scala.Array[element]^ =

    collection.raw

  // Lends a table to a loop, padded.
  def tabled[element <: AnyVal, result]
    ( table: Array[element]^{}, tag: scala.reflect.ClassTag[element], bits: Int )
    ( lambda: (scala.Array[element], Int, Int) => result )
  :   result =

    Vectorizable.primitives[element].lend[result](padded[element](table, tag, bits))(lambda)

  // How the map of what a loop found leaves it, as a swept lane does.
  final class Charted(val array: Array[B64]^{})

  // An array of as many words as hold a bit for each of `length` elements, all clear, for a
  // loop to set bits in, frozen once the loop has done.
  def chart(length: Int)(fill: scala.Array[B64]^ => Unit): Charted =
    val array: Array[B64]^ = Array.allocate[B64]((length + 63)/64)
    fill(array.raw)
    Charted(Array.freeze(array))

  // Sets bits in a map: those of `bits`, of which the lowest is the bit of the element at
  // `position`. They may fall across two words.
  def imprint(bits: Long, position: Int, target: scala.Array[B64]^): Unit =
    if bits != 0L then
      val word: Int = position >>> 6
      val shift: Int = position & 63
      target(word) = target(word) | B64(bits << shift)

      if shift != 0 && (bits >>> (64 - shift)) != 0L
      then target(word + 1) = target(word + 1) | B64(bits >>> (64 - shift))

  // A window of bytes as a collection of a loop: one of Zephyrine's windows, a `Region` or a
  // `Slate`, together with the interval of it which was lent with it. Zephyrine keeps the two
  // apart, so that a window is a reference and a `Long` and never an object; a loop is given
  // them together, by `region.simd(range)` and `slate.simd(space)`, which make one of these for
  // as long as the loop runs. The interval is branded to its window, so that what the loop
  // reaches is in range by construction, as it is for whoever lent the window.
  object Window:
    // What a loop over a window which was lent to be read needs of it, given to a lambda which
    // is inlined: no lambda is made. The window is bound here, where its type can say that it
    // captures its region; the macro which writes a loop cannot name that.
    inline def open[result](window: Reading^)
      ( inline body: (scala.Array[Byte], Int, Int) => result )
    :   result =

      body(window.array, window.offset, window.length)

    object Reading:
      given vectorizable: Reading is Vectorizable.Contiguous:
        type Operand = Byte

        def lend[result](window: Reading^{scala.caps.any.rd})
          ( lambda: (scala.Array[Byte], Int, Int) => result )
        :   result =

          window.region.borrow[result](window.range)(lambda)

    // A window which was lent to be read. It is `Vectorizable` and not `Updatable`: there is
    // nothing to write through.
    final class Reading(val region: Region[Data]^{scala.caps.any.rd})
      ( val range: Interval in region.type ):

      // What `lend` gives its lambda, each on its own, so that a loop over a window takes
      // them directly, with no lambda to make.
      // The array outlives no borrow of the region here, as a lambda's would not: a loop reads
      // it where the window was lent, and the binder which makes the window confines it there.
      def array: scala.Array[Byte] =
        given Unsafe = Unsafe
        Universal.cast[scala.Array[Byte]](region.unsafeRaw)

      def offset: Int = region.borrow[Int](range): (_, offset, _) => offset
      def length: Int = region.borrow[Int](range): (_, _, length) => length

    object Writing:
      given vectorizable: Writing is Vectorizable.Contiguous:
        type Operand = Byte

        def lend[result](window: Writing^{scala.caps.any.rd})
          ( lambda: (scala.Array[Byte], Int, Int) => result )
        :   result =

          window.slate.borrow[result](window.space)(lambda(_, _, _))

      given updatable: Writing is Updatable:
        type Operand = Byte

        def entrust[result](window: Writing^)(lambda: (scala.Array[Byte]^, Int, Int) => result)
        :   result =

          window.slate.borrow[result](window.space)(lambda)

    // A window which was lent to be written. A loop may store into it, and may read what is
    // there, which is whatever was left in it.
    final class Writing(val slate: Slate[Data])(val space: Interval in slate.type)

  // The marker which an inner binder leaves. It holds what the outermost binder needs of it:
  // the collection, its instance, and the lambda.
  def bound[collection, element, result]
    ( source: collection^, vectorizable: Vectorizable.For[collection, element] )
    ( body: Scope ?=> Lane[element] => result )
  :   result =

    phantom

  transparent inline def binding[collection, element, result]
    ( inline source:       collection^,
      inline vectorizable: Vectorizable.For[collection, element],
      inline backend:      Simd.Backend )
    ( inline body: Scope ?=> Lane[element] => result )
  :   Any =

    $ {
        phalanx.protointernal.loop
          ( '{bound[collection, element, result](source, vectorizable)(body)}, 'backend )
      }
