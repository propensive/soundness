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

import scala.caps

import anticipation.*
import denominative.*
import prepositional.*
import zephyrine.*

// What can be taken into a SIMD loop, to be read. `Operand` is the element. An instance is one
// of two kinds, which say how the storage is reached, and so what a loop over it may do.
// Either way the loop is lent the array which holds the elements, with the offset and the
// length of the stretch it may use, only for as long as it runs; an instance gets them from
// one of Zephyrine's windows, a `Region`, so that the stretch is in range by construction.
//
// Reading is all that an instance offers. A collection whose lane a loop stores into must be
// `Updatable` as well.
object Vectorizable:
  // A collection which is all there at once, whose array is lent to the loop to read. Several
  // of these can be in one loop, each read at the same position.
  trait Contiguous extends Vectorizable:
    def lend[result](collection: Self^{caps.any.rd})
      ( lambda: (scala.Array[Operand], Int, Int) => result )
    :   result

  // A source whose elements arrive in parts, such as a cursor: each part is lent in turn to
  // a lambda which gives the number of its elements it has taken. If it takes fewer than it
  // was lent, the loop has all it needs: nothing more is asked of the source, which is left
  // at the first element not taken. A loop over such a source has no other collection, since
  // the parts of two would not line up.
  trait Chunked extends Vectorizable:
    def relay(source: Self^)(lambda: (scala.Array[Operand], Int, Int) => Int): Unit

  // A collection of bytes which need not be in an array on the heap: an `Offheap`, such as
  // a file which is mapped into memory. It is all there at once, and can share a loop with
  // others. The loop reads it where it lies, through the `Offheap` itself, and with vector
  // instructions wherever the `Offheap` lends its memory; and stores into it if it is a
  // `Holding`, which needs no instance of `Updatable`.
  trait Detached extends Vectorizable

  // A collection which lies in the memory of a device, such as a GPU, and not in this
  // program's. It lends nothing: a loop over it is compiled for the device and runs there, so
  // it is the collection of a `simt` loop, and of no other. The loop stores into it as it
  // reads it, and needs no instance of `Updatable`.
  trait Resident extends Vectorizable

  // Bytes which lie wherever an `Offheap` has them.
  given offheap: [captures^, offheap <: Offheap^{captures}] => offheap is Detached:
    type Operand = Byte

  // An array of any primitive type, frozen or not. Which of those types a loop can be
  // compiled for is the macro's to say.
  given primitives: [element <: AnyVal] => Array[element] is Contiguous:
    type Operand = element

    def lend[result](collection: Array[element]^{caps.any.rd})
      ( lambda: (scala.Array[element], Int, Int) => result )
    :   result =

      Region.spanning[element, result](collection): region =>
        range => region.borrow[result](range)(lambda)

  // A cursor is read from where it stands. What it has buffered is one part; the next is
  // asked for only when the loop has taken the whole of the last, so a search which finds
  // its element never waits for input which comes after it.
  given cursor: [cap^] => Cursor[Data, cap] is Chunked:
    type Operand = Byte

    def relay(source: Cursor[Data, cap]^)(lambda: (scala.Array[Byte], Int, Int) => Int): Unit =
      def recur(): Unit =
        if source.more then
          val size = source.available
          val taken = source.lend[Int]: region => range => region.borrow[Int](range)(lambda)
          source.skip(taken)
          if taken >= size then recur()

      recur()

  // A stream is read from where it stands, a refill at a time. One which is read to its end
  // is closed. One whose loop was settled before the end is left open, at the first element
  // the loop did not take, for whatever reads it next.
  given stream: (buffering: Buffering) => (Stream[Data] over Credit) is Chunked:
    type Operand = Byte

    def relay(source: (Stream[Data] over Credit)^)
      ( lambda: (scala.Array[Byte], Int, Int) => Int )
    :   Unit =

      val block = buffering.transfer(Substrate.Bytes)

      def recur(): Unit = source.refill(Credit(block)) match
        case count: Int =>
          val taken = source.lend[Int]: region => range => region.borrow[Int](range)(lambda)
          source.skip(taken)
          if taken >= count then recur()

        case _ =>
          source.close()

      recur()

  // The instance which a binder asks for: one for the collection's type, or for a type which
  // that one refines, as an array made with a literal length refines `Array` by being `Sized`.
  type For[collection, element] = Vectorizable { type Self >: collection; type Operand = element }

trait Vectorizable extends Typeclass, Operable
