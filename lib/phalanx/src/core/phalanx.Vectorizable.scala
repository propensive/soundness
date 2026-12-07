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

// What can be taken into a SIMD loop. `Operand` is the element, and `Medium` the Zephyrine
// medium whose storage holds it. An instance is one of two kinds, which say how the storage
// is reached, and so what a loop over it may do.
object Vectorizable:
  // A collection which is all there at once: its storage is lent whole, for as long as the
  // loop runs, and the loop never holds it afterwards. A loop which only reads the collection
  // is lent a Zephyrine `Region`, with the extent which may be read, and one which stores
  // into it a `Slate`, which can only be had of an exclusive reference: so a frozen collection
  // can be read by a loop, but never written. Several of these can be in one loop, each
  // read at the same position.
  trait Contiguous extends Vectorizable:
    def lend[result](collection: Self^{caps.any.rd})
      ( lambda: (region: Region[Medium]) => (Interval in region.type) => result )
    :   result

    def entrust[result](collection: Self^)
      ( lambda: (slate: Slate[Medium]) => (Interval in slate.type) => result )
    :   result

  // A source whose elements arrive in parts, such as a cursor: each part is lent in turn, as
  // a `Region`, to a lambda which gives the number of its elements it has taken. If it takes
  // fewer than it was lent, the loop has all it needs: nothing more is asked of the source,
  // which is left at the first element not taken. A loop over such a source has no other
  // collection, since the parts of two would not line up, and cannot store.
  trait Sequential extends Vectorizable:
    def sweep(source: Self^)
      ( lambda: (region: Region[Medium]) => (Interval in region.type) => Int )
    :   Unit

  given bytes: Array[Byte] is Contiguous:
    type Operand = Byte
    type Form = Data

    def lend[result](collection: Array[Byte]^{caps.any.rd})
      ( lambda: (region: Region[Data]) => (Interval in region.type) => result )
    :   result =

      Region.spanning[result](collection)(lambda)

    def entrust[result](collection: Array[Byte]^)
      ( lambda: (slate: Slate[Data]) => (Interval in slate.type) => result )
    :   result =

      Slate.spanning[result](collection)(lambda)

  // A cursor is read from where it stands. What it has buffered is one part; the next is
  // asked for only when the loop has taken the whole of the last, so a search which finds
  // its element never waits for input which comes after it.
  given cursor: [cap^] => Cursor[Data, cap] is Sequential:
    type Operand = Byte
    type Form = Data

    def sweep(source: Cursor[Data, cap]^)
      ( lambda: (region: Region[Data]) => (Interval in region.type) => Int )
    :   Unit =

      def recur(): Unit =
        if source.more then
          val size = source.available
          val taken = source.lend[Int](lambda)
          source.skip(taken)
          if taken >= size then recur()

      recur()

  // A stream is read from where it stands, a refill at a time. One which is read to its end
  // is closed. One whose loop was settled before the end is left open, at the first element
  // the loop did not take, for whatever reads it next.
  given stream: (buffering: Buffering) => (Stream[Data] over Credit) is Sequential:
    type Operand = Byte
    type Form = Data

    def sweep(source: (Stream[Data] over Credit)^)
      ( lambda: (region: Region[Data]) => (Interval in region.type) => Int )
    :   Unit =

      val block = buffering.transfer(Substrate.Bytes)

      def recur(): Unit = source.refill(Credit(block)) match
        case count: Int =>
          val taken = source.lend[Int](lambda)
          source.skip(taken)
          if taken >= count then recur()

        case _ =>
          source.close()

      recur()

trait Vectorizable extends Typeclass, Operable, Formal:
  type Medium = Form
