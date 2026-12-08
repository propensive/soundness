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

import java.lang.foreign.{MemorySegment, ValueLayout}
import java.nio.ByteOrder

import prepositional.*

// A collection of bytes which need not be in an array on the heap: a file which is mapped
// into memory, or memory which another language allocated. It is `Vectorizable`, so a loop
// takes it as it takes any other collection of bytes; and it lends the loop not an array, but
// the segment of memory its bytes lie in, for as long as the loop runs. The loop reads the
// segment where it is, and copies none of it onto the heap.
//
// A loop takes a segment of fewer than 2³¹ bytes; a longer one is taken a slice at a time.
//
// There are such collections on the JVM alone, since the segments are the JVM's.
object Offheap:
  object Updatable:
    // A segment of memory is stored into if it is not read-only, which only the segment
    // knows: a store into one which is fails when the loop runs.
    given segment: MemorySegment is Updatable:
      def entrust[result](collection: MemorySegment^)
        ( lambda: MemorySegment^{collection} => result )
      :   result =

        lambda(collection)

  // What a loop can store into, of the collections which lend a segment of memory: the twin
  // of `phalanx.Updatable`, which lends an array.
  trait Updatable extends Typeclass:
    def entrust[result](collection: Self^)(lambda: MemorySegment^{collection} => result): result

  private val order: ByteOrder = ByteOrder.LITTLE_ENDIAN.nn
  private val short: ValueLayout.OfShort = ValueLayout.JAVA_SHORT_UNALIGNED.nn.withOrder(order).nn
  private val int: ValueLayout.OfInt = ValueLayout.JAVA_INT_UNALIGNED.nn.withOrder(order).nn
  private val long: ValueLayout.OfLong = ValueLayout.JAVA_LONG_UNALIGNED.nn.withOrder(order).nn

  // The byte of a segment at `place`, and the two, four or eight bytes from there on as one
  // whole number, the least significant byte first; and the same, stored there. They are what
  // the loops which take one element at a time read and write a segment with, as
  // `phalanx.internal` has for an array.
  def load8(segment: MemorySegment, place: Int): Byte =
    segment.get(ValueLayout.JAVA_BYTE.nn, place.toLong)

  def load16(segment: MemorySegment, place: Int): Short = segment.get(short, place.toLong)
  def load32(segment: MemorySegment, place: Int): Int = segment.get(int, place.toLong)
  def load64(segment: MemorySegment, place: Int): Long = segment.get(long, place.toLong)

  def store8(segment: MemorySegment, place: Int, value: Byte): Unit =
    segment.set(ValueLayout.JAVA_BYTE.nn, place.toLong, value)

  def store16(segment: MemorySegment, place: Int, value: Short): Unit =
    segment.set(short, place.toLong, value)

  def store32(segment: MemorySegment, place: Int, value: Int): Unit =
    segment.set(int, place.toLong, value)

  def store64(segment: MemorySegment, place: Int, value: Long): Unit =
    segment.set(long, place.toLong, value)

trait Offheap extends Vectorizable:
  type Operand = Byte

  def lend[result](collection: Self^{scala.caps.any.rd})
    ( lambda: MemorySegment^{collection} => result )
  :   result
