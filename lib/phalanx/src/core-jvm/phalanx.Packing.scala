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

import jdk.incubator.vector.{ByteVector, DoubleVector, FloatVector, IntVector, LongVector,
    ShortVector, VectorShuffle, VectorSpecies}

// How a vector's kept lanes are brought together where the processor has no instruction which
// does it. The Vector API's `compress` is one instruction where there is one, and elsewhere an
// imitation many times slower than taking an element at a time. A vector can instead be
// rearranged by a shuffle which puts its kept lanes first, in order, and there are few enough
// patterns of kept lanes for every such shuffle to be made beforehand and looked up by the
// bits of the mask: the method of the vectorized quicksort described at
// https://jbaker.io/2022/06/09/vectors-in-java/.
//
// The shuffles are of vectors of 128 bits, which are the only ones the method has been
// measured upon; `narrow` says whether a vector here is one. A vector of bytes has sixteen
// lanes, and 65,536 patterns, so it is packed as two halves of eight, each by one of 256
// shuffles: those for the upper half follow those for the lower.
//
// This is loaded only where a kernel of vectors runs, as the Vector API must be for it to be.
object Packing:
  val narrow: Boolean = ByteVector.SPECIES_PREFERRED.nn.vectorBitSize() == 128

  // The shuffle for each pattern of each run of `width` lanes: the kept lanes of the run come
  // first, in order. The lanes after them are not kept by whoever stores the vector, so each is
  // left where it was.
  private def shuffles[boxed](species: VectorSpecies[boxed], width: Int)
  :   Array[VectorShuffle[boxed]]^{} =

    val count: Int = (species.length()/width) << width
    val table: Array[VectorShuffle[boxed]]^ = Array.allocate[VectorShuffle[boxed]](count)
    fill(species, width, table, 0, count)
    Array.freeze(table)

  @tailrec
  private def fill[boxed]
    ( species: VectorSpecies[boxed],
      width:   Int,
      table:   Array[VectorShuffle[boxed]]^,
      index:   Int,
      count:   Int )
  :   Unit =

    if index < count then
      val pattern: Long = (index & ((1 << width) - 1)).toLong
      val base: Int = (index >>> width)*width

      table(index) = VectorShuffle.fromOp[boxed](species, lane =>
        if lane >= java.lang.Long.bitCount(pattern) then lane else
          val kept: Long = java.lang.Long.expand(1L << lane, pattern)
          base + java.lang.Long.numberOfTrailingZeros(kept)).nn

      fill(species, width, table, index + 1, count)

  private val byteShuffles = shuffles(ByteVector.SPECIES_128.nn, 8)
  private val shortShuffles = shuffles(ShortVector.SPECIES_128.nn, 8)
  private val intShuffles = shuffles(IntVector.SPECIES_128.nn, 4)
  private val longShuffles = shuffles(LongVector.SPECIES_128.nn, 2)
  private val floatShuffles = shuffles(FloatVector.SPECIES_128.nn, 4)
  private val doubleShuffles = shuffles(DoubleVector.SPECIES_128.nn, 2)

  def bytes(pattern: Int): VectorShuffle[java.lang.Byte] = byteShuffles(pattern)
  def shorts(pattern: Int): VectorShuffle[java.lang.Short] = shortShuffles(pattern)
  def ints(pattern: Int): VectorShuffle[java.lang.Integer] = intShuffles(pattern)
  def longs(pattern: Int): VectorShuffle[java.lang.Long] = longShuffles(pattern)
  def floats(pattern: Int): VectorShuffle[java.lang.Float] = floatShuffles(pattern)
  def doubles(pattern: Int): VectorShuffle[java.lang.Double] = doubleShuffles(pattern)
