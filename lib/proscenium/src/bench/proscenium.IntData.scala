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

// The keys, and three maps of them, for one size: the unboxed table `Map.build` makes for
// `Int` keys and `Int` values, the generic table of boxes it makes when it knows the key type
// only as a type parameter, and the standard library's persistent map. Each is read through
// the `stdlib` bridge, the interface every map has.
final class IntData(val size: Int):
  val keys: Array[Int]^{} = Array.tabulate(size) { index => index*7919 + 13 }

  // The keys shuffled, to be looked up in that order. In the order they were added, or in any
  // other with an even stride, their slots are an even stride apart too, which a processor's
  // prefetcher follows and a real workload does not offer.
  val sought: Array[Int]^{} =
    val shuffled: Array[Int]^ = Array.allocate[Int](size)
    val random = new java.util.Random(2718281828L)
    var index = 0

    // Bounded by the keys.
    while index < size do
      shuffled(index) = keys(index)
      index += 1

    // Bounded by the keys: Fisher and Yates' shuffle.
    while index > 1 do
      val other = random.nextInt(index)
      index -= 1
      val held = shuffled(index)
      shuffled(index) = shuffled(other)
      shuffled(other) = held

    Array.freeze(shuffled)

  // What `Map.build` makes for these types: the unboxed table.
  def buildUnboxed(): Map[Int, Int] =
    Map.build[Int, Int]: map =>
      var index = 0

      // Bounded by the keys.
      while index < size do
        map(keys(index)) = index
        index += 1

  // The table of boxes, which `Map.build` makes when it knows the key type only as a type
  // parameter: what it made for these types before there was an unboxed one.
  def boxes[key: Discernible](keys: Array[key]^{}): sci.Map[key, Int] =
    val built = Map.build[key, Int]: map =>
      var index = 0

      // Bounded by the keys.
      while index < size do
        map(keys(index)) = index
        index += 1

    built.stdlib

  def buildGeneric(): sci.Map[Int, Int] = boxes[Int](keys)

  def buildStdlib(): sci.Map[Int, Int] =
    val builder = sci.HashMap.newBuilder[Int, Int]
    var index = 0

    // Bounded by the keys.
    while index < size do
      builder.addOne((keys(index), index))
      index += 1

    builder.result()

  lazy val generic: sci.Map[Int, Int] = buildGeneric()
  lazy val unboxed: Map[Int, Int] = buildUnboxed()
  lazy val stdlib: sci.Map[Int, Int] = buildStdlib()

  // Every key looked up once, displaced by `offset`: none for keys which are there, one for
  // keys which are not.
  def read(map: sci.Map[Int, Int], offset: Int): Long =
    var total = 0L
    var index = 0

    // Bounded by the keys.
    while index < size do
      total += map.getOrElse(sought(index) + offset, -1)
      index += 1

    total

  def readGeneric(offset: Int): Long = read(generic, offset)

  def readUnboxed(offset: Int): Long = read(unboxed.stdlib, offset)
  def readStdlib(offset: Int): Long = read(stdlib, offset)

  // The same three of a set of the keys.
  def gatherUnboxed(): Set[Int] =
    Set.build[Int]: set =>
      var index = 0

      // Bounded by the keys.
      while index < size do
        set.add(keys(index))
        index += 1

  def gathered[element: Discernible](elements: Array[element]^{}): sci.Set[element] =
    val built = Set.build[element]: set =>
      var index = 0

      // Bounded by the keys.
      while index < size do
        set.add(elements(index))
        index += 1

    built.stdlib

  def gatherGeneric(): sci.Set[Int] = gathered[Int](keys)

  def gatherStdlib(): sci.Set[Int] =
    val builder = sci.HashSet.newBuilder[Int]
    var index = 0

    // Bounded by the keys.
    while index < size do
      builder.addOne(keys(index))
      index += 1

    builder.result()

  lazy val unboxedSet: Set[Int] = gatherUnboxed()
  lazy val genericSet: sci.Set[Int] = gatherGeneric()
  lazy val stdlibSet: sci.Set[Int] = gatherStdlib()

  // How many of the keys, displaced by `offset`, are members.
  def members(set: sci.Set[Int], offset: Int): Int =
    var total = 0
    var index = 0

    // Bounded by the keys.
    while index < size do
      if set.contains(sought(index) + offset) then total += 1
      index += 1

    total

  def membersUnboxed(offset: Int): Int = members(unboxedSet.stdlib, offset)
  def membersGeneric(offset: Int): Int = members(genericSet, offset)
  def membersStdlib(offset: Int): Int = members(stdlibSet, offset)

  def soundSets: Boolean =
    membersUnboxed(0) == size && membersGeneric(0) == size && membersStdlib(0) == size &&
      membersUnboxed(1) == 0 && membersGeneric(1) == 0 && membersStdlib(1) == 0

  def sound: Boolean =
    val hits = size.toLong*(size - 1)/2
    val misses = -size.toLong

    readUnboxed(0) == hits && readGeneric(0) == hits && readStdlib(0) == hits &&
      readUnboxed(1) == misses && readGeneric(1) == misses && readStdlib(1) == misses
