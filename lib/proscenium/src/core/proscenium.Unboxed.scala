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
import scala.compiletime.erasedValue
import scala.language.experimental.inlineTraits
import scala.language.experimental.specializedTraits
import scala.specialize.Specialized

// The flat hash table of `Hashtable`, for keys and values which are primitives, with nothing
// boxed: the keys are an array of `Int`s or `Long`s and the values an array of whatever they
// are, so a read touches no object but the two arrays, and a build allocates nothing else.
//
// `Table` and `Filler` are specialized traits: each is written once, for any key and value,
// and a class which extends one at particular types gets a copy of its body compiled for
// them. The classes below are those copies, for `Int` and `Long` keys with `Int`, `Long`,
// `Double` and any other values; a map of any other types is the generic table.
//
// A key is its own hash, so there is no array of hashes, and equality is `==` on the
// primitive, which is what the universal table means by it for keys of one type. An empty
// slot holds the key zero; the key zero itself is kept in a slot of its own, past the end of
// the table. Slots are chosen and probed as in `Hashtable`.
//
// A specialized type cannot be named by generic code, so `Map` reaches these through
// `Boxed`, which every table and filler is, and through inline methods which know the types
// where they are called.
object Unboxed:
  // A key's slot in a table of `1 << (32 - shift)` slots.
  inline def spread[key](key: key, shift: Int): Int = inline erasedValue[key] match
    case _: Int  => (key.asInstanceOf[Int]*0x9E3779B9) >>> shift
    case _: Long => ((key.asInstanceOf[Long]*0x9E3779B97F4A7C15L) >>> 32).toInt >>> shift

  // The key which marks an empty slot.
  inline def blank[key]: key = inline erasedValue[key] match
    case _: Int  => 0.asInstanceOf[key]
    case _: Long => 0L.asInstanceOf[key]

  inline def array[element](size: Int): scala.Array[element]^ =
    inline erasedValue[element] match
      case _: Int    => new scala.Array[Int](size).asInstanceOf[scala.Array[element]^]
      case _: Long   => new scala.Array[Long](size).asInstanceOf[scala.Array[element]^]
      case _: Double => new scala.Array[Double](size).asInstanceOf[scala.Array[element]^]
      case _         => new scala.Array[Any](size).asInstanceOf[scala.Array[element]^]

  // What generic code may ask of a filler, whatever its types: the same operations, boxed.
  trait Boxed:
    def held: Int
    def holds(key: Any): Boolean
    def place(key: Any, value: Any): Unit
    def finish(): sci.Map[Any, Any]

  // The table. `keys` and `values` have one slot more than the table's capacity: the last is
  // the key zero's, in use if `zeroed`.
  inline trait Table[key: Specialized, value: Specialized]
    ( keys:   scala.Array[key]^{},
      values: scala.Array[value]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.Map[key, value]:

    // [synchronized] the tree is a cache of what the table already determines: racing threads
    // build equal trees, and `@volatile` publishes whichever is kept safely
    @scala.caps.unsafe.untrackedCaptures
    @volatile
    private var tree: sci.Map[key, value] | Null = null

    private def persistent: sci.Map[key, value] =
      val cached = tree

      if cached != null then cached else
        val builder = sci.HashMap.newBuilder[key, value]
        foreachEntry: (key, value) => builder.addOne((key, value))
        val built = builder.result()
        tree = built
        built

    // The slot holding `key`, or -1.
    def slot(key: key): Int =
      val capacity = keys.length - 1

      if key == blank[key] then (if zeroed then capacity else -1) else
        val mask = capacity - 1
        var index = spread[key](key, shift)
        var result = -2

        // Bounded by the load: at most half the slots are occupied.
        while result == -2 do
          val found = keys(index)

          if found == key then result = index
          else if found == blank[key] then result = -1
          else index = (index + 1) & mask

        result

    // The value for `key`, or `default`: the read which boxes nothing.
    def read(key: key, default: value): value =
      val at = slot(key)
      if at < 0 then default else values(at)

    override def size: Int = count
    override def knownSize: Int = count
    override def isEmpty: Boolean = count == 0
    override def contains(key: key): Boolean = slot(key) >= 0

    override def apply(key: key): value =
      val at = slot(key)
      if at < 0 then default(key) else values(at)

    override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
      val at = slot(key)
      if at < 0 then default else values(at)

    def get(key: key): scala.Option[value] =
      val at = slot(key)
      if at < 0 then scala.None else scala.Some(values(at))

    def iterator: scala.collection.Iterator[(key, value)] =
      def occupied(index: Int): Boolean =
        if index == keys.length - 1 then zeroed else keys(index) != blank[key]

      scala.collection.Iterator.range(0, keys.length).filter(occupied(_)).map: index =>
        (keys(index), values(index))

    override def foreachEntry[result](lambda: (key, value) => result): Unit =
      val capacity = keys.length - 1
      var index = 0

      // Bounded by the table.
      while index < capacity do
        val key = keys(index)
        if key != blank[key] then lambda(key, values(index))
        index += 1

      if zeroed then lambda(blank[key], values(capacity))

    // Removing a key that is not there changes nothing, and so builds nothing.
    def removed(key: key): sci.Map[key, value] =
      if slot(key) < 0 then this else persistent.removed(key)

    def updated[value2 >: value](key: key, value: value2): sci.Map[key, value2] =
      persistent.updated(key, value)

  // The table while it is being filled: `Map.Builder`, for these types. It starts at sixteen
  // slots and doubles whenever one more key would leave it more than half full.
  //
  // A specialized trait cannot be a tracked capability, since the interface generated for
  // each specialization has an empty capture set, so a filler's state is untracked. It is
  // sound because a filler is only ever held by a `Map.Builder`, which is tracked, and which
  // is the only thing that writes to it.
  inline trait Filler[key: Specialized, value: Specialized] extends Boxed:
    // [specialized-interface] held only by a tracked `Map.Builder`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var keys: scala.Array[key]^ = array[key](17)

    // [specialized-interface] held only by a tracked `Map.Builder`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var values: scala.Array[value]^ = array[value](17)

    // [specialized-interface] held only by a tracked `Map.Builder`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var shift: Int = 28

    // [specialized-interface] held only by a tracked `Map.Builder`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var count: Int = 0

    // [specialized-interface] held only by a tracked `Map.Builder`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var zeroed: Boolean = false

    // The table of the right class over the arrays, which are frozen.
    protected def table
      ( keys:   scala.Array[key]^{},
        values: scala.Array[value]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[key, value]

    def size: Int = count

    def defines(key: key): Boolean =
      if key == blank[key] then zeroed else
        val mask = keys.length - 2
        var index = spread[key](key, shift)
        var result = 0

        // Bounded by the load.
        while result == 0 do
          val found = keys(index)

          if found == key then result = 1
          else if found == blank[key] then result = -1
          else index = (index + 1) & mask

        result > 0

    private def grow(): Unit =
      val capacity = keys.length - 1
      val keys2 = array[key]((capacity << 1) + 1)
      val values2 = array[value]((capacity << 1) + 1)
      val mask = (capacity << 1) - 1
      var from = 0

      // Bounded by the table; the probe within by the load.
      while from < capacity do
        val key = keys(from)

        if key != blank[key] then
          var index = spread[key](key, shift - 1)
          while keys2(index) != blank[key] do index = (index + 1) & mask
          keys2(index) = key
          values2(index) = values(from)

        from += 1

      values2(capacity << 1) = values(capacity)
      keys = keys2
      values = values2
      shift -= 1

    def put(key: key, value: value): Unit =
      if key == blank[key] then
        if !zeroed then count += 1
        zeroed = true
        values(keys.length - 1) = value
      else
        if (count + 1) << 1 > keys.length - 1 then grow()
        val mask = keys.length - 2
        var index = spread[key](key, shift)

        // Bounded by the load.
        while keys(index) != blank[key] && keys(index) != key do index = (index + 1) & mask
        if keys(index) == blank[key] then count += 1
        keys(index) = key
        values(index) = value

    def result(): sci.Map[key, value] =
      // [transfer] freeze: the builder's block has returned, retiring every writer
      val frozen = scala.caps.unsafe.unsafeAssumePure(keys)
      // [transfer] freeze: as for the keys
      val stored = scala.caps.unsafe.unsafeAssumePure(values)
      table(frozen, stored, shift, count, zeroed)

    def held: Int = count
    def holds(key: Any): Boolean = defines(key.asInstanceOf[key])

    def place(key: Any, value: Any): Unit =
      put(key.asInstanceOf[key], value.asInstanceOf[value])

    def finish(): sci.Map[Any, Any] = result().asInstanceOf[sci.Map[Any, Any]]

  // The copies: a table and its filler for each pair of types. Each is the trait's body,
  // compiled for those types, and nothing else.

  final class IntInt
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Int]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Int, Int], Table[Int, Int](keys, values, shift, count, zeroed)

  final class IntIntFiller extends Filler[Int, Int]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Int]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Int, Int] =

      new IntInt(keys, values, shift, count, zeroed)

  final class IntLong
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Long]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Int, Long], Table[Int, Long](keys, values, shift, count, zeroed)

  final class IntLongFiller extends Filler[Int, Long]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Long]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Int, Long] =

      new IntLong(keys, values, shift, count, zeroed)

  final class IntDouble
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Double]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Int, Double], Table[Int, Double](keys, values, shift, count, zeroed)

  final class IntDoubleFiller extends Filler[Int, Double]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Double]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Int, Double] =

      new IntDouble(keys, values, shift, count, zeroed)

  final class IntRef
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Any]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Int, Any], Table[Int, Any](keys, values, shift, count, zeroed)

  final class IntRefFiller extends Filler[Int, Any]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Any]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Int, Any] =

      new IntRef(keys, values, shift, count, zeroed)

  final class LongInt
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Int]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Long, Int], Table[Long, Int](keys, values, shift, count, zeroed)

  final class LongIntFiller extends Filler[Long, Int]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Int]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Long, Int] =

      new LongInt(keys, values, shift, count, zeroed)

  final class LongLong
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Long]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Long, Long], Table[Long, Long](keys, values, shift, count, zeroed)

  final class LongLongFiller extends Filler[Long, Long]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Long]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Long, Long] =

      new LongLong(keys, values, shift, count, zeroed)

  final class LongDouble
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Double]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Long, Double], Table[Long, Double](keys, values, shift, count, zeroed)

  final class LongDoubleFiller extends Filler[Long, Double]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Double]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Long, Double] =

      new LongDouble(keys, values, shift, count, zeroed)

  final class LongRef
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Any]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends sci.AbstractMap[Long, Any], Table[Long, Any](keys, values, shift, count, zeroed)

  final class LongRefFiller extends Filler[Long, Any]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Any]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   sci.Map[Long, Any] =

      new LongRef(keys, values, shift, count, zeroed)
