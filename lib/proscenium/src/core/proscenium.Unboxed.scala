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
// them. The classes at the end are those copies: for `Int` and `Long` keys with `Int`,
// `Long`, `Double` and any other values, and for `Char`, `Short` and `Byte` keys with values
// of any type. `Roster` and `Gatherer` are the same for a set, of any of those five as its
// elements. A map or a set of any other types is the generic table.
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
    case _: Int   => (Universal.cast[Int](key)*0x9E3779B9) >>> shift
    case _: Long  => ((Universal.cast[Long](key)*0x9E3779B97F4A7C15L) >>> 32).toInt >>> shift
    case _: Char  => (Universal.cast[Char](key).toInt*0x9E3779B9) >>> shift
    case _: Short => (Universal.cast[Short](key).toInt*0x9E3779B9) >>> shift
    case _: Byte  => (Universal.cast[Byte](key).toInt*0x9E3779B9) >>> shift

  // Whether two keys are the same. Every key here is a primitive, so this is the comparison of
  // primitives which its instance makes, written once for every table and filler.
  inline def same[key](left: key, right: key): Boolean = Universal.equal(left, right)

  // The key which marks an empty slot.
  inline def blank[key]: key = inline erasedValue[key] match
    case _: Int   => Universal.cast[key](0)
    case _: Long  => Universal.cast[key](0L)
    case _: Char  => Universal.cast[key](0.toChar)
    case _: Short => Universal.cast[key](0.toShort)
    case _: Byte  => Universal.cast[key](0.toByte)

  inline def array[element](size: Int): scala.Array[element]^ =
    inline erasedValue[element] match
      case _: Int    => Universal.cast[scala.Array[element]^](new scala.Array[Int](size))
      case _: Long   => Universal.cast[scala.Array[element]^](new scala.Array[Long](size))
      case _: Double => Universal.cast[scala.Array[element]^](new scala.Array[Double](size))
      case _: Char   => Universal.cast[scala.Array[element]^](new scala.Array[Char](size))
      case _: Short  => Universal.cast[scala.Array[element]^](new scala.Array[Short](size))
      case _: Byte   => Universal.cast[scala.Array[element]^](new scala.Array[Byte](size))
      case _         => Universal.cast[scala.Array[element]^](new scala.Array[Any](size))

  // Whether a value can be kept in a table whose values are of this type.
  inline def fits[value](candidate: Any): Boolean = inline erasedValue[value] match
    case _: Int    => candidate.isInstanceOf[java.lang.Integer]
    case _: Long   => candidate.isInstanceOf[java.lang.Long]
    case _: Double => candidate.isInstanceOf[java.lang.Double]
    case _         => true

  // The value an emptied slot is left holding: nothing, so that a reference is not kept.
  inline def vacant[value]: value = inline erasedValue[value] match
    case _: Int    => Universal.cast[value](0)
    case _: Long   => Universal.cast[value](0L)
    case _: Double => Universal.cast[value](0.0)
    case _         => Universal.cast[value](null)

  // What generic code may ask of a filler, whatever its types: the same operations, boxed.
  trait Boxed:
    def held: Int
    def holds(key: Any): Boolean
    def fetch(key: Any, absent: Any): Any
    def place(key: Any, value: Any): Unit
    def discard(key: Any): Boolean
    def reset(): Unit
    def finish(): MapTable[Any, Any]
    def copy(): MapTable[Any, Any]

  // The same of a set's filler.
  trait BoxedSet:
    def held: Int
    def holds(element: Any): Boolean
    def include(element: Any): Unit
    def exclude(element: Any): Boolean
    def reset(): Unit
    def finish(): SetTable[Any]
    def copy(): SetTable[Any]

  // The table. `keys` and `values` have one slot more than the table's capacity: the last is
  // the key zero's, in use if `zeroed`.
  inline trait Table[key: Specialized, value: Specialized]
    ( keys:   scala.Array[key]^{},
      values: scala.Array[value]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends MapTable[key, value]:

    // A new filler of this table's class.
    protected def refill(): Filler[key, value]

    def kept: Hashtable.Policy | Null = null
    override def accepts(value: Any): Boolean = fits[value](value)
    override def strict: Boolean = !fits[value](MapTable.Missing)

    // A registry which goes on from a copy of the arrays.
    override def thaw[value2 >: value](): Registry[key, value2]^ =
      new Registry[key, value2](null, refilled())

    // A filler which goes on from a copy of the arrays: nothing is hashed again.
    override def refilled(): Boxed | Null =
      val filler = refill()
      val keys2 = array[key](keys.length)
      java.lang.System.arraycopy(keys, 0, keys2, 0, keys.length)
      val values2 = array[value](values.length)
      java.lang.System.arraycopy(values, 0, values2, 0, values.length)
      filler.adopt(keys2, values2, shift, count, zeroed)
      filler

    // The slot holding `key`, or -1.
    def slot(key: key): Int =
      val capacity = keys.length - 1

      if same(key, blank[key]) then (if zeroed then capacity else -1) else
        val mask = capacity - 1
        var index = spread[key](key, shift)
        var result = -2

        // Bounded by the load: at most half the slots are occupied.
        while result == -2 do
          val found = keys(index)

          if same(found, key) then result = index
          else if same(found, blank[key]) then result = -1
          else index = (index + 1) & mask

        result

    // The value for `key`, or `default`: the read which boxes nothing.
    def read(key: key, default: value): value =
      val at = slot(key)
      if at < 0 then default else values(at)

    // The value in a slot which `slot` gave.
    def valueAt(at: Int): value = values(at)

    override def intOrElse(key: key, absent: Int): Int =
      val at = slot(key)
      if at < 0 then absent else Universal.cast[Int](values(at))

    override def size: Int = count
    override def knownSize: Int = count
    override def isEmpty: Boolean = count == 0
    override def contains(key: key): Boolean = slot(key) >= 0

    override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
      val at = slot(key)
      if at < 0 then default else values(at)

    def iterator: scala.collection.Iterator[(key, value)] =
      def occupied(index: Int): Boolean =
        if index == keys.length - 1 then zeroed else !same(keys(index), blank[key])

      scala.collection.Iterator.range(0, keys.length).filter(occupied(_)).map: index =>
        (keys(index), values(index))

    override def forallEntry(predicate: (key, value) => Boolean): Boolean =
      val capacity = keys.length - 1
      var index = 0
      var result = !zeroed || predicate(blank[key], values(capacity))

      // Bounded by the table.
      while result && index < capacity do
        val key = keys(index)
        if !same(key, blank[key]) then result = predicate(key, values(index))
        index += 1

      result

    override def foreachEntry[result](lambda: (key, value) => result): Unit =
      val capacity = keys.length - 1
      var index = 0

      // Bounded by the table.
      while index < capacity do
        val key = keys(index)
        if !same(key, blank[key]) then lambda(key, values(index))
        index += 1

      if zeroed then lambda(blank[key], values(capacity))

  // The table while it is being filled: `Registry`, for these types. It starts at sixteen
  // slots and doubles whenever one more key would leave it more than half full.
  //
  // A specialized trait cannot be a tracked capability, since the interface generated for
  // each specialization has an empty capture set, so a filler's state is untracked. It is
  // sound because a filler is only ever held by a `Registry`, which is tracked, and which
  // is the only thing that writes to it.
  inline trait Filler[key: Specialized, value: Specialized] extends Boxed:
    // [specialized-interface] held only by a tracked `Registry`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var keys: scala.Array[key]^ = array[key](17)

    // [specialized-interface] held only by a tracked `Registry`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var values: scala.Array[value]^ = array[value](17)

    // [specialized-interface] held only by a tracked `Registry`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var shift: Int = 28

    // [specialized-interface] held only by a tracked `Registry`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var count: Int = 0

    // [specialized-interface] held only by a tracked `Registry`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var zeroed: Boolean = false

    // The table of the right class over the arrays, which are frozen.
    protected def table
      ( keys:   scala.Array[key]^{},
        values: scala.Array[value]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[key, value]

    // Goes on from arrays which nothing else holds.
    def adopt
      ( consume keys2:   scala.Array[key]^,
        consume values2: scala.Array[value]^,
        shift2:          Int,
        count2:          Int,
        zeroed2:         Boolean )
    :   Unit =

      keys = keys2
      values = values2
      shift = shift2
      count = count2
      zeroed = zeroed2

    def size: Int = count

    def defines(key: key): Boolean =
      if same(key, blank[key]) then zeroed else
        val mask = keys.length - 2
        var index = spread[key](key, shift)
        var result = 0

        // Bounded by the load.
        while result == 0 do
          val found = keys(index)

          if same(found, key) then result = 1
          else if same(found, blank[key]) then result = -1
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

        if !same(key, blank[key]) then
          var index = spread[key](key, shift - 1)
          while !same(keys2(index), blank[key]) do index = (index + 1) & mask
          keys2(index) = key
          values2(index) = values(from)

        from += 1

      values2(capacity << 1) = values(capacity)
      keys = keys2
      values = values2
      shift -= 1

    def put(key: key, value: value): Unit =
      if same(key, blank[key]) then
        if !zeroed then count += 1
        zeroed = true
        values(keys.length - 1) = value
      else
        if (count + 1) << 1 > keys.length - 1 then grow()
        val mask = keys.length - 2
        var index = spread[key](key, shift)

        // Bounded by the load.
        while !same(keys(index), blank[key]) && !same(keys(index), key)
        do index = (index + 1) & mask
        if same(keys(index), blank[key]) then count += 1
        keys(index) = key
        values(index) = value

    // The value for `key`, or `default`.
    def read(key: key, default: value): value =
      if same(key, blank[key])
      then (if zeroed then values(keys.length - 1) else default)
      else
        val mask = keys.length - 2
        var index = spread[key](key, shift)
        var result = default
        var searching = true

        // Bounded by the load.
        while searching do
          val found = keys(index)

          if same(found, key) then
            result = values(index)
            searching = false
          else if same(found, blank[key]) then searching = false
          else index = (index + 1) & mask

        result

    // Removes `key`, and says whether it was there. The entries which were probed past the
    // slot it leaves are moved back into it, so that every probe still ends at an empty slot
    // and no slot is ever marked as deleted.
    def remove(key: key): Boolean =
      if same(key, blank[key]) then
        val present = zeroed

        if present then
          zeroed = false
          values(keys.length - 1) = vacant[value]
          count -= 1

        present
      else
        val mask = keys.length - 2
        var index = spread[key](key, shift)
        var state = 0

        // Bounded by the load.
        while state == 0 do
          val found = keys(index)

          if same(found, key) then state = 1
          else if same(found, blank[key]) then state = -1
          else index = (index + 1) & mask

        if state > 0 then
          var hole = index
          var next = (hole + 1) & mask

          // Bounded by the load: the run of occupied slots after the hole ends.
          while !same(keys(next), blank[key]) do
            val ideal = spread[key](keys(next), shift)

            // An entry stays if its own slot lies after the hole and no later than itself.
            val stays =
              if hole <= next then hole < ideal && ideal <= next
              else hole < ideal || ideal <= next

            if !stays then
              keys(hole) = keys(next)
              values(hole) = values(next)
              hole = next

            next = (next + 1) & mask

          keys(hole) = blank[key]
          values(hole) = vacant[value]
          count -= 1

        state > 0

    def clear(): Unit =
      keys = array[key](17)
      values = array[value](17)
      shift = 28
      count = 0
      zeroed = false

    def result(): MapTable[key, value] =
      // [transfer] freeze: the filler is spent, and nothing writes to its arrays after this
      val frozen: scala.Array[key]^{} = scala.caps.unsafe.unsafeAssumePure(keys)
      // [transfer] freeze: as for the keys
      val stored: scala.Array[value]^{} = scala.caps.unsafe.unsafeAssumePure(values)
      table(frozen, stored, shift, count, zeroed)

    def held: Int = count
    def holds(key: Any): Boolean = defines(Universal.cast[key](key))

    def fetch(key: Any, absent: Any): Any =
      read(Universal.cast[key](key), Universal.cast[value](absent))

    def place(key: Any, value: Any): Unit =
      put(Universal.cast[key](key), Universal.cast[value](value))

    def discard(key: Any): Boolean = remove(Universal.cast[key](key))
    def reset(): Unit = clear()

    def finish(): MapTable[Any, Any] = Universal.cast[MapTable[Any, Any]](result())

    // The table as it stands, over copies of the arrays, which the filler goes on writing.
    def copy(): MapTable[Any, Any] =
      // [construction-fresh] a copy made here, which nothing else holds
      val frozen = scala.caps.unsafe.unsafeAssumePure(keys.clone())
      // [construction-fresh] as for the keys
      val stored = scala.caps.unsafe.unsafeAssumePure(values.clone())
      Universal.cast[MapTable[Any, Any]](table(frozen, stored, shift, count, zeroed))

  // A set's table: the map's, without the values. Whether the element zero is a member is
  // `zeroed`, and needs no slot.
  inline trait Roster[element: Specialized]
    ( keys: scala.Array[element]^{}, shift: Int, count: Int, zeroed: Boolean )
  extends SetTable[element]:

    // A new gatherer of this set's class.
    protected def regather(): Gatherer[element]

    def kept: Hashtable.Policy | Null = null

    // A pool which goes on from a copy of the array.
    def thaw(): Pool[element]^ =
      val gatherer = regather()
      val keys2 = array[element](keys.length)
      java.lang.System.arraycopy(keys, 0, keys2, 0, keys.length)
      gatherer.adopt(keys2, shift, count, zeroed)
      new Pool[element](null, gatherer)

    def contains(element: element): Boolean =
      if same(element, blank[element]) then zeroed else
        val mask = keys.length - 1
        var index = spread[element](element, shift)
        var result = 0

        // Bounded by the load: at most half the slots are occupied.
        while result == 0 do
          val found = keys(index)

          if same(found, element) then result = 1
          else if same(found, blank[element]) then result = -1
          else index = (index + 1) & mask

        result > 0

    override def size: Int = count
    override def knownSize: Int = count
    override def isEmpty: Boolean = count == 0

    def iterator: scala.collection.Iterator[element] =
      val members = scala.collection.Iterator.range(0, keys.length).map(keys(_))
      val present = members.filter(!same(_, blank[element]))
      if zeroed then scala.collection.Iterator.single(blank[element]) ++ present else present

    override def forall(predicate: element => Boolean): Boolean =
      var index = 0
      var result = !zeroed || predicate(blank[element])

      // Bounded by the table.
      while result && index < keys.length do
        val element = keys(index)
        if !same(element, blank[element]) then result = predicate(element)
        index += 1

      result

    override def foreach[result](lambda: element => result): Unit =
      var index = 0

      // Bounded by the table.
      while index < keys.length do
        val element = keys(index)
        if !same(element, blank[element]) then lambda(element)
        index += 1

      if zeroed then lambda(blank[element])

  // The set's table while it is being filled: `Filler`, without the values. Its state is
  // untracked for the same reason, and is held only by a `Pool`.
  inline trait Gatherer[element: Specialized] extends BoxedSet:
    // [specialized-interface] held only by a tracked `Pool`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var keys: scala.Array[element]^ = array[element](16)

    // [specialized-interface] held only by a tracked `Pool`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var shift: Int = 28

    // [specialized-interface] held only by a tracked `Pool`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var count: Int = 0

    // [specialized-interface] held only by a tracked `Pool`, which alone writes to it
    @scala.caps.unsafe.untrackedCaptures
    private var zeroed: Boolean = false

    // The set of the right class over the array, which is frozen.
    protected def roster
      ( keys: scala.Array[element]^{}, shift: Int, count: Int, zeroed: Boolean )
    :   SetTable[element]

    // Goes on from an array which nothing else holds.
    def adopt
      ( consume keys2: scala.Array[element]^, shift2: Int, count2: Int, zeroed2: Boolean )
    :   Unit =

      keys = keys2
      shift = shift2
      count = count2
      zeroed = zeroed2

    def size: Int = count

    def has(element: element): Boolean =
      if same(element, blank[element]) then zeroed else
        val mask = keys.length - 1
        var index = spread[element](element, shift)
        var result = 0

        // Bounded by the load.
        while result == 0 do
          val found = keys(index)

          if same(found, element) then result = 1
          else if same(found, blank[element]) then result = -1
          else index = (index + 1) & mask

        result > 0

    private def grow(): Unit =
      val capacity = keys.length
      val keys2 = array[element](capacity << 1)
      val mask = (capacity << 1) - 1
      var from = 0

      // Bounded by the table; the probe within by the load.
      while from < capacity do
        val element = keys(from)

        if !same(element, blank[element]) then
          var index = spread[element](element, shift - 1)
          while !same(keys2(index), blank[element]) do index = (index + 1) & mask
          keys2(index) = element

        from += 1

      keys = keys2
      shift -= 1

    def add(element: element): Unit =
      if same(element, blank[element]) then
        if !zeroed then count += 1
        zeroed = true
      else
        if (count + 1) << 1 > keys.length then grow()
        val mask = keys.length - 1
        var index = spread[element](element, shift)

        // Bounded by the load.
        while !same(keys(index), blank[element])
              && !same(keys(index), element)
        do index = (index + 1) & mask

        if same(keys(index), blank[element]) then count += 1
        keys(index) = element

    // Removes `element`, and says whether it was there, closing the gap as `Filler` does.
    def remove(element: element): Boolean =
      if same(element, blank[element]) then
        val present = zeroed

        if present then
          zeroed = false
          count -= 1

        present
      else
        val mask = keys.length - 1
        var index = spread[element](element, shift)
        var state = 0

        // Bounded by the load.
        while state == 0 do
          val found = keys(index)

          if same(found, element) then state = 1
          else if same(found, blank[element]) then state = -1
          else index = (index + 1) & mask

        if state > 0 then
          var hole = index
          var next = (hole + 1) & mask

          // Bounded by the load: the run of occupied slots after the hole ends.
          while !same(keys(next), blank[element]) do
            val ideal = spread[element](keys(next), shift)

            val stays =
              if hole <= next then hole < ideal && ideal <= next
              else hole < ideal || ideal <= next

            if !stays then
              keys(hole) = keys(next)
              hole = next

            next = (next + 1) & mask

          keys(hole) = blank[element]
          count -= 1

        state > 0

    def clear(): Unit =
      keys = array[element](16)
      shift = 28
      count = 0
      zeroed = false

    def result(): SetTable[element] =
      // [transfer] freeze: the gatherer is spent, and nothing writes to its array after this
      val frozen: scala.Array[element]^{} = scala.caps.unsafe.unsafeAssumePure(keys)
      roster(frozen, shift, count, zeroed)

    def held: Int = count
    def holds(element: Any): Boolean = has(Universal.cast[element](element))
    def include(element: Any): Unit = add(Universal.cast[element](element))
    def exclude(element: Any): Boolean = remove(Universal.cast[element](element))
    def reset(): Unit = clear()
    def finish(): SetTable[Any] = Universal.cast[SetTable[Any]](result())

    // The set as it stands, over a copy of the array, which the filler goes on writing.
    def copy(): SetTable[Any] =
      // [construction-fresh] a copy made here, which nothing else holds
      val frozen = scala.caps.unsafe.unsafeAssumePure(keys.clone())
      Universal.cast[SetTable[Any]](roster(frozen, shift, count, zeroed))

  // The copies: a table and its filler for each pair of types, and a set's for each element
  // type. Each is the trait's body, compiled for those types, and nothing else.
  final class IntInt
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Int]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Int, Int](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Int, Int] = new IntIntFiller()

  final class IntIntFiller extends Filler[Int, Int]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Int]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Int, Int] =

      new IntInt(keys, values, shift, count, zeroed)

  final class IntLong
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Long]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Int, Long](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Int, Long] = new IntLongFiller()

  final class IntLongFiller extends Filler[Int, Long]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Long]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Int, Long] =

      new IntLong(keys, values, shift, count, zeroed)

  final class IntDouble
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Double]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Int, Double](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Int, Double] = new IntDoubleFiller()

  final class IntDoubleFiller extends Filler[Int, Double]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Double]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Int, Double] =

      new IntDouble(keys, values, shift, count, zeroed)

  final class IntRef
    ( keys:   scala.Array[Int]^{},
      values: scala.Array[Any]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Int, Any](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Int, Any] = new IntRefFiller()

  final class IntRefFiller extends Filler[Int, Any]:
    protected def table
      ( keys:   scala.Array[Int]^{},
        values: scala.Array[Any]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Int, Any] =

      new IntRef(keys, values, shift, count, zeroed)

  final class LongInt
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Int]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Long, Int](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Long, Int] = new LongIntFiller()

  final class LongIntFiller extends Filler[Long, Int]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Int]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Long, Int] =

      new LongInt(keys, values, shift, count, zeroed)

  final class LongLong
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Long]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Long, Long](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Long, Long] = new LongLongFiller()

  final class LongLongFiller extends Filler[Long, Long]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Long]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Long, Long] =

      new LongLong(keys, values, shift, count, zeroed)

  final class LongDouble
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Double]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Long, Double](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Long, Double] = new LongDoubleFiller()

  final class LongDoubleFiller extends Filler[Long, Double]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Double]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Long, Double] =

      new LongDouble(keys, values, shift, count, zeroed)

  final class LongRef
    ( keys:   scala.Array[Long]^{},
      values: scala.Array[Any]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Long, Any](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Long, Any] = new LongRefFiller()

  final class LongRefFiller extends Filler[Long, Any]:
    protected def table
      ( keys:   scala.Array[Long]^{},
        values: scala.Array[Any]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Long, Any] =

      new LongRef(keys, values, shift, count, zeroed)

  final class CharRef
    ( keys:   scala.Array[Char]^{},
      values: scala.Array[Any]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Char, Any](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Char, Any] = new CharRefFiller()

  final class CharRefFiller extends Filler[Char, Any]:
    protected def table
      ( keys:   scala.Array[Char]^{},
        values: scala.Array[Any]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Char, Any] =

      new CharRef(keys, values, shift, count, zeroed)

  final class ShortRef
    ( keys:   scala.Array[Short]^{},
      values: scala.Array[Any]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Short, Any](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Short, Any] = new ShortRefFiller()

  final class ShortRefFiller extends Filler[Short, Any]:
    protected def table
      ( keys:   scala.Array[Short]^{},
        values: scala.Array[Any]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Short, Any] =

      new ShortRef(keys, values, shift, count, zeroed)

  final class ByteRef
    ( keys:   scala.Array[Byte]^{},
      values: scala.Array[Any]^{},
      shift:  Int,
      count:  Int,
      zeroed: Boolean )
  extends Table[Byte, Any](keys, values, shift, count, zeroed):
    protected def refill(): Filler[Byte, Any] = new ByteRefFiller()

  final class ByteRefFiller extends Filler[Byte, Any]:
    protected def table
      ( keys:   scala.Array[Byte]^{},
        values: scala.Array[Any]^{},
        shift:  Int,
        count:  Int,
        zeroed: Boolean )
    :   MapTable[Byte, Any] =

      new ByteRef(keys, values, shift, count, zeroed)

  final class IntRoster(keys: scala.Array[Int]^{}, shift: Int, count: Int, zeroed: Boolean)
  extends Roster[Int](keys, shift, count, zeroed):
    protected def regather(): Gatherer[Int] = new IntGatherer()

  final class IntGatherer extends Gatherer[Int]:
    protected def roster(keys: scala.Array[Int]^{}, shift: Int, count: Int, zeroed: Boolean)
    :   SetTable[Int] =

      new IntRoster(keys, shift, count, zeroed)

  final class LongRoster(keys: scala.Array[Long]^{}, shift: Int, count: Int, zeroed: Boolean)
  extends Roster[Long](keys, shift, count, zeroed):
    protected def regather(): Gatherer[Long] = new LongGatherer()

  final class LongGatherer extends Gatherer[Long]:
    protected def roster(keys: scala.Array[Long]^{}, shift: Int, count: Int, zeroed: Boolean)
    :   SetTable[Long] =

      new LongRoster(keys, shift, count, zeroed)

  final class CharRoster(keys: scala.Array[Char]^{}, shift: Int, count: Int, zeroed: Boolean)
  extends Roster[Char](keys, shift, count, zeroed):
    protected def regather(): Gatherer[Char] = new CharGatherer()

  final class CharGatherer extends Gatherer[Char]:
    protected def roster(keys: scala.Array[Char]^{}, shift: Int, count: Int, zeroed: Boolean)
    :   SetTable[Char] =

      new CharRoster(keys, shift, count, zeroed)

  final class ShortRoster(keys: scala.Array[Short]^{}, shift: Int, count: Int, zeroed: Boolean)
  extends Roster[Short](keys, shift, count, zeroed):
    protected def regather(): Gatherer[Short] = new ShortGatherer()

  final class ShortGatherer extends Gatherer[Short]:
    protected def roster(keys: scala.Array[Short]^{}, shift: Int, count: Int, zeroed: Boolean)
    :   SetTable[Short] =

      new ShortRoster(keys, shift, count, zeroed)

  final class ByteRoster(keys: scala.Array[Byte]^{}, shift: Int, count: Int, zeroed: Boolean)
  extends Roster[Byte](keys, shift, count, zeroed):
    protected def regather(): Gatherer[Byte] = new ByteGatherer()

  final class ByteGatherer extends Gatherer[Byte]:
    protected def roster(keys: scala.Array[Byte]^{}, shift: Int, count: Int, zeroed: Boolean)
    :   SetTable[Byte] =

      new ByteRoster(keys, shift, count, zeroed)
