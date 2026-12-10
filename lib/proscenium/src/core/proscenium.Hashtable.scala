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

// The flat hash table behind a `Map` made by `Map.build`: one open-addressing array, slot i
// holding its key at 2i and its value at 2i + 1, with the slot's hash beside it in a parallel
// array, probed linearly from a Fibonacci hash and never more than half full. A `null` key
// marks an empty slot, so a `null` key proper is stored as `Absence`.
//
// Keys are compared exactly as the standard library's maps compare them, by `==` and `##`: a
// table and the persistent tree later built from it must agree on which keys are equal, or a
// map would change its answers on its first `define`. Universal equality differs from
// `equals` and `hashCode` only for boxed numbers and characters, so every other key takes
// the direct calls, which are what make a text-keyed table fast.
private[proscenium] object Hashtable:
  object Absence

  // A build of this many entries or fewer yields the standard library's compact small maps
  // rather than a table: they are a third of the size, and as quick to read at one entry. A
  // builder keeps that many packed at the front of its slots, in the order they arrived, and
  // allocates the table only when one more comes.
  inline val Compact = 4

  // The table a fifth entry is spread into: sixteen slots, indexed by a hash's top four bits.
  inline val Capacity = 16
  inline val Shift = 28

  def marked(key: Any): Any = if key == null then Absence else key
  // `Absence` is asked, and its `equals` is identity: `==` on a value of unknown type would ask
  // the key's own `equals`, on every probe.
  def unmarked(key: Any): Any = if Universal.equals(Absence, key) then null else key

  def numeric(key: Any): Boolean =
    key.isInstanceOf[java.lang.Number] || key.isInstanceOf[java.lang.Character]

  // Through `java.util.Objects`, which takes any value: the same calls as `hashCode` and
  // `equals`, with the identity test `equals` would make anyway done first.
  def hash(key: Any): Int = if numeric(key) then scala.Universal.hash(key) else java.util.Objects.hashCode(key)

  def same(universal: Boolean, key: Any, found: Any): Boolean =
    if universal then key == found else java.util.Objects.equals(key, found)

  // The position of `key` among the first `count` packed entries, or -1. `key` is `marked`.
  def scan(slots: scala.Array[Any], count: Int, key: Any): Int =
    val universal = numeric(key)
    var index = 0
    var result = -1

    // Bounded by `count`, which is at most `Compact`.
    while result < 0 && index < count do
      if same(universal, key, slots(index << 1)) then result = index else index += 1

    result

  // Spreads `count` packed entries, which are distinct, into an empty table.
  def spread
    ( packed:  scala.Array[Any],
      count:   Int,
      slots2:  scala.Array[Any]^,
      hashes2: scala.Array[Int]^,
      shift:   Int )
  :   Unit =

    val mask = hashes2.length - 1
    var from = 0

    while from < count do
      val key = packed(from << 1)
      val wanted = hash(key)
      var index = (wanted*0x9E3779B9) >>> shift
      while slots2(index << 1) != null do index = (index + 1) & mask
      slots2(index << 1) = key
      slots2((index << 1) + 1) = packed((from << 1) + 1)
      hashes2(index) = wanted
      from += 1

  // The packed entries as one of the standard library's small maps, in the order they came.
  def compact[key, value](slots: scala.Array[Any], count: Int): sci.Map[key, value] =
    def key(index: Int): key = Universal.cast[key](unmarked(slots(index << 1)))
    def value(index: Int): value = Universal.cast[value](slots((index << 1) + 1))

    if count == 0 then sci.Map.empty[key, value]
    else if count == 1 then new sci.Map.Map1(key(0), value(0))
    else if count == 2 then new sci.Map.Map2(key(0), value(0), key(1), value(1))
    else if count == 3 then new sci.Map.Map3(key(0), value(0), key(1), value(1), key(2), value(2))
    else
      new sci.Map.Map4(key(0), value(0), key(1), value(1), key(2), value(2), key(3), value(3))

  // The slot holding `key`, or -1. `key` is already `marked`.
  def find(slots: scala.Array[Any], hashes: scala.Array[Int], shift: Int, key: Any): Int =
    val wanted = hash(key)
    val mask = hashes.length - 1
    var index = (wanted*0x9E3779B9) >>> shift
    var result = -2

    // The loop is bounded by the load: at most half the slots are occupied, so a probe
    // sequence always reaches an empty one.
    if numeric(key) then
      while result == -2 do
        val found = slots(index << 1)

        if found == null then result = -1
        else if hashes(index) == wanted && key == found then result = index
        else index = (index + 1) & mask
    else
      while result == -2 do
        val found = slots(index << 1)

        if found == null then result = -1
        else if hashes(index) == wanted && java.util.Objects.equals(key, found) then result = index
        else index = (index + 1) & mask

    result

  // The same table for keys kept by a `Discernible` which is not `==` and `##`: each slot's
  // hash is the instance's, all sixty-four bits of it, and its top bits choose the slot, since
  // a `Discernible` hash is already mixed. A stored hash that matches leaves only the
  // instance's `residual` to ask, which for an exact instance is nothing.
  type Policy = Discernible { type Self = Any }

  inline val WideShift = 60

  def policy[key](discernible: key is Discernible): Policy = Universal.cast[Policy](discernible)

  // The position of `key` among the first `count` packed entries, or -1. `key` is not marked.
  def scan(slots: scala.Array[Any], count: Int, key: Any, policy: Policy): Int =
    var index = 0
    var result = -1

    // Bounded by `count`, which is at most `Compact`.
    while result < 0 && index < count do
      if policy.equal(key, unmarked(slots(index << 1))) then result = index else index += 1

    result

  // Spreads `count` packed entries, which are distinct, into an empty table.
  def spread
    ( packed:  scala.Array[Any],
      count:   Int,
      slots2:  scala.Array[Any]^,
      hashes2: scala.Array[Long]^,
      shift:   Int,
      policy:  Policy )
  :   Unit =

    val mask = hashes2.length - 1
    var from = 0

    // Bounded by `count`; the probe within by the load.
    while from < count do
      val key = packed(from << 1)
      val wanted = policy.hash(unmarked(key))
      var index = (wanted >>> shift).toInt
      while slots2(index << 1) != null do index = (index + 1) & mask
      slots2(index << 1) = key
      slots2((index << 1) + 1) = packed((from << 1) + 1)
      hashes2(index) = wanted
      from += 1

  // The slot holding `key`, or -1. `key` is not marked.
  def find
    ( slots: scala.Array[Any], hashes: scala.Array[Long], shift: Int, key: Any, policy: Policy )
  :   Int =

    val wanted = policy.hash(key)
    val mask = hashes.length - 1
    var index = (wanted >>> shift).toInt
    var result = -2

    // Bounded by the load: at most half the slots are occupied, so a probe sequence always
    // reaches an empty one.
    while result == -2 do
      val found = slots(index << 1)

      if found == null then result = -1
      else if hashes(index) == wanted && policy.residual(key, unmarked(found)) then result = index
      else index = (index + 1) & mask

    result

  // Moves every entry of a full table into an empty one of twice the capacity.
  def rehash
    ( slots:   scala.Array[Any],
      hashes:  scala.Array[Long],
      slots2:  scala.Array[Any]^,
      hashes2: scala.Array[Long]^,
      shift:   Int )
  :   Unit =

    val mask = hashes2.length - 1
    var from = 0

    // Bounded by the table; the probe within by the load.
    while from < hashes.length do
      val key = slots(from << 1)

      if key != null then
        val stored = hashes(from)
        var index = (stored >>> shift).toInt
        while slots2(index << 1) != null do index = (index + 1) & mask
        slots2(index << 1) = key
        slots2((index << 1) + 1) = slots((from << 1) + 1)
        hashes2(index) = stored

      from += 1

  // Moves every entry of a full table into an empty one of twice the capacity.
  def rehash
    ( slots:   scala.Array[Any],
      hashes:  scala.Array[Int],
      slots2:  scala.Array[Any]^,
      hashes2: scala.Array[Int]^,
      shift:   Int )
  :   Unit =

    val mask = hashes2.length - 1
    var from = 0

    while from < hashes.length do
      val key = slots(from << 1)

      if key != null then
        val stored = hashes(from)
        var index = (stored*0x9E3779B9) >>> shift
        while slots2(index << 1) != null do index = (index + 1) & mask
        slots2(index << 1) = key
        slots2((index << 1) + 1) = slots((from << 1) + 1)
        hashes2(index) = stored

      from += 1

  // A table's entries as a persistent map: the tree it grows on its first update.
  def persistent[key, value]
    ( slots:   scala.Array[Any],
      builder: scala.collection.mutable.Builder[(key, value), sci.Map[key, value]] )
  :   sci.Map[key, value] =

    var from = 0

    while from < slots.length do
      val key = slots(from)

      if key != null
      then builder.addOne((Universal.cast[key](unmarked(key)), Universal.cast[value](slots(from + 1))))

      from += 2

    builder.result()

// A table that nothing can write to any longer, as a standard-library immutable map: so it can
// stand behind the opaque `Map` beside the library's own, equal to them and hashed like them.
// Reads go to the table in one probe. The first `updated` or `removed` that changes anything
// builds the persistent tree, once, and every later one shares structure with it as usual; a
// map that is only ever read never pays for the tree at all.
private[proscenium] final class FlatMap[key, +value]
  ( slots: scala.Array[Any]^{}, hashes: scala.Array[Int]^{}, shift: Int, count: Int )
extends sci.AbstractMap[key, value]:

  // [synchronized] the tree is a cache of what the table already determines: racing threads
  // build equal trees, and `@volatile` publishes whichever is kept safely
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var tree: sci.Map[key, value] | Null = null

  private def persistent: sci.Map[key, value] =
    val cached = tree

    if cached != null then cached else
      val built = Hashtable.persistent[key, value](slots, sci.HashMap.newBuilder[key, value])
      tree = built
      built

  private def slot(key: key): Int = Hashtable.find(slots, hashes, shift, Hashtable.marked(key))

  override def size: Int = count
  override def knownSize: Int = count
  override def isEmpty: Boolean = count == 0
  override def contains(key: key): Boolean = slot(key) >= 0

  override def apply(key: key): value =
    val index = slot(key)
    if index < 0 then default(key) else Universal.cast[value](slots((index << 1) + 1))

  override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    val index = slot(key)
    if index < 0 then default else Universal.cast[value](slots((index << 1) + 1))

  def get(key: key): scala.Option[value] =
    val index = slot(key)
    if index < 0 then scala.None else scala.Some(Universal.cast[value](slots((index << 1) + 1)))

  // Over the slot numbers rather than a cursor of its own: the stdlib's range iterator holds
  // the position, and the closures hold only the frozen table.
  def iterator: scala.collection.Iterator[(key, value)] =
    def occupied(index: Int): Boolean = slots(index << 1) != null

    scala.collection.Iterator.range(0, hashes.length).filter(occupied(_)).map: index =>
      ( Universal.cast[key](Hashtable.unmarked(slots(index << 1))),
        Universal.cast[value](slots((index << 1) + 1)) )

  override def foreachEntry[result](lambda: (key, value) => result): Unit =
    var from = 0

    while from < slots.length do
      val key = slots(from)

      if key != null
      then lambda(Universal.cast[key](Hashtable.unmarked(key)), Universal.cast[value](slots(from + 1)))

      from += 2

  // Removing a key that is not there changes nothing, and so builds nothing.
  def removed(key: key): sci.Map[key, value] =
    if slot(key) < 0 then this else persistent.removed(key)

  def updated[value2 >: value](key: key, value: value2): sci.Map[key, value2] =
    persistent.updated(key, value)

// A table whose keys are kept by a `Discernible` of their own, as a standard-library immutable
// map: `FlatMap` for another policy, which it carries. Reads go to the table in one probe, by
// the instance. The first `updated` or `removed` that changes anything builds a persistent map
// which keeps the same instance (`KeyedMap`), once.
private[proscenium] final class DiscernedMap[key, +value]
  ( slots:      scala.Array[Any]^{},
    hashes:     scala.Array[Long]^{},
    shift:      Int,
    count:      Int,
    val policy: Hashtable.Policy )
extends sci.AbstractMap[key, value]:

  // [synchronized] the tree is a cache of what the table already determines: racing threads
  // build equal trees, and `@volatile` publishes whichever is kept safely
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var tree: KeyedMap[key, value] | Null = null

  private def persistent: KeyedMap[key, value] =
    val cached = tree

    if cached != null then cached else
      var built = KeyedMap.empty[key, value](Universal.cast[key is Discernible](policy))
      var from = 0

      // Bounded by the table.
      while from < slots.length do
        val key = slots(from)

        if key != null then
          built = built.updated
            ( Universal.cast[key](Hashtable.unmarked(key)), Universal.cast[value](slots(from + 1)) )

        from += 2

      tree = built
      built

  private def slot(key: key): Int = Hashtable.find(slots, hashes, shift, key, policy)

  override def size: Int = count
  override def knownSize: Int = count
  override def isEmpty: Boolean = count == 0
  override def contains(key: key): Boolean = slot(key) >= 0

  override def apply(key: key): value =
    val index = slot(key)
    if index < 0 then default(key) else Universal.cast[value](slots((index << 1) + 1))

  override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    val index = slot(key)
    if index < 0 then default else Universal.cast[value](slots((index << 1) + 1))

  def get(key: key): scala.Option[value] =
    val index = slot(key)
    if index < 0 then scala.None else scala.Some(Universal.cast[value](slots((index << 1) + 1)))

  def iterator: scala.collection.Iterator[(key, value)] =
    def occupied(index: Int): Boolean = slots(index << 1) != null

    scala.collection.Iterator.range(0, hashes.length).filter(occupied(_)).map: index =>
      ( Universal.cast[key](Hashtable.unmarked(slots(index << 1))),
        Universal.cast[value](slots((index << 1) + 1)) )

  override def foreachEntry[result](lambda: (key, value) => result): Unit =
    var from = 0

    // Bounded by the table.
    while from < slots.length do
      val key = slots(from)

      if key != null
      then lambda(Universal.cast[key](Hashtable.unmarked(key)), Universal.cast[value](slots(from + 1)))

      from += 2

  // Removing a key that is not there changes nothing, and so builds nothing.
  def removed(key: key): sci.Map[key, value] =
    if slot(key) < 0 then this else persistent.removed(key)

  def updated[value2 >: value](key: key, value: value2): sci.Map[key, value2] =
    persistent.updated(key, value)

// Multiset intersection and difference by a `Discernible`, for the ordered collections: an
// element of `right` accounts for at most one element of `left` which its instance calls the
// same, and what is kept of `left` stays in its order.
private[proscenium] object Multiset:
  // How many times each element of `right` occurs.
  private def tally[element]
    ( right: scala.collection.Iterator[element]^, policy: Hashtable.Policy | Null )
  :   Registry[element, Int]^ =

    val counts: Registry[element, Int]^ = new Registry[element, Int](policy)

    // Terminated by the source's own state.
    while right.hasNext do
      val next = right.next()
      counts.put(next, counts.lookup(next, 0) + 1)

    counts

  // The elements of `left` which `right` accounts for, if `common`, or those it does not.
  def select[element, result]
    ( left:    scala.collection.Iterator[element]^,
      right:   scala.collection.Iterator[element]^,
      common:  Boolean,
      builder: scala.collection.mutable.Builder[element, result] )
    ( using discernible: element is Discernible )
  :   result =

    val counts = tally(right, if discernible.native then null else Hashtable.policy(discernible))

    // Terminated by the source's own state.
    while left.hasNext do
      val next = left.next()
      val count = counts.lookup(next, 0)

      if count > 0 then
        counts.put(next, count - 1)
        if common then builder.addOne(next)
      else if !common then builder.addOne(next)

    builder.result()
