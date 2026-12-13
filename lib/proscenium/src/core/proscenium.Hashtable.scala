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
// Keys are compared exactly as the standard library's maps compare them, by `==` and `##`,
// which is what the universal `Discernible` asks for. Universal equality differs from
// `equals` and `hashCode` only for boxed numbers and characters, so every other key takes
// the direct calls, which are what make a text-keyed table fast.
private[proscenium] object Hashtable:
  object Absence

  // A build of this many entries or fewer yields a packed table rather than a hashed one: it
  // is a third of the size, and as quick to read. A registry keeps that many packed at the
  // front of its slots, in the order they arrived, and allocates the table only when one
  // more comes.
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

  // The key's own `hashCode` and `equals`, called from here and not through
  // `java.util.Objects`: those methods are the whole JVM's, so the calls inside them have seen
  // every class there is and are never inlined, where these have seen only the keys of
  // tables. A key is never `null` here, since it is `marked`.
  // An `Int`'s universal hash is itself, which is asked for directly: the key of a table is
  // more often that than any other number.
  def hash(key: Any): Int =
    if key.isInstanceOf[java.lang.Integer] then Universal.cast[java.lang.Integer](key).intValue
    else if numeric(key) then scala.Universal.hash(key)
    else scala.Universal.hashCode(key)

  def alike(key: Any, found: Any): Boolean =
    Universal.eq(Universal.cast[AnyRef](key), Universal.cast[AnyRef](found))
    || Universal.equals(key, found)

  def same(universal: Boolean, key: Any, found: Any): Boolean =
    if universal then matching(key, found) else alike(key, found)

  // `==` on two numbers, which the standard library answers by asking what each of them is:
  // two `Int`s or two `Long`s, which is what the keys of a table nearly always are, are
  // compared as those, and anything else is left to it.
  def matching(key: Any, found: Any): Boolean =
    if key.isInstanceOf[java.lang.Integer] && found.isInstanceOf[java.lang.Integer] then
      Universal.cast[java.lang.Integer](key).intValue
      == Universal.cast[java.lang.Integer](found).intValue
    else if key.isInstanceOf[java.lang.Long] && found.isInstanceOf[java.lang.Long] then
      Universal.cast[java.lang.Long](key).longValue
      == Universal.cast[java.lang.Long](found).longValue
    else Universal.equal(key, found)

  // The position of `key` among the first `count` packed entries, or -1. `key` is `marked`.
  def scan(slots: scala.Array[Any], count: Int, key: Any): Int =
    val universal = numeric(key)
    var index = 0
    var result = -1

    // Bounded by `count`, which is at most `Compact`.
    while result < 0 && index < count do
      if same(universal, key, slots(index << 1)) then result = index else index += 1

    result

  // The hashes of the first `count` packed keys, in their order: what a frozen table of them
  // keeps, so that a key is compared only with an entry whose hash is its own.
  def digest(slots: scala.Array[Any], count: Int): scala.Array[Int]^ =
    val hashes: scala.Array[Int]^ = new scala.Array[Int](count)
    var index = 0

    // Bounded by `count`, which is at most `Compact`.
    while index < count do
      hashes(index) = hash(slots(index << 1))
      index += 1

    hashes

  // The position of `key` among the packed entries whose hashes are `hashes`, or -1: a key
  // which is not there costs its hash and a comparison of integers for each entry.
  def scan(slots: scala.Array[Any], hashes: scala.Array[Int], key: Any): Int =
    val wanted = hash(key)
    val universal = numeric(key)
    val count = hashes.length
    var index = 0
    var result = -1

    // Bounded by `count`, which is at most `Compact`.
    while result < 0 && index < count do
      if hashes(index) == wanted && same(universal, key, slots(index << 1)) then result = index
      else index += 1

    result

  // The entries of a table whose keys lie at the even places of `slots` below `limit`, each
  // with its value after it, and whose gaps are `null`: an iterator which holds the table and
  // a position, and makes nothing but the pair it gives.
  final class Entries[key, +value](slots: scala.Array[Any]^{}, limit: Int)
  extends scala.collection.AbstractIterator[(key, value)]:
    // [stdlib-boundary] the cursor of a standard-library iterator, which cannot be `Stateful`
    @scala.caps.unsafe.untrackedCaptures
    private var from: Int = 0

    // Bounded by the table.
    private def settle(): Unit = while from < limit && slots(from) == null do from += 2

    override def knownSize: Int = -1

    def hasNext: Boolean =
      settle()
      from < limit

    def next(): (key, value) =
      settle()
      if from >= limit then throw new java.util.NoSuchElementException("next on empty iterator")

      val entry =
        (Universal.cast[key](unmarked(slots(from))), Universal.cast[value](slots(from + 1)))

      from += 2
      entry

  // The keys alone of such a table.
  final class Keys[key](slots: scala.Array[Any]^{}, limit: Int)
  extends scala.collection.AbstractIterator[key]:
    // [stdlib-boundary] the cursor of a standard-library iterator, which cannot be `Stateful`
    @scala.caps.unsafe.untrackedCaptures
    private var from: Int = 0

    // Bounded by the table.
    private def settle(): Unit = while from < limit && slots(from) == null do from += 2

    def hasNext: Boolean =
      settle()
      from < limit

    def next(): key =
      settle()
      if from >= limit then throw new java.util.NoSuchElementException("next on empty iterator")
      val key = Universal.cast[key](unmarked(slots(from)))
      from += 2
      key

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
        else if hashes(index) == wanted && matching(key, found) then result = index
        else index = (index + 1) & mask
    else
      while result == -2 do
        val found = slots(index << 1)

        if found == null then result = -1
        else if hashes(index) == wanted && alike(key, found) then result = index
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

// A table that nothing can write to any longer, for keys told apart by `==` and `##`. Reads go
// to the table in one probe. A table of no more than `Hashtable.Compact` entries has no
// hashes: its entries are packed at the front of `slots`, in the order they were written, and
// are scanned.
private[proscenium] final class FlatMap[key, +value]
  ( slots: scala.Array[Any]^{}, hashes: scala.Array[Int]^{}, val shift: Int, count: Int )
extends MapTable[key, value]:

  // The hashes of the packed entries, reckoned when a key is first looked for, so that a
  // small map which is only ever traversed does not pay for them. Two threads may each
  // reckon them, and reckon the same; the field is volatile, so neither sees an array before
  // it is filled.
  // [synchronized] a cache written once with a value which is the same whoever writes it
  @scala.caps.unsafe.untrackedCaptures @volatile
  private var packed: scala.Array[Int] | Null = null

  private def slot(key: key): Int =
    if hashes.length == 0 then
      var digest = packed

      if digest == null then
        // [construction-fresh] made here, and never written again
        val made = scala.caps.unsafe.unsafeAssumePure(Hashtable.digest(slots, count))
        packed = made
        digest = made

      Hashtable.scan(slots, digest, Hashtable.marked(key))
    else Hashtable.find(slots, hashes, shift, Hashtable.marked(key))

  def size: Int = count
  def kept: Hashtable.Policy | Null = null
  def contains(key: key): Boolean = slot(key) >= 0

  def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    val index = slot(key)
    if index < 0 then default else Universal.cast[value](slots((index << 1) + 1))

  // The packed entries lie together at the front, so there is nothing to pass over.
  private def limit: Int = if hashes.length == 0 then count << 1 else slots.length

  def iterator: scala.collection.Iterator[(key, value)] =
    new Hashtable.Entries[key, value](slots, limit)

  // The keys alone, with no pair made for each: what a set of them is traversed by.
  override def keysIterator: scala.collection.Iterator[key] = new Hashtable.Keys[key](slots, limit)

  override def intOrElse(key: key, absent: Int): Int =
    val index = slot(key)
    if index < 0 then absent else Universal.cast[Int](slots((index << 1) + 1))

  override def forallEntry(predicate: (key, value) => Boolean): Boolean =
    val limit = if hashes.length == 0 then count << 1 else slots.length
    var from = 0
    var result = true

    // Bounded by the table.
    while result && from < limit do
      val key = slots(from)

      if key != null then
        result =
          predicate
            ( Universal.cast[key](Hashtable.unmarked(key)), Universal.cast[value](slots(from + 1)) )

      from += 2

    result

  def foreachEntry[result](lambda: (key, value) => result): Unit =
    var from = 0

    // Bounded by the table.
    while from < slots.length do
      val key = slots(from)

      if key != null
      then lambda(Universal.cast[key](Hashtable.unmarked(key)), Universal.cast[value](slots(from + 1)))

      from += 2

  // Copies of the arrays, for a registry to go on from.
  def slotsCopy(): scala.Array[Any]^ =
    val copy: scala.Array[Any]^ = new scala.Array[Any](slots.length)
    java.lang.System.arraycopy(slots, 0, copy, 0, slots.length)
    copy

  def hashesCopy(): scala.Array[Int]^ =
    val copy: scala.Array[Int]^ = new scala.Array[Int](hashes.length)
    java.lang.System.arraycopy(hashes, 0, copy, 0, hashes.length)
    copy

  override def thaw[value2 >: value](): Registry[key, value2]^ =
    val registry: Registry[key, value2]^ = new Registry[key, value2]()
    registry.absorb(this)
    registry

// A table whose keys are kept by a `Discernible` of their own, which it carries: `FlatMap`
// for another policy. Reads go to the table in one probe, by the instance.
private[proscenium] final class DiscernedMap[key, +value]
  ( slots:      scala.Array[Any]^{},
    hashes:     scala.Array[Long]^{},
    val shift:  Int,
    count:      Int,
    val policy: Hashtable.Policy )
extends MapTable[key, value]:

  private def slot(key: key): Int = Hashtable.find(slots, hashes, shift, key, policy)

  def size: Int = count
  def kept: Hashtable.Policy | Null = policy
  def contains(key: key): Boolean = slot(key) >= 0

  def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    val index = slot(key)
    if index < 0 then default else Universal.cast[value](slots((index << 1) + 1))

  def iterator: scala.collection.Iterator[(key, value)] =
    new Hashtable.Entries[key, value](slots, slots.length)

  override def keysIterator: scala.collection.Iterator[key] =
    new Hashtable.Keys[key](slots, slots.length)

  override def intOrElse(key: key, absent: Int): Int =
    val index = slot(key)
    if index < 0 then absent else Universal.cast[Int](slots((index << 1) + 1))

  override def forallEntry(predicate: (key, value) => Boolean): Boolean =
    val limit = slots.length
    var from = 0
    var result = true

    // Bounded by the table.
    while result && from < limit do
      val key = slots(from)

      if key != null then
        result =
          predicate
            ( Universal.cast[key](Hashtable.unmarked(key)), Universal.cast[value](slots(from + 1)) )

      from += 2

    result

  def foreachEntry[result](lambda: (key, value) => result): Unit =
    var from = 0

    // Bounded by the table.
    while from < slots.length do
      val key = slots(from)

      if key != null
      then lambda(Universal.cast[key](Hashtable.unmarked(key)), Universal.cast[value](slots(from + 1)))

      from += 2

  // Copies of the arrays, for a registry to go on from.
  def slotsCopy(): scala.Array[Any]^ =
    val copy: scala.Array[Any]^ = new scala.Array[Any](slots.length)
    java.lang.System.arraycopy(slots, 0, copy, 0, slots.length)
    copy

  def hashesCopy(): scala.Array[Long]^ =
    val copy: scala.Array[Long]^ = new scala.Array[Long](hashes.length)
    java.lang.System.arraycopy(hashes, 0, copy, 0, hashes.length)
    copy

  override def thaw[value2 >: value](): Registry[key, value2]^ =
    val registry: Registry[key, value2]^ = new Registry[key, value2](policy)
    registry.absorb(this)
    registry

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
