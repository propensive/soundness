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

@unexported
object MapTable:
  object Missing

  // The empty table for keys told apart by `==` and `##`.
  val empty: MapTable[Nothing, Nothing] =
    // [construction-fresh] made here, and never written
    val slots = scala.caps.unsafe.unsafeAssumePure(new scala.Array[Any](Hashtable.Compact << 1))
    // [construction-fresh] as for the slots
    val hashes = scala.caps.unsafe.unsafeAssumePure(new scala.Array[Int](0))
    new FlatMap[Nothing, Nothing](slots, hashes, Hashtable.Shift, 0)

// What stands behind the opaque `Map` and `Ledger`: a table which nothing can write to any
// longer. It is not a standard-library collection. Its members have the names the standard
// library gives the same operations, which is how the code of this package reads it, but the
// only way to it from outside is through the opaque types and their typeclasses, or through
// `stdlib`, which wraps it in a view.
//
// The layouts are the flat table for keys told apart by `==` and `##` (`FlatMap`), the one
// kept by another `Discernible` (`DiscernedMap`), the unboxed tables of primitives
// (`Unboxed`), the perfect-hash tables (`PerfectMap`), and the table which remembers the order
// its keys were written in (`OrderedTable`), which is a `Ledger`.
//
// A table is never changed, so `updated` and `removed` copy it: the cost of one is the size of
// the table. Whatever fills a map one entry at a time fills a `Registry` and freezes it.
//
// `equals`, `hashCode` and `toString` are defined for the code which still compares values
// universally: two tables are equal if they hold the same keys, by the account of the one
// asked, each with an equal value.
// A class, and not a trait: a read is then a virtual call, where one through an interface
// which has as many implementations as this would be searched for on every call.
abstract class MapTable[key, +value] extends Universalized, scala.caps.Pure:
  def size: Int
  def contains(key: key): Boolean
  def getOrElse[value2 >: value](key: key, default: => value2): value2
  def iterator: scala.collection.Iterator[(key, value)]
  def foreachEntry[result](lambda: (key, value) => result): Unit

  // The instance the keys are kept by, or `null` if it is `==` and `##`.
  def kept: Hashtable.Policy | Null

  def isEmpty: Boolean = size == 0
  def knownSize: Int = size

  def apply(key: key): value =
    getOrElse(key, throw new java.util.NoSuchElementException("key not found: "+key))

  def get(key: key): scala.Option[value] =
    val found = getOrElse[Any](key, MapTable.Missing)

    if Universal.eq(Universal.cast[AnyRef](found), MapTable.Missing) then scala.None
    else scala.Some(Universal.cast[value](found))

  def keysIterator: scala.collection.Iterator[key] = iterator.map(_(0))
  def valuesIterator: scala.collection.Iterator[value] = iterator.map(_(1))
  def toList: sci.List[(key, value)] = iterator.toList
  def forall(predicate: ((key, value)) => Boolean): Boolean = iterator.forall(predicate)

  // Whether every entry satisfies `predicate`, which is given the key and the value apart: a
  // table which can walk its own slots does so, and makes neither an iterator nor a pair.
  def forallEntry(predicate: (key, value) => Boolean): Boolean =
    iterator.forall: entry => predicate(entry(0), entry(1))

  def foldLeft[state](initial: state)(lambda: (state, (key, value)) => state): state =
    iterator.foldLeft(initial)(lambda)

  // The value for `key` in a table whose values are `Int`s, or `absent`: a read which makes no
  // closure for the default and boxes no result, for the index of an ordered table.
  def intOrElse(key: key, absent: Int): Int =
    val found = getOrElse[Any](key, MapTable.Missing)

    if Universal.eq(Universal.cast[AnyRef](found), MapTable.Missing) then absent
    else Universal.cast[Int](found)

  // Whether a table of this layout can hold `value`: all but those whose values are unboxed
  // can hold anything.
  def accepts(value: Any): Boolean = true

  // Whether there is a value this table cannot hold.
  def strict: Boolean = false

  // A registry holding a copy of the entries, kept as this table keeps them.
  def thaw[value2 >: value](): Registry[key, value2]^ = rebuild[value2](kept)

  // For an unboxed table, a filler which goes on from a copy of its arrays; `null` for any
  // other, which has none.
  def refilled(): Unboxed.Boxed | Null = null

  // A registry of the generic layout for `policy`, holding the entries.
  def rebuild[value2 >: value](policy: Hashtable.Policy | Null): Registry[key, value2]^ =
    val registry: Registry[key, value2]^ = new Registry[key, value2](policy)
    foreachEntry: (key, value) => registry.put(key, value)
    registry

  def updated[value2 >: value](key: key, value: value2): MapTable[key, value2] =
    val registry: Registry[key, value2]^ =
      if accepts(value) then thaw[value2]() else rebuild[value2](kept)

    registry.put(key, value)
    registry.result()

  // Removing a key that is not there changes nothing, and so copies nothing.
  def removed(key: key): MapTable[key, value] =
    if !contains(key) then this else
      val registry: Registry[key, value]^ = thaw[value]()
      registry.discard(key)
      registry.result()

  // The table as a standard-library map: a wrapper, which is all `stdlib` costs.
  def view: sci.Map[key, value] = new MapView[key, value](this)

  protected def universallyEqual(that: Any): Boolean = Universal.cast[Matchable](that) match
    case that: MapTable[?, ?] =>
      val other = Universal.cast[MapTable[Any, Any]](that)

      Universal.eq(this, that) || size == that.size && locally:
        try
          val iterator = this.iterator
          var same = true

          // Terminated by the source's own state.
          while same && iterator.hasNext do
            val entry = iterator.next()
            val found = other.getOrElse[Any](entry(0), MapTable.Missing)
            same = Universal.equal(entry(1), found)

          same
        catch case error: java.lang.ClassCastException => false

    case that: MapView[?, ?] =>
      Universal.equals(this, that.table)

    case _ =>
      false

  protected def universalHash: Int =
    val policy = kept
    var sum = 0

    foreachEntry: (key, value) =>
      val first = if policy == null then Universal.hash(key) else policy.hash(key).toInt
      sum += first*31 ^ Universal.hash(value)

    sum

// What stands behind the opaque `Set`, as `MapTable` stands behind `Map`: the elements of a
// table (`KeyedSet`), or an unboxed table of primitives (`Unboxed`).
abstract class SetTable[element] extends Universalized, scala.caps.Pure:
  def size: Int
  def contains(element: element): Boolean
  def iterator: scala.collection.Iterator[element]
  def foreach[result](lambda: element => result): Unit

  // The instance the elements are kept by, or `null` if it is `==` and `##`.
  def kept: Hashtable.Policy | Null

  // A pool holding a copy of the elements, kept as this set keeps them.
  def thaw(): Pool[element]^

  def isEmpty: Boolean = size == 0
  def knownSize: Int = size
  def toList: sci.List[element] = iterator.toList
  def forall(predicate: element => Boolean): Boolean = iterator.forall(predicate)
  def exists(predicate: element => Boolean): Boolean = iterator.exists(predicate)

  // Adding an element which is there already changes nothing, and so copies nothing.
  def incl(element: element): SetTable[element] =
    if contains(element) then this else
      val pool: Pool[element]^ = thaw()
      pool.put(element)
      pool.result()

  def excl(element: element): SetTable[element] =
    if !contains(element) then this else
      val pool: Pool[element]^ = thaw()
      pool.discard(element)
      pool.result()

  def concat(that: SetTable[element]): SetTable[element] =
    if that.isEmpty then this else
      val pool: Pool[element]^ = thaw()
      that.foreach: element => pool.put(element)
      pool.result()

  def diff(that: SetTable[element]): SetTable[element] =
    if that.isEmpty || isEmpty then this else
      val pool: Pool[element]^ = thaw()
      that.foreach: element => pool.discard(element)
      pool.result()

  def intersect(that: SetTable[element]): SetTable[element] =
    val pool: Pool[element]^ = thaw()
    foreach: element => if !that.contains(element) then pool.discard(element)
    pool.result()

  // The set as a standard-library set: a wrapper, which is all `stdlib` costs.
  def view: sci.Set[element] = new SetView[element](this)

  protected def universallyEqual(that: Any): Boolean = Universal.cast[Matchable](that) match
    case that: SetTable[?] =>
      val other = Universal.cast[SetTable[Any]](that)

      Universal.eq(this, that) || size == that.size && locally:
        try iterator.forall(other.contains(_))
        catch case error: java.lang.ClassCastException => false

    case that: SetView[?] =>
      Universal.equals(this, that.table)

    case _ =>
      false

  protected def universalHash: Int =
    val policy = kept
    var sum = 0

    foreach: element =>
      sum += (if policy == null then Universal.hash(element) else policy.hash(element).toInt)

    sum

// A table as a standard-library immutable map: what `stdlib` gives. It reads the table, by the
// table's own account of its keys. Its `updated` and `removed` give the standard library's
// persistent map where the keys are told apart as that map tells them, so that code which
// goes on to update what it is given pays for one copy and no more; where the table keeps
// another instance, they give a view of a copy, which keeps it.
final class MapView[key, +value](val table: MapTable[key, value])
extends sci.AbstractMap[key, value]:
  override def size: Int = table.size
  override def knownSize: Int = table.size
  override def isEmpty: Boolean = table.isEmpty
  override def contains(key: key): Boolean = table.contains(key)
  override def apply(key: key): value = table.getOrElse(key, default(key))

  override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    table.getOrElse(key, default)

  def get(key: key): scala.Option[value] = table.get(key)
  def iterator: scala.collection.Iterator[(key, value)] = table.iterator

  override def foreachEntry[result](lambda: (key, value) => result): Unit =
    table.foreachEntry(lambda)

  def removed(key: key): sci.Map[key, value] =
    if !table.contains(key) then this
    else if table.kept == null then sci.HashMap.from(this).removed(key)
    else new MapView[key, value](table.removed(key))

  def updated[value2 >: value](key: key, value: value2): sci.Map[key, value2] =
    if table.kept == null then sci.HashMap.from[key, value2](this).updated(key, value)
    else new MapView[key, value2](table.updated(key, value))

// The same for a `Ledger`, which the standard library can see is ordered.
final class LedgerView[key, +value](val table: OrderedTable[key, value])
extends sci.AbstractMap[key, value], sci.SeqMap[key, value]:
  override def size: Int = table.size
  override def knownSize: Int = table.size
  override def isEmpty: Boolean = table.isEmpty
  override def contains(key: key): Boolean = table.contains(key)
  override def apply(key: key): value = table.getOrElse(key, default(key))

  override def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    table.getOrElse(key, default)

  def get(key: key): scala.Option[value] = table.get(key)
  def iterator: scala.collection.Iterator[(key, value)] = table.iterator

  override def foreachEntry[result](lambda: (key, value) => result): Unit =
    table.foreachEntry(lambda)

  def removed(key: key): sci.SeqMap[key, value] =
    if !table.contains(key) then this
    else if table.kept == null then sci.VectorMap.from(this).removed(key)
    else new LedgerView[key, value](table.removed(key))

  def updated[value2 >: value](key: key, value: value2): sci.SeqMap[key, value2] =
    if table.kept == null then sci.VectorMap.from[key, value2](this).updated(key, value)
    else new LedgerView[key, value2](table.updated(key, value))

// A set's table as a standard-library immutable set, as `MapView` is a map's.
final class SetView[element](val table: SetTable[element]) extends sci.AbstractSet[element]:
  override def size: Int = table.size
  override def knownSize: Int = table.size
  override def isEmpty: Boolean = table.isEmpty
  def contains(element: element): Boolean = table.contains(element)
  def iterator: scala.collection.Iterator[element] = table.iterator
  override def foreach[result](lambda: element => result): Unit = table.foreach(lambda)

  def incl(element: element): sci.Set[element] =
    if table.contains(element) then this
    else if table.kept == null then sci.HashSet.from(this).incl(element)
    else new SetView[element](table.incl(element))

  def excl(element: element): sci.Set[element] =
    if !table.contains(element) then this
    else if table.kept == null then sci.HashSet.from(this).excl(element)
    else new SetView[element](table.excl(element))

// The table behind a `Ledger`: its entries lie in a row in the order their keys were first
// written, key at 2i and value at 2i + 1, and `index` says where in the row each key is. It
// is a `Register` which has been frozen, and the row may have gaps, where entries were removed
// before it was: a gap's key is `null`.
final class OrderedTable[key, +value]
  ( val row: scala.Array[Any]^{}, val used: Int, val index: MapTable[key, Int] )
extends MapTable[key, value]:
  def size: Int = index.size
  def contains(key: key): Boolean = index.intOrElse(key, -1) >= 0
  def kept: Hashtable.Policy | Null = index.kept

  def getOrElse[value2 >: value](key: key, default: => value2): value2 =
    val at = index.intOrElse(key, -1)
    if at < 0 then default else Universal.cast[value](row((at << 1) + 1))

  def iterator: scala.collection.Iterator[(key, value)] =
    new Hashtable.Entries[key, value](row, used << 1)

  override def keysIterator: scala.collection.Iterator[key] =
    new Hashtable.Keys[key](row, used << 1)

  override def forallEntry(predicate: (key, value) => Boolean): Boolean =
    var position = 0
    var result = true

    // Bounded by the row.
    while result && position < used do
      val found = row(position << 1)

      if found != null then
        result =
          predicate
            ( Universal.cast[key](Hashtable.unmarked(found)),
              Universal.cast[value](row((position << 1) + 1)) )

      position += 1

    result

  def foreachEntry[result](lambda: (key, value) => result): Unit =
    var position = 0

    // Bounded by the row.
    while position < used do
      val found = row(position << 1)

      if found != null then
        lambda
          ( Universal.cast[key](Hashtable.unmarked(found)),
            Universal.cast[value](row((position << 1) + 1)) )

      position += 1

  // A register holding a copy of the entries, in their order.
  def unfreeze[value2 >: value](): Register[key, value2]^ =
    // An unboxed index is copied as it stands, and the register keeps it unboxed; any other
    // is absorbed, which is a copy too when the register's is of the same kind.
    val filler = index.refilled()
    val register: Register[key, value2]^ = new Register[key, value2](kept, filler)
    register.absorb(this, filler != null)
    register

  override def updated[value2 >: value](key: key, value: value2): OrderedTable[key, value2] =
    val register: Register[key, value2]^ = unfreeze[value2]()
    register(key) = value
    register.result()

  override def removed(key: key): OrderedTable[key, value] =
    if !contains(key) then this else
      val register: Register[key, value]^ = unfreeze[value]()
      register.remove(key)
      register.result()

  override def view: sci.SeqMap[key, value] = new LedgerView[key, value](this)

// The standard library's view of a collection, for code a codec generates, which holds a
// value it has found to be a collection without knowing which kind: a `Map`, a `Set`, a `List`
// or a `Sequence` is seen through its view, made in constant time, and any other is a
// standard-library collection already.
object Traversal:
  def iterable[element](collection: Any): scala.collection.Iterable[element] =
    Universal.cast[Matchable](collection) match
      case table: SetTable[?] =>
        Universal.cast[scala.collection.Iterable[element]](table.view)

      case table: MapTable[?, ?] =>
        Universal.cast[scala.collection.Iterable[element]](table.view)

      case cell: ListCell[?] =>
        Universal.cast[scala.collection.Iterable[element]](ListCell.view(cell))

      case tree: SequenceTree[?] =>
        Universal.cast[scala.collection.Iterable[element]](new SequenceView[Any](tree))

      case other =>
        Universal.cast[scala.collection.Iterable[element]](other)

// `FlatMap` and `DiscernedMap` are written here, after `MapTable`, and not beside `Hashtable`:
// a class which overrides `getOrElse` in a file the compiler reaches before this one is
// checked against `MapTable`'s by-name parameter before capture checking has set it up, and
// is wrongly reported as not implementing it.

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
    else
      Hashtable.find(slots, hashes, shift, Hashtable.marked(key))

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
      then
        lambda
          ( Universal.cast[key](Hashtable.unmarked(key)),
            Universal.cast[value](slots(from + 1)) )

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
      then
        lambda
          ( Universal.cast[key](Hashtable.unmarked(key)),
            Universal.cast[value](slots(from + 1)) )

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
