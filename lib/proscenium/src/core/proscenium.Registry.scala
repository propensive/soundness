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

// A map which is written in place: filled, read and emptied by whoever holds it exclusively,
// and by nobody else. `Registry[key, value]()` makes one to be held for as long as it is
// wanted — in a field, say, of something which is itself exclusive; `Map.build` lends one to
// its block; and `Map.freeze` makes one an ordinary immutable `Map` without copying it. It
// has no equality and is not a collection: what can change has no fixed answer to either.
//
// Up to `Hashtable.Compact` entries are
// kept packed at the front of `slots` and scanned; the hashes stay empty until one more
// arrives, when the table is allocated and they are spread into it.
//
// A registry for keys kept by another policy than the universal one has that `policy`, and
// keeps each slot's hash in `wide`, in full, where the universal table keeps `hashes`:
// every operation asks first which it is.
//
// A registry of an unboxed table (see `Unboxed`) has a `filler`, which holds everything:
// the operations here reach it boxed, and `update`, which knows the types where it is
// called, reaches it directly.
final class Registry[key, value] private[proscenium]
  ( policy: Hashtable.Policy | Null, val filler: Unboxed.Boxed | Null )
extends scala.caps.Mutable:
  private[proscenium] def this(policy: Hashtable.Policy | Null) = this(policy, null)
  private[proscenium] def this() = this(null, null)

  private var slots: scala.Array[Any]^ = new scala.Array[Any](Hashtable.Compact << 1)
  private var hashes: scala.Array[Int]^ = new scala.Array[Int](0)
  private var wide: scala.Array[Long]^ = new scala.Array[Long](0)
  private var shift: Int = if policy == null then Hashtable.Shift else Hashtable.WideShift
  private var count: Int = 0

  def size: Int = if filler != null then filler.held else count

  // The slot holding `key` in this registry's own arrays, or -1.
  private def slot(key: key): Int =
    if policy != null then
      if wide.length == 0 then Hashtable.scan(slots, count, key, policy)
      else Hashtable.find(slots, wide, shift, key, policy)
    else
      val marked = Hashtable.marked(key)

      if hashes.length == 0 then Hashtable.scan(slots, count, marked)
      else Hashtable.find(slots, hashes, shift, marked)

  // The four operations on an entry, boxed. `map.defines(key)`, `map.fetch(key, absent)`,
  // `map(key) = value` and `map.remove(key)` are the extensions below, which come to these
  // unless they can do better.
  def holds(key: key): Boolean = if filler != null then filler.holds(key) else slot(key) >= 0

  def lookup(key: key, absent: value): value =
    if filler != null then Universal.cast[value](filler.fetch(key, absent)) else
      val at = slot(key)
      if at < 0 then absent else Universal.cast[value](slots((at << 1) + 1))

  update def put(key: key, value: value): Unit =
    if filler != null then filler.place(key, value)
    else if policy != null then fill(key, value, policy)
    else fill(key, value)

  update def discard(key: key): Boolean =
    if filler != null then filler.discard(key) else
      val at = slot(key)

      if at >= 0 then
        if policy != null then (if wide.length == 0 then unpack(at) else vacate(at, policy))
        else if hashes.length == 0 then unpack(at)
        else vacate(at)

      at >= 0

  // Empties the map, which is then as it was when it was made.
  update def clear(): Unit =
    if filler != null then filler.reset() else
      slots = new scala.Array[Any](Hashtable.Compact << 1)
      hashes = new scala.Array[Int](0)
      wide = new scala.Array[Long](0)
      shift = if policy == null then Hashtable.Shift else Hashtable.WideShift
      count = 0

  // Removes a packed entry: the last takes its place.
  private update def unpack(at: Int): Unit =
    val last = count - 1
    slots(at << 1) = slots(last << 1)
    slots((at << 1) + 1) = slots((last << 1) + 1)
    slots(last << 1) = null
    slots((last << 1) + 1) = null
    count -= 1

  // Removes the entry in a slot of the table. The entries which were probed past it are
  // moved back into the gap, so that every probe still ends at an empty slot and no slot is
  // ever marked as deleted.
  private update def vacate(at: Int): Unit =
    val mask = hashes.length - 1
    var hole = at
    var next = (hole + 1) & mask

    // Bounded by the load: the run of occupied slots after the hole ends.
    while slots(next << 1) != null do
      val ideal = (hashes(next)*0x9E3779B9) >>> shift

      // An entry stays if its own slot lies after the hole and no later than itself.
      val stays =
        if hole <= next then hole < ideal && ideal <= next
        else hole < ideal || ideal <= next

      if !stays then
        slots(hole << 1) = slots(next << 1)
        slots((hole << 1) + 1) = slots((next << 1) + 1)
        hashes(hole) = hashes(next)
        hole = next

      next = (next + 1) & mask

    slots(hole << 1) = null
    slots((hole << 1) + 1) = null
    count -= 1

  // The same in a table kept by a policy, whose stored hashes say where each entry belongs.
  private update def vacate(at: Int, policy: Hashtable.Policy): Unit =
    val mask = wide.length - 1
    var hole = at
    var next = (hole + 1) & mask

    // Bounded by the load: the run of occupied slots after the hole ends.
    while slots(next << 1) != null do
      val ideal = (wide(next) >>> shift).toInt

      val stays =
        if hole <= next then hole < ideal && ideal <= next
        else hole < ideal || ideal <= next

      if !stays then
        slots(hole << 1) = slots(next << 1)
        slots((hole << 1) + 1) = slots((next << 1) + 1)
        wide(hole) = wide(next)
        hole = next

      next = (next + 1) & mask

    slots(hole << 1) = null
    slots((hole << 1) + 1) = null
    count -= 1

  private update def fill(key: key, value: value): Unit =
    val marked = Hashtable.marked(key)

    if hashes.length > 0 then insert(marked, value) else
      val index = Hashtable.scan(slots, count, marked)

      if index >= 0 then slots((index << 1) + 1) = value
      else if count < Hashtable.Compact then
        slots(count << 1) = marked
        slots((count << 1) + 1) = value
        count += 1
      else
        val slots2 = new scala.Array[Any](Hashtable.Capacity << 1)
        val hashes2 = new scala.Array[Int](Hashtable.Capacity)
        Hashtable.spread(slots, count, slots2, hashes2, shift)
        slots = slots2
        hashes = hashes2
        insert(marked, value)

  private update def fill(key: key, value: value, policy: Hashtable.Policy): Unit =
    if wide.length > 0 then insert(key, value, policy) else
      val index = Hashtable.scan(slots, count, key, policy)

      if index >= 0 then slots((index << 1) + 1) = value
      else if count < Hashtable.Compact then
        slots(count << 1) = Hashtable.marked(key)
        slots((count << 1) + 1) = value
        count += 1
      else
        tabulate(policy)
        insert(key, value, policy)

  // The packed entries spread into the first table.
  private update def tabulate(policy: Hashtable.Policy): Unit =
    val slots2 = new scala.Array[Any](Hashtable.Capacity << 1)
    val hashes2 = new scala.Array[Long](Hashtable.Capacity)
    Hashtable.spread(slots, count, slots2, hashes2, shift, policy)
    slots = slots2
    wide = hashes2

  // The probe is written here rather than in `Hashtable`: both arrays belong to this
  // registry, and two exclusive arguments may not share an owner.
  private update def insert(marked: Any, value: value): Unit =
    val wanted = Hashtable.hash(marked)
    val universal = Hashtable.numeric(marked)
    val mask = hashes.length - 1
    var index = (wanted*0x9E3779B9) >>> shift
    var done = false

    // Bounded by the load: at most half the slots are occupied, so the probe reaches an
    // empty one.
    while !done do
      val found = slots(index << 1)

      if found == null then
        slots(index << 1) = marked
        slots((index << 1) + 1) = value
        hashes(index) = wanted
        count += 1
        if (count << 1) > hashes.length then grow()
        done = true
      else if hashes(index) == wanted && Hashtable.same(universal, marked, found) then
        slots((index << 1) + 1) = value
        done = true
      else
        index = (index + 1) & mask

  // The same probe by the policy. The key already held is kept, as a standard-library map
  // keeps it: only the value changes.
  private update def insert(key: Any, value: value, policy: Hashtable.Policy): Unit =
    val wanted = policy.hash(key)
    val mask = wide.length - 1
    var index = (wanted >>> shift).toInt
    var done = false

    // Bounded by the load: at most half the slots are occupied, so the probe reaches an
    // empty one.
    while !done do
      val found = slots(index << 1)

      if found == null then
        slots(index << 1) = Hashtable.marked(key)
        slots((index << 1) + 1) = value
        wide(index) = wanted
        count += 1
        if (count << 1) > wide.length then grow()
        done = true
      else if wide(index) == wanted && policy.residual(key, Hashtable.unmarked(found)) then
        slots((index << 1) + 1) = value
        done = true
      else
        index = (index + 1) & mask

  private update def grow(): Unit =
    if policy != null then
      val capacity = wide.length << 1
      val slots2 = new scala.Array[Any](capacity << 1)
      val hashes2 = new scala.Array[Long](capacity)
      Hashtable.rehash(slots, wide, slots2, hashes2, shift - 1)
      slots = slots2
      wide = hashes2
    else
      val capacity = hashes.length << 1
      val slots2 = new scala.Array[Any](capacity << 1)
      val hashes2 = new scala.Array[Int](capacity)
      Hashtable.rehash(slots, hashes, slots2, hashes2, shift - 1)
      slots = slots2
      hashes = hashes2

    shift -= 1

  private[proscenium] update def result(): sci.Map[key, value] =
    if filler != null then Universal.cast[sci.Map[key, value]](filler.finish())
    else if policy != null then
      // A map which keeps another policy is always a table, however few its entries: the
      // standard library's small maps would compare its keys by `==`.
      if wide.length == 0 then tabulate(policy)
      // [transfer] freeze: the registry's block has returned, retiring every writer
      val table = scala.caps.unsafe.unsafeAssumePure(slots)
      // [transfer] freeze: as for the slots
      val stored = scala.caps.unsafe.unsafeAssumePure(wide)
      new DiscernedMap[key, value](table, stored, shift, count, policy)
    else if hashes.length == 0 then
      Hashtable.compact[key, value](slots, count)
    else
      // The block that held the only exclusive reference has returned, so the table's
      // writers are gone, and its arrays can be handed over frozen and uncopied.
      // [transfer] freeze: the registry's block has returned, retiring every writer
      val table = scala.caps.unsafe.unsafeAssumePure(slots)
      // [transfer] freeze: as for the slots
      val stored = scala.caps.unsafe.unsafeAssumePure(hashes)
      new FlatMap[key, value](table, stored, shift, count)

object Registry:
  // A new registry, which is the kind of table `Map.build` would make for the same types.
  def apply[key, value]()(using discernible: key is Discernible, shape: Map.Shape[key, value])
  :   Registry[key, value]^ =

    val filler: Unboxed.Boxed | Null = if discernible.native then shape.filler() else null

    if filler != null then new Registry[key, value](null, filler)
    else if discernible.native then new Registry[key, value]()
    else new Registry[key, value](Hashtable.policy(discernible))

  // The operations on a registry's entries: `map.defines(key)`, `map.fetch(key, absent)`,
  // `map(key) = value` and `map.remove(key)`. Where the types are known to be those of an
  // unboxed table, and the registry is filling one, each reaches it with primitives; any
  // other goes to the boxed method of the registry. (The type parameters are in backticks in
  // the patterns because a lower-case name in a type pattern would otherwise bind a new
  // type, which anything matches.)
  extension [key, value](registry: Registry[key, value]^)
    inline def defines(key: key): Boolean =
      scala.compiletime.summonFrom:
        case given (`key` =:= Int) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.IntIntFiller =>
              filler.defines(Universal.cast[Int](key))

            case _ => registry.holds(key)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.IntLongFiller =>
              filler.defines(Universal.cast[Int](key))

            case _ => registry.holds(key)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.IntDoubleFiller =>
              filler.defines(Universal.cast[Int](key))

            case _ => registry.holds(key)

          case _ => registry.filler match
            case filler: Unboxed.IntRefFiller =>
              filler.defines(Universal.cast[Int](key))

            case _ => registry.holds(key)

        case given (`key` =:= Long) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.LongIntFiller =>
              filler.defines(Universal.cast[Long](key))

            case _ => registry.holds(key)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.LongLongFiller =>
              filler.defines(Universal.cast[Long](key))

            case _ => registry.holds(key)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.LongDoubleFiller =>
              filler.defines(Universal.cast[Long](key))

            case _ => registry.holds(key)

          case _ => registry.filler match
            case filler: Unboxed.LongRefFiller =>
              filler.defines(Universal.cast[Long](key))

            case _ => registry.holds(key)

        case given (`key` =:= Char) => registry.filler match
          case filler: Unboxed.CharRefFiller =>
            filler.defines(Universal.cast[Char](key))

          case _ => registry.holds(key)

        case given (`key` =:= Short) => registry.filler match
          case filler: Unboxed.ShortRefFiller =>
            filler.defines(Universal.cast[Short](key))

          case _ => registry.holds(key)

        case given (`key` =:= Byte) => registry.filler match
          case filler: Unboxed.ByteRefFiller =>
            filler.defines(Universal.cast[Byte](key))

          case _ => registry.holds(key)

        case _ =>
          registry.holds(key)

    // The value for a key, or `absent` if it has none.
    inline def fetch(key: key, absent: value): value =
      scala.compiletime.summonFrom:
        case given (`key` =:= Int) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.IntIntFiller =>
              Universal.cast[value](filler.read(Universal.cast[Int](key), Universal.cast[Int](absent)))

            case _ => registry.lookup(key, absent)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.IntLongFiller =>
              Universal.cast[value](filler.read(Universal.cast[Int](key), Universal.cast[Long](absent)))

            case _ => registry.lookup(key, absent)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.IntDoubleFiller =>
              Universal.cast[value](filler.read(Universal.cast[Int](key), Universal.cast[Double](absent)))

            case _ => registry.lookup(key, absent)

          case _ => registry.filler match
            case filler: Unboxed.IntRefFiller =>
              Universal.cast[value](filler.read(Universal.cast[Int](key), absent))

            case _ => registry.lookup(key, absent)

        case given (`key` =:= Long) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.LongIntFiller =>
              Universal.cast[value](filler.read(Universal.cast[Long](key), Universal.cast[Int](absent)))

            case _ => registry.lookup(key, absent)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.LongLongFiller =>
              Universal.cast[value](filler.read(Universal.cast[Long](key), Universal.cast[Long](absent)))

            case _ => registry.lookup(key, absent)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.LongDoubleFiller =>
              Universal.cast[value](filler.read(Universal.cast[Long](key), Universal.cast[Double](absent)))

            case _ => registry.lookup(key, absent)

          case _ => registry.filler match
            case filler: Unboxed.LongRefFiller =>
              Universal.cast[value](filler.read(Universal.cast[Long](key), absent))

            case _ => registry.lookup(key, absent)

        case given (`key` =:= Char) => registry.filler match
          case filler: Unboxed.CharRefFiller =>
            Universal.cast[value](filler.read(Universal.cast[Char](key), absent))

          case _ => registry.lookup(key, absent)

        case given (`key` =:= Short) => registry.filler match
          case filler: Unboxed.ShortRefFiller =>
            Universal.cast[value](filler.read(Universal.cast[Short](key), absent))

          case _ => registry.lookup(key, absent)

        case given (`key` =:= Byte) => registry.filler match
          case filler: Unboxed.ByteRefFiller =>
            Universal.cast[value](filler.read(Universal.cast[Byte](key), absent))

          case _ => registry.lookup(key, absent)

        case _ =>
          registry.lookup(key, absent)

    inline def update(key: key, value: value): Unit =
      scala.compiletime.summonFrom:
        case given (`key` =:= Int) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.IntIntFiller =>
              filler.put(Universal.cast[Int](key), Universal.cast[Int](value))

            case _ => registry.put(key, value)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.IntLongFiller =>
              filler.put(Universal.cast[Int](key), Universal.cast[Long](value))

            case _ => registry.put(key, value)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.IntDoubleFiller =>
              filler.put(Universal.cast[Int](key), Universal.cast[Double](value))

            case _ => registry.put(key, value)

          case _ => registry.filler match
            case filler: Unboxed.IntRefFiller =>
              filler.put(Universal.cast[Int](key), value)

            case _ => registry.put(key, value)

        case given (`key` =:= Long) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.LongIntFiller =>
              filler.put(Universal.cast[Long](key), Universal.cast[Int](value))

            case _ => registry.put(key, value)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.LongLongFiller =>
              filler.put(Universal.cast[Long](key), Universal.cast[Long](value))

            case _ => registry.put(key, value)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.LongDoubleFiller =>
              filler.put(Universal.cast[Long](key), Universal.cast[Double](value))

            case _ => registry.put(key, value)

          case _ => registry.filler match
            case filler: Unboxed.LongRefFiller =>
              filler.put(Universal.cast[Long](key), value)

            case _ => registry.put(key, value)

        case given (`key` =:= Char) => registry.filler match
          case filler: Unboxed.CharRefFiller =>
            filler.put(Universal.cast[Char](key), value)

          case _ => registry.put(key, value)

        case given (`key` =:= Short) => registry.filler match
          case filler: Unboxed.ShortRefFiller =>
            filler.put(Universal.cast[Short](key), value)

          case _ => registry.put(key, value)

        case given (`key` =:= Byte) => registry.filler match
          case filler: Unboxed.ByteRefFiller =>
            filler.put(Universal.cast[Byte](key), value)

          case _ => registry.put(key, value)

        case _ =>
          registry.put(key, value)

    // Removes a key, and says whether it was there.
    inline def remove(key: key): Boolean =
      scala.compiletime.summonFrom:
        case given (`key` =:= Int) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.IntIntFiller =>
              filler.remove(Universal.cast[Int](key))

            case _ => registry.discard(key)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.IntLongFiller =>
              filler.remove(Universal.cast[Int](key))

            case _ => registry.discard(key)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.IntDoubleFiller =>
              filler.remove(Universal.cast[Int](key))

            case _ => registry.discard(key)

          case _ => registry.filler match
            case filler: Unboxed.IntRefFiller =>
              filler.remove(Universal.cast[Int](key))

            case _ => registry.discard(key)

        case given (`key` =:= Long) => scala.compiletime.summonFrom:
          case given (`value` =:= Int) => registry.filler match
            case filler: Unboxed.LongIntFiller =>
              filler.remove(Universal.cast[Long](key))

            case _ => registry.discard(key)

          case given (`value` =:= Long) => registry.filler match
            case filler: Unboxed.LongLongFiller =>
              filler.remove(Universal.cast[Long](key))

            case _ => registry.discard(key)

          case given (`value` =:= Double) => registry.filler match
            case filler: Unboxed.LongDoubleFiller =>
              filler.remove(Universal.cast[Long](key))

            case _ => registry.discard(key)

          case _ => registry.filler match
            case filler: Unboxed.LongRefFiller =>
              filler.remove(Universal.cast[Long](key))

            case _ => registry.discard(key)

        case given (`key` =:= Char) => registry.filler match
          case filler: Unboxed.CharRefFiller =>
            filler.remove(Universal.cast[Char](key))

          case _ => registry.discard(key)

        case given (`key` =:= Short) => registry.filler match
          case filler: Unboxed.ShortRefFiller =>
            filler.remove(Universal.cast[Short](key))

          case _ => registry.discard(key)

        case given (`key` =:= Byte) => registry.filler match
          case filler: Unboxed.ByteRefFiller =>
            filler.remove(Universal.cast[Byte](key))

          case _ => registry.discard(key)

        case _ =>
          registry.discard(key)
