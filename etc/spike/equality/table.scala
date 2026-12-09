package scratch

import scala.caps
import scala.annotation.unchecked.uncheckedVariance

// One private representation: open addressing, linear probing, stored hashes.
final class Table[key, value](initial: Int, val discernible: Discernible { type Self >: key })
extends caps.Mutable:
  private var keys: scala.Array[AnyRef | Null]^ = new scala.Array[AnyRef | Null](initial)
  private var values: scala.Array[AnyRef | Null]^ = new scala.Array[AnyRef | Null](initial)
  private var hashes: scala.Array[Long]^ = new scala.Array[Long](initial)
  private var count: Int = 0

  def size: Int = count

  def slot(key: key, hash: Long): Int =
    val mask = keys.length - 1
    var index = hash.toInt & mask
    var result = 0
    var searching = true
    while searching do
      val found = keys(index)
      if found == null then { result = ~index; searching = false }
      else if hashes(index) == hash && discernible.equal(scala.Universal.cast[key](found), key)
      then { result = index; searching = false }
      else index = (index + 1) & mask
    result

  def get(key: key): value | Null =
    val index = slot(key, discernible.hash(key))
    if index < 0 then null else scala.Universal.cast[value](values(index))

  update def put(key: key, value: value): Unit =
    if (count + 1)*2 > keys.length then grow()
    val hash = discernible.hash(key)
    val index = slot(key, hash)
    if index >= 0 then values(index) = scala.Universal.cast[AnyRef](value) else
      keys(~index) = scala.Universal.cast[AnyRef](key)
      values(~index) = scala.Universal.cast[AnyRef](value)
      hashes(~index) = hash
      count += 1

  private update def grow(): Unit =
    val oldKeys = keys
    val oldValues = values
    val oldHashes = hashes
    val size = oldKeys.length*2
    keys = new scala.Array[AnyRef | Null](size)
    values = new scala.Array[AnyRef | Null](size)
    hashes = new scala.Array[Long](size)
    var index = 0
    while index < oldKeys.length do
      val found = oldKeys(index)
      if found != null then
        val target = ~slot(scala.Universal.cast[key](found), oldHashes(index))
        keys(target) = found
        values(target) = oldValues(index)
        hashes(target) = oldHashes(index)
      index += 1

  def capacity: Int = keys.length

  private[scratch] update def load(source: Table[key, value]): Unit =
    System.arraycopy(source.keys, 0, keys, 0, keys.length)
    System.arraycopy(source.values, 0, values, 0, values.length)
    System.arraycopy(source.hashes, 0, hashes, 0, hashes.length)
    count = source.count

  def each(lambda: (key, value) => Unit): Unit =
    var index = 0
    while index < keys.length do
      val found = keys(index)
      if found != null
      then lambda(scala.Universal.cast[key](found), scala.Universal.cast[value](values(index)))
      index += 1

object Table:
  def copy[key, value](source: Table[key, value]): Table[key, value]^ =
    val table: Table[key, value]^ = new Table[key, value](source.capacity, source.discernible)
    table.load(source)
    table

  def allocate[key, value](using discernible: Discernible { type Self >: key }): Table[key, value]^ =
    new Table[key, value](16, discernible)

  def freeze[key, value](consume table: Table[key, value]^): Tables.Frozen[key, value] =
    Tables.frozen(table)

object Tables:
  opaque type Frozen[key, +value] = Table[key, value @uncheckedVariance]^{}

  def frozen[key, value](consume table: Table[key, value]^): Frozen[key, value] =
    caps.unsafe.unsafeAssumePure(table)

  extension [key, value](frozen: Frozen[key, value])
    def apply(key: key): value | Null = frozen.get(key)
    def size: Int = frozen.size
    def each(lambda: (key, value) => Unit): Unit = frozen.each(lambda)
    def updated(key: key, value: value): Frozen[key, value] =
      val table: Table[key, value]^ = Table.copy(frozen)
      table.put(key, value)
      Tables.frozen(table)

    def thaw: Table[key, value]^ =
      val table = new Table[key, value](16, frozen.discernible)
      frozen.each(table.put(_, _))
      table
