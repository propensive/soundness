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

// A `Ledger` is an insertion-ordered immutable map: iteration visits entries in the order
// they were first added, which `Map` deliberately does not promise. It is a table whose
// entries lie in a row, in that order, beside an index of where each key is (`OrderedTable`):
// what a `Register` is once nothing can write to it. Same design as `Map`: members invisible,
// API via typeclasses and the compat surface, construction and the greppable `stdlib` bridge
// in the companion, and deliberately NO `Conversion` to a stdlib supertype. An edit copies
// the ledger, as it does a `Map`: whatever fills one an entry at a time fills a `Register`.
object Ledger:
  // The same entries in the same order: the order is what a ledger is for, so two ledgers
  // which hold the same entries in different orders are different ledgers.
  given discernible: [key, value] => (key: Aggregate.Part[key], value: Aggregate.Part[value])
  =>  (Ledger[key, value] is Discernible) =

    new Aggregate.Sequential[Ledger[key, value]]
      ( new Aggregate.Fieldwise[(key, value)](sci.Vector(key, value)), false )

  // `of` is a plain method, not `inline`: inline expansion of the cast inside capturing
  // lambdas crashes the capture checker's boxer (boxDeeply assertion).
  private[proscenium] def of[key, value](table: OrderedTable[key, value]): Ledger[key, value] =
    Universal.cast[Ledger[key, value]](table)

  // Every ledger is made with the `Discernible` found for its keys where it is made, and
  // keeps them by it, as a `Map` does.
  def apply[key, value](pairs: (key, value)*)(using discernible: key is Discernible)
  :   Ledger[key, value] =

    from(pairs)

  // `Ledger()` and `Ledger.empty` are inline, and find the instance as they are inlined, when
  // the key type has been decided (see `Map.empty`).
  inline def apply[key, value](): Ledger[key, value] =
    vacant[key, value](scala.compiletime.summonInline[key is Discernible])

  inline def empty[key, value]: Ledger[key, value] =
    vacant[key, value](scala.compiletime.summonInline[key is Discernible])

  def vacant[key, value](discernible: key is Discernible): Ledger[key, value] =
    val register: Register[key, value]^ = fresh[key, value](discernible)
    of(register.result())

  private def fresh[key, value](discernible: key is Discernible): Register[key, value]^ =
    val policy = if discernible.native then null else Hashtable.policy(discernible)
    new Register[key, value](policy, null)

  // A ledger kept by the same instance is handed back as it is; anything else is written
  // into a new one, in the order it is yielded.
  def from[key, value](pairs: IterableOnce[(key, value)]^)(using discernible: key is Discernible)
  :   Ledger[key, value] =

    val policy = if discernible.native then null else Hashtable.policy(discernible)

    if pairs.isInstanceOf[LedgerView[?, ?]]
       && Universal.eq(Universal.cast[LedgerView[key, value]](pairs).table.kept, policy)
    then of(Universal.cast[LedgerView[key, value]](pairs).table)
    else
      val register: Register[key, value]^ = fresh[key, value](discernible)
      val iterator = pairs.iterator

      // Terminated by the source's own state.
      while iterator.hasNext do
        val pair = iterator.next()
        register(pair(0)) = pair(1)

      of(register.result())

  // The table of the ledger `from` makes, for a `Map` which is to keep its order.
  private[proscenium] def table[key, value](pairs: IterableOnce[(key, value)]^)
    ( using discernible: key is Discernible )
  :   OrderedTable[key, value] =

    from(pairs)

  // Allocate → mutate → freeze, for a ledger, as `Map.build` is for a map: the block is lent
  // an exclusive `Register` to write to, and what it has written comes back as an ordinary
  // immutable `Ledger`, its keys in the order each was first written, without being copied —
  //     Ledger.build[Int, Text]: ledger =>
  //       ledger(8) = t"eight"
  def build[key, value](lambda: Register[key, value]^ => Unit)
    ( using discernible: key is Discernible )
  :   Ledger[key, value] =

    val register: Register[key, value]^ = fresh[key, value](discernible)
    lambda(register)
    of(register.result())

  // Freezing consumes the register, as `Map.freeze` consumes a registry.
  def freeze[key, value](consume register: Register[key, value]^): Ledger[key, value] =
    of(register.result())

  // A register holding a copy of the ledger's entries in their order, kept as the ledger keeps
  // them, as `Map.thaw` is a registry holding a map's.
  def thaw[key, value](ledger: Ledger[key, value]): Register[key, value]^ =
    ledger.unfreeze[value]()

  // `.to(Ledger)` support (see `List`): the conversion is on `Ledger.type` only, so it cannot
  // expose members of `Ledger` values.
  given factory: [key, value] => (discernible: key is Discernible)
  =>  Conversion[Ledger.type, scala.collection.Factory[(key, value), Ledger[key, value]]] =
    _ =>
      new scala.collection.Factory[(key, value), Ledger[key, value]]:
        def fromSpecific(elements: IterableOnce[(key, value)]^): Ledger[key, value] =
          Ledger.from(elements)

        def newBuilder: scala.collection.mutable.Builder[(key, value), Ledger[key, value]] =
          sci.List.newBuilder[(key, value)].mapResult(Ledger.from(_))

  extension [key, value](ledger: Ledger[key, value])
    def stdlib: sci.SeqMap[key, value] = ledger.view

  // Lifting and unlifting for macros; see `List`'s companion for the full rationale
  // (public `from` splice, backticked pattern types, unlift limited to produced shapes).
  given toExpr: [key: {scala.quoted.Type, scala.quoted.ToExpr},
                  value: {scala.quoted.Type, scala.quoted.ToExpr}]
  =>  scala.quoted.ToExpr[Ledger[key, value]]:
    def apply(ledger: Ledger[key, value])(using scala.quoted.Quotes)
    :   scala.quoted.Expr[Ledger[key, value]] =

      val instance = scala.quoted.Expr.summon[key is Discernible].getOrElse:
        scala.quoted.quotes.reflect.report.errorAndAbort
          ( "proscenium: the keys of a ledger which is lifted must have a Discernible instance" )

      val entries = scala.quoted.Expr.ofList(ledger.toList.map(scala.quoted.Expr(_)))
      '{Ledger.from($entries)(using $instance)}

  given fromExpr: [key: {scala.quoted.Type, scala.quoted.FromExpr},
                    value: {scala.quoted.Type, scala.quoted.FromExpr}]
  =>  (key is Discernible)
  =>  scala.quoted.FromExpr[Ledger[key, value]]:
    def unapply(expr: scala.quoted.Expr[Ledger[key, value]])(using scala.quoted.Quotes)
    :   Option[Ledger[key, value]] =

      expr match
        case '{Ledger.from($pairs: sci.List[(`key`, `value`)])(using $instance)} =>
          scala.quoted.FromExpr.ListFromExpr[(key, value)].unapply(pairs).map(Ledger.from(_))

        case _ => None

  // The primitive operations, for the typeclass instances defined in the libraries above;
  // see `List` and `Map` for the rationale.
  def size[key, value](ledger: Ledger[key, value]): Int = ledger.size
  def nil[key, value](ledger: Ledger[key, value]): Boolean = ledger.isEmpty
  def defines[key, value](ledger: Ledger[key, value], index: key): Boolean = ledger.contains(index)
  def at[key, value](ledger: Ledger[key, value], index: key): value = ledger(index)

  // Every entry in turn, in its order, with its key and its value apart.
  def visit[key, value](ledger: Ledger[key, value])(lambda: (key, value) => Unit): Unit =
    ledger.foreachEntry(lambda)

  // Whether every entry satisfies `predicate`, stopping at the first which does not.
  def every[key, value](ledger: Ledger[key, value])(predicate: (key, value) => Boolean)
  :   Boolean =

    ledger.forallEntry(predicate)

  def read[key, value](ledger: Ledger[key, value], index: key): value | Null =
    ledger.getOrElse[value | Null](index, null)

  def define[key, value](ledger: Ledger[key, value], index: key, value0: value)
  :   Ledger[key, value] =

    ledger.updated(index, value0)

  def omit[key, value](ledger: Ledger[key, value], index: key): Ledger[key, value] =
    ledger.removed(index)

  def keys[key, value](ledger: Ledger[key, value]): List[key] =
    List.of(ledger.keysIterator.toList)

  def values[key, value](ledger: Ledger[key, value]): List[value] =
    List.of(ledger.valuesIterator.toList)

  def concat[key, value](left: Ledger[key, value], right: Ledger[key, value])
  :   Ledger[key, value] =

    if right.isEmpty then left else
      val register: Register[key, value]^ = left.unfreeze[value]()
      right.foreachEntry { (key, value) => register(key) = value }
      of(register.result())

  // `map` transforms the *values*, preserving entry order.
  def map[key, value, value2](ledger: Ledger[key, value], lambda: value => value2)
  :   Ledger[key, value2] =

    val register: Register[key, value2]^ = new Register[key, value2](ledger.kept, null)
    ledger.foreachEntry { (key, value) => register(key) = lambda(value) }
    of(register.result())

  def iterator[key, value](ledger: Ledger[key, value]): Iterator[(key, value)] = ledger.iterator

opaque type Ledger[key, +value] = OrderedTable[key, value]

// `Register` is defined in this file, beside `Ledger`, as `Registry` is beside `Map`.
// A ledger which is written in place: a map which keeps its keys in the order each was first
// written, as a `Registry` is one which keeps them in none. `Register[key, value]()` makes
// one to hold. Its entries lie in a row, in order, and a registry says where in the row each
// key is; an entry which is removed leaves a gap, and the row is closed up when half of it
// is gaps.
final class Register[key, value] private[proscenium]
  ( policy: Hashtable.Policy | Null, filler: Unboxed.Boxed | Null )
extends scala.caps.Mutable:
  private val index: Registry[key, Int]^ = new Registry[key, Int](policy, filler)
  private var row: scala.Array[Any]^ = new scala.Array[Any](16)
  private var used: Int = 0

  def size: Int = index.size
  def defines(key: key): Boolean = index.holds(key)

  def fetch(key: key, absent: value): value =
    val at = index.lookup(key, -1)
    if at < 0 then absent else Universal.cast[value](row((at << 1) + 1))

  // The value kept for `key`, or `absent`, which may be of another type.
  def probe[absent](key: key, absent: absent): value | absent =
    val at = index.lookup(key, -1)
    if at < 0 then absent else Universal.cast[value](row((at << 1) + 1))

  // Writes the value for `key`, which keeps its place if it has one, and is last if not.
  update def update(key: key, value: value): Unit =
    val at = index.lookup(key, -1)

    if at >= 0 then row((at << 1) + 1) = value else
      if (used << 1) == row.length then
        val row2 = new scala.Array[Any](row.length << 1)
        java.lang.System.arraycopy(row, 0, row2, 0, row.length)
        row = row2

      row(used << 1) = Hashtable.marked(key)
      row((used << 1) + 1) = value
      index.put(key, used)
      used += 1

  update def remove(key: key): Boolean =
    val at = index.lookup(key, -1)

    if at >= 0 then
      index.discard(key)
      row(at << 1) = null
      row((at << 1) + 1) = null

      // The row is closed up when half of it is gaps: every entry moves back over those
      // before it.
      if used > 8 && (index.size << 1) < used then
        var from = 0
        var to = 0

        // Bounded by the row.
        while from < used do
          val found = row(from << 1)

          if found != null then
            if to < from then
              row(to << 1) = found
              row((to << 1) + 1) = row((from << 1) + 1)
              row(from << 1) = null
              row((from << 1) + 1) = null
              index.put(Universal.cast[key](Hashtable.unmarked(found)), to)

            to += 1

          from += 1

        used = to

    at >= 0

  // Removes the entry for `key`, and gives the value it had, or `absent` if it had none.
  update def pull[absent](key: key, absent: absent): value | absent =
    val at = index.lookup(key, -1)

    if at < 0 then absent else
      val found = Universal.cast[value](row((at << 1) + 1))
      remove(key)
      found

  // Writes `value` for `key` only if it has none, and says whether it did.
  update def claim(key: key, value: value): Boolean =
    if index.holds(key) then false else
      update(key, value)
      true

  // Empties the register, which is then as it was when it was made.
  update def clear(): Unit =
    index.clear()
    row = new scala.Array[Any](16)
    used = 0

  // The value kept for `key`, which is the one `make` gives, and is kept, if there was none.
  update def establish(key: key)(make: => value): value =
    val at = index.lookup(key, -1)

    if at >= 0 then Universal.cast[value](row((at << 1) + 1)) else
      val made = make
      update(key, made)
      made

  // Every entry in turn, in the order its key was first written.
  def each(lambda: (key, value) => Unit): Unit =
    val entries = row
    val limit = used
    var position = 0

    // Bounded by the row.
    while position < limit do
      val found = entries(position << 1)

      if found != null then
        lambda
          ( Universal.cast[key](Hashtable.unmarked(found)),
            Universal.cast[value](entries((position << 1) + 1)) )

      position += 1

  // The keys as they stand, in order: a copy, which later writes leave as it was.
  def keys: List[key] =
    val builder = sci.List.newBuilder[key]
    each: (key, value) =>
      builder.addOne(key)

    List.of(builder.result())

  // The values as they stand, in the order of their keys: a copy, as `keys` is.
  def values: List[value] =
    val builder = sci.List.newBuilder[value]
    each: (key, value) =>
      builder.addOne(value)

    List.of(builder.result())

  // The entries as they stand, as an immutable ledger: a copy, which later writes to the
  // register leave as it was.
  def snapshot(): Ledger[key, value] =
    val row2: scala.Array[Any]^ = new scala.Array[Any](used << 1)
    java.lang.System.arraycopy(row, 0, row2, 0, used << 1)
    // [construction-fresh] a copy made here, which nothing else holds
    val frozen = scala.caps.unsafe.unsafeAssumePure(row2)
    Ledger.of(new OrderedTable[key, value](frozen, used, index.duplicate()))

  // Takes the entries of `table`, in their order: this register is empty.
  // Takes a copy of a table's entries. `indexed` says that this register was made with a
  // filler which already holds the table's index.
  private[proscenium] update def absorb(table: OrderedTable[key, value], indexed: Boolean): Unit =
    if !indexed then index.absorb(table.index)
    val row2: scala.Array[Any]^ = new scala.Array[Any]((table.used << 1).max(16))
    java.lang.System.arraycopy(table.row, 0, row2, 0, table.used << 1)
    row = row2
    used = table.used

  private[proscenium] update def result(): OrderedTable[key, value] =
    // [transfer] freeze: the register's block has returned, retiring every writer
    val frozen = scala.caps.unsafe.unsafeAssumePure(row)
    new OrderedTable[key, value](frozen, used, index.result())

object Register:
  // A new register, whose keys are told apart as a `Registry` made for them would tell them.
  def apply[key, value]()(using discernible: key is Discernible, shape: Map.Shape[key, Int])
  :   Register[key, value]^ =

    val filler: Unboxed.Boxed | Null = if discernible.native then shape.filler() else null

    if filler != null then new Register[key, value](null, filler)
    else if discernible.native then new Register[key, value](null, null)
    else new Register[key, value](Hashtable.policy(discernible), null)

  object Shared:
    // A new register, as `Register()` makes one, inside the cell which lends it.
    def apply[key, value]()(using key is Discernible, Map.Shape[key, Int]): Shared[key, value] =
      // [construction-fresh] the register is made here, and only the cell ever holds it
      new Shared[key, value](scala.caps.unsafe.unsafeAssumePure(Register[key, value]()))

  // A register which any number may hold at once, as `Registry.Shared` is a registry which
  // they may: it is reached only in a block, which is lent it while a lock is held.
  final class Shared[key, value] private[proscenium] (register: Register[key, value]^{}):
    private val lock: java.util.concurrent.locks.ReentrantLock =
      java.util.concurrent.locks.ReentrantLock()

    def apply[result](block: Register[key, value]^ => result): result =
      if lock.isHeldByCurrentThread then
        throw new java.lang.IllegalStateException("a shared register was entered by its own block")

      lock.lock()

      try
        block:
          // [synchronized] the lock is held, and not by a block further out, so this is the
          // only reference to the register in use
          scala.caps.unsafe.unsafeAssumeSeparate(Universal.cast[Register[key, value]^](register))

      finally lock.unlock()
