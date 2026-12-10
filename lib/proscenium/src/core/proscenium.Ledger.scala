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
// they were first added, which `Map` deliberately does not promise. Backed by `sci.VectorMap`
// rather than `sci.ListMap`: both iterate in insertion order, but `VectorMap` looks up and
// appends in effectively constant time where `ListMap` needs a full traversal for each, and
// the registries kept in ledgers (dialect member tables, attribute lists, test reports) grow
// into the hundreds. Same design as `Map`: members invisible, API via typeclasses and the
// compat surface, construction and the greppable `stdlib` bridge in the companion, casts at
// the boundary, and deliberately NO `Conversion` to a stdlib supertype.
object Ledger:
  // The same entries in the same order: the order is what a ledger is for, so two ledgers
  // which hold the same entries in different orders are different ledgers.
  given discernible: [key, value] => (key: Aggregate.Part[key], value: Aggregate.Part[value])
  =>  (Ledger[key, value] is Discernible) =

    new Aggregate.Sequential[Ledger[key, value]]
      ( new Aggregate.Fieldwise[(key, value)](sci.Vector(key, value)), false )

  // `of` is a plain method, not `inline`: inline expansion of the cast inside capturing
  // lambdas crashes the capture checker's boxer (boxDeeply assertion).
  private[proscenium] def of[key, value](map: sci.VectorMap[key, value]): Ledger[key, value] =
    Universal.cast[Ledger[key, value]](map)

  def apply[key, value](pairs: (key, value)*): Ledger[key, value] = of(sci.VectorMap(pairs*))
  def empty[key, value]: Ledger[key, value] = of(sci.VectorMap.empty[key, value])

  def from[key, value](pairs: IterableOnce[(key, value)]^): Ledger[key, value] =
    of(sci.VectorMap.from(pairs))

  // Allocate → mutate → freeze, for a ledger, as `Map.build` is for a map: the block is lent
  // an exclusive `Builder` to write to, and what it has written comes back as an ordinary
  // immutable `Ledger`, its keys in the order each was first written —
  //     Ledger.build[Int, Text]: ledger =>
  //       ledger(8) = t"eight"
  def build[key, value](lambda: Builder[key, value]^ => Unit): Ledger[key, value] =
    val builder: Builder[key, value]^ = new Builder[key, value]()
    lambda(builder)
    of(builder.result())

  // The ledger while it is being filled. Only an exclusive reference can write to it, and the
  // only one there is belongs to the block `build` runs.
  final class Builder[key, value] private[proscenium] () extends scala.caps.Mutable:
    private val buffer: scala.collection.mutable.Builder[(key, value), sci.VectorMap[key, value]] =
      sci.VectorMap.newBuilder[key, value]

    update def update(key: key, value: value): Unit = buffer.addOne((key, value))
    private[proscenium] update def result(): sci.VectorMap[key, value] = buffer.result()

  // `.to(Ledger)` support (see `List`): the conversion is on `Ledger.type` only, so it cannot
  // expose members of `Ledger` values.
  given factory: [key, value]
  =>  Conversion[Ledger.type, scala.collection.Factory[(key, value), Ledger[key, value]]] =
    _ =>
      new scala.collection.Factory[(key, value), Ledger[key, value]]:
        def fromSpecific(elements: IterableOnce[(key, value)]^): Ledger[key, value] =
          Ledger.from(elements)

        def newBuilder: scala.collection.mutable.Builder[(key, value), Ledger[key, value]] =
          sci.VectorMap.newBuilder[key, value].mapResult(of(_))

  extension [key, value](ledger: Ledger[key, value])
    inline def stdlib: sci.VectorMap[key, value] = Universal.cast[sci.VectorMap[key, value]](ledger)

  // Lifting and unlifting for macros; see `List`'s companion for the full rationale
  // (public `from` splice, backticked pattern types, unlift limited to produced shapes).
  given toExpr: [key: {scala.quoted.Type, scala.quoted.ToExpr},
                  value: {scala.quoted.Type, scala.quoted.ToExpr}]
  =>  scala.quoted.ToExpr[Ledger[key, value]]:
    def apply(ledger: Ledger[key, value])(using scala.quoted.Quotes)
    :   scala.quoted.Expr[Ledger[key, value]] =

      '{Ledger.from(${scala.quoted.Expr.ofList(ledger.toList.map(scala.quoted.Expr(_)))})}

  given fromExpr: [key: {scala.quoted.Type, scala.quoted.FromExpr},
                    value: {scala.quoted.Type, scala.quoted.FromExpr}]
  =>  scala.quoted.FromExpr[Ledger[key, value]]:
    def unapply(expr: scala.quoted.Expr[Ledger[key, value]])(using scala.quoted.Quotes)
    :   Option[Ledger[key, value]] =

      expr match
        case '{Ledger.from($pairs: sci.List[(`key`, `value`)])} =>
          scala.quoted.FromExpr.ListFromExpr[(key, value)].unapply(pairs).map(Ledger.from(_))

        case _ => None

  // The primitive operations, for the typeclass instances defined in the libraries above;
  // see `List` and `Map` for the rationale.
  def size[key, value](ledger: Ledger[key, value]): Int = ledger.size
  def nil[key, value](ledger: Ledger[key, value]): Boolean = ledger.isEmpty
  def defines[key, value](ledger: Ledger[key, value], index: key): Boolean = ledger.contains(index)
  def at[key, value](ledger: Ledger[key, value], index: key): value = ledger(index)

  def read[key, value](ledger: Ledger[key, value], index: key): value | Null =
    ledger.getOrElse[value | Null](index, null)

  def define[key, value](ledger: Ledger[key, value], index: key, value0: value)
  :   Ledger[key, value] =

    ledger.updated(index, value0)

  def omit[key, value](ledger: Ledger[key, value], index: key): Ledger[key, value] =
    ledger.removed(index)

  def keys[key, value](ledger: Ledger[key, value]): List[key] = List.of(ledger.keys.toList)
  def values[key, value](ledger: Ledger[key, value]): List[value] = List.of(ledger.values.toList)

  def concat[key, value](left: Ledger[key, value], right: Ledger[key, value])
  :   Ledger[key, value] =

    left ++ right

  // `map` transforms the *values*, preserving entry order, so it builds through
  // `VectorMap.from` rather than a view's unordered `toMap`.
  def map[key, value, value2](ledger: Ledger[key, value], lambda: value => value2)
  :   Ledger[key, value2] =

    sci.VectorMap.from(ledger.iterator.map { (key, value0) => key -> lambda(value0) })

  def iterator[key, value](ledger: Ledger[key, value]): Iterator[(key, value)] = ledger.iterator

opaque type Ledger[key, +value] = sci.VectorMap[key, value]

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
    val builder = sci.VectorMap.newBuilder[key, value]
    each: (key, value) =>
      builder.addOne((key, value))

    Ledger.of(builder.result())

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
