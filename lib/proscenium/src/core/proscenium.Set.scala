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

// The second opaque collection alias: an immutable set, which is a table of proscenium's own
// (`SetTable`) and no standard-library collection. Invariant, like the stdlib's. Same design
// as `Sequence`: members invisible, API via typeclasses, construction and the greppable
// `stdlib` bridge in the companion, casts at the boundary (capture checking rejects identity
// ascriptions for capturing element types), and deliberately NO `Conversion` to any stdlib
// supertype, which would re-expose the partial surface at member selection.
// The companion is `Pure`: the umbrella forwards it as a `val`, and under capture checking a
// value of a non-pure object type is a tracked capability, so `xs.to(Set)` — which passes the
// companion as a factory — would otherwise capture the forwarder and freshen its result.
object Set extends scala.caps.Pure:
  // The same elements, in whatever order: what an element is, is each set's own account.
  given discernible: [element] => (element: Aggregate.Part[element])
  =>  (Set[element] is Discernible) =

    new Aggregate.Unordered[Set[element]](element)

  // `of` is a plain method, not `inline`: inline expansion of the cast inside capturing
  // lambdas crashes the capture checker's boxer (boxDeeply assertion).
  private[proscenium] def of[element](set: SetTable[element]): Set[element] =
    Universal.cast[Set[element]](set)

  // Every set is made with the `Discernible` found for its elements where it is made, and
  // keeps them by it, as a `Map` keeps its keys.
  def apply[element](elements: element*)(using discernible: element is Discernible)
  :   Set[element] =

    from(elements)

  // `Set()` and `Set.empty` are inline, and find the instance as they are inlined, when the
  // element type has been decided (see `Map.empty`).
  inline def apply[element](): Set[element] =
    vacant[element](scala.compiletime.summonInline[element is Discernible])

  inline def empty[element]: Set[element] =
    vacant[element](scala.compiletime.summonInline[element is Discernible])

  def vacant[element](discernible: element is Discernible): Set[element] =
    of(KeyedSet.empty[element](if discernible.native then null else Hashtable.policy(discernible)))

  // A branded set (`& Populated`, as the literal constructors mint) compares with a plain one:
  // `CanEqual` is sought in the companions of the compared types, and the brand, a refinement of
  // `Any`, contributes no companion, so the equalities live here rather than at package level.
  given populatedEquality: [left, right] => CanEqual[Set[left] & Populated, Set[right]] =
    CanEqual.derived

  given populatedEqualityReversed: [left, right] => CanEqual[Set[left], Set[right] & Populated] =
    CanEqual.derived

  // A set kept by the same instance is handed back as it is; anything else is gathered
  // afresh, by the instance.
  def from[element](elements: IterableOnce[element]^)(using discernible: element is Discernible)
  :   Set[element] =

    val policy = if discernible.native then null else Hashtable.policy(discernible)

    if elements.isInstanceOf[SetView[?]]
       && Universal.eq(Universal.cast[SetView[element]](elements).table.kept, policy)
    then of(Universal.cast[SetView[element]](elements).table)
    else of(KeyedSet.from[element](elements, policy))

  // Allocate → mutate → freeze, for a set, as `Map.build` is for a map: the block is lent an
  // exclusive `Pool` to fill in place, and what it has filled comes back as an ordinary
  // immutable `Set` without being copied —
  //     Set.build[Int]: set =>
  //       set.add(8)
  // The elements are kept by the `Discernible` found for them where the set is built, exactly
  // as `Map.build` keeps a map's keys: in a flat hash table, by `==` and `##` if the instance
  // agrees with them, and otherwise hashed and compared by the instance, which the set
  // carries with it, and keeps when an element is added or removed and through a union, an
  // intersection or a difference. An operation which rebuilds a set from its elements, as a
  // `filter` or a `map` does, builds it afresh.
  //
  // A set of `Int`s or `Long`s is a table of those, with nothing boxed, as a map of such keys
  // is (see `Unboxed`): that is decided where `build` is called, by the `Map.Shape` found for
  // the element type there.
  def build[element](lambda: Pool[element]^ => Unit)
    ( using discernible: element is Discernible, shape: Map.Shape[element, Any] )
  :   Set[element] =

    val pool: Pool[element]^ = Pool[element]()
    lambda(pool)
    of(pool.result())

  // Freezing consumes the pool, as `Map.freeze` does.
  def freeze[element](consume pool: Pool[element]^): Set[element] = of(pool.result())

  // A pool holding a copy of the set's elements, kept as the set keeps them, as `Map.thaw` is
  // a registry holding a map's.
  def thaw[element](set: Set[element]): Pool[element]^ = set.thaw()

  // `.to[Set]` support (see `List`): the conversion is on `Set.type` only, so it cannot
  // expose members of `Set` values.
  given factory: [element] => (discernible: element is Discernible)
  =>  Conversion[Set.type, scala.collection.Factory[element, Set[element]]] =
    _ => gathering[element]

  // The standard library's own way to build a collection one element at a time, for a `Set`:
  // what a codec's generated code asks for, by the type of the field it is filling.
  given gathering: [element] => (discernible: element is Discernible)
  =>  scala.collection.Factory[element, Set[element]] =
    new scala.collection.Factory[element, Set[element]]:
      def fromSpecific(elements: IterableOnce[element]^): Set[element] =
        Set.from(elements)

      def newBuilder: scala.collection.mutable.Builder[element, Set[element]] =
        sci.List.newBuilder[element].mapResult(Set.from(_))

  extension [element](set: Set[element])
    def stdlib: sci.Set[element] = set.view

  // Lifting and unlifting for macros; see `List`'s companion for the full rationale
  // (public `from` splice, backticked pattern types, unlift limited to produced shapes).
  given toExpr: [element: {scala.quoted.Type, scala.quoted.ToExpr}]
  =>  scala.quoted.ToExpr[Set[element]]:
    def apply(set: Set[element])(using scala.quoted.Quotes): scala.quoted.Expr[Set[element]] =
      val instance = scala.quoted.Expr.summon[element is Discernible].getOrElse:
        scala.quoted.quotes.reflect.report.errorAndAbort
          ( "proscenium: the elements of a set which is lifted must have a Discernible instance" )

      val entries = scala.quoted.Expr.ofList(set.toList.map(scala.quoted.Expr(_)))
      '{Set.from($entries)(using $instance)}

  given fromExpr: [element: {scala.quoted.Type, scala.quoted.FromExpr}]
  =>  (element is Discernible)
  =>  scala.quoted.FromExpr[Set[element]]:
    def unapply(expr: scala.quoted.Expr[Set[element]])(using scala.quoted.Quotes)
    :   Option[Set[element]] =

      expr match
        case '{Set.from($elements: sci.List[`element`])(using $instance)} =>
          scala.quoted.FromExpr.ListFromExpr[element].unapply(elements).map(Set.from(_))

        case _ => None

  // The primitive operations, for the typeclass instances defined in the libraries above;
  // see `List` for the rationale. Within this file the opaque alias is transparent.
  def size[element](set: Set[element]): Int = set.size
  def nil[element](set: Set[element]): Boolean = set.isEmpty
  def has[element](set: Set[element], value: element): Boolean = set.contains(value)

  // The table behind a set, for the inline read below, which is expanded where the alias is
  // opaque.
  def table[element](set: Set[element]): SetTable[element] = set

  // Every element in turn: the table walks its own slots, and makes no iterator.
  def visit[element](set: Set[element])(lambda: element => Unit): Unit = set.foreach(lambda)

  // Whether every element satisfies `predicate`, stopping at the first which does not.
  def every[element](set: Set[element])(predicate: element => Boolean): Boolean =
    set.forall(predicate)

  // `has`, for a call which knows its element type: where the set is an unboxed table of it,
  // the element goes to that as a primitive, and through no interface.
  inline def quick[element](set: Set[element], value: element): Boolean =
    scala.compiletime.summonFrom:
      case given (`element` =:= Int) => table(set) match
        case found: Unboxed.IntRoster => found.contains(Universal.cast[Int](value))
        case _ => has(set, value)

      case given (`element` =:= Long) => table(set) match
        case found: Unboxed.LongRoster => found.contains(Universal.cast[Long](value))
        case _ => has(set, value)

      case given (`element` =:= Char) => table(set) match
        case found: Unboxed.CharRoster => found.contains(Universal.cast[Char](value))
        case _ => has(set, value)

      case given (`element` =:= Short) => table(set) match
        case found: Unboxed.ShortRoster => found.contains(Universal.cast[Short](value))
        case _ => has(set, value)

      case given (`element` =:= Byte) => table(set) match
        case found: Unboxed.ByteRoster => found.contains(Universal.cast[Byte](value))
        case _ => has(set, value)

      case _ => has(set, value)
  def insert[element](set: Set[element], value: element): Set[element] = set.incl(value)
  def concat[element](left: Set[element], right: Set[element]): Set[element] =
    left.concat(right)


  def intersect[element](left: Set[element], right: Set[element]): Set[element] =
    left.intersect(right)

  def except[element](left: Set[element], right: Set[element]): Set[element] = left.diff(right)

  // A set of other elements is gathered afresh, by the instance found for them.
  def map[element, element2](set: Set[element], lambda: element => element2)
    ( using element2 is Discernible )
  :   Set[element2] =

    from(set.iterator.map(lambda))

  def iterator[element](set: Set[element]): Iterator[element] = set.iterator

opaque type Set[element] = SetTable[element]

// `Pool` is defined in this file, beside `Set`, and not in one of its own: each refers to the
// other, and this file is one which the compiler suspends and types in a later run, where a
// `Pool` typed in the earlier one would be left holding a `Set` companion which no longer
// exists (a `StaleSymbolException` in erasure, on a clean build only).
// A set which is written in place, as a `Registry` is a map which is: `Pool[element]()` makes
// one to hold, `Set.build` lends one to its block, and `Set.freeze` makes one an ordinary
// immutable `Set` without copying it. One with a `filler` is filling an unboxed table, which
// the operations reach directly where they know the element type; any other is a `Registry`
// whose keys are the elements.
final class Pool[element] private[proscenium]
  ( policy: Hashtable.Policy | Null, val filler: Unboxed.BoxedSet | Null )
extends scala.caps.Mutable:
  private val entries: Registry[element, Any]^ = new Registry[element, Any](policy)

  def size: Int = if filler != null then filler.held else entries.size

  // The three operations on an element, boxed. `set.has(element)`, `set.add(element)` and
  // `set.remove(element)` are the extensions below, which come to these unless they can do
  // better.
  def holds(element: element): Boolean =
    if filler != null then filler.holds(element) else entries.holds(element)

  update def put(element: element): Unit =
    if filler != null then filler.include(element) else entries.put(element, ())

  // Adds `element`, and says whether it was new to the set.
  update def admit(element: element): Boolean =
    val before = size
    put(element)
    size > before

  update def discard(element: element): Boolean =
    if filler != null then filler.exclude(element) else entries.discard(element)

  // Empties the set, which is then as it was when it was made.
  update def clear(): Unit = if filler != null then filler.reset() else entries.clear()

  // Every element in turn, in no particular order.
  def each(lambda: element => Unit): Unit =
    if filler != null then filler.copy().foreach: element =>
      lambda(Universal.cast[element](element))
    else entries.each: (element, unit) =>
      lambda(element)

  // The elements as they stand, as an immutable set: a copy, which later writes to the pool
  // leave as it was.
  def snapshot(): Set[element] =
    if filler != null then Set.of(Universal.cast[SetTable[element]](filler.copy()))
    else Set.of(new KeyedSet[element](entries.duplicate(), policy))

  // Takes the keys of `table`, which this pool, being empty, keeps as the table does.
  private[proscenium] update def absorb(table: MapTable[element, Any]): Unit =
    if filler != null then table.foreachEntry { (element, value) => filler.include(element) }
    else entries.absorb(table)

  private[proscenium] update def result(): SetTable[element] =
    if filler != null then Universal.cast[SetTable[element]](filler.finish())
    else new KeyedSet[element](entries.result(), policy)

object Pool:
  object Shared:
    // A new pool, as `Pool()` makes one, inside the cell which lends it.
    def apply[element]()(using element is Discernible, Map.Shape[element, Any]): Shared[element] =
      // [construction-fresh] the pool is made here, and only the cell ever holds it
      new Shared[element](scala.caps.unsafe.unsafeAssumePure(Pool[element]()))

  // A pool which any number may hold at once, as `Registry.Shared` is a registry which they
  // may: it is reached only in a block, which is lent it while a lock is held.
  final class Shared[element] private[proscenium] (pool: Pool[element]^{}):
    private val lock: java.util.concurrent.locks.ReentrantLock =
      java.util.concurrent.locks.ReentrantLock()

    def apply[result](block: Pool[element]^ => result): result =
      if lock.isHeldByCurrentThread then
        throw new java.lang.IllegalStateException("a shared pool was entered by its own block")

      lock.lock()

      try
        block:
          // [synchronized] the lock is held, and not by a block further out, so this is the
          // only reference to the pool in use
          scala.caps.unsafe.unsafeAssumeSeparate(Universal.cast[Pool[element]^](pool))

      finally lock.unlock()

  // A new pool, which is the kind of table `Set.build` would make for the same type.
  def apply[element]()(using discernible: element is Discernible, shape: Map.Shape[element, Any])
  :   Pool[element]^ =

    val filler: Unboxed.BoxedSet | Null = if discernible.native then shape.gatherer() else null

    if filler != null then new Pool[element](null, filler)
    else if discernible.native then new Pool[element](null, null)
    else new Pool[element](Hashtable.policy(discernible), null)

  // The operations on a pool's elements. Where the element type is known to be that of
  // an unboxed table, and the pool is filling one, each reaches it with a primitive; any
  // other goes to the boxed method of the pool. (The type parameter is in backticks in the
  // patterns because a lower-case name in a type pattern would otherwise bind a new type,
  // which anything matches.)
  extension [element](pool: Pool[element]^)
    inline def has(element: element): Boolean =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => pool.filler match
          case filler: Unboxed.IntGatherer => filler.has(Universal.cast[Int](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Long) => pool.filler match
          case filler: Unboxed.LongGatherer => filler.has(Universal.cast[Long](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Char) => pool.filler match
          case filler: Unboxed.CharGatherer => filler.has(Universal.cast[Char](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Short) => pool.filler match
          case filler: Unboxed.ShortGatherer => filler.has(Universal.cast[Short](element))
          case _                           => pool.holds(element)

        case given (`element` =:= Byte) => pool.filler match
          case filler: Unboxed.ByteGatherer => filler.has(Universal.cast[Byte](element))
          case _                           => pool.holds(element)

        case _ =>
          pool.holds(element)

    inline def add(element: element): Unit =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => pool.filler match
          case filler: Unboxed.IntGatherer => filler.add(Universal.cast[Int](element))
          case _                           => pool.put(element)

        case given (`element` =:= Long) => pool.filler match
          case filler: Unboxed.LongGatherer => filler.add(Universal.cast[Long](element))
          case _                           => pool.put(element)

        case given (`element` =:= Char) => pool.filler match
          case filler: Unboxed.CharGatherer => filler.add(Universal.cast[Char](element))
          case _                           => pool.put(element)

        case given (`element` =:= Short) => pool.filler match
          case filler: Unboxed.ShortGatherer => filler.add(Universal.cast[Short](element))
          case _                           => pool.put(element)

        case given (`element` =:= Byte) => pool.filler match
          case filler: Unboxed.ByteGatherer => filler.add(Universal.cast[Byte](element))
          case _                           => pool.put(element)

        case _ =>
          pool.put(element)

    // Removes an element, and says whether it was there.
    inline def remove(element: element): Boolean =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => pool.filler match
          case filler: Unboxed.IntGatherer => filler.remove(Universal.cast[Int](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Long) => pool.filler match
          case filler: Unboxed.LongGatherer => filler.remove(Universal.cast[Long](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Char) => pool.filler match
          case filler: Unboxed.CharGatherer => filler.remove(Universal.cast[Char](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Short) => pool.filler match
          case filler: Unboxed.ShortGatherer => filler.remove(Universal.cast[Short](element))
          case _                           => pool.discard(element)

        case given (`element` =:= Byte) => pool.filler match
          case filler: Unboxed.ByteGatherer => filler.remove(Universal.cast[Byte](element))
          case _                           => pool.discard(element)

        case _ =>
          pool.discard(element)
