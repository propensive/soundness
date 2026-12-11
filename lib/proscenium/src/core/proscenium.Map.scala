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

// The third opaque collection alias: an immutable map, which is a table of proscenium's own
// (`MapTable`) and no standard-library collection. Same design as
// `Sequence` and `Set`: members invisible, API via typeclasses (`Applicable` provides
// `at`/`defines`/`confine`; `Traversable by (key, value)` the transforming surface), construction
// and the greppable `stdlib` bridge in the companion, casts at the boundary, and deliberately NO
// `Conversion` to a stdlib supertype.
// The companion is `Pure`: the umbrella forwards it as a `val`, and under capture checking a
// value of a non-pure object type is a tracked capability, so `xs.to(Map)` — which passes the
// companion as a factory — would otherwise capture the forwarder and freshen its result.
object Map extends scala.caps.Pure:
  // The same keys, each with the same value, in whatever order.
  given discernible: [key, value] => (key: Aggregate.Part[key], value: Aggregate.Part[value])
  =>  (Map[key, value] is Discernible) =

    new Aggregate.Keyed[Map[key, value]](key, value)

  // `of` is a plain method, not `inline`: inline expansion of the cast inside capturing
  // lambdas crashes the capture checker's boxer (boxDeeply assertion).
  private[proscenium] def of[key, value](map: MapTable[key, value]): Map[key, value] =
    Universal.cast[Map[key, value]](map)

  // Every map is made with the `Discernible` found for its keys where it is made, and keeps
  // them by it: one which agrees with `==` and `##` gives the tables described at `build`, and
  // any other a table hashed and compared by that instance, which the map carries with it.
  //
  // A literal is filled in place like any other map made all at once: five entries or more
  // are a flat hash table, fewer a packed table in the order written.
  def apply[key, value](pairs: (key, value)*)(using discernible: key is Discernible)
  :   Map[key, value] =

    filled(pairs, discernible)

  // The empty map carries the instance too, so that the keys it is later given are kept by
  // it. `Map()` and `Map.empty` are inline, and find the instance as they are inlined: by
  // then the key type has been decided by whatever the map is given to, where a `using`
  // parameter would be sought before it was known, among the instances of every type.
  inline def apply[key, value](): Map[key, value] =
    vacant[key, value](scala.compiletime.summonInline[key is Discernible])

  inline def empty[key, value]: Map[key, value] =
    vacant[key, value](scala.compiletime.summonInline[key is Discernible])

  def vacant[key, value](discernible: key is Discernible): Map[key, value] =
    if discernible.native then of(Universal.cast[MapTable[key, value]](MapTable.empty)) else
      val registry: Registry[key, value]^ = new Registry[key, value](Hashtable.policy(discernible))
      of(registry.result())

  // What is already a map kept by the same instance is handed back as it is: a built one
  // recognised here first, since the standard library's `from` passes only its own maps
  // through and would copy a table into a tree. Anything else is filled in place, by the
  // instance: a map kept by another is never taken as it stands.
  def from[key, value](pairs: IterableOnce[(key, value)]^)(using discernible: key is Discernible)
  :   Map[key, value] =

    if pairs.isInstanceOf[MapView[?, ?]] then
      val table = Universal.cast[MapView[key, value]](pairs).table
      val kept = table.kept

      if discernible.native then (if kept == null then of(table) else filled(pairs, discernible))
      else if kept != null && Universal.eq(kept, Hashtable.policy(discernible)) then of(table)
      else filled(pairs, discernible)
    // A map made from one which the standard library keeps in order, or from a ledger's view,
    // keeps that order: its table is the one a `Ledger` has.
    else if pairs.isInstanceOf[sci.SeqMap[?, ?]] then of(Ledger.table(pairs)(using discernible))
    else filled(pairs, discernible)

  private def filled[key, value]
    ( pairs: IterableOnce[(key, value)]^, discernible: key is Discernible )
  :   Map[key, value] =

    val builder: Registry[key, value]^ =
      new Registry[key, value](if discernible.native then null else Hashtable.policy(discernible))

    val iterator = pairs.iterator

    // Terminated by the source's own state.
    while iterator.hasNext do
      val pair = iterator.next()
      builder(pair._1) = pair._2

    of(builder.result())

  // A map whose keys are written out where it is made, read through a perfect hash of them
  // which is found as the code is compiled —
  //     val ages = Map.fixed(t"Lear" -> 80, t"Kent" -> 48, …)
  // The keys must be literals: texts, `Int`s, `Long`s or `Char`s, all of one kind, each given
  // once. A map that cannot be fixed is a compile error, never an ordinary map in its place.
  inline def fixed[key, value](inline entries: (key, value)*): Map[key, value] =
    ${PerfectMap.fixed[key, value]('entries)}

  // A perfect-hash table as a map: what the code `fixed` generates calls.
  def perfected[key, value](table: PerfectMap[key, value]): Map[key, value] = of(table)

  // Allocate → mutate → freeze, for a map: the block is lent an exclusive `Registry` to fill in
  // place, and what it has filled comes back as an ordinary immutable `Map` without being
  // copied —
  //     Map.build[Int, Text]: map =>
  //       map(8) = t"eight"
  // The registry is a capability the block cannot let escape, so nothing can write to the table
  // once it is a `Map`. Five entries or more are a flat hash table (see `Hashtable`); fewer
  // are packed into an array half the size, in the order written, and scanned. An edit of
  // the map once it is made copies the table.
  //
  // The keys are kept by the `Discernible` found for them where the map is built. One which
  // agrees with `==` and `##` — the universal one, found for any type which has no other, and
  // those of the integers, characters and strings — gives the table described above. With any
  // other — one derived for the key type, or `equalities.identityEquality` for keys told
  // apart by reference — the table is one hashed and compared by that instance, which the map
  // carries with it, and keeps when a key is added or removed, when it is concatenated, and
  // when its values are mapped. An operation which makes a map of *other* keys builds it
  // afresh, by the instance found there.
  //
  // A map from `Int`s or `Long`s is a table of those, with nothing boxed (see `Unboxed`), and
  // its values are unboxed too if they are `Int`s, `Long`s or `Double`s. That is decided
  // where `build` is called, by the `Shape` found for the types it is called with: a call
  // which knows its key type only as a type parameter finds the generic one, and makes the
  // generic table, whatever the keys turn out to be.
  def build[key, value](lambda: Registry[key, value]^ => Unit)
    ( using discernible: key is Discernible, shape: Shape[key, value] )
  :   Map[key, value] =

    // An unboxed table tells its keys apart as primitives, which is what their own instance
    // does; with any other in scope, the map is the one that instance asks for.
    val registry: Registry[key, value]^ = Registry[key, value]()
    lambda(registry)
    of(registry.result())

  // Freezing consumes the registry: `consume` retires every writer, so its table can be the
  // map's as it stands, exactly as `Array.freeze` hands over an array.
  def freeze[key, value](consume registry: Registry[key, value]^): Map[key, value] =
    of(registry.result())

  // The opposite of `freeze`, but a copy: a registry holding the map's entries, kept by the
  // instance the map keeps them by, for the many edits which would each copy the map if they
  // were made to it one at a time —
  //     val registry = Map.thaw(ages)
  //     updates.each { (name, age) => registry(name) = age }
  //     Map.freeze(registry)
  def thaw[key, value](map: Map[key, value]): Registry[key, value]^ =
    if map.strict then map.rebuild[value](map.kept) else map.thaw[value]()

  object Shape extends Shape.Keyed:
    // Those which are found for more than one type, shared by them all.
    private[proscenium] object Boxes extends Shape[Any, Any]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = null

    private[proscenium] object IntKeys extends Shape[Int, Any]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.IntRefFiller()

      private[proscenium] override def gatherer(): Unboxed.BoxedSet | Null =
        new Unboxed.IntGatherer()

    private[proscenium] object LongKeys extends Shape[Long, Any]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.LongRefFiller()

      private[proscenium] override def gatherer(): Unboxed.BoxedSet | Null =
        new Unboxed.LongGatherer()

    private[proscenium] object CharKeys extends Shape[Char, Any]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.CharRefFiller()

      private[proscenium] override def gatherer(): Unboxed.BoxedSet | Null =
        new Unboxed.CharGatherer()

    private[proscenium] object ShortKeys extends Shape[Short, Any]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.ShortRefFiller()

      private[proscenium] override def gatherer(): Unboxed.BoxedSet | Null =
        new Unboxed.ShortGatherer()

    private[proscenium] object ByteKeys extends Shape[Byte, Any]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.ByteRefFiller()

      private[proscenium] override def gatherer(): Unboxed.BoxedSet | Null =
        new Unboxed.ByteGatherer()

    // For any types: the generic table.
    trait Generic extends scala.caps.Pure:
      given boxed: [key, value] => Shape[key, value] = Universal.cast[Shape[key, value]](Boxes)

    // For keys which are primitives, and values of any type: unboxed keys.
    trait Keyed extends Generic:
      given intKeyed: [value] => Shape[Int, value] = Universal.cast[Shape[Int, value]](IntKeys)
      given longKeyed: [value] => Shape[Long, value] = Universal.cast[Shape[Long, value]](LongKeys)
      given charKeyed: [value] => Shape[Char, value] = Universal.cast[Shape[Char, value]](CharKeys)
      given shortKeyed: [value] => Shape[Short, value] = Universal.cast[Shape[Short, value]](ShortKeys)
      given byteKeyed: [value] => Shape[Byte, value] = Universal.cast[Shape[Byte, value]](ByteKeys)

    given intInt: Shape[Int, Int]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.IntIntFiller()

    given intLong: Shape[Int, Long]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.IntLongFiller()

    given intDouble: Shape[Int, Double]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.IntDoubleFiller()

    given longInt: Shape[Long, Int]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.LongIntFiller()

    given longLong: Shape[Long, Long]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.LongLongFiller()

    given longDouble: Shape[Long, Double]:
      private[proscenium] def filler(): Unboxed.Boxed | Null = new Unboxed.LongDoubleFiller()

  // Which table `build` makes for a key type and a value type: an unboxed one, for those
  // which have one, and otherwise the generic table. An instance is found for any two types.
  sealed abstract class Shape[key, value] extends scala.caps.Pure:
    // A new filler of the unboxed table, or `null` for the generic one.
    private[proscenium] def filler(): Unboxed.Boxed | Null

    // A new filler of the unboxed set of these keys, or `null` if they have none.
    private[proscenium] def gatherer(): Unboxed.BoxedSet | Null = null

  // The instance a map carries, if it keeps its keys by one other than `==` and `##`.
  private def policy(map: MapTable[?, ?]): Hashtable.Policy | Null = map.kept

  // The exact instance a map keeps its keys by, if it has one of its own: the keys of such a
  // map are told apart by one word each, which is what a perfect hash of them is found over.
  private def exact[key](map: MapTable[key, ?]): Discernible.Exact[key] | Null =
    val kept = policy(map)

    if kept != null && kept.isInstanceOf[Discernible.Exact[?]]
    then Universal.cast[Discernible.Exact[key]](kept)
    else null

  // The word of each key of `map`, in the order it yields them; or `null`, if its keys are
  // not kept by an exact instance of its own, or one of them is `null`.
  def words[key, value](map: Map[key, value]): scala.Array[Long]^{} | Null =
    val instance = exact(map)

    if instance == null then null else
      val words: scala.Array[Long]^ = new scala.Array[Long](map.size)
      val iterator = map.keysIterator
      var index = 0
      var sound = true

      // Terminated by the source's own state.
      while sound && iterator.hasNext do
        val key = iterator.next()

        if key == null then sound = false else
          words(index) = instance.word(key)
          index += 1

      // [transfer] freeze: the words are written only above, and never after this
      if sound then scala.caps.unsafe.unsafeAssumePure(words) else null

  // The entries of `map` laid out for a perfect hash of its keys, which `make` supplies as a
  // `PerfectMap` over whatever slots it is given: it is made once over none, to ask where each
  // key belongs, and once more over the table that answers. Nothing is taken on trust: if any
  // key is sent outside `capacity` slots, or two to the same one, or there is a `null` key,
  // `map` is handed back as it was.
  def perfect[key, value](map: Map[key, value], capacity: Int)
    ( make: scala.Array[Any]^{} => PerfectMap[key, value] )
  :   Map[key, value] =

    val count = map.size
    // [construction-fresh] an empty array, which nothing could write to
    val none: scala.Array[Any]^{} = scala.caps.unsafe.unsafeAssumePure(new scala.Array[Any](0))
    val probe = make(none)
    val slots: scala.Array[Any]^ = new scala.Array[Any](capacity << 1)
    val iterator = map.iterator
    var sound = count <= capacity

    // Terminated by the source's own state.
    while sound && iterator.hasNext do
      val pair = iterator.next()
      val key: Any = pair._1
      val at = if key == null then -1 else probe.index(key)

      if at < 0 || at >= capacity || slots(at << 1) != null then sound = false else
        slots(at << 1) = key
        slots((at << 1) + 1) = pair._2

    if !sound then map else
      // [transfer] freeze: the table is written only above, and never after this
      val table: scala.Array[Any]^{} = scala.caps.unsafe.unsafeAssumePure(slots)
      of(make(table))

  // The same for a map whose keys are kept by an exact instance (see `words`), read through a
  // perfect hash of their words: `make` supplies a `PerfectMap.Discerned` over the slots, the
  // word beside each, and the instance, which is the map's own and never the caller's. As
  // little is taken on trust: `map` is handed back as it was if it has no such instance, or
  // the hash sends a key outside `capacity` slots or two keys to the same one.
  def discerned[key, value](map: Map[key, value], capacity: Int)
    ( make: (scala.Array[Any]^{}, scala.Array[Long]^{}, Discernible.Exact[key])
            =>  PerfectMap.Discerned[key, value] )
  :   Map[key, value] =

    val instance = exact(map)

    if instance == null then map else
      val count = map.size
      // [construction-fresh] empty arrays, which nothing could write to
      val none: scala.Array[Any]^{} = scala.caps.unsafe.unsafeAssumePure(new scala.Array[Any](0))
      val blank: scala.Array[Long]^{} = scala.caps.unsafe.unsafeAssumePure(new scala.Array[Long](0))
      val probe = make(none, blank, instance)
      val slots: scala.Array[Any]^ = new scala.Array[Any](capacity << 1)
      val words: scala.Array[Long]^ = new scala.Array[Long](capacity)
      val iterator = map.iterator
      var sound = count <= capacity

      // Terminated by the source's own state.
      while sound && iterator.hasNext do
        val pair = iterator.next()
        val key = pair._1

        if key == null then sound = false else
          val word = instance.word(key)
          val at = probe.index(word)

          if at < 0 || at >= capacity || slots(at << 1) != null then sound = false else
            slots(at << 1) = key
            slots((at << 1) + 1) = pair._2
            words(at) = word

      if !sound then map else
        // [transfer] freeze: the table is written only above, and never after this
        val table: scala.Array[Any]^{} = scala.caps.unsafe.unsafeAssumePure(slots)
        // [transfer] freeze: as for the slots
        val stored: scala.Array[Long]^{} = scala.caps.unsafe.unsafeAssumePure(words)
        of(make(table, stored, instance))

  // `.to[Map]` support (see `List`): the conversion is on `Map.type` only, so it cannot
  // expose members of `Map` values.
  given factory: [key, value] => (discernible: key is Discernible)
  =>  Conversion[Map.type, scala.collection.Factory[(key, value), Map[key, value]]] =
    _ => gathering[key, value]

  // The standard library's own way to build a collection one entry at a time, for a `Map`:
  // what a codec's generated code asks for, by the type of the field it is filling.
  given gathering: [key, value] => (discernible: key is Discernible)
  =>  scala.collection.Factory[(key, value), Map[key, value]] =
    new scala.collection.Factory[(key, value), Map[key, value]]:
      def fromSpecific(elements: IterableOnce[(key, value)]^): Map[key, value] =
        Map.from(elements)

      def newBuilder: scala.collection.mutable.Builder[(key, value), Map[key, value]] =
        sci.List.newBuilder[(key, value)].mapResult(Map.from(_))

  extension [key, value](map: Map[key, value])
    def stdlib: sci.Map[key, value] = map.view

  // Lifting and unlifting for macros; see `List`'s companion for the full rationale
  // (public `from` splice, backticked pattern types, unlift limited to produced shapes).
  given toExpr: [key: {scala.quoted.Type, scala.quoted.ToExpr},
                  value: {scala.quoted.Type, scala.quoted.ToExpr}]
  =>  scala.quoted.ToExpr[Map[key, value]]:
    def apply(map: Map[key, value])(using scala.quoted.Quotes)
    :   scala.quoted.Expr[Map[key, value]] =

      val instance = scala.quoted.Expr.summon[key is Discernible].getOrElse:
        scala.quoted.quotes.reflect.report.errorAndAbort
          ( "proscenium: the keys of a map which is lifted must have a Discernible instance" )

      val entries = scala.quoted.Expr.ofList(map.toList.map(scala.quoted.Expr(_)))
      '{Map.from($entries)(using $instance)}

  given fromExpr: [key: {scala.quoted.Type, scala.quoted.FromExpr},
                    value: {scala.quoted.Type, scala.quoted.FromExpr}]
  =>  (key is Discernible)
  =>  scala.quoted.FromExpr[Map[key, value]]:
    def unapply(expr: scala.quoted.Expr[Map[key, value]])(using scala.quoted.Quotes)
    :   Option[Map[key, value]] =

      expr match
        case '{Map.from($pairs: sci.List[(`key`, `value`)])(using $instance)} =>
          scala.quoted.FromExpr.ListFromExpr[(key, value)].unapply(pairs).map(Map.from(_))

        case _ => None

  // The primitive operations, for the typeclass instances defined in the libraries above;
  // see `List` for the rationale. Within this file the opaque alias is transparent. `read`
  // gives `null` for a key that is not defined, with no `Option` made: the ergonomic
  // `Optional` form is layered above, in `vacuous`-aware libraries.
  def size[key, value](map: Map[key, value]): Int = map.size
  def nil[key, value](map: Map[key, value]): Boolean = map.isEmpty
  def defines[key, value](map: Map[key, value], index: key): Boolean = map.contains(index)
  def at[key, value](map: Map[key, value], index: key): value = map(index)

  def read[key, value](map: Map[key, value], index: key): value | Null =
    map.getOrElse[value | Null](index, null)

  // The checked read in one probe: the value for `index`, or `absent`, with no `Option` made
  // and the key hashed once, where `defines` followed by `at` hashes it twice. The by-name
  // default is a constant object, so no closure is allocated; `==` on it is identity.
  @scala.annotation.internal.distinct
  def probe[key, value, absent](map: Map[key, value], index: key, absent: absent)
  :   value | absent =

    val found = map.getOrElse[Any](index, Missing)
    if Universal.eq(Universal.cast[AnyRef](found), Missing) then absent
    else Universal.cast[value](found)

  private object Missing

  // The table behind a map, for the inline reads below, which are expanded where the alias
  // is opaque.
  def table[key, value](map: Map[key, value]): MapTable[key, value] = map

  // Every entry in turn, with its key and its value apart: the table walks its own slots,
  // and makes neither an iterator nor a pair.
  def visit[key, value](map: Map[key, value])(lambda: (key, value) => Unit): Unit =
    map.foreachEntry(lambda)

  // Whether every entry satisfies `predicate`, stopping at the first which does not.
  def every[key, value](map: Map[key, value])(predicate: (key, value) => Boolean): Boolean =
    map.forallEntry(predicate)

  // `probe`, for a call which knows its types: where they are those of an unboxed table, and
  // the map is one, the key goes to it as a primitive, and through no interface. (The type
  // parameters are in backticks in the patterns because a lower-case name in a type pattern
  // would otherwise bind a new type, which anything matches.)
  inline def swift[key, value, absent](map: Map[key, value], index: key, absent: absent)
  :   value | absent =

    scala.compiletime.summonFrom:
      case given (`key` =:= Int) => scala.compiletime.summonFrom:
        case given (`value` =:= Int) => table(map) match
          case found: Unboxed.IntInt =>
            val at = found.slot(Universal.cast[Int](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

        case given (`value` =:= Long) => table(map) match
          case found: Unboxed.IntLong =>
            val at = found.slot(Universal.cast[Int](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

        case given (`value` =:= Double) => table(map) match
          case found: Unboxed.IntDouble =>
            val at = found.slot(Universal.cast[Int](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

        case _ => table(map) match
          case found: Unboxed.IntRef =>
            val at = found.slot(Universal.cast[Int](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

      case given (`key` =:= Long) => scala.compiletime.summonFrom:
        case given (`value` =:= Int) => table(map) match
          case found: Unboxed.LongInt =>
            val at = found.slot(Universal.cast[Long](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

        case given (`value` =:= Long) => table(map) match
          case found: Unboxed.LongLong =>
            val at = found.slot(Universal.cast[Long](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

        case given (`value` =:= Double) => table(map) match
          case found: Unboxed.LongDouble =>
            val at = found.slot(Universal.cast[Long](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

        case _ => table(map) match
          case found: Unboxed.LongRef =>
            val at = found.slot(Universal.cast[Long](index))
            if at < 0 then absent else Universal.cast[value](found.valueAt(at))

          case _ => probe(map, index, absent)

      case _ => probe(map, index, absent)

  // `defines`, for a call which knows its types, as `swift` is `probe`.
  inline def settles[key, value](map: Map[key, value], index: key): Boolean =
    scala.compiletime.summonFrom:
      case given (`key` =:= Int) => scala.compiletime.summonFrom:
        case given (`value` =:= Int) => table(map) match
          case found: Unboxed.IntInt =>
            found.slot(Universal.cast[Int](index)) >= 0

          case _ => defines(map, index)

        case given (`value` =:= Long) => table(map) match
          case found: Unboxed.IntLong =>
            found.slot(Universal.cast[Int](index)) >= 0

          case _ => defines(map, index)

        case given (`value` =:= Double) => table(map) match
          case found: Unboxed.IntDouble =>
            found.slot(Universal.cast[Int](index)) >= 0

          case _ => defines(map, index)

        case _ => table(map) match
          case found: Unboxed.IntRef =>
            found.slot(Universal.cast[Int](index)) >= 0

          case _ => defines(map, index)

      case given (`key` =:= Long) => scala.compiletime.summonFrom:
        case given (`value` =:= Int) => table(map) match
          case found: Unboxed.LongInt =>
            found.slot(Universal.cast[Long](index)) >= 0

          case _ => defines(map, index)

        case given (`value` =:= Long) => table(map) match
          case found: Unboxed.LongLong =>
            found.slot(Universal.cast[Long](index)) >= 0

          case _ => defines(map, index)

        case given (`value` =:= Double) => table(map) match
          case found: Unboxed.LongDouble =>
            found.slot(Universal.cast[Long](index)) >= 0

          case _ => defines(map, index)

        case _ => table(map) match
          case found: Unboxed.LongRef =>
            found.slot(Universal.cast[Long](index)) >= 0

          case _ => defines(map, index)

      case _ => defines(map, index)

  def define[key, value](map: Map[key, value], index: key, value0: value): Map[key, value] =
    map.updated(index, value0)

  def omit[key, value](map: Map[key, value], index: key): Map[key, value] = map.removed(index)
  // The keys of a map kept by a policy of its own are a set kept by the same one.
  def keys[key, value](map: Map[key, value]): Set[key] =
    Set.of(new KeyedSet[key](map, map.kept))

  def values[key, value](map: Map[key, value]): List[value] =
    List.of(map.valuesIterator.toList)


  // The left operand's entries, and then the right's, kept as the left keeps its own.
  def concat[key, value](left: Map[key, value], right: Map[key, value]): Map[key, value] =
    if right.isEmpty then left else
      val fits = !left.strict || right.valuesIterator.forall(left.accepts(_))

      val registry: Registry[key, value]^ =
        if fits then left.thaw[value]() else left.rebuild[value](left.kept)

      right.foreachEntry { (key, value) => registry.put(key, value) }
      of(registry.result())

  // `map` transforms the *values*, keys structural — the shape `Mappable` gives a `Map`.
  // Filled in place: the result is a new map made all at once, of the same size as its source.
  // A map whose keys are kept by a policy of their own keeps it.
  def map[key, value, value2](map: Map[key, value], lambda: value => value2): Map[key, value2] =
    val builder: Registry[key, value2]^ = new Registry[key, value2](policy(map))
    val iterator = map.iterator

    // Terminated by the source's own state.
    while iterator.hasNext do
      val pair = iterator.next()
      builder(pair._1) = lambda(pair._2)

    of(builder.result())

  def iterator[key, value](map: Map[key, value]): Iterator[(key, value)] = map.iterator

opaque type Map[key, +value] = MapTable[key, value]

// `Registry` is defined in this file, beside `Map`, and not in one of its own: each refers to the
// other, and this file is one which the compiler suspends and types in a later run, where a
// `Registry` typed in the earlier one would be left holding a `Map` companion which no longer
// exists (a `StaleSymbolException` in erasure, on a clean build only).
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

  // The value kept for `key`, or `absent`, which may be of another type.
  def probe[absent](key: key, absent: absent): value | absent =
    if filler != null then
      if filler.holds(key) then Universal.cast[value](filler.fetch(key, null)) else absent
    else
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

  // Removes the entry for `key`, and gives the value it had, or `absent` if it had none.
  update def pull[absent](key: key, absent: absent): value | absent =
    if !holds(key) then absent else
      val found = lookup(key, Universal.cast[value](null))
      discard(key)
      found

  // Writes `value` for `key` only if it has none, and says whether it did.
  update def claim(key: key, value: value): Boolean =
    if holds(key) then false else
      put(key, value)
      true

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

  // The value kept for `key`, which is the one `make` gives, and is kept, if there was none.
  update def establish(key: key)(make: => value): value =
    if holds(key) then lookup(key, Universal.cast[value](null)) else
      val made = make
      put(key, made)
      made

  // Every entry in turn, in no particular order.
  def each(lambda: (key, value) => Unit): Unit =
    if filler != null then
      filler.copy().foreachEntry: (key, value) =>
        lambda(Universal.cast[key](key), Universal.cast[value](value))
    else
      val table = slots
      val limit = if hashes.length == 0 && wide.length == 0 then count else table.length >> 1
      var index = 0

      // Bounded by the table.
      while index < limit do
        val found = table(index << 1)

        if found != null then
          lambda
            ( Universal.cast[key](Hashtable.unmarked(found)),
              Universal.cast[value](table((index << 1) + 1)) )

        index += 1

  // The entries as they stand, as an immutable map: a copy, which later writes to the registry
  // leave as it was.
  def snapshot(): Map[key, value] = Map.of(duplicate())

  // The keys as they stand, as an immutable set: a copy, as `snapshot` is.
  def keys: Set[key] = Set.of(new KeyedSet[key](duplicate(), policy))

  // The values as they stand, in no particular order: a copy, as `snapshot` is.
  def values: List[value] =
    val builder = sci.List.newBuilder[value]
    each { (key, value) => builder.addOne(value) }
    List.of(builder.result())

  private[proscenium] def duplicate(): MapTable[key, value] =
    if filler != null then Universal.cast[MapTable[key, value]](filler.copy())
    else if policy != null then
      if wide.length == 0 then
        val slots2 = new scala.Array[Any](Hashtable.Capacity << 1)
        val hashes2 = new scala.Array[Long](Hashtable.Capacity)
        Hashtable.spread(slots, count, slots2, hashes2, shift, policy)
        // [construction-fresh] made here, and written only above
        val table = scala.caps.unsafe.unsafeAssumePure(slots2)
        // [construction-fresh] as for the slots
        val stored = scala.caps.unsafe.unsafeAssumePure(hashes2)
        new DiscernedMap[key, value](table, stored, shift, count, policy)
      else
        // [construction-fresh] a copy made here, which nothing else holds
        val table = scala.caps.unsafe.unsafeAssumePure(slots.clone())
        // [construction-fresh] as for the slots
        val stored = scala.caps.unsafe.unsafeAssumePure(wide.clone())
        new DiscernedMap[key, value](table, stored, shift, count, policy)
    else
      // A packed registry has no hashes, and neither has its copy.
      // [construction-fresh] a copy made here, which nothing else holds
      val table = scala.caps.unsafe.unsafeAssumePure(slots.clone())
      // [construction-fresh] as for the slots
      val stored = scala.caps.unsafe.unsafeAssumePure(hashes.clone())
      new FlatMap[key, value](table, stored, shift, count)

  // Goes on from arrays which nothing else holds, as a table which was frozen left them.
  private[proscenium] update def adopt
    ( consume slots2:  scala.Array[Any]^,
      consume hashes2: scala.Array[Int]^,
      consume wide2:   scala.Array[Long]^,
      shift2:          Int,
      count2:          Int )
  :   Unit =

    slots = slots2
    hashes = hashes2
    wide = wide2
    shift = shift2
    count = count2

  // Takes the entries of `table`, which this registry, being empty, keeps as the table does
  // if it can go on from a copy of its arrays.
  private[proscenium] update def absorb(table: MapTable[key, value]): Unit =
    if filler == null && policy == null && table.isInstanceOf[FlatMap[?, ?]] then
      val flat = Universal.cast[FlatMap[key, value]](table)
      adopt(flat.slotsCopy(), flat.hashesCopy(), new scala.Array[Long](0), flat.shift, flat.size)
    else if filler == null && policy != null && table.isInstanceOf[DiscernedMap[?, ?]]
            && Universal.eq(Universal.cast[DiscernedMap[key, value]](table).policy, policy)
    then
      val discerned = Universal.cast[DiscernedMap[key, value]](table)

      adopt
        ( discerned.slotsCopy(),
          new scala.Array[Int](0),
          discerned.hashesCopy(),
          discerned.shift,
          discerned.size )
    else table.foreachEntry { (key, value) => put(key, value) }

  private[proscenium] update def result(): MapTable[key, value] =
    if filler != null then Universal.cast[MapTable[key, value]](filler.finish())
    else if policy != null then
      // A map which keeps another policy is always a hashed table, however few its entries.
      if wide.length == 0 then tabulate(policy)
      // [transfer] freeze: the registry's block has returned, retiring every writer
      val table = scala.caps.unsafe.unsafeAssumePure(slots)
      // [transfer] freeze: as for the slots
      val stored = scala.caps.unsafe.unsafeAssumePure(wide)
      new DiscernedMap[key, value](table, stored, shift, count, policy)
    else
      // The block that held the only exclusive reference has returned, so the table's
      // writers are gone, and its arrays can be handed over frozen and uncopied.
      // [transfer] freeze: the registry's block has returned, retiring every writer
      val table = scala.caps.unsafe.unsafeAssumePure(slots)
      // [transfer] freeze: as for the slots
      val stored = scala.caps.unsafe.unsafeAssumePure(hashes)
      new FlatMap[key, value](table, stored, shift, count)

object Registry:
  object Shared:
    // A new registry, as `Registry()` makes one, inside the cell which lends it.
    def apply[key, value]()(using key is Discernible, Map.Shape[key, value]): Shared[key, value] =
      // [construction-fresh] the registry is made here, and only the cell ever holds it
      new Shared[key, value](scala.caps.unsafe.unsafeAssumePure(Registry[key, value]()))

  // A registry which any number may hold at once, as a class may in a field without becoming
  // a capability itself. The registry is reached only in a block, which is lent it while a
  // lock is held, so one thread reads or writes at a time —
  //     val seen = Registry.Shared[Text, Int]()
  //     seen(_(t"first") = 1)
  //     seen(_.snapshot())
  // The registry cannot leave its block: the compiler rejects a block which returns it or
  // keeps it. A block which enters the same cell again would hold a second exclusive
  // reference to the one registry, so that is an error when it runs.
  final class Shared[key, value] private[proscenium] (registry: Registry[key, value]^{}):
    private val lock: java.util.concurrent.locks.ReentrantLock =
      java.util.concurrent.locks.ReentrantLock()

    def apply[result](block: Registry[key, value]^ => result): result =
      if lock.isHeldByCurrentThread then
        throw new java.lang.IllegalStateException("a shared registry was entered by its own block")

      lock.lock()

      try
        block:
          // [synchronized] the lock is held, and not by a block further out, so this is the
          // only reference to the registry in use
          scala.caps.unsafe.unsafeAssumeSeparate(Universal.cast[Registry[key, value]^](registry))

      finally lock.unlock()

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
