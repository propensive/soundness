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

// The second opaque collection alias: an immutable set backed by `sci.Set`. Invariant, like the
// stdlib's. Same design as `Sequence`: members invisible, API via typeclasses, construction and
// the greppable `stdlib` bridge in the companion, casts at the boundary (capture checking
// rejects identity ascriptions for capturing element types), and deliberately NO `Conversion`
// to any stdlib supertype, which would re-expose the partial surface at member selection.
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
  private[proscenium] def of[element](set: sci.Set[element]): Set[element] =
    Universal.cast[Set[element]](set)

  def apply[element](elements: element*): Set[element] = of(sci.Set(elements*))
  def empty[element]: Set[element] = of(sci.Set.empty[element])

  // A branded set (`& Populated`, as the literal constructors mint) compares with a plain one:
  // `CanEqual` is sought in the companions of the compared types, and the brand, a refinement of
  // `Any`, contributes no companion, so the equalities live here rather than at package level.
  given populatedEquality: [left, right] => CanEqual[Set[left] & Populated, Set[right]] =
    CanEqual.derived

  given populatedEqualityReversed: [left, right] => CanEqual[Set[left], Set[right] & Populated] =
    CanEqual.derived

  def from[element](elements: IterableOnce[element]^): Set[element] =
    of(sci.Set.from(elements))

  // Allocate → mutate → freeze, for a set, as `Map.build` is for a map: the block is lent an
  // exclusive `Builder` to fill in place, and what it has filled comes back as an ordinary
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
  def build[element](lambda: Builder[element]^ => Unit)
    ( using discernible: element is Discernible, shape: Map.Shape[element, Any] )
  :   Set[element] =

    val builder: Builder[element]^ = allocate[element]()
    lambda(builder)
    of(builder.result())

  // A set to be filled, asked and emptied in place: the builder `build` lends to its block,
  // but held for as long as it is wanted. `freeze` makes it an ordinary immutable `Set`,
  // without copying it.
  def allocate[element]()
    ( using discernible: element is Discernible, shape: Map.Shape[element, Any] )
  :   Builder[element]^ =

    val filler: Unboxed.BoxedSet | Null =
      if discernible.native then shape.gatherer() else null

    if filler != null then new Builder[element](null, filler)
    else if discernible.native then new Builder[element](null, null)
    else new Builder[element](Hashtable.policy(discernible), null)

  // Freezing consumes the builder, as `Map.freeze` does.
  def freeze[element](consume builder: Builder[element]^): Set[element] = of(builder.result())

  // The set while it is being filled. One with a `filler` is filling an unboxed table, which
  // the operations reach directly where they know the element type; any other is a
  // `Map.Builder` whose keys are the elements.
  final class Builder[element] private[proscenium]
    ( policy: Hashtable.Policy | Null, val filler: Unboxed.BoxedSet | Null )
  extends scala.caps.Mutable:
    private val entries: Map.Builder[element, Any]^ = new Map.Builder[element, Any](policy)

    def size: Int = if filler != null then filler.held else entries.size

    // The three operations on an element, boxed. `set.has(element)`, `set.add(element)` and
    // `set.remove(element)` are the extensions below, which come to these unless they can do
    // better.
    def holds(element: element): Boolean =
      if filler != null then filler.holds(element) else entries.holds(element)

    update def put(element: element): Unit =
      if filler != null then filler.include(element) else entries.put(element, ())

    update def discard(element: element): Boolean =
      if filler != null then filler.exclude(element) else entries.discard(element)

    // Empties the set, which is then as it was when it was made.
    update def clear(): Unit = if filler != null then filler.reset() else entries.clear()

    private[proscenium] update def result(): sci.Set[element] =
      if filler != null then Universal.cast[sci.Set[element]](filler.finish())
      else new KeyedSet[element](entries.result(), policy)

  // The operations on a builder's elements. Where the element type is known to be that of
  // an unboxed table, and the builder is filling one, each reaches it with a primitive; any
  // other goes to the boxed method of the builder. (The type parameter is in backticks in the
  // patterns because a lower-case name in a type pattern would otherwise bind a new type,
  // which anything matches.)
  extension [element](builder: Builder[element]^)
    inline def has(element: element): Boolean =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => builder.filler match
          case filler: Unboxed.IntGatherer => filler.has(Universal.cast[Int](element))
          case _                           => builder.holds(element)

        case given (`element` =:= Long) => builder.filler match
          case filler: Unboxed.LongGatherer => filler.has(Universal.cast[Long](element))
          case _                           => builder.holds(element)

        case given (`element` =:= Char) => builder.filler match
          case filler: Unboxed.CharGatherer => filler.has(Universal.cast[Char](element))
          case _                           => builder.holds(element)

        case given (`element` =:= Short) => builder.filler match
          case filler: Unboxed.ShortGatherer => filler.has(Universal.cast[Short](element))
          case _                           => builder.holds(element)

        case given (`element` =:= Byte) => builder.filler match
          case filler: Unboxed.ByteGatherer => filler.has(Universal.cast[Byte](element))
          case _                           => builder.holds(element)

        case _ =>
          builder.holds(element)

    inline def add(element: element): Unit =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => builder.filler match
          case filler: Unboxed.IntGatherer => filler.add(Universal.cast[Int](element))
          case _                           => builder.put(element)

        case given (`element` =:= Long) => builder.filler match
          case filler: Unboxed.LongGatherer => filler.add(Universal.cast[Long](element))
          case _                           => builder.put(element)

        case given (`element` =:= Char) => builder.filler match
          case filler: Unboxed.CharGatherer => filler.add(Universal.cast[Char](element))
          case _                           => builder.put(element)

        case given (`element` =:= Short) => builder.filler match
          case filler: Unboxed.ShortGatherer => filler.add(Universal.cast[Short](element))
          case _                           => builder.put(element)

        case given (`element` =:= Byte) => builder.filler match
          case filler: Unboxed.ByteGatherer => filler.add(Universal.cast[Byte](element))
          case _                           => builder.put(element)

        case _ =>
          builder.put(element)

    // Removes an element, and says whether it was there.
    inline def remove(element: element): Boolean =
      scala.compiletime.summonFrom:
        case given (`element` =:= Int) => builder.filler match
          case filler: Unboxed.IntGatherer => filler.remove(Universal.cast[Int](element))
          case _                           => builder.discard(element)

        case given (`element` =:= Long) => builder.filler match
          case filler: Unboxed.LongGatherer => filler.remove(Universal.cast[Long](element))
          case _                           => builder.discard(element)

        case given (`element` =:= Char) => builder.filler match
          case filler: Unboxed.CharGatherer => filler.remove(Universal.cast[Char](element))
          case _                           => builder.discard(element)

        case given (`element` =:= Short) => builder.filler match
          case filler: Unboxed.ShortGatherer => filler.remove(Universal.cast[Short](element))
          case _                           => builder.discard(element)

        case given (`element` =:= Byte) => builder.filler match
          case filler: Unboxed.ByteGatherer => filler.remove(Universal.cast[Byte](element))
          case _                           => builder.discard(element)

        case _ =>
          builder.discard(element)

  // `.to[Set]` support (see `List`): the conversion is on `Set.type` only, so it cannot
  // expose members of `Set` values.
  given factory: [element]
  =>  Conversion[Set.type, scala.collection.Factory[element, Set[element]]] =
    _ =>
      new scala.collection.Factory[element, Set[element]]:
        def fromSpecific(elements: IterableOnce[element]^): Set[element] =
          Set.from(elements)

        def newBuilder: scala.collection.mutable.Builder[element, Set[element]] =
          sci.Set.newBuilder[element].mapResult(of(_))

  extension [element](set: Set[element])
    inline def stdlib: sci.Set[element] = Universal.cast[sci.Set[element]](set)

  // Lifting and unlifting for macros; see `List`'s companion for the full rationale
  // (public `from` splice, backticked pattern types, unlift limited to produced shapes).
  given toExpr: [element: {scala.quoted.Type, scala.quoted.ToExpr}]
  =>  scala.quoted.ToExpr[Set[element]]:
    def apply(set: Set[element])(using scala.quoted.Quotes): scala.quoted.Expr[Set[element]] =
      '{Set.from(${scala.quoted.Expr.ofList(set.toList.map(scala.quoted.Expr(_)))})}

  given fromExpr: [element: {scala.quoted.Type, scala.quoted.FromExpr}]
  =>  scala.quoted.FromExpr[Set[element]]:
    def unapply(expr: scala.quoted.Expr[Set[element]])(using scala.quoted.Quotes)
    :   Option[Set[element]] =

      expr match
        case '{Set.from($elements: sci.List[`element`])} =>
          scala.quoted.FromExpr.ListFromExpr[element].unapply(elements).map(Set.from(_))

        case _ => None

  // The primitive operations, for the typeclass instances defined in the libraries above;
  // see `List` for the rationale. Within this file the opaque alias is transparent.
  def size[element](set: Set[element]): Int = set.size
  def nil[element](set: Set[element]): Boolean = set.isEmpty
  def has[element](set: Set[element], value: element): Boolean = set.contains(value)
  def insert[element](set: Set[element], value: element): Set[element] = set.incl(value)
  def concat[element](left: Set[element], right: Set[element]): Set[element] = left ++ right

  def intersect[element](left: Set[element], right: Set[element]): Set[element] =
    left.intersect(right)

  def except[element](left: Set[element], right: Set[element]): Set[element] = left.diff(right)

  def map[element, element2](set: Set[element], lambda: element => element2): Set[element2] =
    set.map(lambda)

  def iterator[element](set: Set[element]): Iterator[element] = set.iterator

opaque type Set[element] = sci.Set[element]
