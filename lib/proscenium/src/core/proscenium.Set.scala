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
