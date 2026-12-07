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
package murmuration

import scala.collection.immutable.IndexedSeq
import scala.reflect.ClassTag

import prepositional.*

// The rebuild relation behind the transforming operations (`map`, `filter`, `flatMap`, …): from a
// source collection `Self`, with a *new* element type `Operand`, implicit search selects the
// natural `Result` shape and builds it from an iterator of elements. Result shapes are chosen per
// (source shape, new element type), which lets them be more precise than an inheritance hierarchy
// allows: a `Map` mapped to pairs stays a `Map`, while a `Map` mapped to anything else naturally
// yields a `List`.
//
// Every shape is filled in place, through its own `build`: the iterator is drained into a
// builder lent for the purpose, and no standard-library builder is named here. A `Set` and a
// `Map` are built by the `Discernible` found for their new elements or keys where the
// operation is written, so a set of a type which derives one is rebuilt by it.
//
// `reshape`'s parameter is a *capturing* iterator (`Iterator[Operand]^`): the iterators produced
// by `map` et al capture the caller's lambda, and a pure parameter type would reject them. Strict
// instances consume the iterator eagerly, so nothing escapes; `lazyList` is the deliberate
// exception, preserving the source's laziness.
object Reshapable extends Reshapable.Fallback:
  // Order-preserving instances additionally extend `Stable`; order-sensitive operations
  // (`sortBy`, `distinct`, `zip`) demand it, making them unavailable on unordered shapes
  // rather than silently reordering.
  trait Stable extends Reshapable

  // `Self` is subtype-parametric (as `Traversable`'s instances are) so intersections like
  // `List[T] & Populated` — from `occupied` or a branded literal — also match.
  given list: [element, element2, list <: List[element]]
  =>  list is Reshapable.Stable by element2 to List[element2] =
    elements => List.build[element2]: list => elements.each(list.add(_))

  given set: [element, element2: Discernible, set <: Set[element]]
  =>  set is Reshapable by element2 to Set[element2] =
    elements => Set.build[element2]: set => elements.each(set.add(_))

  // `Text` rebuilds from its own characters, so the generic operations (`keep`, `skip`, `filter`,
  // …) serve text as well as collections, with no competing text-only extension at the umbrella.
  // Rebuilding from anything else is deliberately absent: it would have no natural result shape.
  given sequence: [element, element2, sequence <: Sequence[element]]
  =>  sequence is Reshapable.Stable by element2 to Sequence[element2] =
    elements => Sequence.build[element2]: sequence => elements.each(sequence.add(_))

  // The one instance whose shape is the standard library's own, which a `Sequence` already is
  // behind its alias: it is built as one, and crosses the bridge.
  given indexedSeq: [element, element2]
  =>  IndexedSeq[element] is Reshapable.Stable by element2 to IndexedSeq[element2] =
    elements => Sequence.build[element2] { sequence => elements.each(sequence.add(_)) }.stdlib

  // The lazy exception: the chain pulls from the iterator as it is forced, so the iterator
  // escapes into it — which `Chain.from`'s pure result does not record, as it never did.
  given chain: [element, element2]
  =>  Chain[element] is Reshapable.Stable by element2 to Chain[element2] =
    elements => elements.chain

  // The frozen array reshapes to a frozen array: the rebuilt array is fresh, so freezing
  // it is discharged by construction.
  given frozenArray: [element, element2: ClassTag]
  =>  (Array[element]^{}) is Reshapable.Stable by element2 to (Array[element2]^{}) =
    elements => Array.gather[element2]: array => elements.each(array.add(_))

  // A `Map` rebuilt from pairs remains a `Map`, filled in place.
  given map: [key, value, key2: Discernible, value2]
  =>  Map[key, value] is Reshapable by (key2, value2) to Map[key2, value2] =
    elements =>
      Map.build[key2, value2]: map =>
        elements.each: pair => map(pair(0)) = pair(1)

  // A `Ledger` rebuilt from pairs remains a `Ledger`, and legitimately `Stable`: insertion
  // order is its identity, so it carries the whole order-sensitive surface (`sort`, `distinct`,
  // `trace`, `zip`).
  given ledger: [key, value, key2, value2]
  =>  Ledger[key, value] is Reshapable.Stable by (key2, value2) to Ledger[key2, value2] =
    elements =>
      Ledger.build[key2, value2]: ledger =>
        elements.each: pair => ledger(pair(0)) = pair(1)

  trait Fallback extends Fallback2:
    // A `Stable` pair-rebuild of a `Map` yields a `Ledger`: the unordered `Map` shape cannot
    // honestly receive an order-sensitive result, but the insertion-ordered map can — so
    // `map.order(…)` is an ordered map iterating in sorted order. Lower priority than `map`
    // above, so plain reshapes (`filter`, pairwise `bind`) still rebuild the cheaper `Map`.
    given mapToLedger: [key, value, key2, value2]
    =>  Map[key, value] is Reshapable.Stable by (key2, value2) to Ledger[key2, value2] =
      elements =>
        Ledger.build[key2, value2]: ledger =>
          elements.each: pair => ledger(pair(0)) = pair(1)

    // A `Ledger` rebuilt from non-pair elements naturally yields a `List`, order preserved.
    given ledgerToList: [key, value, element2]
    =>  Ledger[key, value] is Reshapable.Stable by element2 to List[element2] =
      elements => List.build[element2]: list => elements.each(list.add(_))

  trait Fallback2:
    // …and a `Map` rebuilt from non-pair elements likewise yields a `List` — a more precise
    // result than the stdlib's `Iterable`. Lowest priority, so pair results prefer the `Map`
    // (plain) or `Ledger` (`Stable`) shapes above.
    given mapToList: [key, value, element2]
    =>  Map[key, value] is Reshapable.Stable by element2 to List[element2] =
      elements => List.build[element2]: list => elements.each(list.add(_))

trait Reshapable extends Typeclass.Pure, Operable, Resultant:
  def reshape(elements: Iterator[Operand]^): Result
