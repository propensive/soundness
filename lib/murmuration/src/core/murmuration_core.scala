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

import prepositional.*

// `collection.has(value)` (value membership) for any `collection` that is `Inclusive`; the queried
// value type is fixed by the instance's `Operand`. Whether a *key/index* is present is
// `Applicable`'s `defines` instead (that lives in `rudiments`, being `Ordinal`-adjacent).
extension [self](self: self)(using inclusive: self is Inclusive)
  // A set whose element type is known where it is asked goes straight to its table, which
  // for primitives is an unboxed one; anything else is asked through its instance.
  inline def has(value: inclusive.Operand): Boolean =
    scala.compiletime.summonFrom:
      case _: (`self` <:< Set[inclusive.Operand]) =>
        Set.quick[inclusive.Operand](Universal.cast[Set[inclusive.Operand]](self), value)

      case _ =>
        inclusive.has(self, value)

// The shape-preserving `map`, driven by `Mappable` rather than `Traversable`+`Reshapable`, so a
// `Map` maps its *values* (keys preserved) instead of iterating `(key, value)` pairs; `remap`
// (below) covers the pairwise/entry case. `mappable` is summoned at the *extension* level so the
// lambda's parameter type is the concrete `mappable.Operand` (so `xs.map(_.field)` infers the
// element type); the mapped-container constructor is bound as the higher-kinded type parameter
// `result[_]` so the return type `result[element2]` is a plain application, never a path-dependent
// projection (#1411).
extension [self, result[_]](self: self)
  ( using mappable: self is Mappable { type Result[element2] = result[element2] } )
  def map[element2](lambda: mappable.Operand => element2): result[element2] =
    mappable.map(self, lambda)

// A set maps to a set of other elements, which is gathered by the instance found for them
// here; it is beside the `map` above, which it overloads. The primitive, not a conversion:
// the conversion route lets the lambda's capture contaminate the result, where the
// primitive's result type is pure.
extension [element](set: Set[element])
  def map[element2](lambda: element => element2)(using element2 is Discernible): Set[element2] =
    Set.map(set, lambda)

// The transforming operations over any `Traversable`, rebuilt through `Reshapable`. `remap` is the
// pairwise/entry map (a `Map`'s entries as `(key, value)` pairs, reshaped into whatever the
// lambda's result implies). The `Ordinal`-indexed `each` and `Optional`-returning `seek`/`where`
// stay in rudiments (they depend on denominative/vacuous, which sit above this module).
extension [self](self: self)(using traversable: self is Traversable)
  def remap[element2, result](lambda: traversable.Operand => element2)
    ( using reshapable: self is Reshapable by element2 to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).map(lambda))

  // `subsumes` tests whether `subsequence` occurs as a contiguous run of elements within `self` — a
  // substring, for `Text`. The empty subsequence is always present.
  @unexported
  def subsumes(subsequence: self)(using discernible: traversable.Operand is Discernible)
  :   Boolean =

    val whole = Array.gather[Any]: array => traversable.each(self)(array.add(_))
    val part = Array.gather[Any]: array => traversable.traverse(subsequence).each(array.add(_))
    val last = whole.length - part.length

    part.length == 0 || scala.Range.inclusive(0, last).exists: start =>
      scala.Range(0, part.length).forall: offset =>
        discernible.equal
          ( Universal.cast[traversable.Operand](whole.readUnchecked(start + offset)),
            Universal.cast[traversable.Operand](part.readUnchecked(offset)) )

  // The preferred name for monadic binding at explicit call sites; `flatMap` (below) is the same
  // operation, retained solely because `for`-comprehensions desugar to that name.
  def bind[inner, element2, result](lambda: traversable.Operand => inner)
    ( using innerTraversable: inner is Traversable by element2,
            reshapable:       self is Reshapable by element2 to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).flatMap(lambda))

  def flatMap[inner, element2, result](lambda: traversable.Operand => inner)
    ( using innerTraversable: inner is Traversable by element2,
            reshapable:       self is Reshapable by element2 to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).flatMap(lambda))

  def filter[result](predicate: traversable.Operand => Boolean)
    ( using reshapable: self is Reshapable by traversable.Operand to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).filter(predicate))

  // For-comprehension desugaring requires the literal name `withFilter`; this is *strict*, a
  // deliberate divergence from the stdlib's lazy `WithFilter` carrier, whose captured predicate
  // would have to thread through every desugared stage under capture checking.
  def withFilter[result](predicate: traversable.Operand => Boolean)
    ( using reshapable: self is Reshapable by traversable.Operand to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).filter(predicate))

  def foreach(lambda: traversable.Operand => Unit): Unit =
    traversable.each(self)(lambda)

  inline def exists(predicate: traversable.Operand => Boolean): Boolean =
    traversable.exists(self)(predicate)

  def fold[state](initial: state)(lambda: (state, traversable.Operand) => state): state =
    traversable.fold(self, initial)(lambda)

  // A value-taking overload is deliberately omitted, like `where`'s: a path-dependent
  // `traversable.Operand` makes it ambiguous with the predicate form for any lambda argument,
  // so `count(_ == value)` is the idiom for counting a specific element.
  inline def count(predicate: traversable.Operand => Boolean): Int =
    traversable.count(self)(predicate)

  // Flattens one level of nesting, rebuilding in the outer source's shape: the inner
  // values may be any `Traversable`, so a `List[Set[element]]` flattens to `List[element]`.
  def flat[element2, result]
    ( using innerTraversable: traversable.Operand is Traversable by element2,
            reshapable:       self is Reshapable by element2 to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).flatMap(identity(_)))

  // The running accumulation (the stdlib's `scanLeft`): every intermediate state, initial
  // state first, in the source's own (stable) shape.
  def trace[state, result](initial: state)(lambda: (state, traversable.Operand) => state)
    ( using reshapable: self is Reshapable.Stable by state to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).trace(initial)(lambda))

  // The contiguous run from `from` (inclusive) to `until` (exclusive), by position: the
  // total counterpart of `slice`, empty when the bounds fall outside the source.
  def excerpt[result](from: Int, until: Int)
    ( using reshapable: self is Reshapable.Stable by traversable.Operand to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).excerpt(from, until))

  def zip[that, result](that: that)
    ( using thatTraversable: that is Traversable,
            reshapable:      self is Reshapable.Stable
                             by (traversable.Operand, thatTraversable.Operand) to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).zip(thatTraversable.traverse(that)))

  // Each group is rebuilt in the source's own shape.
  inline def group[key, result](lambda: traversable.Operand => key)
    ( using reshapable:  self is Reshapable by traversable.Operand to result,
            discernible: key is Discernible )
  :   Map[key, result] =

    grouped[key, result](lambda)
      ( using reshapable, discernible, scala.compiletime.summonInline[Map.Shape[key, result]] )

  // `group`, with the shape of its map: found by `group` once its types are decided.
  def grouped[key, result](lambda: traversable.Operand => key)
    ( using reshapable:  self is Reshapable by traversable.Operand to result,
            discernible: key is Discernible,
            shape:       Map.Shape[key, result] )
  :   Map[key, result] =

    // The elements of each group gather in the order they are met, under the key's instance.
    val groups = Register[key, scala.collection.mutable.ListBuffer[traversable.Operand]]()

    traversable.each(self): element =>
      groups.establish(lambda(element))(scala.collection.mutable.ListBuffer()).addOne(element)

    Map.build[key, result]: map =>
      groups.each: (key, elements) =>
        map(key) = reshapable.reshape(Iterator.from(elements.iterator))

  def distinct[result]
    ( using reshapable: self is Reshapable.Stable by traversable.Operand to result )
    ( using discernible: traversable.Operand is Discernible )
  :   result =

    reshapable.reshape(traversable.traverse(self).distinct[traversable.Operand])

  // The first element for each value of `lambda`, in first-occurrence order (the stdlib's
  // `distinctBy`). Which occurrence survives is positional, so — like `distinct` — this is
  // honestly unavailable on unordered shapes.
  def deduplicate[key, result](lambda: traversable.Operand => key)
    ( using reshapable: self is Reshapable.Stable by traversable.Operand to result )
    ( using discernible: key is Discernible )
  :   result =

    reshapable.reshape(traversable.traverse(self).deduplicate(lambda))

  // The longest leading run satisfying `predicate`, and the remainder; each side is traversed
  // independently, since a single `Iterator` cannot be consumed twice.
  def span[result](predicate: traversable.Operand => Boolean)
    ( using reshapable: self is Reshapable.Stable by traversable.Operand to result )
  :   (result, result) =

    ( reshapable.reshape(traversable.traverse(self).keep(predicate)),
      reshapable.reshape(traversable.traverse(self).skip(predicate)) )

  // Every element satisfying `predicate`, and every element that does not; each side is rebuilt
  // in the source's own shape. Unlike `span`, membership ignores position, so unordered shapes
  // (`Set`, `Map`) partition meaningfully; hence not `Stable`.
  def partition[result](predicate: traversable.Operand => Boolean)
    ( using reshapable: self is Reshapable by traversable.Operand to result )
  :   (result, result) =

    ( reshapable.reshape(traversable.traverse(self).filter(predicate)),
      reshapable.reshape(traversable.traverse(self).filter(!predicate(_))) )

  // Filter and map in one pass, keeping only the elements the partial function is defined at
  // (the stdlib's `collect`). Not `Stable`: gathering from a `Set` or `Map` is meaningful. The
  // partial function is capability-annotated so that lambdas capturing a `Tactic` (or any other
  // capability) are accepted; `sweep` applies it eagerly and retains nothing.
  def sweep[element2, result](lambda: PartialFunction[traversable.Operand, element2]^)
    ( using reshapable: self is Reshapable by element2 to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).sweep(lambda))

  // Split into consecutive batches of at most `size` elements, each rebuilt in the source's own
  // shape; `Stable` because the batch boundaries depend on order. The final batch may be shorter.
  def batched[result](size: Int)
    ( using reshapable: self is Reshapable.Stable by traversable.Operand to result )
  :   List[result] =

    List.build[result]: list =>
      traversable.traverse(self).batched(size).each: chunk =>
        list.add(reshapable.reshape(Iterator.from(List.iterator(chunk))))

// The choice of sorting algorithm, imported by name to make it. Only one may be in scope: two
// would make every `sorted` and `order` ambiguous, which is the intended way of saying that a
// program sorts with one algorithm unless it says otherwise at the call site.
// Conversion to a requested shape, which may be a proper type or an unapplied constructor:
// `chars.to[List]`, `text.to[Set]`, `pairs.to[Map]`. `transparent inline` so the
// umbrella export forwards it by inlining: a plain def's path-dependent result fails at the
// cross-package forwarder (#1411), and the result cannot be bound as a second type parameter here
// because the explicit `form` argument precludes partial type application.
//
// The generic receiver coexists with the receiver-specific `to`s (quantitative's
// `quantity.convert[Pounds]`, the tuple `to[Product]` below) because extension
// resolution falls through when no `Convertible` instance is found. It is here, beside
// `Convertible`, so that the libraries beneath `rudiments` have it. The bracket form
// `xs.to[List]` is the normal spelling; the parens Factory form `xs.to(List)` survives in three
// cases: on `Iterator`/`IterableOnce` receivers, which have no `Traversable` instance and so no
// `Convertible`; inside `transparent inline` contexts where the type parameter cannot be
// elaborated; and where no expected type pins `convertible.Result`, leaving the bare type
// constructor unapplied.
extension [self](self: self)
  transparent inline def to[form <: AnyKind](using convertible: self is Convertible in form)
  :   convertible.Result =

    convertible.convert(self)

// A tuple as the product whose fields it has. It is with the `to` above because two
// extensions of one name are overloads only where one package defines them both.
extension [tuple <: Tuple](tuple: tuple)
  def to[product: scala.deriving.Mirror.ProductOf]: product = product.fromProduct(tuple)

package sortingAlgorithms:
  given timsort: SortAlgorithm = SortAlgorithm.timsorted(_, _)
  given powersort: SortAlgorithm = SortAlgorithm.powersorted(_, _)
  given quicksort: SortAlgorithm = SortAlgorithm.quicksorted(_, _)
  given heapsort: SortAlgorithm = SortAlgorithm.heapsorted(_, _)
  given bubbleSort: SortAlgorithm = SortAlgorithm.bubbleSorted(_, _)
  given insertionSort: SortAlgorithm = SortAlgorithm.insertionSorted(_, _)
