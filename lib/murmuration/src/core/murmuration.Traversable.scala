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

// A type that can be traversed as a sequence of its elements (its `Operand`, bound
// with `by` — e.g. `List[Int] is Traversable by Int`). It is the basis for
// element-oriented operations like `where` that need to visit elements in order and
// short-circuit, and for the transforming operations (`map`, `filter`, …) built with
// `Reshapable`. `traverse` returns a fresh, one-shot `Iterator`, which callers
// consume only as far as they need; it is internal currency, never user-facing.
// The blanket `Iterable` instance lives in a parent trait so per-alias instances in the
// object take priority (the compiler otherwise reports an ambiguity for alias receivers).
transparent trait Traversable2:
  given iterable: [element, collection <: Iterable[element]]
  =>  collection is Traversable by element =
    collection => Iterator.from(collection.iterator)

object Traversable extends Traversable2:
  // The two parts of an element which is a pair, for `pairwise`: neither reduces for an
  // element of any other type, which has no walk of two parameters.
  type First[pair] = pair match
    case (first, second) => first

  type Second[pair] = pair match
    case (first, second) => second

  // The entries of a keyed collection, about to be visited: what its `each` is, so that the
  // lambda's shape may choose between a walk of keys and values apart and a walk of pairs.
  // A value class, so it is the collection itself at runtime.
  final class Entries[self, key, value](val self: self) extends scala.AnyVal:
    // Each key and its value, by the instance's `pairwise`: a map and a ledger answer it from
    // their own tables, so no pair is made for an entry.
    inline def apply(lambda: (key, value) => Unit)
      ( using traversable: self is Traversable by (key, value) )
    :   Unit =

      traversable.pairwise(self)(lambda)

    // Each entry as a pair. It counts no ordinal, as the `each` of another collection does:
    // a lambda is matched to an overload by its shape, which a context function's is not.
    inline def apply(lambda: ((key, value)) => Unit)
      ( using traversable: self is Traversable by (key, value) )
    :   Unit =

      traversable.each(self)(lambda)


  // `Text` (opaque over `String`) is not an `Iterable`, so it needs its own instance;
  // placing it here (the typeclass companion) keeps it in implicit scope for
  // Opaque `List` likewise; subtype-parametric for `List[e] & Populated` receivers.
  // The whole of a list is visited by its own walk, as a set's is; `traverse` is for the
  // operations which stop part of the way through, or which hand the elements on.
  given list: [element, list <: List[element]] => list is Traversable by element =
    new Traversable:
      type Self = list
      type Operand = element

      def traverse(list: Self): Iterator[element]^ = Iterator.from(List.iterator(list))
      override def each(list: Self)(lambda: element => Unit): Unit = List.visit(list)(lambda)

  // A `Chain` may retain capabilities, which its instance names as a parameter, so that a chain
  // which holds a lambda can be visited while the lambda is live. The instance is for a `Chain` exactly, and a second is for one proven
  // `Populated`, since a receiver of a type parameter's type would be boxed.
  given chain: [element, retained^]
  =>  (Chain[element]^{retained}) is Traversable by element =

    // The iterator retains what the chain retains, which the instance's type names, and so not
    // the parameter itself, which a result may not hide.
    chain =>
      val source: Chain[element]^{retained} = chain
      // [fresh-in-lambda] `traverse`'s fresh result cannot hide `retained`, which is not
      // shared, and the instance, of a pure type, cannot retain it in its place
      scala.caps.unsafe.unsafeAssumePure(Iterator.over(source))

  given populatedChain: [element, retained^]
  =>  ((Chain[element]^{retained}) & Populated) is Traversable by element =

    // The iterator retains what the chain retains, which the instance's type names, and so not
    // the parameter itself, which a result may not hide.
    chain =>
      val source: Chain[element]^{retained} = chain
      // [fresh-in-lambda] as for `chain`, above
      scala.caps.unsafe.unsafeAssumePure(Iterator.over(source))

  // Opaque `Sequence` likewise; subtype-parametric for `Sequence[e] & Populated` receivers.
  given sequence: [element, sequence <: Sequence[element]] => sequence is Traversable by element =
    new Traversable:
      type Self = sequence
      type Operand = element

      def traverse(sequence: Self): Iterator[element]^ =
        Iterator.from(Sequence.iterator(sequence))

      override def each(sequence: Self)(lambda: element => Unit): Unit =
        Sequence.visit(sequence)(lambda)

  // Opaque `Set` likewise. A set, a map and a ledger are walked by their own tables where the
  // whole of one is visited, with no iterator made: `traverse` is for the operations which
  // stop part of the way through, or which hand the elements on.
  given set: [element, set <: Set[element]] => set is Traversable by element =
    new Traversable:
      type Self = set
      type Operand = element

      def traverse(set: Self): Iterator[element]^ = Iterator.from(Set.iterator(set))
      override def each(set: Self)(lambda: element => Unit): Unit = Set.visit(set)(lambda)

      override def fold[state](set: Self, initial: state)(lambda: (state, element) => state)
      :   state =

        var state = initial
        Set.visit(set) { element => state = lambda(state, element) }
        state

      override def all(set: Self)(predicate: element => Boolean): Boolean =
        Set.every(set)(predicate)

      override def exists(set: Self)(predicate: element => Boolean): Boolean =
        !Set.every(set) { element => !predicate(element) }

      override def count(set: Self)(predicate: element => Boolean): Int =
        var total = 0
        Set.visit(set) { element => if predicate(element) then total += 1 }
        total

  // Opaque `Map` traverses as its pairs.
  given map: [key, value] => Map[key, value] is Traversable by (key, value) =
    new Traversable:
      type Self = Map[key, value]
      type Operand = (key, value)

      def traverse(map: Self): Iterator[(key, value)]^ = Iterator.from(Map.iterator(map))

      override def each(map: Self)(lambda: ((key, value)) => Unit): Unit =
        Map.visit(map) { (key, value) => lambda((key, value)) }

      override def pairwise(map: Self)(lambda: (key, value) => Unit): Unit =
        Map.visit(map)(lambda)

      override def fold[state](map: Self, initial: state)
        ( lambda: (state, (key, value)) => state )
      :   state =

        var state = initial
        Map.visit(map) { (key, value) => state = lambda(state, (key, value)) }
        state

      override def all(map: Self)(predicate: ((key, value)) => Boolean): Boolean =
        Map.every(map) { (key, value) => predicate((key, value)) }

      override def exists(map: Self)(predicate: ((key, value)) => Boolean): Boolean =
        !Map.every(map) { (key, value) => !predicate((key, value)) }

      override def count(map: Self)(predicate: ((key, value)) => Boolean): Int =
        var total = 0
        Map.visit(map) { (key, value) => if predicate((key, value)) then total += 1 }
        total

  given ledger: [key, value] => Ledger[key, value] is Traversable by (key, value) =
    new Traversable:
      type Self = Ledger[key, value]
      type Operand = (key, value)

      def traverse(ledger: Self): Iterator[(key, value)]^ = Iterator.from(Ledger.iterator(ledger))

      override def each(ledger: Self)(lambda: ((key, value)) => Unit): Unit =
        Ledger.visit(ledger) { (key, value) => lambda((key, value)) }

      override def pairwise(ledger: Self)(lambda: (key, value) => Unit): Unit =
        Ledger.visit(ledger)(lambda)

      override def fold[state](ledger: Self, initial: state)
        ( lambda: (state, (key, value)) => state )
      :   state =

        var state = initial
        Ledger.visit(ledger) { (key, value) => state = lambda(state, (key, value)) }
        state

      override def all(ledger: Self)(predicate: ((key, value)) => Boolean): Boolean =
        Ledger.every(ledger) { (key, value) => predicate((key, value)) }

      override def exists(ledger: Self)(predicate: ((key, value)) => Boolean): Boolean =
        !Ledger.every(ledger) { (key, value) => !predicate((key, value)) }

      override def count(ledger: Self)(predicate: ((key, value)) => Boolean): Int =
        var total = 0
        Ledger.visit(ledger) { (key, value) => if predicate((key, value)) then total += 1 }
        total

  // The frozen array, and any other readable reference: reading through a shared reference
  // is sound under separation checking (live writers are excluded wherever readers alias),
  // and inline re-elaboration freshens even statically-frozen references to `any.rd`, so
  // the receiver admits the whole read-only spectrum. Capture-set polymorphism (rather
  // than a fixed `any.rd` bound) lets boxed capture variables instantiate too.
  given frozenArray: [element, refs^] => (Array[element]^{refs}) is Traversable by element =
    array => Iterator.array(Universal.cast[scala.Array[element]](array))

  // A `Sized` array is its own instance rather than a subtype-parametric widening of the one
  // above: a type variable bounded by a capturing type is elaborated as `array^{any.rd}`, so
  // the instance it selects no longer satisfies evidence declared for the pure array
  // (`Array[Int]^{} is Traversable`). Spelling the brand in the Self keeps the shape exact.
  given sizedFrozenArray: [element, refs^, length <: Int]
  =>  (Array[element]^{refs} & Sized[length]) is Traversable by element =
    array => Iterator.array(Universal.cast[scala.Array[element]](array))

  // Java collections traverse through `.asScala`, so `javaCollection.to[List]` (and `[Set]`,
  // `[Map]`, …) work with no explicit conversion — the builder is the standard-library converter.
  // `java.lang.Iterable` covers `java.util.List`/`Set`/`Collection`/…; `java.util.Iterator` and
  // `java.util.Map` (traversed as its pairs) are neither, so they get their own instances.
  given javaIterable: [element, collection <: java.lang.Iterable[element]]
  =>  collection is Traversable by element =
    collection => Iterator.from(collection.iterator().nn)

  given javaIterator: [element] => java.util.Iterator[element] is Traversable by element =
    iterator => Iterator.from(iterator)

  given javaMap: [key, value] => java.util.Map[key, value] is Traversable by (key, value) =
    map => Iterator.from(scala.jdk.CollectionConverters.MapHasAsScala(map).asScala.iterator)

  given javaEnumeration: [element] => java.util.Enumeration[element] is Traversable by element =
    enumeration => Iterator.from(enumeration)

trait Traversable extends Typeclass.Pure, Operable:
  def traverse(self: Self): Iterator[Operand]^

  // The operations which visit every element, or stop at the first which decides them. Each
  // is `traverse` and the iterator's own, unless the collection can walk itself faster.
  def each(self: Self)(lambda: Operand => Unit): Unit = traverse(self).each(lambda)

  // Every element in turn where each is a pair, with its two parts apart. A map and a ledger
  // walk their own tables and make no pair for an entry; any other collection of pairs takes
  // apart the pairs it already holds. It is what `each` calls for a lambda of two parameters.
  def pairwise(self: Self)
    ( lambda: (Traversable.First[Operand], Traversable.Second[Operand]) => Unit )
  :   Unit =

    each(self): operand =>
      val pair =
        Universal.cast[(Traversable.First[Operand], Traversable.Second[Operand])](operand)

      lambda(pair(0), pair(1))

  def fold[state](self: Self, initial: state)(lambda: (state, Operand) => state): state =
    traverse(self).fold(initial)(lambda)

  def all(self: Self)(predicate: Operand => Boolean): Boolean = traverse(self).all(predicate)

  def exists(self: Self)(predicate: Operand => Boolean): Boolean =
    traverse(self).exists(predicate)

  def count(self: Self)(predicate: Operand => Boolean): Int = traverse(self).count(predicate)
