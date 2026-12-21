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
┃    Soundness, version 0.64.0.                                                                    ┃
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
package rudiments

import java.io as ji

import scala.collection.mutable as scm
import scala.compiletime.*
import scala.deriving.*
import scala.language.dynamics
import scala.{caps, compiletime, math}

import anticipation.*
import denominative.*
import murmuration.*
import prepositional.*
import symbolism.*
import vacuous.*

export rudiments.internal.{Memory, Digit}

// `Atomic[value]` is a match type over the concrete atomic types, not a representation: the
// distinction is what makes it work. A match type AS the representation cannot reduce for an
// abstract type parameter, and `contingency.Accrual.AccrueTactic` holds a cell over an abstract
// `accrual` — so the operations would have nothing to dispatch on. Layered *over* concrete types
// it is pure spelling: `Atomic[Int]` reduces to `Atomic.Int` and picks up that type's own
// extensions, while an abstract context writes `Atomic.Ref[accrual]` and loses nothing.
//
// It does not reduce for every type. The final arm needs the scrutinee proved distinct from
// `Int`, `Long` and `Boolean`, and that proof is not always available: `Atomic[Text]`,
// `Atomic[Optional[Text]]` and `Atomic[SomeClass]` all reduce, but `Atomic[List[x]]` does not,
// because the prelude's `List` is an opaque type whose representation is not visible here. A
// cell over a prelude collection is therefore spelled `Atomic.Ref[List[x]]`, as
// `exoskeleton.Cli` does. The same applies to an abstract type parameter, as in
// `contingency.Accrual`.
//
// Its value is that it makes the unboxed spelling the obvious one. `Atomic.Ref[Int]` is legal
// and boxes every write; `Atomic[Int]` is what a reader reaches for, and is an `AtomicInteger`.
//
// Declared here rather than beside `object Atomic`: a top-level type alias and an object of the
// same name in ONE file are made companions inside that file's synthesized `$package` wrapper,
// which buries the object at `rudiments$u002EAtomic$package$Atomic$`. Kept apart, the object is
// a plain package member, so reaching it is a `getstatic` rather than an accessor call.
type Atomic[value] = value match
  case Int     => Atomic.Int
  case Long    => Atomic.Long
  case Boolean => Atomic.Bool
  case _       => Atomic.Ref[value]

// The SAM trait names the knot's true aliasing: the recursion passed as `recur` captures the
// recurrence itself (`->{this}`), and the result arrow declares its dependency on `recur`
// rather than claiming purity (#1412). A context-function formal cannot express this (it
// cannot name the function value inside its own type), so separation checking rightly rejects
// that shape. Call sites still write `fixpoint(init) { recur ?=> ... }`: the context lambda
// SAM-converts. The knot is tied eta-delayed, so `fn` is only re-entered when the recursion
// is applied (the old eager knot recursed unconditionally).
trait Fixpoint[value]:
  def apply(using recur: value ->{this} value): value ->{recur} value

def fixpoint[value](initial: value)(fn: Fixpoint[value]^): value =
  def recurrence(v: value): value = fn(using recurrence)(v)
  recurrence(initial)

inline def probe[target]: Nothing = ${rudiments.internal.probe[target]}
inline def typeName[target]: Text = ${rudiments.internal.name[target]}
inline def reflectClass[target]: Class[target] = ${rudiments.internal.reflectClass}
inline def that[result](inline block: => result): result = block
inline def state[value](using value: value aka "state"): value =
  // The explicit import outranks the package-scope deindexing `apply`, which would
  // otherwise shadow the `Tagged` unwrapping.
  value()
inline def next[value](using value: value aka "next"): value =
  // The explicit import outranks the package-scope deindexing `apply`, which would
  // otherwise shadow the `Tagged` unwrapping.
  value()

inline def prior[value](using value: value aka "prior"): value =
  value()

inline def ordinal(using value: Ordinal aka "ordinal"): Ordinal =
  value()

inline def repeat(count: Int)(inline action: => Unit): Unit =
  var i = 0

  while i < count do
    action
    i += 1

extension [value](value: value)
  def unit: Unit = ()
  def waive: Any => value = _ => value
  def twin: (value, value) = (value, value)
  def triple: (value, value, value) = (value, value, value)

  inline def when(inline predicate: Boolean)(inline lambda: value => value): value =
    if predicate then lambda(value) else value

  inline def when(inline predicate: value => Boolean)(inline lambda: value => value): value =
    if predicate(value) then lambda(value) else value

  inline def typed[ValueSubtype <: value]: Boolean = value.isInstanceOf[ValueSubtype]

  transparent inline def unsafeMatchable(using erased unsafe: Unsafe): value & Matchable =
    Universal.cast[value & Matchable](value)

  def give[result](block: value ?=> result): result = block(using value)

extension [input, result](inline lambda: (=> input) => result)
  inline def upon(inline value: => input): result = lambda(value)

// The value and the block which follows it are run one after the other, never together, so
// they may use the same capabilities, exclusive ones among them: `cap` is what both capture.
extension [value, cap^](inline value: ->{cap} value)
  inline def pipe[result](inline lambda: value ->{cap} result): result = lambda(value)

  inline def tap(inline block: value ->{cap} Unit): value =
    val result: value = value
    block(result)
    result

  inline def also(inline block: ->{cap} Unit): value =
    val result: value = value
    block
    result

extension [cap^](inline statement: ->{cap} Unit)
  inline infix def yet [result](inline block: ->{cap} result): result =
    statement
    block

extension [input, result](inline lambda: input => result)
  inline infix def and (inline input2: => input): result = lambda(input2)
  inline def context: input ?=> result = (input: input) ?=> lambda(input)

// The loop retains its block — the declared result says so — but the fresh capability the
// instance itself constitutes is laundered away here, once, at the construction site (as
// `parasite.Task.apply` does for a worker), so a loop over pure state is a pure value.
def loop(block: ->{scala.caps.any.only[anticipation.Durable]} Unit): Loop^{block} =
  def lambda(): Unit = block
  // [construction-fresh] loop's fresh capability laundered at construction
  scala.caps.unsafe.unsafeAssumePure(Loop(lambda))

export rudiments.internal.&
export murmuration.Iterator

@targetName("erasedValue")
// [erased-evidence] erased value summoner
inline def !! [erasure]: erasure = caps.unsafe.unsafeErasedValue

// The `Traversable`-receiver twins of the `Iterable` groups in this file (as `all` has, below):
// a native collection is not an `Iterable`, so each materialises the traversal and delegates.
extension [self, value <: Matchable](self: self)(using traversable: self is Traversable by value)
  transparent inline def sift[filter <: value: Typeable]: List[filter] =
    (traversable.traverse(self): Iterator[value]^).sweep { case value: filter => value }.to[List]

  // Shape-preserving: a `Set` of pairs from a `Set`, a `List` from a `List`. Plain `Reshapable`,
  // not `Stable`: pairing an element with itself cannot collapse a set.
  def bi[result]
    ( using reshapable: self is murmuration.Reshapable by (value, value) to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).map { v => (v, v) })

  def tri[result]
    ( using reshapable: self is murmuration.Reshapable by (value, value, value) to result )
  :   result =

    reshapable.reshape(traversable.traverse(self).map { v => (v, v, v) })

extension [value <: Matchable](iterable: Iterable[value])
  transparent inline def sift[filter <: value: Typeable]: Iterable[filter] =
    iterable.flatMap(filter.unapply(_))

  // Built with an explicit iterator rather than `zip(right).flatMap(Iterable(_, _))`: under capture
  // checking the `Iterable(_, _)` closure returns a fresh collection per element that cannot flow
  // into `flatMap`'s result capture set.
  def weave(right: Iterable[value]): Iterable[value] =
    val left = iterable.iterator
    val rght = right.iterator
    val builder = scala.collection.immutable.List.newBuilder[value]

    while left.hasNext && rght.hasNext do
      builder += left.next()
      builder += rght.next()

    builder.result()

// Element-oriented queries over any `Traversable` value. `seek` returns the first
// element satisfying a predicate; `where` returns the *index* (`Ordinal`) of the
// first element satisfying a predicate. (A value-taking overload of `where` is
// deliberately omitted: a path-dependent `traversable.Operand` makes it ambiguous
// with the predicate form for any lambda argument, so `where(_ == value)` is the
// idiom for locating a specific element.)
// The `each` of a keyed collection, whose lambda may take a key and a value apart, or an
// entry as a pair. What chooses between them is the lambda's shape, and an overload is chosen
// so only among the members of a type: among extensions it is chosen by the receiver alone,
// and those which follow a `using` clause not at all. So a map's `each` and a ledger's are a
// `Traversable.Entries`, which costs nothing, and its two `apply` methods are the overloads.
// They are here, beside the `each` of every `Traversable`, which their receivers choose them
// over.
extension [key, value](map: Map[key, value])
  inline def each: Traversable.Entries[Map[key, value], key, value] = Traversable.Entries(map)

extension [key, value](ledger: Ledger[key, value])
  inline def each: Traversable.Entries[Ledger[key, value], key, value] =
    Traversable.Entries(ledger)

extension [self](self: self)(using traversable: self is Traversable)
  def seek(predicate: traversable.Operand => Boolean): Optional[traversable.Operand] =
    traversable.traverse(self).seek[Optional[traversable.Operand]](predicate)(Unset)(identity(_))

  // The first element the partial function is defined at, transformed by it: the total
  // counterpart of `collectFirst`, and the single-result sibling of `sweep`. A distinct name
  // rather than a `seek` overload, because a case-literal closure matches both the predicate
  // and the partial-function shapes, making every call site ambiguous.
  def reap[element2](lambda: PartialFunction[traversable.Operand, element2]): Optional[element2] =
    traversable.traverse(self).sweep(lambda).seek(_ => true)(Unset)(identity(_))

  def where(predicate: traversable.Operand => Boolean): Optional[Ordinal] =
    traversable.traverse(self).indexed.seek { (element, _) => predicate(element) }(Unset):
      (_, index) => index.z

  // Each element paired with its `Ordinal` position, in the source's own (stable) shape:
  // the total counterpart of `zipWithIndex`.
  def indexed[result]
    ( using reshapable: self is murmuration.Reshapable.Stable
                        by (traversable.Operand, Ordinal) to result )
  :   result =

    reshapable.reshape:
      traversable.traverse(self).indexed.map: (element, index) => (element, index.z)

  // The extremum operations (`minimum`/`maximum`, the total counterparts of `min`/`max`) live
  // in hypotenuse, driven by `Commensurable` rather than `Comparable` — `Commensurable.orderable`
  // derives from any `Comparable`, so a second `Comparable`-based pair here would be ambiguous
  // with them wherever both libraries are in scope.

  // The lambda is inlined, so that its body is the body of the walk, and the position is
  // counted as an `Int`: neither a function for each element nor a boxed ordinal is made, and
  // a body which does not ask for `ordinal` pays for an increment alone. The position is a
  // value of its own because the lambda is then given a name and not an expression, which is
  // what lets it be reduced to its body.
  transparent inline def each
    ( inline lambda: Ordinal aka "ordinal" ?=> traversable.Operand => Unit )
  :   Unit =

    var index: Int = 0

    traversable.each(self): operand =>
      val position: Ordinal aka "ordinal" = index.z.aka["ordinal"]
      lambda(using position)(operand)
      index += 1

  // Kept here (not moved to `murmuration`) so it stays overloaded with the `Iterable`/`Iterator`
  // `all` below, avoiding a split-name clash across two modules at the `soundness` umbrella.
  inline def all(predicate: traversable.Operand => Boolean): Boolean =
    traversable.all(self)(predicate)

  // The first element satisfying the predicate, or `Unset`: the `Traversable` sibling of the
  // stdlib's `find`, whose `Option` result the collections do not use.
  inline def find(predicate: traversable.Operand => Boolean): Optional[traversable.Operand] =
    traversable.traverse(self).seek[Optional[traversable.Operand]](predicate)(Unset)(identity(_))

  // The `Traversable` sibling of the `Iterable` `fuse` below, so the opaque collections fold
  // through the same name.
  inline def fuse[state](base: state)
    ( lambda: (state aka "state", traversable.Operand aka "next") ?=> state )
  :   state =

    var state: state = base

    traversable.each(self): next => state = lambda(using state.aka["state"], next.aka["next"])

    state

  // The `Traversable` siblings of the `Iterable` `total`/`product` below, so the opaque
  // collections sum and multiply through the same names. Explicit return types (#1410).
  transparent inline def total
    ( using addable:  traversable.Operand is Addable by traversable.Operand,
            equality: addable.Result =:= traversable.Operand )
  :   Optional[traversable.Operand] =

    compiletime.summonFrom:
      case zeroic: ((? <: traversable.Operand) is Zeroic) =>
        traversable.traverse(self).fold(zeroic.zero)(addable.add)

      case _ =>
        var started = false
        var state: traversable.Operand = Universal.cast[traversable.Operand](null)

        traversable.each(self): element =>
          if started then state = addable.add(state, element)
          else
            state = element
            started = true

        if started then state else Unset

  def product
    ( using unital:        traversable.Operand is Unital,
            multiplicable: traversable.Operand is Multiplicable by traversable.Operand,
            equality:      multiplicable.Result =:= traversable.Operand )
  :   traversable.Operand =

    traversable.traverse(self).fold(unital.one)(multiplicable.multiply)

// The `Populated` producer: one non-emptiness check, recorded in the type, so the operations
// below are total on the result. The presence check *is* the proof, in the same way a confined
// ordinal's range check is (`Ordinal in value.type`).
extension [self](value: self)(using traversable: self is Traversable)
  def occupied: Optional[self & Populated] =
    if traversable.traverse(value).exists(_ => true) then Universal.cast[self & Populated](value)
    else Unset

// Operations that are partial on possibly-empty collections but *total* on receivers carrying a
// `Populated` proof (obtained from `occupied`, whose bounds check is thereby discharged exactly
// once). Stdlib members shadow these for stdlib receivers while the aliases remain transparent.
// `head` *adapts* to what the receiver's type proves, like `last` below: on a `Populated`
// receiver it is total and yields the element; otherwise it yields `Optional[element]`,
// checking emptiness once.
extension [self](value: self)(using traversable: self is Traversable)
  transparent inline def head: Optional[traversable.Operand] =
    compiletime.summonFrom:
      case _: (`self` <:< Populated) =>
        val next = traversable.traverse(value).next()

        // Matched by its type, and so by identity, since the element type, which the
        // comparison would be made at, may have no instance.
        next match
          case _: Iterator.Exhausted => throw java.util.NoSuchElementException()
          case _                     => Universal.cast[traversable.Operand](next)

      case _ =>
        traversable.traverse(value)
        . seek[Optional[traversable.Operand]](_ => true)(Unset)(identity(_))

extension [self <: Populated](value: self)(using traversable: self is Traversable)
  def reduce(lambda: (traversable.Operand, traversable.Operand) => traversable.Operand)
  :   traversable.Operand =

    var started = false
    var state: traversable.Operand = Universal.cast[traversable.Operand](null)

    traversable.traverse(value).each: element =>
      if started then state = lambda(state, element)
      else
        state = element
        started = true

    if started then state else throw java.util.NoSuchElementException()

// The back end of a container: `last` is its final element and `lead` everything before it,
// mirroring `head` and `tail`. Separate typeclasses from `Traversable` so each container
// supplies its own implementation at its own cost — O(1) for an indexed shape, gated for a
// linked or lazy one — rather than every receiver paying for a full traversal.
//
// `last` *adapts* to what the receiver's type proves: given a `Populated` receiver it is total
// and yields the element, and otherwise it yields `Optional[element]`, checking emptiness once.
// `transparent inline` narrows the declared `Optional[Operand]` to `Operand` in the proven
// branch — the same technique as `total` above, whose result narrows when a `Zeroic` is found.
extension [self](value: self)
  ( using terminable: self is Terminable, traversable: self is Traversable )

  transparent inline def last: Optional[terminable.Operand] =
    compiletime.summonFrom:
      case _: (`self` <:< Populated) => terminable.last(value)

      case _ =>
        if traversable.traverse(value).exists(_ => true) then terminable.last(value) else Unset

// A sequence is searched, and its last element read, as a collection's is, though it is not
// `Traversable`: a typeclass's subject cannot be a type which holds a capability. These are
// beside the operations they overload, since an extension found in one scope hides those of
// the same name in the scopes outside it.
extension [element](sequence: Sequence[element]^)
  def where(predicate: element => Boolean): Optional[Ordinal] =
    val index = sequence.position(predicate)
    if index < 0 then Unset else index.z

  def seek(predicate: element => Boolean): Optional[element] =
    sequence.probe(sequence.position(predicate), Unset)

  def last: Optional[element] = sequence.probe(sequence.size - 1, Unset)

// The two ends of a queue, read without being taken: the front is the oldest element, which
// `take` would give, and the back the newest. Each is `Unset` for a queue which is empty.
extension [element](queue: Queue[element]^)
  def head: Optional[element] = queue.probe(0, Unset)
  def last: Optional[element] = queue.probe(queue.size - 1, Unset)

// `lead` adapts like `head` and `last`: everything before the last element, total on a
// `Populated` receiver and `Optional` otherwise.
extension [self, result](value: self)
  ( using truncable: self is Truncable to result, traversable: self is Traversable )

  transparent inline def lead: Optional[result] =
    compiletime.summonFrom:
      case _: (`self` <:< Populated) => truncable.lead(value)

      case _ =>
        if traversable.traverse(value).exists(_ => true) then truncable.lead(value) else Unset

extension [value](iterables: Iterable[Iterable[value]])
  def intercalate(between: Iterable[value] = Iterable()): Iterable[value] =
    if iterables.nil then Iterable() else iterables.reduceLeft(_ ++ between ++ _)

extension [value](iterable: Iterable[value])
  transparent inline def total
    ( using addable:  value is Addable by value,
            equality: addable.Result =:= value )
  :   Optional[value] =

    compiletime.summonFrom:
      case zeroic: ((? <: value) is Zeroic) => iterable.foldLeft(zeroic.zero)(addable.add)

      case _ =>
        if iterable.nil then Unset else iterable.tail.foldLeft(iterable.head)(addable.add)


  transparent inline def mean
    ( using addable:   value is Addable by value,
            equality:  addable.Result =:= value,
            divisible: value is Divisible by Double,
            eqality2:  divisible.Result =:= value )
  :   Optional[value] =

    iterable.total.let(_/iterable.size.toDouble)

  inline def mean2
    ( using subtractable: value is Subtractable by value,
            addable:      subtractable.Result is Addable by subtractable.Result,
            equality:     addable.Result =:= subtractable.Result,
            divisible:    subtractable.Result is Divisible by Double,
            equality2:    divisible.Result =:= subtractable.Result,
            addable2:     value is Addable by divisible.Result,
            equality3:    addable2.Result =:= value )
  :   Optional[value] =

    if iterable.nil then Unset else
      val arbitrary = iterable.head

      iterable.map(_ - arbitrary).total.let: total => arbitrary + total/iterable.size.toDouble

  def variance
    ( using addable:       value is Addable by value,
            equality:      addable.Result =:= value,
            divisible:     value is Divisible by Double,
            equality2:     divisible.Result =:= value,
            subtractable:  value is Subtractable by value,
            multiplicable: subtractable.Result is Multiplicable by subtractable.Result,
            addable2:      multiplicable.Result is Addable by multiplicable.Result,
            zeroic2:       multiplicable.Result is Zeroic,
            equality3:     addable2.Result =:= multiplicable.Result,
            divisible2:    multiplicable.Result is Divisible by Double )
  :   Optional[divisible2.Result] =

    iterable.mean.let: mean =>
      iterable.map(_ - mean).map { value => value*value }.total/iterable.size.toDouble


  def std
    ( using addable:       value is Addable by value,
            equality:      addable.Result =:= value,
            divisible:     value is Divisible by Double,
            equality2:     divisible.Result =:= value,
            divisible2:    value is Divisible by value,
            equality3:     divisible2.Result =:= Double,
            multiplicable: value is Multiplicable by Double,
            equality4:     multiplicable.Result =:= value )
  :   Optional[value] =

    iterable.mean.let: mean0 =>
      val mean: value = mean0
      val divisor: value = iterable.head
      var sum: Double = 0.0
      val mean2: Double = mean/divisor

      for item <- iterable do
        val x: Double = item/divisor
        val y: Double = x - mean2
        sum += y*y

      divisor*math.sqrt(sum/iterable.size.toDouble)


  def product
    ( using unital:        value is Unital,
            multiplicable: value is Multiplicable by value,
            equality:      multiplicable.Result =:= value )
  :   value =

    iterable.foldLeft(unital.one)(multiplicable.multiply)


  transparent inline def each(inline lambda: Ordinal aka "ordinal" ?=> value => Unit): Unit =
    var index: Int = 0

    iterable.iterator.foreach: value =>
      val position: Ordinal aka "ordinal" = index.z.aka["ordinal"]
      lambda(using position)(value)
      index += 1

  // The explicit `Iterable[Tuple]` return type is load-bearing under capture checking: without it
  // the inferred type pickled into the cross-package `export` forwarder carries a malformed capture
  // set and crashes the compiler (#1410). `transparent` still refines the type at each call site.
  transparent inline def annex[right](lambda: value => right): Iterable[Tuple] =
    iterable.map: item =>
      inline scala.compiletime.erasedValue[value] match
        case tuple: Tuple => tuple :* lambda(tuple)
        case other        => (other, lambda(other))


  inline def fuse[state](base: state)(lambda: (state aka "state", value aka "next") ?=> state)
  :   state =

    val iterator: scala.collection.Iterator[value] = iterable.iterator
    var state: state = base

    while iterator.hasNext do state = lambda(using state.aka["state"], iterator.next().aka["next"])

    state


  def sumBy[number: Numeric](lambda: value => number): number =
    var count = number.zero

    iterable.foreach: value => count = number.plus(count, lambda(value))

    count

  inline def all(predicate: value => Boolean): Boolean = iterable.forall(predicate)
  transparent inline def bi: Iterable[(value, value)] = iterable.map: value => (value, value)

  transparent inline def tri: Iterable[(value, value, value)] =
    iterable.map: value => (value, value, value)

  def indexBy[value2](lambda: value => value2)(using value2 is Discernible)
  :   Map[value2, value] =

    // `Map.from`, not a conversion: the conversion route lets the (vacuous, strict-map)
    // `lambda` capture contaminate the result, where `from`'s signature is pure.
    Map.from(iterable.map { value => (lambda(value), value) })

  def longestTrain(predicate: value => Boolean): (Int, Int) =
    longestTrainOf(iterable)(predicate)

extension [self, value](self: self)(using traversable: self is Traversable by value)
  // The one-shot traversal itself, for a consumer that pulls: `list.iterator.next()`.
  def iterator: Iterator[value]^ = traversable.traverse(self)

  def longestTrain(predicate: value => Boolean): (Int, Int) =
    longestTrainOf(traversable.traverse(self).to[List].stdlib)(predicate)

  def mean
    ( using addable:   value is Addable by value,
            equality:  addable.Result =:= value,
            divisible: value is Divisible by Double,
            eqality2:  divisible.Result =:= value )
  :   Optional[value] =

    traversable.traverse(self).to[List].stdlib.mean

  def variance
    ( using addable:       value is Addable by value,
            equality:      addable.Result =:= value,
            divisible:     value is Divisible by Double,
            equality2:     divisible.Result =:= value,
            subtractable:  value is Subtractable by value,
            multiplicable: subtractable.Result is Multiplicable by subtractable.Result,
            addable2:      multiplicable.Result is Addable by multiplicable.Result,
            zeroic2:       multiplicable.Result is Zeroic,
            equality3:     addable2.Result =:= multiplicable.Result,
            divisible2:    multiplicable.Result is Divisible by Double )
  :   Optional[divisible2.Result] =

    traversable.traverse(self).to[List].stdlib.variance

  def std
    ( using addable:       value is Addable by value,
            equality:      addable.Result =:= value,
            divisible:     value is Divisible by Double,
            equality2:     divisible.Result =:= value,
            divisible2:    value is Divisible by value,
            equality3:     divisible2.Result =:= Double,
            multiplicable: value is Multiplicable by Double,
            equality4:     multiplicable.Result =:= value )
  :   Optional[value] =

    traversable.traverse(self).to[List].stdlib.std

private def longestTrainOf[value](iterable: Iterable[value])(predicate: value => Boolean)
:   (Int, Int) =

  @tailrec
  def recur(index: Int, iterable: Iterable[value], bestStart: Int, bestLength: Int, length: Int)
  :   (Int, Int) =

    if iterable.nil then (bestStart, bestLength) else
      if predicate(iterable.head) then
        if length >= bestLength
        then recur(index + 1, iterable.tail, index - length, length + 1, length + 1)
        else recur(index + 1, iterable.tail, bestStart, bestLength, length + 1)
      else
        recur(index + 1, iterable.tail, bestStart, bestLength, 0)

  recur(0, iterable, 0, 0, 0)

extension [element](array: scala.Array[element])
  def snapshot(using ClassTag[element]): Array[element]^{} =
    val newArray = Array.allocate[element](array.length)
    System.arraycopy(array, 0, newArray.raw, 0, array.length)
    Array.freeze(newArray)

  inline def place(value: Array[element]^{}, ordinal: Ordinal = Prim): Unit =
    System.arraycopy
      ( Universal.cast[scala.Array[element]](value), 0, array, ordinal.n0, value.length )

extension [key, value](map: Map[key, value])
  // One entry is changed, and the map copied whole to change it.
  def upsert(key: key, optional: Optional[value] => value)(using Dysasymptotic.LinearEdit)
  :   Map[key, value] =

    map.define(key, optional(map.at(key)))

  // The entries of both, in a table filled in place: one copy of `map`, however many entries
  // `right` has.
  def collate(right: Map[key, value])(merge: (value, value) => value): Map[key, value] =
    val registry = Map.thaw(map)

    right.each: (key, value) => registry(key) = registry.at(key).lay(value)(merge(_, value))

    Map.freeze(registry)

extension [key, value](map: scm.Map[key, value])
  inline def establish(key: key)(evaluate: => value): value = map.getOrElseUpdate(key, evaluate)

extension [key, value](map: Map[key, List[value]])
  def plus(key: key, value: value)(using Dysasymptotic.LinearEdit): Map[key, List[value]] =
    map.define(key, value :: map.at(key).or(Nil))

extension [value](list: List[value])
  def unwind(tail: List[value]): List[value] = list.reverse + tail

// The first name in the series `base`, `base2`, `base3`, ... that `taken` does not reject. The
// suffixes start at 2: an unadorned `base` is the first candidate, so `base1` is never produced.
def unused(base: Text)(taken: Text => Boolean): Text =
  @tailrec
  def recur(n: Int): Text =
    val candidate: Text = (base.s+n.tt.s).tt
    if taken(candidate) then recur(n + 1) else candidate

  if taken(base) then recur(2) else base

extension [element](sequence: List[element])
  def unique: Optional[element] = sequence match
    case element :: Nil => element
    case _              => Unset

  def runs(using element is Discernible): List[List[element]] = runsBy(identity)

  def runsBy[focus: Discernible](lambda: element => focus): List[List[element]] =
    @tailrec
    def recur
      ( current: focus,
        todo:    List[element],
        run:     List[element],
        done:    List[List[element]] )
    :   List[List[element]] =

      todo.absolve match
        case Nil => (run.reverse :: done).reverse

        case head :: tail =>
          val focus = lambda(head)

          if current == focus then recur(current, tail, head :: run, done)
          else recur(focus, tail, List(head), run.reverse :: done)

    sequence.absolve match
      case Nil          => Nil
      case head :: tail => recur(lambda(head), tail, List(head), Nil)

extension (bytes: Data)
  def javaInputStream: ji.InputStream = new ji.ByteArrayInputStream(Array.unsafeJvm(bytes))

extension [value: Segmentable as segmentable](inline value: value)
  inline def segment(interval: Interval): segmentable.Segment = segmentable.segment(value, interval)

// The write-twin of `at`: a copy of the container in which `at(index)` yields `result` —
// positionally for `Ordinal`-indexed containers, by key for maps. Total: an out-of-range
// ordinal returns the container unchanged, and an absent key defines a new entry.
extension [self](value: self)(using definable: self is Definable)
  def define(index: definable.Operand, result: definable.Result): self =
    definable.define(value, index, result)

// Available only on key-addressed containers; see `Omissible`.
extension [self, operand](value: self)(using omissible: self is Omissible by operand)
  def omit(index: operand): self = omissible.omit(value, index)

// The generic positional operations, over any value that can be segmented and counted: one
// definition serves the collections and, through the instances `Textual` extends, every textual
// type — shape-preservingly, since a segment of a styled text keeps its styling. (Moved here
// from gossamer, which retains only the genuinely textual operations.)
extension [value](value: value)
  ( using segmentable: value is Segmentable, countable: value is Countable )

  def before(ordinal: Ordinal): segmentable.Segment = value.segment(Prim till ordinal)
  def upto(ordinal: Ordinal): segmentable.Segment = value.segment(Prim thru ordinal)
  def from(ordinal: Ordinal): segmentable.Segment = value.segment(ordinal thru value.limit)
  def after(ordinal: Ordinal): segmentable.Segment = value.segment((ordinal + 1) till value.limit)

  def keep(count: Int, bidi: Bidi = Bidi.Ltr): segmentable.Segment = bidi match
    case Bidi.Ltr => value.segment(Interval.initial(count))
    case Bidi.Rtl => value.segment(value.limit - count till value.limit)

  def skip(count: Int, bidi: Bidi = Bidi.Ltr): segmentable.Segment = bidi match
    case Bidi.Ltr => value.segment(count.z till value.limit)
    case Bidi.Rtl => value.segment(Prim till value.limit - count)

  def snip(count: Int): (segmentable.Segment, segmentable.Segment) =
    (value.segment(Prim till count.z), value.segment(count.z till value.limit))

  // Everything after the first element. Adapts like `head`: total on a `Populated` receiver,
  // `Optional` otherwise (an empty value has no tail). Generalized here from gossamer (which
  // kept only the genuinely textual operations), so the collections and every textual type
  // answer to the same name.
  transparent inline def tail: Optional[segmentable.Segment] =
    compiletime.summonFrom:
      case _: (`value` <:< Populated) => value.skip(1, Bidi.Ltr)

      case _ =>
        if countable.nil(value) then Unset else value.skip(1, Bidi.Ltr)

// The predicate forms find the boundary of the leading (or trailing) run satisfying the
// predicate by traversal, then rebuild by segmentation — never element-by-element, so styled
// texts stay styled. The typeclass is bound at the extension so the lambda's parameter type is
// known before it elaborates.
extension [value](value: value)
  ( using traversable: value is Traversable,
          segmentable: value is Segmentable,
          countable:   value is Countable )

  def keep(predicate: traversable.Operand => Boolean): segmentable.Segment =
    value.keep(predicate, Bidi.Ltr)

  def keep(predicate: traversable.Operand => Boolean, bidi: Bidi): segmentable.Segment =
    bidi match
    case Bidi.Ltr => value.segment(Interval.initial(leading(predicate)))
    case Bidi.Rtl => value.segment(value.limit - trailing(predicate) till value.limit)

  def skip(predicate: traversable.Operand => Boolean): segmentable.Segment =
    value.skip(predicate, Bidi.Ltr)

  def skip(predicate: traversable.Operand => Boolean, bidi: Bidi): segmentable.Segment =
    bidi match
    case Bidi.Ltr => value.segment(leading(predicate).z till value.limit)
    case Bidi.Rtl => value.segment(Prim till value.limit - trailing(predicate))

  // Everything strictly before (or up to and including) the first element satisfying
  // `predicate`; without a match, everything before (or up to) the last element.
  def before(predicate: traversable.Operand => Boolean): segmentable.Segment =
    value.before(locate(predicate, 0).lay(value.limit - 1)(_.z))

  def upto(predicate: traversable.Operand => Boolean): segmentable.Segment =
    value.upto(locate(predicate, 0).lay(value.limit - 1)(_.z))

  // The two sides of the first element at or after `index` satisfying `predicate`, the
  // element itself starting the right side; `Unset` when nothing matches.
  def snip(predicate: traversable.Operand => Boolean, index: Ordinal = Prim)
  :   Optional[(segmentable.Segment, segmentable.Segment)] =

    locate(predicate, index.n0).let(value.snip(_))

  // The length of the longest leading run satisfying `predicate`.
  private def leading(predicate: traversable.Operand => Boolean): Int =
    traversable.traverse(value).keep(predicate).size

  // The length of the longest trailing run satisfying `predicate`.
  private def trailing(predicate: traversable.Operand => Boolean): Int =
    traversable.traverse(value).fold(0): (count, element) =>
      if predicate(element) then count + 1 else 0

  // The position of the first element at or after `start` satisfying `predicate`.
  private def locate(predicate: traversable.Operand => Boolean, start: Int): Optional[Int] =
    traversable.traverse(value).skip(start).indexed
    . seek { (element, _) => predicate(element) }(Unset):
      (_, index) => start + index

// The lazy shape's `keep` and `skip`: `Chain` deliberately has NO `Segmentable` instance —
// segmentation counts and rebuilds, which would force an unbounded chain — so it cannot use the
// generic forms above. These overloads sit in the same scope as the generic forms, so overload
// resolution prefers them for `Chain` receivers by specificity, and they stay lazy throughout
// (see the primitives in `Chain`'s companion). No `Bidi` parameter: a right-to-left segment of a
// lazy stream has no non-forcing meaning. Do NOT give `Chain` a `Segmentable` instance in
// future: it would make the generic forms applicable to `Chain` receivers too, creating an
// ambiguity with these overloads — and a forcing `segment` besides.

extension (bs: Int)
  def b: Memory = Memory(bs)
  def kib: Memory = Memory(bs*1024L)
  def mib: Memory = Memory(bs*1024L*1024)
  def gib: Memory = Memory(bs*1024L*1024*1024)
  def tib: Memory = Memory(bs*1024L*1024*1024*1024)

extension (bs: Long)
  def b: Memory = Memory(bs)
  def kib: Memory = Memory(bs*1024)
  def mib: Memory = Memory(bs*1024*1024)
  def gib: Memory = Memory(bs*1024*1024*1024)
  def tib: Memory = Memory(bs*1024*1024*1024*1024)

extension (data: Data)
  def bytes: Memory = Memory(data.length)

extension [product <: Product: Mirror.ProductOf](value: product)
  def tuple: product.MirroredElemTypes = Tuple.fromProductTyped(value)

extension (erased tuple: Tuple)
  @unexported
  inline def contains[element]: Boolean = indexOf[element] >= 0
  @unexported
  inline def indexOf[element]: Int = recurIndex[tuple.type, element](0)

  @unexported
  transparent inline def subtypes[supertype]: Tuple = recurSubtypes[tuple.type, supertype, Zero]

  private transparent inline def recurSubtypes[tuple <: Tuple, supertype, done <: Tuple]: Tuple =
    inline scala.compiletime.erasedValue[tuple] match
      case _: Zero => !![Tuple.Reverse[done]]

      case _: (head *: tail) =>
        inline scala.compiletime.erasedValue[head] match
          case _: `supertype`     => recurSubtypes[tail, supertype, head *: done]
          case _                  => recurSubtypes[tail, supertype, done]

  private inline def recurIndex[tuple <: Tuple, element](index: Int): Int =
    inline scala.compiletime.erasedValue[tuple] match
      case _: Zero              => -1
      case _: (element *: tail) => index
      case _: (other *: tail)   => recurIndex[tail, element](index + 1)
