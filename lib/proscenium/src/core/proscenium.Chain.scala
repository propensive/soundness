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

import scala.annotation.unchecked.uncheckedVariance
import scala.caps.unsafe.untrackedCaptures // [chain-cell] for the memo's fields
import scala.collection.immutable as sci

// The companion is `Pure`: the umbrella forwards it as a `val`, and under capture checking a
// value of a non-pure object type is a tracked capability, so `xs.to(Chain)` — which passes the
// companion as a factory — would otherwise capture the forwarder and freshen its result.
object Chain extends scala.caps.Pure:
  // EXPERIMENT (`proscenium.Written`): a tuple where one of these is expected is one, and
  // `()` is an empty one.
  given written: [element, tuple <: NonEmptyTuple] => inscription.Written.ToChain[element, tuple] =
    inscription.Written.ToChain()

  given unwritten: inscription.Written.NoChain = inscription.Written.NoChain()

  // Element by element, in order, as `List` is; comparing forces both chains as far as they
  // agree, so two infinite chains which agree never finish comparing.
  given discernible: [element] => (element: Aggregate.Part[element])
  =>  ( Chain[element] is Discernible ) =

    new Aggregate.Sequential[Chain[element]](element)

  private val nothing: Chain[Nothing] = new Chain[Nothing]()

  def empty[element]: Chain[element] = nothing

  // A chain whose first cell is whatever `thunk` yields, once it is asked for. The cell keeps
  // the thunk until it has run, which its field's type does not say: the result's does.
  def lazily[element](thunk: () => Chain[element]^): Chain[element]^{thunk} =
    val chain = new Chain[element]()
    // [chain-cell] the cell keeps the thunk, and the result's type says so
    val pure: () -> Chain[element]^ = caps.unsafe.unsafeAssumePure(thunk)
    chain.deferred = Universal.cast[() -> Chain[element]](pure)
    chain

  // An evaluated cell. It keeps `tail` for good, which again only the result's type says.
  def cell[element](head: element, tail: Chain[element]^): Chain[element]^{tail} =
    val chain = new Chain[element]()
    chain.first = head
    // [chain-cell] the cell keeps the tail, and the result's type says so
    chain.rest = caps.unsafe.unsafeAssumePure(tail)
    chain

  // Deliberately NOT the branded literal constructor `List` and `Sequence` have: `Chain` is the
  // streaming collection, and a `Chain` literal is unbranded; prove non-emptiness with
  // `occupied` or a `#::` match where it matters.
  def apply[element](elements: element*): Chain[element] = from(elements)

  // The elements of a standard-library collection, read from its iterator as the chain is
  // evaluated: the chain retains the collection.
  def from[element](elements: IterableOnce[element]^): Chain[element]^{elements} =
    val iterator = elements.iterator

    def recur(): Chain[element]^{iterator} = lazily: () =>
      if iterator.hasNext then cell(iterator.next(), recur()) else empty

    recur()

  // `continually`/`iterate`/`unfold` build (potentially infinite) lazy streams; the generators
  // stay by-name so nothing is evaluated until forced.
  def continually[element](element: => element): Chain[element]^{element} =
    lazily: () => cell(element, continually(element))

  def iterate[element](start: => element)(next: element => element)
  :   Chain[element]^{start, next} =

    lazily: () => iterated(start, next)

  private def iterated[element](head: element, next: element => element)
  :   Chain[element]^{next} =

    cell(head, lazily { () => iterated(next(head), next) })

  def unfold[state, element](init: state)(lambda: state => Option[(element, state)])
  :   Chain[element]^{lambda} =

    lazily: () =>
      lambda(init) match
        case Some((head, next)) => cell(head, unfold(next)(lambda))
        case None               => empty

  def range[element: Integral as integral](start: element, end: element): Chain[element] =
    lazily: () =>
      if integral.gteq(start, end) then empty
      else cell(start, range(integral.plus(start, integral.one), end))

  // The primitive lazy cons: the tail is by-name and stays unforced until demanded.
  def cons[element](head: element, tail: => Chain[element]^): Chain[element]^{tail} =
    cell(head, lazily { () => tail })

  // Defers evaluation of `chain` until the result is forced.
  def defer[element](chain: => Chain[element]^): Chain[element]^{chain} = lazily: () => chain

  // What the `Chain(first, second)` pattern reads a chain through: it evaluates only as many
  // cells as the pattern names.
  final class Elements[element] private[Chain] (chain: Chain[element]):
    def lengthCompare(length: Int): Int = chain.lengthCompare(length)
    def apply(index: Int): element = chain(index)
    def drop(count: Int): sci.Seq[element] = chain.drop(count).toSeq
    def toSeq: sci.Seq[element] = chain.toSeq

  def unapplySeq[element](chain: Chain[element]): Some[Elements[element]] =
    Some(Elements(chain))

  // A value whose elements `bind` can run into a chain: a strict collection, where a chain itself
  // is given to the `bind` which takes one.
  object Spliceable:
    given list: [element] => Spliceable[List[element], element] = list => from(List.iterator(list))

    given sequence: [element] => Spliceable[Sequence[element], element] =
      sequence => from(Sequence.iterator(sequence))

    given iterable: [element] => Spliceable[sci.Iterable[element], element] = from(_)

    given array: [element] => Spliceable[Array[element]^{}, element] =
      array => from(Universal.cast[scala.Array[element]](array).iterator)

  trait Spliceable[-inner, +element] extends scala.caps.Pure:
    def chain(inner: inner): Chain[element]

  // `.to[Chain]` support (see `List`): the conversion is on `Chain.type` only, so it cannot
  // expose members of `Chain` values.
  given factory: [element]
  =>  Conversion[Chain.type, scala.collection.Factory[element, Chain[element]]] =
    _ =>
      new scala.collection.Factory[element, Chain[element]]:
        def fromSpecific(elements: IterableOnce[element]^): Chain[element] =
          Chain.from(elements.iterator.toList)

        def newBuilder: scala.collection.mutable.Builder[element, Chain[element]] =
          sci.List.newBuilder[element].mapResult(Chain.from(_))

  // The greppable bridge to the standard library. A `LazyList` is declared pure, so this is
  // where a chain's captures stop being recorded.
  extension [element](chain: Chain[element]^)
    def stdlib: sci.LazyList[element] = sci.LazyList.from(chain.iterator)

  def size[element](chain: Chain[element]^): Int = chain.length
  def nil[element](chain: Chain[element]^): Boolean = chain.isEmpty
  def head[element](chain: Chain[element]^): element = chain.head
  def tail[element](chain: Chain[element]^): Chain[element]^{chain} = chain.tail
  def last[element](chain: Chain[element]^): element = chain.last
  def lead[element](chain: Chain[element]^): Chain[element]^{chain} = chain.init

  def append[element](chain: Chain[element]^, value: element): Chain[element]^{chain} =
    chain.appended(value)

  def prepend[element](chain: Chain[element]^, value: element): Chain[element]^{chain} =
    cell(value, chain)

  def concat[element](left: Chain[element]^, right: Chain[element]^)
  :   Chain[element]^{left, right} =

    left.lazyAppendedAll(right)

  def intersect[element](left: Chain[element], right: Chain[element])
    ( using element is Discernible, Map.Shape[element, Int] )
  :   Chain[element] =

    selected(left, right, true)

  def except[element](left: Chain[element], right: Chain[element])
    ( using element is Discernible, Map.Shape[element, Int] )
  :   Chain[element] =

    selected(left, right, false)

  // The counts are kept in a shared cell, which the lazy filter may hold: they are made, and
  // `right` read, when the first element of the result is asked for.
  private def selected[element](left: Chain[element], right: Chain[element], common: Boolean)
    ( using element is Discernible, Map.Shape[element, Int] )
  :   Chain[element] =

    lazy val counts: Registry.Shared[element, Int] =
      val cell = Registry.Shared[element, Int]()

      cell: registry =>
        right.foreach: next => registry.put(next, registry.lookup(next, 0) + 1)

      cell

    left.filter: next =>
      counts: registry =>
        val count = registry.lookup(next, 0)
        if count > 0 then registry.put(next, count - 1)
        (count > 0) == common

  def map[element, element2](chain: Chain[element]^, lambda: element => element2)
  :   Chain[element2]^{chain, lambda} =

    chain.map(lambda)

  def iterator[element](chain: Chain[element]^): Iterator[element]^{chain} = chain.iterator

  // For spreading a chain into a variadic call (`f(chain*)`), which evaluates all of it.
  given chainIsSpreadable: [element]
  =>  ( Spreadable[Chain[element]] { type Out = sci.Seq[element] } ) =
    new Spreadable[Chain[element]]:
      type Out = sci.Seq[element]
      def spread(value: Chain[element]): sci.Seq[element] = value.toSeq

// The lazy, potentially-infinite collection. It is not a standard-library collection: a chain
// is a cell of Proscenium's own, which holds either a computation not yet run, or the head it
// yielded and the chain which follows. The standard library's `LazyList` is declared pure, so
// it cannot say what its unevaluated tail retains; a `Chain` can, and every operation which
// defers work says so in its result: `chain.map(lambda)` is a `Chain[element2]^{chain, lambda}`.
// A chain made of pure parts is a pure `Chain[element]`, and is what the typeclasses see.
//
// The distinguishing constraint is LAZINESS: the `#::` cons keeps its tail operand by-name, and
// the `#::` extractor is name-based and non-forcing (matching a head forces only the first
// element, never the tail's contents). A cell is evaluated once, by whichever thread asks first;
// the computation is dropped as soon as it has run, so a chain holds no more than its cells.
//
// The cell's own fields are pure types. What the cell retains is stated instead by the two
// methods which make one, `Chain.lazily` and `Chain.cell`, in their results; they are the only
// places a capability is put into a cell, and each discards it with a hatch for that reason.
//
// A new cell is an evaluated, empty one, and the constructor takes nothing: a parameter which
// may hold a capability becomes part of the type of every chain.
final class Chain[+element] private[proscenium] () extends Universalized:

  // The memo. A chain is a value, and not a `Stateful` capability: evaluating a cell changes
  // nothing which can be observed but the time it takes, so the fields are untracked.
  // [chain-cell] the computation, until it has run
  @untrackedCaptures @volatile
  private var deferred: (() -> Chain[element @uncheckedVariance]) | Null = null

  // [chain-cell] the head it yielded
  @untrackedCaptures private var first: Any = null

  // [chain-cell] the chain which follows
  @untrackedCaptures private var rest: Chain[element @uncheckedVariance] | Null = null

  // [chain-cell] whether the computation is running: how one which asks for itself is found
  @untrackedCaptures private var forcing: Boolean = false

  // Runs the computation, if it has not been run. The fields are written before `deferred` is
  // cleared, which is the volatile write another thread's unsynchronized read waits upon.
  private def force(): Unit =
    if deferred != null then Universal.synchronized(this):
      val thunk = deferred

      if thunk != null then
        if forcing then
          throw java.lang.IllegalStateException("a chain's evaluation depends on its own result")

        forcing = true

        try
          val state = thunk()
          state.force()
          first = state.first
          rest = state.rest
          deferred = null
        finally forcing = false

  // Whether the first cell has been evaluated, without evaluating it.
  def computed: Boolean = deferred == null

  private[proscenium] def isEmpty: Boolean =
    force()
    rest == null

  private[proscenium] def head: element =
    if isEmpty then throw new java.util.NoSuchElementException("head of an empty chain")
    else Universal.cast[element](first)

  private[proscenium] def tail: Chain[element]^{this} =
    if isEmpty then throw new java.lang.UnsupportedOperationException("tail of an empty chain")
    else rest.nn

  // The lazy operations: nothing is evaluated until the result is asked for, so the result
  // retains this chain and the lambda.

  def map[element2](lambda: element => element2): Chain[element2]^{this, lambda} =
    Chain.lazily: () =>
      if isEmpty then Chain.empty else Chain.cell(lambda(head), tail.map(lambda))

  // The longest prefix whose elements all satisfy the predicate, and what follows it. Both are
  // lazy, and the predicate is asked of an element once for each of them which is evaluated.
  def span(predicate: element => Boolean)
  :   (Chain[element]^{this, predicate}, Chain[element]^{this, predicate}) =

    (takeWhile(predicate), dropWhile(predicate))

  // What a `for` comprehension's guard is written as. It is lazy, as `filter` is.
  def withFilter(predicate: element => Boolean): Chain[element]^{this, predicate} =
    filter(predicate)

  // Each element's own chain, one after another. A chain is asked for only when the one before
  // it is spent; the result retains whatever those chains do, which is what the lambda does.
  def bind[element2](lambda: element => Chain[element2]^): Chain[element2]^{this, lambda} =
    def splice(inner: Chain[element2]^{lambda}, outer: Chain[element]^{this})
    :   Chain[element2]^{this, lambda} =

      Chain.lazily: () =>
        var spliced: Chain[element2]^{lambda} = inner
        var rest: Chain[element]^{this} = outer

        while spliced.isEmpty && !rest.isEmpty do
          spliced = lambda(rest.head)
          rest = rest.tail

        if spliced.isEmpty then Chain.empty
        else Chain.cell(spliced.head, splice(spliced.tail, rest))

    splice(Chain.empty, this)

  // Each element's own run of elements, where a run is a strict collection: anything
  // `Chain.Spliceable`.
  def bind[inner, element2](lambda: element => inner)
    ( using spliceable: Chain.Spliceable[inner, element2] )
  :   Chain[element2]^{this, lambda} =

    bind[element2]: element => spliceable.chain(lambda(element))

  // The elements of a chain of collections, one collection after another, lazily.
  def flat[element2](using spliceable: Chain.Spliceable[element, element2])
  :   Chain[element2]^{this} =

    bind[element2]: element => spliceable.chain(element)

  // The same operations, under the name a `for` comprehension is written as.
  def flatMap[element2](lambda: element => Chain[element2]^): Chain[element2]^{this, lambda} =
    bind[element2](lambda)

  def flatMap[inner, element2](lambda: element => inner)
    ( using spliceable: Chain.Spliceable[inner, element2] )
  :   Chain[element2]^{this, lambda} =

    bind[element2]: element => spliceable.chain(lambda(element))

  // The whole chain, evaluated, which does not finish on an infinite one. A cell drops its
  // computation as soon as it has run, so a chain all of whose cells have run retains nothing,
  // whatever it retained before: this is how a chain which holds a capability is used up while
  // the capability is live, and then kept.
  def strict: Chain[element] =
    var current: Chain[element]^{this} = this
    while !current.isEmpty do current = current.tail

    // [chain-cell] every cell has run, by the loop above, and none holds a computation now
    scala.caps.unsafe.unsafeAssumePure(this)

  // Whether there is nothing in the chain, which evaluates its first cell and no more.
  def nil: Boolean = isEmpty

  def filter(predicate: element => Boolean): Chain[element]^{this, predicate} =
    Chain.lazily: () =>
      var current: Chain[element]^{this} = this
      while !current.isEmpty && !predicate(current.head) do current = current.tail

      if current.isEmpty then Chain.empty
      else Chain.cell(current.head, current.tail.filter(predicate))

  private[proscenium] def take(count: Int): Chain[element]^{this} =
    if count <= 0 then Chain.empty else Chain.lazily: () =>
      if isEmpty then Chain.empty else Chain.cell(head, tail.take(count - 1))

  private[proscenium] def takeWhile(predicate: element => Boolean)
  :   Chain[element]^{this, predicate} =

    Chain.lazily: () =>
      if isEmpty || !predicate(head) then Chain.empty
      else Chain.cell(head, tail.takeWhile(predicate))

  private[proscenium] def drop(count: Int): Chain[element]^{this} =
    if count <= 0 then this else Chain.lazily: () =>
      var current: Chain[element]^{this} = this
      var todo = count

      while todo > 0 && !current.isEmpty do
        current = current.tail
        todo -= 1

      current

  private[proscenium] def dropWhile(predicate: element => Boolean)
  :   Chain[element]^{this, predicate} =

    Chain.lazily: () =>
      var current: Chain[element]^{this} = this
      while !current.isEmpty && predicate(current.head) do current = current.tail
      current

  private[proscenium] def lazyAppendedAll[element2 >: element](suffix: => Chain[element2]^)
  :   Chain[element2]^{this, suffix} =

    Chain.lazily: () =>
      if isEmpty then suffix else Chain.cell(head, tail.lazyAppendedAll(suffix))

  private[proscenium] def appended[element2 >: element](value: element2): Chain[element2]^{this} =
    lazyAppendedAll(Chain.cell(value, Chain.empty))

  // All but the last element, lazily: a cell is yielded once the one after it is known to exist.
  private[proscenium] def init: Chain[element]^{this} =
    Chain.lazily: () =>
      if isEmpty then throw new java.lang.UnsupportedOperationException("init of an empty chain")
      else if tail.isEmpty then Chain.empty
      else Chain.cell(head, tail.init)

  // The operations which evaluate the whole chain, and do not finish on an infinite one.

  private[proscenium] def foreach[result](lambda: element => result): Unit =
    var current: Chain[element]^{this} = this

    while !current.isEmpty do
      lambda(current.head)
      current = current.tail

  private[proscenium] def length: Int =
    var current: Chain[element]^{this} = this
    var count = 0

    while !current.isEmpty do
      count += 1
      current = current.tail

    count

  private[proscenium] def last: element =
    if isEmpty then throw new java.util.NoSuchElementException("last of an empty chain")

    var current: Chain[element]^{this} = this
    while !current.tail.isEmpty do current = current.tail
    current.head

  // An iterator which evaluates one cell for each element asked of it.
  private[proscenium] def iterator: scala.collection.Iterator[element]^{this} =
    new scala.collection.AbstractIterator[element]:
      // [stdlib-boundary] where a standard-library iterator has reached
      @untrackedCaptures private var current: Chain[element]^{Chain.this} = Chain.this
      def hasNext: Boolean = !current.isEmpty

      def next(): element =
        val value = current.head
        current = current.tail
        value

  // For the `Chain(first, second)` pattern, which asks these of what `unapplySeq` returns.
  private[proscenium] def lengthCompare(length: Int): Int =
    var current: Chain[element]^{this} = this
    var count = 0

    while count <= length && !current.isEmpty do
      count += 1
      current = current.tail

    count - length

  private[proscenium] def apply(index: Int): element = drop(index).head
  private[proscenium] def toSeq: sci.Seq[element] = iterator.toList

  // Element by element, in order, evaluating both chains as far as they agree.
  protected def universallyEqual(that: scala.Any): scala.Boolean = that match
    case that: Chain[?] =>
      var left: Chain[Any]^{this} = this
      var right: Chain[Any] = that
      var same = true

      while same && !left.isEmpty && !right.isEmpty do
        same = Universal.equal(left.head, right.head)
        left = left.tail
        right = right.tail

      same && left.isEmpty && right.isEmpty

    case _ =>
      false

  protected def universalHash: scala.Int =
    var hash = 1
    foreach: value => hash = hash*31 + Universal.hash(value)
    hash

// The lazy cons operator: `head #:: tail` keeps `tail` by-name (unforced).
given lazyCons: Object with
  extension [element](head: element)
    infix def #:: (tail: => Chain[element]^): Chain[element]^{tail} = Chain.cons(head, tail)

// A prefix of a chain, or the chain without one, lazily.
given chainSegments: Object with
  extension [element](chain: Chain[element]^)
    def keep(count: Int): Chain[element]^{chain} = chain.take(count)

    def keep(predicate: element => Boolean): Chain[element]^{chain, predicate} =
      chain.takeWhile(predicate)

    def skip(count: Int): Chain[element]^{chain} = chain.drop(count)

    def skip(predicate: element => Boolean): Chain[element]^{chain, predicate} =
      chain.dropWhile(predicate)

extension [element](prefix: Chain[element]^)
  infix def #::: [element2 >: element](suffix: => Chain[element2]^)
  :   Chain[element2]^{prefix, suffix} =

    prefix.lazyAppendedAll(suffix)

// The non-forcing lazy-cons deconstructor: a name-based extractor for `case head #:: tail =>`.
// `isEmpty`/`_1` evaluate only the first cell; `_2` is the tail, none of which is evaluated.
object `#::`:
  // The view names what the chain retains as a parameter, so that the tail of a chain which
  // retains nothing is one which retains nothing.
  final class ConsView[element, retained^](chain: Chain[element]^{retained}):
    def isEmpty: Boolean = chain.isEmpty
    def get: this.type = this
    def _1: element = chain.head
    def _2: Chain[element]^{retained} = chain.tail

  def unapply[element, retained^](chain: Chain[element]^{retained})
  :   ConsView[element, retained]^{retained} =

    ConsView(chain)
