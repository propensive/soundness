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

// The workhorse collection: an immutable singly-linked list of Proscenium's own cells, behind
// an opaque alias. Same design as `Sequence`/`Set`/`Map`: members invisible, API via
// typeclasses, construction and the greppable `stdlib` bridge in the companion, and NO
// `Conversion` to a stdlib supertype. A list is not a standard-library collection: `stdlib`
// copies it into one, and `from` copies one into it.
//
// Pattern support: `case head :: tail =>` matches via the name-based extractor below, which
// allocates no `Option`; `case Nil =>` matches by equality against the
// `Nil` value (not an extractor object), so existing syntax compiles unchanged;
// `case List(a, b)` matches via `unapplySeq`.

// The loops over cells which the companion's primitives are made of.
private[proscenium] object ListCell:
  def length(list: ListCell[Any]): Int =
    var count = 0
    var current = list

    // Terminated by the list's end.
    while !current.isEmpty do
      count += 1
      current = current.tail

    count

  def drop[element](list: ListCell[element], count: Int): ListCell[element] =
    var current = list
    var left = count

    // Terminated by the count or the list's end.
    while left > 0 && !current.isEmpty do
      current = current.tail
      left -= 1

    current

  def at[element](list: ListCell[element], index: Int): element =
    val cell = if index < 0 then ListEnd else drop(list, index)
    if cell.isEmpty then throw new java.lang.IndexOutOfBoundsException(index)
    cell.head

  def last[element](list: ListCell[element]): element =
    var current = list
    if current.isEmpty then throw new java.util.NoSuchElementException("last of Nil")

    // Terminated by the list's end.
    while !current.tail.isEmpty do current = current.tail
    current.head

  def reverse[element](list: ListCell[element]): ListCell[element] =
    var result: ListCell[element] = ListEnd
    var current = list

    // Terminated by the list's end.
    while !current.isEmpty do
      result = ListLink(current.head, result)
      current = current.tail

    result

  // The elements of `list` as an array, in order, with `spare` unused slots after them.
  def array(list: ListCell[Any], spare: Int): scala.Array[Any]^ =
    val array: scala.Array[Any]^ = new scala.Array[Any](length(list) + spare)
    var current = list
    var index = 0

    // Terminated by the list's end.
    while !current.isEmpty do
      array(index) = current.head
      current = current.tail
      index += 1

    array

  // The first `count` slots of `array`, in order, before `tail`.
  def link[element](array: scala.Array[Any]^, count: Int, tail: ListCell[element])
  :   ListCell[element] =

    var result: ListCell[element] = tail
    var index = count - 1

    // Terminated by the index reaching the array's start.
    while index >= 0 do
      result = ListLink(Universal.cast[element](array(index)), result)
      index -= 1

    result

  def concat[element](left: ListCell[element], right: ListCell[element]): ListCell[element] =
    if right.isEmpty then left
    else if left.isEmpty then right
    else
      val array = this.array(left, 0)
      link(array, array.length, right)

  def take[element](list: ListCell[element], count: Int): ListCell[element] =
    if count <= 0 then ListEnd else
      val array = this.array(list, 0)
      if count >= array.length then list else link(array, count, ListEnd)

  def map[element, element2](list: ListCell[element], lambda: element => element2)
  :   ListCell[element2] =

    val array = this.array(list, 0)
    var index = 0

    // Terminated by the array's length.
    while index < array.length do
      array(index) = lambda(Universal.cast[element](array(index)))
      index += 1

    link(array, array.length, ListEnd)

  def updated[element](list: ListCell[element], index: Int, value: element): ListCell[element] =
    val array = this.array(list, 0)
    if index < 0 || index >= array.length then throw new java.lang.IndexOutOfBoundsException(index)
    array(index) = value
    link(array, array.length, ListEnd)

  def from[element](elements: IterableOnce[element]^): ListCell[element] =
    if elements.isInstanceOf[ListView[?]]
    then Universal.cast[ListView[element]](elements).cells
    else copied(elements)

  private def copied[element](elements: IterableOnce[element]^): ListCell[element] =
    val builder: List.Builder[element]^ = new List.Builder[element]()
    val iterator = elements.iterator

    // Terminated by the source's own state.
    while iterator.hasNext do builder.add(iterator.next())
    builder.result()

  def iterator[element](list: ListCell[element]): scala.collection.Iterator[element] =
    new scala.collection.AbstractIterator[element]:
      // [stdlib-boundary] where a standard-library iterator has reached
      @scala.caps.unsafe.untrackedCaptures private var current: ListCell[element] = list
      def hasNext: Boolean = !current.isEmpty

      def next(): element =
        val value = current.head
        current = current.tail
        value

  // The list as the standard library sees a sequence, made in constant time.
  def view[element](list: ListCell[element]): sci.LinearSeq[element] = new ListView[element](list)

  def standard[element](list: ListCell[element]): sci.List[element] =
    val builder = sci.List.newBuilder[element]
    var current = list

    // Terminated by the list's end.
    while !current.isEmpty do
      builder.addOne(current.head)
      current = current.tail

    builder.result()

// A cell of a list: a link, which has a head and the cell which follows it, or the end. It is
// immutable, and a list is built from its last link backwards.
abstract class ListCell[+element] private[proscenium] () extends Universalized, scala.caps.Pure:
  def isEmpty: Boolean
  private[proscenium] def head: element
  private[proscenium] def tail: ListCell[element]

  protected def universallyEqual(that: scala.Any): scala.Boolean = that match
    case that: ListCell[?] =>
      var left: ListCell[Any] = this
      var right: ListCell[Any] = that
      var same = true

      // Terminated by the shorter list's end.
      while same && !left.isEmpty && !right.isEmpty do
        same = Universal.equal(left.head, right.head)
        left = left.tail
        right = right.tail

      same && left.isEmpty && right.isEmpty

    // A standard-library list with the same elements, so that `case Nil` and a comparison
    // written when the two were one representation still hold of one.
    case that: sci.List[?] =>
      var left: ListCell[Any] = this
      var right: sci.List[Any] = that
      var same = true

      // Terminated by the shorter list's end.
      while same && !left.isEmpty && !right.isEmpty do
        same = Universal.equal(left.head, right.head)
        left = left.tail
        right = right.tail

      same && left.isEmpty && right.isEmpty

    case _ =>
      false

  protected def universalHash: scala.Int =
    var hash = 1
    var current: ListCell[Any] = this

    // Terminated by the list's end.
    while !current.isEmpty do
      hash = hash*31 + Universal.hash(current.head)
      current = current.tail

    hash

final class ListLink[+element] private[proscenium]
  ( private[proscenium] val head: element, private[proscenium] val tail: ListCell[element] )
extends ListCell[element]:
  def isEmpty: Boolean = false

object ListEnd extends ListCell[Nothing]:
  def isEmpty: Boolean = true
  private[proscenium] def head: Nothing = throw new java.util.NoSuchElementException("head of Nil")

  private[proscenium] def tail: ListCell[Nothing] =
    throw new java.lang.UnsupportedOperationException("tail of Nil")

// A list as a standard-library sequence: a view of its cells, which copies nothing.
private[proscenium] final class ListView[+element](private[proscenium] val cells: ListCell[element])
extends sci.AbstractSeq[element], sci.LinearSeq[element]:
  override def isEmpty: Boolean = cells.isEmpty
  override def head: element = cells.head
  override def tail: sci.LinearSeq[element] = new ListView[element](cells.tail)
  override def iterator: scala.collection.Iterator[element] = ListCell.iterator(cells)
  override def length: Int = ListCell.length(cells)
  override def knownSize: Int = if cells.isEmpty then 0 else -1

  // Shown as the list it is a view of, to whatever writes a sequence by its class name.
  override protected def className: String = "List"

// The companion is `Pure`: the umbrella forwards it as a `val`, and under capture checking a
// value of a non-pure object type is a tracked capability, so `xs.to(List)` — which passes the
// companion as a factory — would otherwise capture the forwarder and freshen its result.
object List extends scala.caps.Pure:
  // What a list consists of, for a match on one: the empty list, and whatever `::` matches.
  // Under `-Zdeclared-cases` a match with those two cases is known to be complete, and one
  // which leaves a list out is reported with the list it leaves out.
  type Cases[element] = Nil.type | ::.type

  // EXPERIMENT (`proscenium.Written`): a tuple where one of these is expected is one, and
  // `()` is an empty one.
  given written: [element, tuple <: NonEmptyTuple] => inscription.Written.ToList[element, tuple] =
    inscription.Written.ToList()

  given unwritten: inscription.Written.NoList = inscription.Written.NoList()

  // Element by element, in order, by the instance of the elements or of a supertype of them.
  given discernible: [element] => (element: Aggregate.Part[element])
  =>  ( List[element] is Discernible ) =

    new Aggregate.Sequential[List[element]](element)

  // The alias is transparent only here, so the cells and the extractor come through these.
  private[proscenium] def wrap[element](cell: ListCell[element]): List[element] = cell
  private[proscenium] def cell[element](list: List[element]): ListCell[element] = list

  // A standard-library list as one of ours, copied.
  private[proscenium] def of[element](list: sci.List[element]): List[element] =
    ListCell.from(list)

  def apply[element](elements: element*): List[element] = ListCell.from(elements)

  // The branded literal constructors: one fixed-arity overload per arity up to twelve, each
  // returning `& Populated` — the arity of the call *is* the non-emptiness proof. Fixed
  // arities rather than a `(head, tail*)` overload (ambiguous with `(elements*)` at every
  // arity) or a `transparent inline` macro (each expansion is an implicit search under the
  // caller's live type variables, the exact trigger of the mainline `wildApprox` crash,
  // scala/scala3#24824). A thirteen-element literal falls back to the unbranded varargs form;
  // `occupied` recovers the proof there.
  def apply[element](e1: element)
  :   List[element] & Populated =

    populated(ListLink(e1, ListEnd))

  def apply[element](e1: element, e2: element)
  :   List[element] & Populated =

    populated(ListLink(e1, ListLink(e2, ListEnd)))

  def apply[element](e1: element, e2: element, e3: element)
  :   List[element] & Populated =

    populated(ListLink(e1, ListLink(e2, ListLink(e3, ListEnd))))

  def apply[element](e1: element, e2: element, e3: element, e4: element)
  :   List[element] & Populated =

    populated(ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListEnd)))))

  def apply[element](e1: element, e2: element, e3: element, e4: element, e5: element)
  :   List[element] & Populated =

    populated(ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListEnd))))))

  def apply[element](e1: element, e2: element, e3: element, e4: element, e5: element, e6: element)
  :   List[element] & Populated =

    populated
      ( ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListLink(e6,
          ListEnd)))))) )

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element )
  :   List[element] & Populated =

    populated
      ( ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListLink(e6,
          ListLink(e7, ListEnd))))))) )

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element )
  :   List[element] & Populated =

    populated
      ( ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListLink(e6,
          ListLink(e7, ListLink(e8, ListEnd)))))))) )

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element )
  :   List[element] & Populated =

    populated
      ( ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListLink(e6,
          ListLink(e7, ListLink(e8, ListLink(e9, ListEnd))))))))) )

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element )
  :   List[element] & Populated =

    populated
      ( ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListLink(e6,
          ListLink(e7, ListLink(e8, ListLink(e9, ListLink(e10, ListEnd)))))))))) )

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element, e11: element )
  :   List[element] & Populated =

    populated
      ( ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListLink(e6,
          ListLink(e7, ListLink(e8, ListLink(e9, ListLink(e10, ListLink(e11, ListEnd))))))))))) )

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element, e11: element, e12: element )
  :   List[element] & Populated =

    populated
      ( ListLink(e1, ListLink(e2, ListLink(e3, ListLink(e4, ListLink(e5, ListLink(e6,
          ListLink(e7, ListLink(e8, ListLink(e9, ListLink(e10, ListLink(e11,
          ListLink(e12, ListEnd)))))))))))) )

  // The branded cast behind the fixed-arity constructors and `append`/`prepend`: a plain
  // method (not an inlined cast), since inline expansion of a cast inside capturing lambdas
  // crashes the capture checker's boxer; its callers' arity is the non-emptiness proof.
  private def populated[element](list: ListCell[element]): List[element] & Populated =
    Universal.cast[List[element] & Populated](list)

  def empty[element]: List[element] = ListEnd

  def from[element](elements: IterableOnce[element]^): List[element] = ListCell.from(elements)

  // Allocate → mutate → freeze, for a list, as `Map.build` is for a map: the block is lent an
  // exclusive `Builder` to append to, and what it has appended comes back as an ordinary
  // immutable `List`, in the order it arrived —
  //     List.build[Int]: list =>
  //       list.add(8)
  def build[element](lambda: Builder[element]^ => Unit): List[element] =
    val builder: Builder[element]^ = new Builder[element]()
    lambda(builder)
    builder.result()

  // The list while it is being filled. Only an exclusive reference can append to it, and the
  // only one there is belongs to the block `build` runs. It keeps what it is given in an
  // array, and links the cells from the last backwards when it is done.
  final class Builder[element] private[proscenium] () extends scala.caps.Mutable:
    private var items: scala.Array[Any]^ = new scala.Array[Any](8)
    private var count: Int = 0

    def size: Int = count

    update def add(element: element): Unit =
      if count == items.length then
        val larger: scala.Array[Any]^ = new scala.Array[Any](count*2)
        java.lang.System.arraycopy(items, 0, larger, 0, count)
        items = larger

      items(count) = element
      count += 1

    private[proscenium] update def result(): ListCell[element] =
      ListCell.link(items, count, ListEnd)

  // The list itself: a sequence pattern is matched against any collection which can be spread.
  def unapplySeq[element](list: List[element]): Some[List[element]] = Some(list)

  def fill[element](count: Int)(element: => element): List[element] =
    val builder: Builder[element]^ = new Builder[element]()
    var index = 0

    // Terminated by the count.
    while index < count do
      builder.add(element)
      index += 1

    builder.result()

  def tabulate[element](count: Int)(lambda: Int => element): List[element] =
    val builder: Builder[element]^ = new Builder[element]()
    var index = 0

    // Terminated by the count.
    while index < count do
      builder.add(lambda(index))
      index += 1

    builder.result()

  def range(start: Int, end: Int): List[Int] =
    var result: ListCell[Int] = ListEnd
    var index = end - 1

    // Terminated by the index reaching the start.
    while index >= start do
      result = ListLink(index, result)
      index -= 1

    result

  // `.to[List]` support: the stdlib's `Iterable.to` takes a `Factory`, and passing the
  // companion object adapts through this conversion — on `List.type` only, so it cannot
  // expose members of `List` values.
  given factory: [element]
  =>  Conversion[List.type, scala.collection.Factory[element, List[element]]] =
    _ => gathering[element]

  // The standard library's own way to build a collection one element at a time, for a `List`:
  // what a codec's generated code asks for, by the type of the field it is filling.
  given gathering: [element] => scala.collection.Factory[element, List[element]] =
    new scala.collection.Factory[element, List[element]]:
      def fromSpecific(elements: IterableOnce[element]^): List[element] = List.from(elements)

      def newBuilder: scala.collection.mutable.Builder[element, List[element]] =
        sci.List.newBuilder[element].mapResult(of(_))

  // The elements as a standard-library list, which is a copy of them: what a boundary with
  // code that takes one needs. `view` is the list as a sequence, with nothing copied.
  extension [element](list: List[element])
    inline def stdlib: sci.List[element] =
      Universal.cast[sci.List[element]](ListCell.standard(Universal.cast[ListCell[Any]](list)))

  // The list as a standard-library sequence, made in constant time: for a codec, which walks
  // a collection it knows only as one, and for spreading a list into a variadic call.
  extension [element](list: List[element])
    def view: sci.LinearSeq[element] = ListCell.view(list)

  // The primitive operations, for the typeclass instances defined in the libraries above
  // (murmuration, denominative, concordance, symbolism). Within this file the opaque alias
  // is transparent, so these bodies touch the cells with no cast and no bridge, and the
  // instances built on them need none either. Deliberately plain methods, not extensions: the
  // ergonomic, cost-honest surface remains the typeclass-driven one, and nothing here is
  // intended for use at ordinary call sites. Not `inline` (see above).
  def size[element](list: List[element]): Int = ListCell.length(list)
  def nil[element](list: List[element]): Boolean = list.isEmpty
  def head[element](list: List[element]): element = list.head
  def tail[element](list: List[element]): List[element] = list.tail
  def last[element](list: List[element]): element = ListCell.last(list)

  def lead[element](list: List[element]): List[element] =
    if list.isEmpty then throw new java.lang.UnsupportedOperationException("lead of Nil")
    val array = ListCell.array(list, 0)
    ListCell.link(array, array.length - 1, ListEnd)

  def at[element](list: List[element], index: Int): element = ListCell.at(list, index)

  def define[element](list: List[element], index: Int, value: element): List[element] =
    ListCell.updated(list, index, value)

  def has[element](list: List[element], value: element)(using discernible: element is Discernible)
  :   Boolean =

    var current: ListCell[element] = list
    var found = false

    // Terminated by the list's end.
    while !found && !current.isEmpty do
      found = discernible.equal(current.head, value)
      current = current.tail

    found

  def drop[element](list: List[element], count: Int): List[element] = ListCell.drop(list, count)

  // Appending or prepending an element makes the list non-empty, so both brand their result:
  // the construction *is* the proof, as with the literal constructors above.
  def append[element](list: List[element], value: element): List[element] & Populated =
    val array = ListCell.array(list, 1)
    array(array.length - 1) = value
    populated(ListCell.link(array, array.length, ListEnd))

  def prepend[element](list: List[element], value: element): List[element] & Populated =
    populated(ListLink(value, list))

  def concat[element](left: List[element], right: List[element]): List[element] =
    ListCell.concat(left, right)

  // Multiset intersection and difference, in the left operand's order: an element of `right`
  // accounts for at most one equal element of `left`.
  def intersect[element](left: List[element], right: List[element])
    ( using element is Discernible )
  :   List[element] =

    of(Multiset.select(iterator(left), iterator(right), true, sci.List.newBuilder[element]))

  def except[element](left: List[element], right: List[element])(using element is Discernible)
  :   List[element] =

    of(Multiset.select(iterator(left), iterator(right), false, sci.List.newBuilder[element]))

  def invert[element](list: List[element]): List[element] = ListCell.reverse(list)

  def map[element, element2](list: List[element], lambda: element => element2): List[element2] =
    ListCell.map(list, lambda)

  def slice[element](list: List[element], from: Int, until: Int): List[element] =
    val start = if from < 0 then 0 else from
    ListCell.take(ListCell.drop(list, start), until - start)

  def iterator[element](list: List[element]): Iterator[element] = ListCell.iterator(list)

  // Every element in turn, by the list's own walk, with no iterator made.
  def visit[element](list: List[element])(lambda: element => Unit): Unit =
    var current: ListCell[element] = list

    // Terminated by the list's end.
    while !current.isEmpty do
      lambda(current.head)
      current = current.tail

  // For spreading a list into a variadic call (`f(list*)`), as its view, which copies nothing.
  // Subtype-parametric so branded lists (`List[T] & Populated`) splat too.
  given listIsSpreadable: [element, list <: List[element]]
  =>  ( Spreadable[list] { type Out = sci.LinearSeq[element] } ) =
    new Spreadable[list]:
      type Out = sci.LinearSeq[element]
      def spread(value: list): sci.LinearSeq[element] = ListCell.view(value)

// The type a repeated parameter is received as, under proscala's `-Zgatherable-varargs`: the
// body of `def f(xs: T*)` sees `xs` as a `List[T]`, converted once on entry, where the language
// would hand it a stdlib `Seq`. `Gatherable[element]` has no subject to anchor to — its type
// argument is whatever the elements are — so the instance is top-level, where `-Yimports` puts
// it in the scope of every module. Callers are unaffected: a method's signature is still `T*`.
given listGatherable: [element] => (Gatherable[element] { type Out = List[element] }) =
  new Gatherable[element]:
    type Out = List[element]
    def gather(elements: sci.Seq[element]): List[element] = List.from(elements)

val Nil: List[Nothing] = ListEnd

// The cons constructor. The extension is *declared* in usage order — the receiver is the
// HEAD, the left operand at a call site — but because `::` is right-associative, the
// compiler swaps the operands during desugaring: in a typer print the receiver appears
// syntactically as the RIGHT operand, with the parameter sections exchanged, which is easy
// to misread as the extension being on the tail (issue #1809). It cannot be a top-level
// extension (the name would clash with the extractor object), so it rides on a given, whose
// extensions are candidates wherever the given is visible — everywhere, via `-Yimports`.
// Not branded `& Populated` like `List.prepend`: a right-associative chain `a :: b :: c` types
// its right operand first, and `element` cannot be inferred from `List[e] & Populated` there.
given consConstructor: Object with
  extension [element](head: element)
    infix def :: (tail: List[element]): List[element] = List.prepend(tail, head)

// The cons deconstructor: a name-based extractor (no `Option` allocation) for
// `case head :: tail =>` patterns on the opaque alias.
object `::`:
  final class ConsView[element](list: ListCell[element]):
    def isEmpty: Boolean = list.isEmpty
    def get: this.type = this
    def _1: element = list.head
    def _2: List[element] = List.wrap(list.tail)

  def unapply[element](list: List[element]): ConsView[element] = ConsView(List.cell(list))

opaque type List[+element] = ListCell[element]
