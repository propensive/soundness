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

import scala.caps
import scala.collection.immutable as sci

// An immutable indexed sequence, and the mutable one it is frozen from. Neither is a
// standard-library collection: a `Series` is a tree of proscenium's own (`SeriesTree`) behind
// an opaque alias, and a `Sequence` is the same tree, held exclusively and written in place.
// Same design as `List`, `Set` and `Map`: members invisible, API via typeclasses,
// construction and the greppable `stdlib` bridge in the companion, and NO `Conversion` to a
// stdlib supertype.
//
// The tree is a relaxed-radix one, thirty-two wide (see `SeriesNode`), with the elements at
// each end kept outside it: up to thirty-two before it, in `head`, and up to thirty-two after
// it, in `tail`. A series of no more than thirty-two elements is the one array. Reading by
// position, appending, prepending and replacing are what a standard-library `Vector` makes
// them; joining two series, and taking the middle out of one, take time in the height of the
// tree and not in the number of elements. Elements which are primitives are kept unboxed
// (see `Series.Shape`).
//
// The companion is `Pure`: the umbrella forwards it as a `val`, and under capture checking a
// value of a non-pure object type is a tracked capability, so `xs.to(Series)` — which passes the
// companion as a factory — would otherwise capture the forwarder and freshen its result.
object Series extends scala.caps.Pure:
  // Element by element, in order, by the instance of the elements or of a supertype of them.
  given discernible: [element] => (element: Aggregate.Part[element])
  =>  ( Series[element] is Discernible ) =

    new Aggregate.Sequential[Series[element]](element)

  // How the elements of a series are kept: as references, or, for a primitive type, in arrays
  // of that type, with nothing boxed. It is found for the element type where a series is
  // made, as `Map.Shape` is for a map's keys: code which knows its elements only as a type
  // parameter finds the generic one, and makes a series of references, whatever the elements
  // turn out to be. A series is read the same way whichever it is.
  sealed abstract class Shape[element] private[proscenium] (private[proscenium] val kind: Int)
  extends scala.caps.Pure

  object Shape extends scala.caps.Pure:
    private[proscenium] object References extends Shape[Any](Leaf.References)

    def boxed[element]: Shape[element] = Universal.cast[Shape[element]](References)

    val ints: Shape[Int] = new Shape[Int](Leaf.Ints) {}
    val longs: Shape[Long] = new Shape[Long](Leaf.Longs) {}
    val doubles: Shape[Double] = new Shape[Double](Leaf.Doubles) {}
    val floats: Shape[Float] = new Shape[Float](Leaf.Floats) {}
    val shorts: Shape[Short] = new Shape[Short](Leaf.Shorts) {}
    val chars: Shape[Char] = new Shape[Char](Leaf.Chars) {}
    val bytes: Shape[Byte] = new Shape[Byte](Leaf.Bytes) {}
    val booleans: Shape[Boolean] = new Shape[Boolean](Leaf.Booleans) {}

    // One instance for every type, chosen where it is used and once the element type is
    // settled. Eight instances side by side would all fit an element type which is not yet
    // known, as that of `Series.empty` is until its expected type decides it, and the search
    // would call them ambiguous. `Nothing` is asked about first, since it conforms to every
    // primitive type and a series of nothing is only ever widened.
    inline given shape: [element] => Shape[element] = scala.compiletime.summonFrom:
      case _: (`element` <:< Nothing) => boxed[element]
      case _ =>
        inline scala.compiletime.erasedValue[element] match
          case _: Int     => Universal.cast[Shape[element]](ints)
          case _: Long    => Universal.cast[Shape[element]](longs)
          case _: Double  => Universal.cast[Shape[element]](doubles)
          case _: Float   => Universal.cast[Shape[element]](floats)
          case _: Short   => Universal.cast[Shape[element]](shorts)
          case _: Char    => Universal.cast[Shape[element]](chars)
          case _: Byte    => Universal.cast[Shape[element]](bytes)
          case _: Boolean => Universal.cast[Shape[element]](booleans)
          case _          => boxed[element]

  // `of` is a plain method, not `inline`: inline expansion of the cast inside capturing
  // lambdas crashes the capture checker's boxer (boxDeeply assertion).
  private[proscenium] def of[element](tree: SeriesTree[element]): Series[element] = tree
  private[proscenium] def tree[element](series: Series[element]): SeriesTree[element] = series

  def apply[element](elements: element*)(using shape: Shape[element]): Series[element] =
    from(elements)

  // The branded literal constructors; see `List.apply`.
  def apply[element](e1: element)(using shape: Shape[element]): Series[element] & Populated =
    val leaf = Leaf.allocate(shape.kind, 1)
    Leaf.write(leaf, shape.kind, 0, e1)
    populated(SeriesTree.small[element](shape.kind, leaf, 1))

  def apply[element](e1: element, e2: element)(using shape: Shape[element])
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 2)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    populated(SeriesTree.small[element](shape.kind, leaf, 2))

  def apply[element](e1: element, e2: element, e3: element)(using shape: Shape[element])
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 3)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    populated(SeriesTree.small[element](shape.kind, leaf, 3))

  def apply[element](e1: element, e2: element, e3: element, e4: element)
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 4)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    populated(SeriesTree.small[element](shape.kind, leaf, 4))

  def apply[element](e1: element, e2: element, e3: element, e4: element, e5: element)
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 5)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    populated(SeriesTree.small[element](shape.kind, leaf, 5))

  def apply[element](e1: element, e2: element, e3: element, e4: element, e5: element, e6: element)
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 6)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    Leaf.write(leaf, shape.kind, 5, e6)
    populated(SeriesTree.small[element](shape.kind, leaf, 6))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element )
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 7)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    Leaf.write(leaf, shape.kind, 5, e6)
    Leaf.write(leaf, shape.kind, 6, e7)
    populated(SeriesTree.small[element](shape.kind, leaf, 7))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element )
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 8)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    Leaf.write(leaf, shape.kind, 5, e6)
    Leaf.write(leaf, shape.kind, 6, e7)
    Leaf.write(leaf, shape.kind, 7, e8)
    populated(SeriesTree.small[element](shape.kind, leaf, 8))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element )
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 9)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    Leaf.write(leaf, shape.kind, 5, e6)
    Leaf.write(leaf, shape.kind, 6, e7)
    Leaf.write(leaf, shape.kind, 7, e8)
    Leaf.write(leaf, shape.kind, 8, e9)
    populated(SeriesTree.small[element](shape.kind, leaf, 9))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element )
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 10)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    Leaf.write(leaf, shape.kind, 5, e6)
    Leaf.write(leaf, shape.kind, 6, e7)
    Leaf.write(leaf, shape.kind, 7, e8)
    Leaf.write(leaf, shape.kind, 8, e9)
    Leaf.write(leaf, shape.kind, 9, e10)
    populated(SeriesTree.small[element](shape.kind, leaf, 10))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element, e11: element )
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 11)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    Leaf.write(leaf, shape.kind, 5, e6)
    Leaf.write(leaf, shape.kind, 6, e7)
    Leaf.write(leaf, shape.kind, 7, e8)
    Leaf.write(leaf, shape.kind, 8, e9)
    Leaf.write(leaf, shape.kind, 9, e10)
    Leaf.write(leaf, shape.kind, 10, e11)
    populated(SeriesTree.small[element](shape.kind, leaf, 11))

  def apply[element]
    ( e1: element, e2: element, e3: element, e4: element, e5: element, e6: element, e7: element,
      e8: element, e9: element, e10: element, e11: element, e12: element )
    ( using shape: Shape[element] )
  :   Series[element] & Populated =

    val leaf = Leaf.allocate(shape.kind, 12)
    Leaf.write(leaf, shape.kind, 0, e1)
    Leaf.write(leaf, shape.kind, 1, e2)
    Leaf.write(leaf, shape.kind, 2, e3)
    Leaf.write(leaf, shape.kind, 3, e4)
    Leaf.write(leaf, shape.kind, 4, e5)
    Leaf.write(leaf, shape.kind, 5, e6)
    Leaf.write(leaf, shape.kind, 6, e7)
    Leaf.write(leaf, shape.kind, 7, e8)
    Leaf.write(leaf, shape.kind, 8, e9)
    Leaf.write(leaf, shape.kind, 9, e10)
    Leaf.write(leaf, shape.kind, 10, e11)
    Leaf.write(leaf, shape.kind, 11, e12)
    populated(SeriesTree.small[element](shape.kind, leaf, 12))

  // See `List.populated`.
  private def populated[element](tree: SeriesTree[element]): Series[element] & Populated =
    Universal.cast[Series[element] & Populated](tree)

  def empty[element](using shape: Shape[element]): Series[element] =
    SeriesTree.empty[element](shape.kind)

  // A series which is already one, beneath its view, is handed back as it is.
  def from[element](elements: IterableOnce[element]^)(using shape: Shape[element])
  :   Series[element] =

    if elements.isInstanceOf[SeriesView[?]]
    then Universal.cast[SeriesView[element]](elements).tree
    else
      val sequence: Sequence[element]^ = new Sequence[element](shape.kind)
      val iterator = elements.iterator

      // Terminated by the iterator's end.
      while iterator.hasNext do sequence.add(iterator.next())
      sequence.result()

  // The standard library's own way to build a collection one element at a time, for a
  // `Series`: what a codec's generated code asks for, by the type of the field it is filling.
  given gathering: [element] => (shape: Shape[element])
  =>  scala.collection.Factory[element, Series[element]] =
    new scala.collection.Factory[element, Series[element]]:
      def fromSpecific(elements: IterableOnce[element]^): Series[element] = Series.from(elements)

      def newBuilder: scala.collection.mutable.Builder[element, Series[element]] =
        new Gatherer[element](shape.kind)

  // Allocate → mutate → freeze, for a series, as `Map.build` is for a map: the block is lent
  // an exclusive `Sequence` to write, and what it has written comes back as an ordinary
  // immutable `Series` without being copied —
  //     Series.build[Int]: sequence =>
  //       sequence.add(8)
  def build[element](lambda: Sequence[element]^ => Unit)(using shape: Shape[element])
  :   Series[element] =

    val sequence: Sequence[element]^ = new Sequence[element](shape.kind)
    lambda(sequence)
    sequence.result()

  // Freezing consumes the sequence: `consume` retires every writer, so its tree can be the
  // series's as it stands, exactly as `Array.freeze` hands over an array.
  def freeze[element](consume sequence: Sequence[element]^): Series[element] = sequence.result()

  // The opposite of `freeze`, and no more of a copy than it is: a sequence which begins as
  // the series, sharing its tree, and copies each part of it only when it first writes there —
  //     val sequence = Series.thaw(lines)
  //     edits.each { (line, text) => sequence(line) = text }
  //     Series.freeze(sequence)
  def thaw[element](series: Series[element]): Sequence[element]^ =
    val sequence: Sequence[element]^ = new Sequence[element](series.kind)
    sequence.adopt(series)
    sequence

  // Whether every element is kept in an array of its own primitive type, with nothing boxed.
  def unboxed[element](series: Series[element]): Boolean =
    series.kind != Leaf.References && series.kind != Leaf.Mixed

  def unapplySeq[element](series: Series[element]): Some[Series[element]] = Some(series)

  // Deliberately NO `Conversion[Series[e], Seq[e]]`: with `implicitConversions` enabled
  // globally, such a conversion applies at *member selection* too, silently re-exposing the
  // entire partial `Seq` surface (`series.head` would compile again). Vararg splices work
  // directly (`f(series*)`), through `seriesIsSpreadable`; other `Seq`-boundary crossings use
  // the explicit, greppable bridge (`series.stdlib`).

  // The series as a standard-library sequence, made in constant time: a view of it, which
  // copies nothing.
  extension [element](series: Series[element])
    def stdlib: sci.IndexedSeq[element] = new SeriesView[element](series)

  // The primitive operations, for the typeclass instances defined in the libraries above;
  // see `List` for the rationale. Within this file the opaque alias is transparent.
  def size[element](series: Series[element]): Int = series.count
  def nil[element](series: Series[element]): Boolean = series.count == 0

  def head[element](series: Series[element]): element =
    if series.count == 0 then throw new java.util.NoSuchElementException("head of an empty series")
    Universal.cast[element](series.fetch(0))

  def tail[element](series: Series[element]): Series[element] =
    if series.count == 0
    then throw new java.lang.UnsupportedOperationException("tail of an empty series")

    series.slice(1, series.count)

  def last[element](series: Series[element]): element =
    if series.count == 0 then throw new java.util.NoSuchElementException("last of an empty series")
    Universal.cast[element](series.fetch(series.count - 1))

  def lead[element](series: Series[element]): Series[element] =
    if series.count == 0
    then throw new java.lang.UnsupportedOperationException("lead of an empty series")

    series.slice(0, series.count - 1)

  def at[element](series: Series[element], index: Int): element =
    Universal.cast[element](series.fetch(index))

  def define[element](series: Series[element], index: Int, value: element): Series[element] =
    series.revised(index, value)

  def has[element](series: Series[element], value: element)
    ( using discernible: element is Discernible )
  :   Boolean =

    val walk = new SeriesTree.Walk[element](series)
    var found = false

    // Terminated by the series's end.
    while !found && walk.hasNext do found = discernible.equal(walk.next(), value)
    found

  def drop[element](series: Series[element], count: Int): Series[element] =
    series.slice(count, series.count)

  def append[element](series: Series[element], value: element): Series[element] =
    Universal.cast[SeriesTree[element]](series.appended(value))

  def prepend[element](series: Series[element], value: element): Series[element] =
    Universal.cast[SeriesTree[element]](series.prepended(value))

  def concat[element](left: Series[element], right: Series[element]): Series[element] =
    Universal.cast[SeriesTree[element]](left.joined(right))

  // Multiset intersection and difference, in the left operand's order: an element of `right`
  // accounts for at most one equal element of `left`.
  def intersect[element](left: Series[element], right: Series[element])
    ( using element is Discernible )
  :   Series[element] =

    val sequence: Sequence[element]^ = new Sequence[element](left.kind)
    Multiset.sift(iterator(left), iterator(right), true)(sequence.add(_))
    sequence.result()

  def except[element](left: Series[element], right: Series[element])
    ( using element is Discernible )
  :   Series[element] =

    val sequence: Sequence[element]^ = new Sequence[element](left.kind)
    Multiset.sift(iterator(left), iterator(right), false)(sequence.add(_))
    sequence.result()

  def invert[element](series: Series[element]): Series[element] = series.reversed

  def map[element, element2](series: Series[element], lambda: element => element2)
    ( using shape: Shape[element2] )
  :   Series[element2] =

    series.mapped[element2](Universal.cast[Any => Any](lambda), shape.kind)

  def slice[element](series: Series[element], from: Int, until: Int): Series[element] =
    series.slice(from, until)

  def iterator[element](series: Series[element]): Iterator[element] =
    new SeriesTree.Walk[element](series)

  // Every element in turn, by the series's own walk, with no iterator made.
  def visit[element](series: Series[element])(lambda: element => Unit): Unit =
    series.each(Universal.cast[Any => Unit](lambda))

  // For spreading a series into a variadic call (`f(series*)`), as its view, which copies
  // nothing. Subtype-parametric so branded series splat too.
  given seriesIsSpreadable: [element, series <: Series[element]]
  =>  ( Spreadable[series] { type Out = sci.IndexedSeq[element] } ) =
    new Spreadable[series]:
      type Out = sci.IndexedSeq[element]
      def spread(value: series): sci.IndexedSeq[element] = new SeriesView[element](value)

opaque type Series[+element] = SeriesTree[element]

// A series as a standard-library sequence: a view of its tree, which copies nothing.
private[proscenium] final class SeriesView[+element](private[proscenium] val tree: SeriesTree[element])
extends sci.AbstractSeq[element], sci.IndexedSeq[element]:
  def length: Int = tree.count
  def apply(index: Int): element = Universal.cast[element](tree.fetch(index))
  override def iterator: scala.collection.Iterator[element] = new SeriesTree.Walk[element](tree)

  // Shown as the series it is a view of, to whatever writes a sequence by its class name.
  override protected def className: String = "Series"

private[proscenium] object SeriesTree:
  private val empties: scala.Array[SeriesTree[Nothing]]^{} =
    // [construction-fresh] made here, and never written again
    caps.unsafe.unsafeAssumePure:
      val array: scala.Array[SeriesTree[Nothing]]^ = new scala.Array[SeriesTree[Nothing]](10)
      var kind = 0

      // Terminated by the number of kinds.
      while kind < 10 do
        array(kind) = new SeriesTree[Nothing](0, kind, null, 0, null, 0, 0, false, null, 0)
        kind += 1

      array

  def empty[element](kind: Int): SeriesTree[element] = empties(kind)

  // A series of the one leaf.
  def small[element](kind: Int, leaf: AnyRef, length: Int): SeriesTree[element] =
    new SeriesTree[element](length, kind, null, 0, null, 0, 0, false, leaf, length)

  // The elements of a series in order, a leaf at a time.
  final class Walk[+element](tree: SeriesTree[element])
  extends scala.collection.AbstractIterator[element]:
    // [stdlib-boundary] where a standard-library iterator has reached
    @scala.caps.unsafe.untrackedCaptures private var position: Int = 0
    @scala.caps.unsafe.untrackedCaptures private var leaf: AnyRef | Null = null
    @scala.caps.unsafe.untrackedCaptures private var start: Int = 0
    @scala.caps.unsafe.untrackedCaptures private var end: Int = 0
    @scala.caps.unsafe.untrackedCaptures private var found: SeriesNode.Found | Null = null

    def hasNext: Boolean = position < tree.count

    def next(): element =
      if position == end then
        if position >= tree.count then throw new java.util.NoSuchElementException("next")
        load()

      val value = Leaf.read(Universal.cast[AnyRef](leaf), tree.kind, position - start)
      position += 1
      Universal.cast[element](value)

    // Finds the leaf which holds the position.
    private def load(): Unit =
      val inner = position - tree.headLength

      if inner < 0 then
        leaf = tree.head
        start = 0
        end = tree.headLength
      else if inner < tree.treeSize then
        if found == null then
          // [construction-fresh] made here, and written only by this iterator
          found = caps.unsafe.unsafeAssumePure(new SeriesNode.Found())

        // [ownership] the iterator is the only holder of what it found
        val place = Universal.cast[SeriesNode.Found^](found)
        SeriesNode.locate(Universal.cast[AnyRef](tree.root), tree.shift, tree.treeSize, inner, place)
        leaf = place.leaf
        start = tree.headLength + place.start
        end = start + place.length
      else
        leaf = tree.tail
        start = tree.headLength + tree.treeSize
        end = tree.count

// The tree a `Series` is: `count` elements, of which the first `headLength` are in `head`, the
// next `treeSize` in the tree beneath `root`, whose height is a fifth of `shift`, and the last
// `tailLength` in `tail`, which may have room for more. `kind` is the kind of every leaf, or
// says that they differ; `relaxed` is false only if no branch of the tree has sizes.
private[proscenium] final class SeriesTree[+element] private[proscenium]
  ( private[proscenium] val count:      Int,
    private[proscenium] val kind:       Int,
    private[proscenium] val head:       AnyRef | Null,
    private[proscenium] val headLength: Int,
    private[proscenium] val root:       AnyRef | Null,
    private[proscenium] val shift:      Int,
    private[proscenium] val treeSize:   Int,
    private[proscenium] val relaxed:    Boolean,
    private[proscenium] val tail:       AnyRef | Null,
    private[proscenium] val tailLength: Int )
extends Universalized, scala.caps.Pure:

  private[proscenium] def fetch(index: Int): Any =
    val inner = index - headLength

    if inner < 0 then
      if index < 0 then throw new java.lang.IndexOutOfBoundsException(index)
      Leaf.read(Universal.cast[AnyRef](head), kind, index)
    else if inner < treeSize
    then SeriesNode.fetch(Universal.cast[AnyRef](root), shift, relaxed, kind, inner)
    else
      val last = inner - treeSize
      if last >= tailLength then throw new java.lang.IndexOutOfBoundsException(index)
      Leaf.read(Universal.cast[AnyRef](tail), kind, last)

  // The kind of a series of this kind which has been given `value`.
  private def widened(value: Any): Int =
    if Leaf.fits(kind, value) then kind else if count == 0 then Leaf.References else Leaf.Mixed

  private[proscenium] def appended(value: Any): SeriesTree[Any] =
    val next = widened(value)

    if tail == null || tailLength == 0 then
      new SeriesTree[Any]
        ( count + 1, next, head, headLength, root, shift, treeSize, relaxed,
          Leaf.single(next, value), 1 )
    else if tailLength < Leaf.Width then
      new SeriesTree[Any]
        ( count + 1, next, head, headLength, root, shift, treeSize, relaxed,
          Leaf.appended(tail, kind, tailLength, value), tailLength + 1 )
    else
      var height = shift

      val grown =
        if root == null then
          height = 5
          SeriesNode.path(5, tail, null)
        else
          val pushed = SeriesNode.pushLast(root, shift, treeSize, tail, Leaf.Width, null)

          if pushed != null then pushed else
            height = shift + 5

            SeriesNode.pair(root, treeSize, SeriesNode.path(shift, tail, null), Leaf.Width, height)
              ( null )

      new SeriesTree[Any]
        ( count + 1, next, head, headLength, grown, height, treeSize + Leaf.Width,
          relaxed || (treeSize & 31) != 0, Leaf.single(next, value), 1 )

  private[proscenium] def prepended(value: Any): SeriesTree[Any] =
    val next = widened(value)

    if head == null || headLength == 0 then
      new SeriesTree[Any]
        ( count + 1, next, Leaf.single(next, value), 1, root, shift, treeSize, relaxed, tail,
          tailLength )
    else if headLength < Leaf.Width then
      new SeriesTree[Any]
        ( count + 1, next, Leaf.prepended(head, kind, headLength, value), headLength + 1, root,
          shift, treeSize, relaxed, tail, tailLength )
    else
      var height = shift

      val grown =
        if root == null then
          height = 5
          SeriesNode.path(5, head, null)
        else
          val pushed = SeriesNode.pushFirst(root, shift, treeSize, head, Leaf.Width, null)

          if pushed != null then pushed else
            height = shift + 5

            SeriesNode.pair(SeriesNode.path(shift, head, null), Leaf.Width, root, treeSize, height)
              ( null )

      new SeriesTree[Any]
        ( count + 1, next, Leaf.single(next, value), 1, grown, height, treeSize + Leaf.Width,
          relaxed || SeriesNode.ragged(grown, height, treeSize + Leaf.Width), tail, tailLength )

  private[proscenium] def revised(index: Int, value: Any): SeriesTree[element] =
    val inner = index - headLength
    val next = if Leaf.fits(kind, value) then kind else Leaf.Mixed

    if inner < 0 then
      if index < 0 then throw new java.lang.IndexOutOfBoundsException(index)

      new SeriesTree[element]
        ( count, next, Leaf.updated(Universal.cast[AnyRef](head), kind, headLength, index, value),
          headLength, root, shift, treeSize, relaxed, tail, tailLength )
    else if inner < treeSize then
      val revised =
        SeriesNode.revise(Universal.cast[AnyRef](root), shift, treeSize, kind, inner, value, null)

      new SeriesTree[element]
        ( count, next, head, headLength, revised, shift, treeSize, relaxed, tail, tailLength )
    else
      val last = inner - treeSize
      if last >= tailLength then throw new java.lang.IndexOutOfBoundsException(index)

      new SeriesTree[element]
        ( count, next, head, headLength, root, shift, treeSize, relaxed,
          Leaf.updated(Universal.cast[AnyRef](tail), kind, tailLength, last, value), tailLength )

  // The elements from `from` until `until`, or as many of them as there are.
  private[proscenium] def slice(from: Int, until: Int): SeriesTree[element] =
    val low = if from < 0 then 0 else from
    val high = if until > count then count else until

    if low >= high then SeriesTree.empty[element](if kind == Leaf.Mixed then Leaf.References else kind)
    else if low == 0 && high == count then this
    else
      var first: AnyRef | Null = null
      var firstLength = 0
      var last: AnyRef | Null = null
      var lastLength = 0
      var node: AnyRef | Null = null
      var height = 0
      var size = 0

      if low < headLength then
        val end = if high < headLength then high else headLength
        first = Leaf.copy(Universal.cast[AnyRef](head), kind, low, end, 0, 0)
        firstLength = end - low

      val start = headLength + treeSize

      if high > start then
        val begin = if low > start then low - start else 0
        last = Leaf.copy(Universal.cast[AnyRef](tail), kind, begin, high - start, 0, 0)
        lastLength = high - start - begin

      // The part of the tree which is wanted, from `inner` until `outer`.
      var inner = if low > headLength then low - headLength else 0
      var outer = if high - headLength < treeSize then high - headLength else treeSize

      if inner < outer then
        val trunk = Universal.cast[AnyRef](root)
        // [construction-fresh] made here, and written only here
        val found: SeriesNode.Found^ = new SeriesNode.Found()

        if inner > 0 then
          SeriesNode.locate(trunk, shift, treeSize, inner, found)

          if found.start != inner then
            // The leaf is cut: what is wanted of it is the new head.
            val end = if outer < found.start + found.length then outer else found.start + found.length
            first = Leaf.copy(found.leaf, kind, inner - found.start, end - found.start, 0, 0)
            firstLength = end - inner
            inner = end

        if inner < outer && outer < treeSize then
          SeriesNode.locate(trunk, shift, treeSize, outer - 1, found)

          if found.start + found.length != outer then
            // The leaf is cut: what is wanted of it is the new tail.
            last = Leaf.copy(found.leaf, kind, 0, outer - found.start, 0, 0)
            lastLength = outer - found.start
            outer = found.start

        if inner < outer then
          node = trunk
          height = shift
          size = treeSize

          if outer < size then
            node = SeriesNode.keep(Universal.cast[AnyRef](node), height, size, outer, null)
            size = outer

          if inner > 0 then
            node = SeriesNode.drop(Universal.cast[AnyRef](node), height, size, inner, null)
            size -= inner

          // Terminated by a branch with more than one child, or by the branch above the leaves.
          while height > 5 && SeriesNode.arity(Universal.cast[AnyRef](node), height, size) == 1 do
            node = SeriesNode.child(Universal.cast[AnyRef](node), 0)
            height -= 5

      new SeriesTree[element]
        ( high - low, kind, first, firstLength, node, height, size,
          node != null && (relaxed || SeriesNode.ragged(node, height, size)), last, lastLength )

  // The tail as a leaf of exactly its length.
  private def tailLeaf: AnyRef =
    val leaf = Universal.cast[AnyRef](tail)
    if Leaf.length(leaf, kind) == tailLength then leaf else Leaf.copy(leaf, kind, 0, tailLength, 0, 0)

  // This series and then `that`.
  private[proscenium] def joined(that: SeriesTree[Any]): SeriesTree[Any] =
    if that.count == 0 then this
    else if count == 0 then that
    else if that.root == null then
      // A few elements: each is added in place to a sequence which begins as this series.
      val sequence: Sequence[Any]^ = new Sequence[Any](kind)
      sequence.adopt(this)
      val walk = new SeriesTree.Walk[Any](that)

      // Terminated by the end of the series which is added.
      while walk.hasNext do sequence.add(walk.next())
      sequence.result()
    else if root == null then
      var result: SeriesTree[Any] = that
      var index = count - 1

      // Terminated by the first element.
      while index >= 0 do
        result = result.prepended(fetch(index))
        index -= 1

      result
    else
      val both = if kind == that.kind then kind else Leaf.Mixed
      var node: AnyRef = root
      var height = shift
      var size = treeSize

      def attach(right: AnyRef, level: Int, length: Int): Unit =
        val top = if height > level then height + 5 else level + 5
        val merged = SeriesNode.merge(node, height, size, right, level, length, both)
        size += length

        if SeriesNode.arity(merged, top, size) == 1 then
          node = SeriesNode.child(merged, 0)
          height = top - 5
        else
          node = merged
          height = top

      if tailLength > 0 then attach(tailLeaf, 0, tailLength)
      if that.headLength > 0 then attach(Universal.cast[AnyRef](that.head), 0, that.headLength)
      attach(that.root, that.shift, that.treeSize)

      new SeriesTree[Any]
        ( count + that.count, both, head, headLength, node, height, size, true, that.tail,
          that.tailLength )

  private[proscenium] def mapped[element2](lambda: Any => Any, target: Int): SeriesTree[element2] =
    new SeriesTree[element2]
      ( count,
        target,
        if headLength == 0 then null
        else Leaf.mapped(Universal.cast[AnyRef](head), kind, headLength, lambda, target),
        headLength,
        if root == null then null else SeriesNode.map(root, shift, treeSize, kind, lambda, target),
        shift,
        treeSize,
        relaxed,
        if tailLength == 0 then null
        else Leaf.mapped(Universal.cast[AnyRef](tail), kind, tailLength, lambda, target),
        tailLength )

  private[proscenium] def each(lambda: Any => Unit): Unit =
    if headLength > 0 then Leaf.each(Universal.cast[AnyRef](head), kind, headLength, lambda)
    if root != null then SeriesNode.each(root, shift, treeSize, kind, lambda)
    if tailLength > 0 then Leaf.each(Universal.cast[AnyRef](tail), kind, tailLength, lambda)

  private[proscenium] def reversed: SeriesTree[element] =
    val sequence: Sequence[element]^ =
      new Sequence[element](if kind == Leaf.Mixed then Leaf.References else kind)

    var index = count - 1

    // Terminated by the first element.
    while index >= 0 do
      sequence.add(Universal.cast[element](fetch(index)))
      index -= 1

    sequence.result()

  protected def universallyEqual(that: scala.Any): scala.Boolean =
    that.isInstanceOf[SeriesTree[?]] && locally:
      val other = Universal.cast[SeriesTree[Any]](that)

      Universal.eq(this, other) || count == other.count && locally:
        val left = new SeriesTree.Walk[Any](this)
        val right = new SeriesTree.Walk[Any](other)
        var same = true

        // Terminated by the series's end: the two are of one length.
        while same && left.hasNext do same = Universal.equal(left.next(), right.next())
        same

  protected def universalHash: scala.Int =
    val walk = new SeriesTree.Walk[Any](this)
    var hash = 1

    // Terminated by the series's end.
    while walk.hasNext do hash = hash*31 + Universal.hash(walk.next())
    hash

// A sequence which is written in place, as a `Registry` is a map which is: `Sequence[element]()`
// makes one to hold, `Series.build` lends one to its block, `Series.thaw` makes one of a
// series, and `Series.freeze` makes one an ordinary immutable `Series`. None of the three
// copies the elements. It is the growable buffer: `add` puts an element at its end, in
// constant time, and an element is read or replaced by its position as it is in a `Series`.
//
// It is the tree a `Series` is, with a *token* of its own. Each branch it makes carries the
// token, and is written in place for as long as the sequence has it; a branch it began with,
// which belongs to a series, carries another or none, and is copied when it is first written.
// Freezing a sequence, or taking a snapshot of one, gives up the token, and so every branch
// with it: nothing is left which could write what the series now holds.
// A standard-library builder over a `Sequence`, for `Series.gathering`. A builder of the
// standard library's cannot be `Mutable`, so the sequence, which is made here and never seen
// outside, is held as a plain reference.
private[proscenium] final class Gatherer[element](kind: Int)
extends scala.collection.mutable.Builder[element, Series[element]]:
  // [stdlib-boundary] the state of a standard-library builder, which cannot be `Mutable`
  @scala.caps.unsafe.untrackedCaptures
  private var held: AnyRef = fresh()

  // [construction-fresh] the sequence is new, and held by nothing else
  private def fresh(): AnyRef = scala.caps.unsafe.unsafeAssumePure(new Sequence[element](kind))

  // [ownership] the sequence belongs to this builder alone
  private def sequence: Sequence[element]^ = Universal.cast[Sequence[element]^](held)

  def addOne(element: element): this.type =
    sequence.add(element)
    this

  def clear(): Unit = held = fresh()
  def result(): Series[element] = sequence.snapshot()

final class Sequence[element] private[proscenium] (initial: Int) extends scala.caps.Mutable:
  private var token: AnyRef = new java.lang.Object()
  private var count: Int = 0
  private var kind: Int = initial
  private var head: AnyRef | Null = null
  private var headLength: Int = 0
  // Whether the head is a leaf this sequence made, and has shown to nothing since: one which
  // is not may be a series's own, and is copied before it goes into the tree as a leaf the
  // sequence may write.
  private var fresh: Boolean = false
  private var root: AnyRef | Null = null
  private var shift: Int = 0
  private var treeSize: Int = 0
  private var relaxed: Boolean = false
  private var tail: AnyRef | Null = null
  private var tailLength: Int = 0

  def size: Int = count

  // The element at `index`, which is one the sequence has.
  def at(index: Int): element =
    val inner = index - headLength

    Universal.cast[element]:
      if inner < 0 then
        if index < 0 then throw new java.lang.IndexOutOfBoundsException(index)
        Leaf.read(Universal.cast[AnyRef](head), kind, index)
      else if inner < treeSize
      then SeriesNode.fetch(Universal.cast[AnyRef](root), shift, relaxed, kind, inner)
      else
        val last = inner - treeSize
        if last >= tailLength then throw new java.lang.IndexOutOfBoundsException(index)
        Leaf.read(Universal.cast[AnyRef](tail), kind, last)

  // Says that the sequence has been given a value its leaves cannot keep unboxed.
  private update def widen(): Unit = kind = if count == 0 then Leaf.References else Leaf.Mixed

  // Puts `element` after the last.
  update def add(element: element): Unit =
    if tailLength == Leaf.Width then flush()
    var leaf = tail

    if leaf == null then
      if !Leaf.fits(kind, element) then widen()
      leaf = Leaf.allocate(if kind == Leaf.Mixed then Leaf.References else kind, Leaf.Width)
      tail = leaf
    else if !Leaf.fits(Leaf.actual(leaf, kind), element) then
      leaf = Leaf.boxed(leaf, kind, tailLength, 0, Leaf.Width - tailLength)
      tail = leaf
      widen()

    Leaf.write(leaf, kind, tailLength, element)
    tailLength += 1
    count += 1

  // Puts the tail, which is full, into the tree.
  private update def flush(): Unit =
    val leaf = Universal.cast[AnyRef](tail)
    val trunk = root

    if trunk == null then
      root = SeriesNode.path(5, leaf, token)
      shift = 5
    else
      val pushed = SeriesNode.pushLast(trunk, shift, treeSize, leaf, Leaf.Width, token)

      if pushed != null then root = pushed else
        root =
          SeriesNode.pair(trunk, treeSize, SeriesNode.path(shift, leaf, token), Leaf.Width, shift + 5)
            ( token )

        shift += 5

    relaxed = relaxed || (treeSize & 31) != 0
    treeSize += Leaf.Width
    tail = null
    tailLength = 0

  // Puts `element` before the first.
  update def prepend(element: element): Unit =
    val held = head

    if held == null || headLength == 0 then
      if !Leaf.fits(kind, element) then widen()
      head = Leaf.single(kind, element)
      headLength = 1
    else if headLength < Leaf.Width then
      if !Leaf.fits(Leaf.actual(held, kind), element) then widen()
      head = Leaf.prepended(held, kind, headLength, element)
      headLength += 1
    else
      val leaf = if fresh then held else Leaf.copy(held, kind, 0, Leaf.Width, 0, 0)
      val trunk = root

      if trunk == null then
        root = SeriesNode.path(5, leaf, token)
        shift = 5
      else
        val pushed = SeriesNode.pushFirst(trunk, shift, treeSize, leaf, Leaf.Width, token)

        if pushed != null then root = pushed else
          root =
            SeriesNode.pair(SeriesNode.path(shift, leaf, token), Leaf.Width, trunk, treeSize, shift + 5)
              ( token )

          shift += 5

      treeSize += Leaf.Width
      relaxed = relaxed || SeriesNode.ragged(root, shift, treeSize)
      if !Leaf.fits(kind, element) then widen()
      head = Leaf.single(kind, element)
      headLength = 1

    fresh = true
    count += 1

  // Puts `element` in place of the one at `index`, which is one the sequence has.
  update def update(index: Int, element: element): Unit =
    val inner = index - headLength

    if inner < 0 then
      if index < 0 then throw new java.lang.IndexOutOfBoundsException(index)
      val leaf = Universal.cast[AnyRef](head)
      if !Leaf.fits(Leaf.actual(leaf, kind), element) then widen()
      head = Leaf.updated(leaf, kind, headLength, index, element)
      fresh = true
    else if inner < treeSize then
      if !Leaf.fits(kind, element) then widen()

      root =
        SeriesNode.revise(Universal.cast[AnyRef](root), shift, treeSize, kind, inner, element, token)
    else
      val last = inner - treeSize
      if last >= tailLength then throw new java.lang.IndexOutOfBoundsException(index)
      var leaf = Universal.cast[AnyRef](tail)

      if !Leaf.fits(Leaf.actual(leaf, kind), element) then
        leaf = Leaf.boxed(leaf, kind, tailLength, 0, Leaf.Width - tailLength)
        tail = leaf
        widen()

      Leaf.write(leaf, kind, last, element)

  // Takes the last element away, and gives it back: the sequence has one.
  update def pull(): element =
    if count == 0 then throw new java.util.NoSuchElementException("pull from an empty sequence")
    val last = at(count - 1)
    if tailLength > 0 then
      tailLength -= 1
      count -= 1
    else adopt(current().slice(0, count - 1))

    last

  // Puts `element` at `index`, before the element which was there: every later one is one
  // place further on.
  update def insert(index: Int, element: element): Unit =
    if index < 0 || index > count then throw new java.lang.IndexOutOfBoundsException(index)

    if index == count then add(element) else if index == 0 then prepend(element) else
      val whole = current()
      adopt(whole.slice(0, index).appended(element).joined(whole.slice(index, whole.count)))

  // Takes away the element at `index`, and gives it back: every later one is one place back.
  update def remove(index: Int): element =
    if index < 0 || index >= count then throw new java.lang.IndexOutOfBoundsException(index)
    val removed = at(index)
    val whole = current()

    if index == whole.count - 1 then adopt(whole.slice(0, index))
    else if index == 0 then adopt(whole.slice(1, whole.count))
    else adopt(whole.slice(0, index).joined(whole.slice(index + 1, whole.count)))

    removed

  // Keeps the first `size` elements, and no others.
  update def truncate(size: Int): Unit = if size < count then adopt(current().slice(0, size))

  // Empties the sequence, which is then as it was when it was made.
  update def clear(): Unit =
    token = new java.lang.Object()
    count = 0
    kind = initial
    head = null
    headLength = 0
    root = null
    shift = 0
    treeSize = 0
    relaxed = false
    tail = null
    tailLength = 0

  // Every element in turn, in order.
  def each(lambda: element => Unit): Unit =
    val visit = Universal.cast[Any => Unit](lambda)
    val first = head
    val trunk = root
    val last = tail
    if first != null && headLength > 0 then Leaf.each(first, kind, headLength, visit)
    if trunk != null then SeriesNode.each(trunk, shift, treeSize, kind, visit)
    if last != null && tailLength > 0 then Leaf.each(last, kind, tailLength, visit)

  // The elements as they stand, as an immutable series, which later writes to the sequence
  // leave as it was. Nothing is copied but the last few elements: the sequence gives up what
  // it has written so far, and copies a part of it only if it writes there again.
  update def snapshot(): Series[element] =
    val series = result()
    val last = tail
    if last != null then tail = Leaf.copy(last, kind, 0, tailLength, 0, Leaf.Width - tailLength)
    Series.of(series)

  // Begins again as `series`, whose tree is shared, and is copied where it is written.
  private[proscenium] update def adopt(series: SeriesTree[Any]): Unit =
    count = series.count
    kind = series.kind
    head = series.head
    headLength = series.headLength
    fresh = false
    root = series.root
    shift = series.shift
    treeSize = series.treeSize
    relaxed = series.relaxed
    val last = series.tail

    tail =
      if last == null || series.tailLength == 0 then null
      else Leaf.copy(last, kind, 0, series.tailLength, 0, Leaf.Width - series.tailLength)

    tailLength = series.tailLength

  // The sequence as a series, which shares everything it has. The token is given up: no
  // branch is the sequence's after this, so nothing it does can be seen in the series.
  private[proscenium] update def result(): SeriesTree[element] =
    token = new java.lang.Object()
    fresh = false
    current()

  // The sequence as a series which goes no further than the operation which asks for it: the
  // token is kept, and what the sequence has written is still its own.
  private def current(): SeriesTree[element] =
    new SeriesTree[element]
      ( count, kind, head, headLength, root, shift, treeSize, relaxed, tail, tailLength )

object Sequence:
  // A new, empty sequence, to hold and to write.
  def apply[element]()(using shape: Series.Shape[element]): Sequence[element]^ =
    new Sequence[element](shape.kind)
