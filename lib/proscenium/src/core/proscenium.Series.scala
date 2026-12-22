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

    series.rest

  def last[element](series: Series[element]): element =
    if series.count == 0 then throw new java.util.NoSuchElementException("last of an empty series")
    Universal.cast[element](series.fetch(series.count - 1))

  def lead[element](series: Series[element]): Series[element] =
    if series.count == 0
    then throw new java.lang.UnsupportedOperationException("lead of an empty series")

    series.most

  // Chosen where it is called, by the element type: a primitive one is read from its array
  // unboxed, and any other, or one known only as a type parameter, as a reference.
  inline def at[element](series: Series[element], index: Int): element =
    inline scala.compiletime.erasedValue[element] match
      case _: Int =>
        Universal.cast[element]:
          if strict(series) then int(series, index) else looseInt(series, index)

      case _: Long =>
        Universal.cast[element]:
          if strict(series) then long(series, index) else looseLong(series, index)

      case _: Double =>
        Universal.cast[element]:
          if strict(series) then double(series, index) else looseDouble(series, index)

      case _: Float =>
        Universal.cast[element]:
          if strict(series) then float(series, index) else looseFloat(series, index)

      case _: Short =>
        Universal.cast[element]:
          if strict(series) then short(series, index) else looseShort(series, index)

      case _: Char =>
        Universal.cast[element]:
          if strict(series) then char(series, index) else looseChar(series, index)

      case _: Byte =>
        Universal.cast[element]:
          if strict(series) then byte(series, index) else looseByte(series, index)

      case _: Boolean =>
        Universal.cast[element]:
          if strict(series) then boolean(series, index) else looseBoolean(series, index)

      case _ =>
        Universal.cast[element]:
          if plain(series) then refer(series, index)
          else if strict(series) then stray(series, index)
          else if referential(series) then looseRefer(series, index)
          else looseStray(series, index)

  // The same read where the series is known only as a type parameter's bound, which an
  // inline method of an opaque type's companion cannot be given.
  def read[element](series: Series[element], index: Int): element =
    Universal.cast[element](series.fetch(index))

  def referential[element](series: Series[element]): Boolean = series.kind == Leaf.References
  def refer[element](series: Series[element], index: Int): Any = series.refer(index)
  def stray[element](series: Series[element], index: Int): Any = series.stray(index)

  // Whether a series is read as a strict tree is, and the reads of one which is not.
  def strict[element](series: Series[element]): Boolean = series.strict
  def plain[element](series: Series[element]): Boolean = series.plain
  def looseRefer[element](series: Series[element], index: Int): Any = series.looseRefer(index)
  def looseStray[element](series: Series[element], index: Int): Any = series.looseStray(index)

  def int[element](series: Series[element], index: Int): Int = series.int(index)
  def long[element](series: Series[element], index: Int): Long = series.long(index)
  def double[element](series: Series[element], index: Int): Double = series.double(index)
  def float[element](series: Series[element], index: Int): Float = series.float(index)
  def short[element](series: Series[element], index: Int): Short = series.short(index)
  def char[element](series: Series[element], index: Int): Char = series.char(index)
  def byte[element](series: Series[element], index: Int): Byte = series.byte(index)
  def boolean[element](series: Series[element], index: Int): Boolean = series.boolean(index)

  def looseInt[element](series: Series[element], index: Int): Int =
    series.looseInt(index)

  def looseLong[element](series: Series[element], index: Int): Long =
    series.looseLong(index)

  def looseDouble[element](series: Series[element], index: Int): Double =
    series.looseDouble(index)

  def looseFloat[element](series: Series[element], index: Int): Float =
    series.looseFloat(index)

  def looseShort[element](series: Series[element], index: Int): Short =
    series.looseShort(index)

  def looseChar[element](series: Series[element], index: Int): Char =
    series.looseChar(index)

  def looseByte[element](series: Series[element], index: Int): Byte =
    series.looseByte(index)

  def looseBoolean[element](series: Series[element], index: Int): Boolean =
    series.looseBoolean(index)

  def define[element](series: Series[element], index: Int, value: element): Series[element] =
    series.revised(index, value)

  def has[element](series: Series[element], value: element)
    ( using discernible: element is Discernible )
  :   Boolean =

    // An instance which agrees with `==` is not asked: the leaves are searched as they are,
    // and those of primitives with nothing boxed.
    if discernible.native then series.holds(value) else
      val walk = SeriesTree.walk[element](series)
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
    SeriesTree.walk[element](series)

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
  override def iterator: scala.collection.Iterator[element] = SeriesTree.walk[element](tree)

  // Shown as the series it is a view of, to whatever writes a sequence by its class name.
  override protected def className: String = "Series"

private[proscenium] object SeriesTree:
  // The bit of a series's packed word which says that its tree is relaxed; the height is
  // below it.
  inline val Loose = 256

  // The bits of the word which hold the kind; and what is added to the word of a series
  // whose head is a place longer, and begins a place sooner.
  inline val Kinds = 0xf000
  inline val Fronted = (1 << 22) - (1 << 16)

  // From the lowest bit: the height, in eight; whether the tree is relaxed, in one; the kind,
  // in four from the twelfth; where the head begins in its leaf, in six from the sixteenth;
  // and the length of the head, in what is left, so that it is read with a shift alone.
  def word(height: Int, loose: Boolean, leaves: Int, headFrom: Int, headCount: Int): Int =
    height | (if loose then Loose else 0) | (leaves << 12) | (headFrom << 16) | (headCount << 22)

  // How far an array which is the last leaf of some series, or the first, has been taken up
  // by them. The array is made with room to spare, and a series which adds an element at
  // that end takes the next place if no other has, and writes it there; one which finds the
  // place taken copies the leaf, as it would have had to anyway.
  final class Claim(initial: Int) extends java.util.concurrent.atomic.AtomicInteger(initial)

  // How many unused places a leaf of `length` elements is copied with, when one is added to
  // it: enough to double it, since a series which is added to once is often added to again,
  // and no more than fill the leaf.
  def room(length: Int): Int =
    val wanted = if length < 3 then 3 else length + 1
    if length + wanted > Leaf.Width then Leaf.Width - length else wanted

  private val empties: scala.Array[SeriesTree[Nothing]]^{} =
    // [construction-fresh] made here, and never written again
    caps.unsafe.unsafeAssumePure:
      val array: scala.Array[SeriesTree[Nothing]]^ = new scala.Array[SeriesTree[Nothing]](10)
      var kind = 0

      // Terminated by the number of kinds.
      while kind < 10 do
        array(kind) = new SeriesTree[Nothing](0, kind, null, 0, 0, null, 0, 0, 0, false, null, 0)
        kind += 1

      array

  def empty[element](kind: Int): SeriesTree[element] = empties(kind)

  // A series of the one leaf.
  def small[element](kind: Int, leaf: AnyRef, length: Int): SeriesTree[element] =
    new SeriesTree[element](length, kind, null, 0, 0, null, 0, 0, 0, false, leaf, length)

  // The leaf of `tree` which holds the element at `position`, put in `found` with the place
  // of that element in the leaf as its start, and the place after the leaf's last as its
  // length.
  def place(tree: SeriesTree[Any], position: Int, found: SeriesNode.Found^): Unit =
    val inner = position - tree.headLength

    if inner < 0 then
      found.leaf = Universal.cast[AnyRef](tree.head)
      found.start = tree.headStart + position
      found.length = tree.headStart + tree.headLength
    else if inner < tree.treeSize then
      val trunk = Universal.cast[AnyRef](tree.root)

      if !tree.relaxed then
        found.leaf = SeriesNode.leaf(trunk, tree.shift, inner + tree.offset)
        found.start = inner & 31
        found.length = Leaf.Width
      else
        SeriesNode.locate(trunk, tree.shift, tree.treeSize, inner, found)
        val start = inner - found.start
        found.start = start
    else
      found.leaf = Universal.cast[AnyRef](tree.tail)
      found.start = inner - tree.treeSize + tree.tailFrom
      found.length = tree.tailEnd

  // The elements of a series in order, a leaf at a time: an iterator, and, for what reads a
  // run of elements at once, the leaf it has reached (`leaf`), where in it the next element
  // is (`at`), and how many of its elements are still to come (`run`).
  //
  // A series of one leaf, which most are, is ready to be read as soon as the iterator is
  // made. `next` chooses between a leaf of references and any other by a value which never
  // changes, so the loop which calls it is compiled as two, each with one kind of read.
  //
  // It is made where it is asked for, with no method between: the loop which reads it can
  // keep it off the heap only if making it is compiled into that loop.
  inline def walk[element](tree: SeriesTree[element]): Walk[element] = new Walk[element](tree)

  final class Walk[+element](tree: SeriesTree[element])
  extends scala.collection.AbstractIterator[element]:
    private val flat: Boolean = tree.treeSize == 0 && tree.headLength == 0
    private val kind: Int = tree.kind
    // [stdlib-boundary] where a standard-library iterator has reached: its leaf,
    @scala.caps.unsafe.untrackedCaptures private var held: AnyRef | Null =
      if flat then tree.tail else null

    // [stdlib-boundary] its place in that leaf, and the end of the leaf,
    @scala.caps.unsafe.untrackedCaptures private var index: Int = if flat then tree.tailFrom else 0
    @scala.caps.unsafe.untrackedCaptures private var limit: Int = if flat then tree.tailEnd else 0
    // [stdlib-boundary] and how many elements lie beyond the leaf.
    @scala.caps.unsafe.untrackedCaptures private var beyond: Int = if flat then 0 else tree.count
    // [construction-fresh] made here, and written only for this iterator
    private val found: AnyRef = caps.unsafe.unsafeAssumePure(new SeriesNode.Found())

    def hasNext: Boolean = index < limit || beyond > 0

    // How many elements are still to come.
    def left: Int = beyond + limit - index

    // How many of them are in the leaf which has been reached: more than none, unless there
    // are none to come at all.
    def run: Int =
      if index == limit && beyond > 0 then load()
      limit - index

    def leaf: AnyRef = Universal.cast[AnyRef](held)
    def at: Int = index

    // Passes over `count` elements of the leaf which has been reached.
    def advance(count: Int): Unit = index += count

    // Finds the leaf which holds the next element. It is written into each method which
    // needs it, and the search is a call which is not given the iterator: an iterator which
    // is passed to nothing can be kept in registers by the loop which reads it.
    private inline def load(): Unit =
      if beyond <= 0 then throw new java.util.NoSuchElementException("next")

      // [ownership] the iterator is the only holder of what it found
      val place = Universal.cast[SeriesNode.Found^](found)
      SeriesTree.place(tree, tree.count - beyond, place)
      held = place.leaf
      index = place.start
      limit = place.length
      beyond -= limit - index

    def next(): element =
      if index == limit then load()
      val at = index
      index = at + 1

      Universal.cast[element]:
        if kind == Leaf.References then Universal.cast[Leaf.Slots](held)(at)
        else Leaf.read(Universal.cast[AnyRef](held), kind, at)

// The tree a `Series` is: `count` elements, of which the first `headLength` are in `head`,
// from its place `headStart`; the next `treeSize` in the tree beneath `root`, whose height is
// a fifth of `shift`; and the last `tailLength` in `tail`, from its first place. `kind` is the
// kind of every leaf, or says that they differ.
//
// A series of one leaf has that leaf as its tail, and it alone may begin elsewhere than at
// the first place of its array, at `tailFrom`: so a short series which was added to at its
// start, or is a part of another, is still read as a tail is, which is the first thing a read
// looks for.
//
// A tree which is not `relaxed` has no branch with sizes, and only full leaves: its elements
// are those from the position `offset` of the tree, and it has nothing before them. A tree
// which is `relaxed` may have branches which say how many elements their children hold, and
// begins at its beginning.
//
// One is made by every change to a series, so it is kept small: forty-eight bytes. What a
// read needs is held as it is needed, which is where the tail begins and how far a position
// in the series is from its position in the tree; and the small numbers are in one word.
private[proscenium] final class SeriesTree[+element] private[proscenium]
  ( private[proscenium] val count: Int,
    private val meta:              Int,
    private val tailStart:         Int,
    private val bias:              Int,
    private[proscenium] val head:  AnyRef | Null,
    private[proscenium] val root:  AnyRef | Null,
    private[proscenium] val tail:  AnyRef | Null,
    private[proscenium] val back:  SeriesTree.Claim | Null,
    private[proscenium] val front: SeriesTree.Claim | Null )
extends Universalized, scala.caps.Pure:

  // A series as it is described: its fields are worked out from the description. `meta` is
  // the small numbers in one word; `tailStart` is the position in the series of the element
  // in the first place of the tail's array, which is less than none for a series of one leaf
  // which begins further on in it; and `bias` is what is added to a position in the series
  // to give the position in the tree.
  def this
    ( count:     Int,
      leaves:    Int,
      head:      AnyRef | Null,
      headFrom:  Int,
      headCount: Int,
      root:      AnyRef | Null,
      height:    Int,
      origin:    Int,
      treeCount: Int,
      loose:     Boolean,
      tail:      AnyRef | Null,
      tailCount: Int,
      back:      SeriesTree.Claim | Null = null,
      front:     SeriesTree.Claim | Null = null ) =

    this
      ( count, SeriesTree.word(height, loose, leaves, headFrom, headCount), headCount + treeCount,
        origin - headCount, head, root, tail, back, front )

  // The same series but for the kind of its leaves.
  private def kinded(leaves: Int): Int = (meta & ~SeriesTree.Kinds) | (leaves << 12)

  private[proscenium] def shift: Int = meta & 255
  private[proscenium] def relaxed: Boolean = (meta & SeriesTree.Loose) != 0
  private[proscenium] def strict: Boolean = (meta & SeriesTree.Loose) == 0

  // Whether the tree is strict and its leaves are all of references, as most are.
  private[proscenium] def plain: Boolean = (meta & (SeriesTree.Loose | SeriesTree.Kinds)) == 0
  private[proscenium] def kind: Int = (meta >>> 12) & 15
  private[proscenium] def headStart: Int = (meta >>> 16) & 63
  private[proscenium] def headLength: Int = meta >>> 22
  private[proscenium] def offset: Int = bias + headLength
  private[proscenium] def treeSize: Int = (if tailStart < 0 then 0 else tailStart) - headLength
  private[proscenium] def tailLength: Int = if tailStart < 0 then count else count - tailStart

  // The place in its array of the first element of the tail, and the place after its last.
  private[proscenium] def tailFrom: Int = if tailStart < 0 then -tailStart else 0
  private[proscenium] def tailEnd: Int = count - tailStart

  // Whether the series is no more than its tail.
  private def lone: Boolean = tailStart <= 0

  // The leaf which holds `index`, and the place in it, given to `read`. It is expanded for
  // a read of any kind and for each primitive type, so that code which knows its elements to
  // be primitive reads them from their array with nothing boxed; and each of those twice,
  // for a tree which is strict and for one which is `loose`.
  //
  // Three things decide its shape, since a read is compiled into the loop which calls it.
  // It must be small, or it is not compiled in at all. No path in it may call a method,
  // however seldom the path is taken: a method called where it is seldom reached is left as
  // a call there, and a loop with a call in it runs slower on the paths beside the call. And
  // a strict tree must not be read by code which could read a relaxed one: that looks for a
  // table of sizes at each branch, which is not beside the branch's children in memory, and
  // goes down the tree by a loop, which a loop that reads many elements is compiled around
  // less well. So a caller chooses between the two where the call is inlined, as `Series.at`
  // does, and a strict tree of up to three levels, which holds a million elements, is read
  // by a path written out for its height.
  private inline def reach[result](index: Int, inline loose: Boolean)
    ( inline read: (AnyRef, Int) => result )
  :   result =

    if index < 0 || index >= count then throw new java.lang.IndexOutOfBoundsException(index)
    // The tail is looked for first: a series of no more than a leaf is nothing else.
    var at = index - tailStart
    var leaf: AnyRef | Null = null

    if at >= 0 then leaf = tail else
      val word = meta

      if index < (word >>> 22) then
        leaf = head
        at = index + ((word >>> 16) & 63)
      else
        var node = Universal.cast[AnyRef](root)
        var level = word & 255
        at = index + bias

        inline if loose then
          // Terminated by the level of the leaves. A branch with no table of sizes is full
          // before its last child, and its child is found by the position alone.
          while level > 0 do
            val table = SeriesNode.table(node)
            var slot = at >>> level

            if table == null then at -= slot << level else
              // Terminated by the child which holds the position: a child holds no more than a
              // full one does, so it is this one or a later one.
              while table(slot) <= at do slot += 1
              if slot > 0 then at -= table(slot - 1)

            node = SeriesNode.below(node, slot)
            level -= 5

          leaf = node
        else
          if level == 5 then leaf = SeriesNode.below(node, at >>> 5)
          else if level == 10 then
            leaf = SeriesNode.below(SeriesNode.below(node, at >>> 10), (at >>> 5) & 31)
          else if level == 15 then
            leaf =
              SeriesNode.below
                ( SeriesNode.below(SeriesNode.below(node, at >>> 15), (at >>> 10) & 31),
                  (at >>> 5) & 31 )
          else
            // Terminated by the level of the leaves.
            while level > 0 do
              node = SeriesNode.below(node, (at >>> level) & 31)
              level -= 5

            leaf = node

          at = at & 31

    read(Universal.cast[AnyRef](leaf), at)

  // A read of any kind is one of two methods, and not one with a test in it. Reading an
  // unboxed element as a value of any type makes a box for it, and a loop which may do that
  // is compiled to spill what it holds around the allocation, whichever kind of series it
  // goes on to meet. So the series of references, which is most of them, has a read with no
  // box in it, and a caller which chooses between the two where it is inlined, as `Series.at`
  // does, is compiled with only the one it has ever needed.
  def refer(index: Int): Any = reach(index, false)(Universal.cast[Leaf.Slots](_)(_))
  def stray(index: Int): Any = reach(index, false)(Leaf.read(_, kind, _))
  def looseRefer(index: Int): Any = reach(index, true)(Universal.cast[Leaf.Slots](_)(_))
  def looseStray(index: Int): Any = reach(index, true)(Leaf.read(_, kind, _))

  private[proscenium] def fetch(index: Int): Any =
    if plain then refer(index)
    else if strict then stray(index)
    else if kind == Leaf.References then looseRefer(index)
    else looseStray(index)

  // The element at a place of a leaf whose elements are statically of a primitive type. A
  // series made where its elements were known keeps them in arrays of that type, and is read
  // from them. One made where they were not holds them boxed, and one put together from
  // both has leaves of each sort: so the leaf is read by its class. The value is taken out
  // of a box, if it is in one, and never put into one, so no path here allocates or calls.
  private inline def ints(leaf: AnyRef, at: Int): Int =
    if leaf.isInstanceOf[scala.Array[Int]] then Universal.cast[scala.Array[Int]](leaf)(at)
    else Universal.cast[java.lang.Integer](Universal.cast[Leaf.Slots](leaf)(at)).intValue

  private inline def longs(leaf: AnyRef, at: Int): Long =
    if leaf.isInstanceOf[scala.Array[Long]] then Universal.cast[scala.Array[Long]](leaf)(at)
    else Universal.cast[java.lang.Long](Universal.cast[Leaf.Slots](leaf)(at)).longValue

  private inline def doubles(leaf: AnyRef, at: Int): Double =
    if leaf.isInstanceOf[scala.Array[Double]] then Universal.cast[scala.Array[Double]](leaf)(at)
    else Universal.cast[java.lang.Double](Universal.cast[Leaf.Slots](leaf)(at)).doubleValue

  private inline def floats(leaf: AnyRef, at: Int): Float =
    if leaf.isInstanceOf[scala.Array[Float]] then Universal.cast[scala.Array[Float]](leaf)(at)
    else Universal.cast[java.lang.Float](Universal.cast[Leaf.Slots](leaf)(at)).floatValue

  private inline def shorts(leaf: AnyRef, at: Int): Short =
    if leaf.isInstanceOf[scala.Array[Short]] then Universal.cast[scala.Array[Short]](leaf)(at)
    else Universal.cast[java.lang.Short](Universal.cast[Leaf.Slots](leaf)(at)).shortValue

  private inline def chars(leaf: AnyRef, at: Int): Char =
    if leaf.isInstanceOf[scala.Array[Char]] then Universal.cast[scala.Array[Char]](leaf)(at)
    else Universal.cast[java.lang.Character](Universal.cast[Leaf.Slots](leaf)(at)).charValue

  private inline def bytes(leaf: AnyRef, at: Int): Byte =
    if leaf.isInstanceOf[scala.Array[Byte]] then Universal.cast[scala.Array[Byte]](leaf)(at)
    else Universal.cast[java.lang.Byte](Universal.cast[Leaf.Slots](leaf)(at)).byteValue

  private inline def booleans(leaf: AnyRef, at: Int): Boolean =
    if leaf.isInstanceOf[scala.Array[Boolean]] then Universal.cast[scala.Array[Boolean]](leaf)(at)
    else Universal.cast[java.lang.Boolean](Universal.cast[Leaf.Slots](leaf)(at)).booleanValue

  def int(index: Int): Int = reach(index, false)(ints(_, _))
  def looseInt(index: Int): Int = reach(index, true)(ints(_, _))
  def long(index: Int): Long = reach(index, false)(longs(_, _))
  def looseLong(index: Int): Long = reach(index, true)(longs(_, _))
  def double(index: Int): Double = reach(index, false)(doubles(_, _))
  def looseDouble(index: Int): Double = reach(index, true)(doubles(_, _))
  def float(index: Int): Float = reach(index, false)(floats(_, _))
  def looseFloat(index: Int): Float = reach(index, true)(floats(_, _))
  def short(index: Int): Short = reach(index, false)(shorts(_, _))
  def looseShort(index: Int): Short = reach(index, true)(shorts(_, _))
  def char(index: Int): Char = reach(index, false)(chars(_, _))
  def looseChar(index: Int): Char = reach(index, true)(chars(_, _))
  def byte(index: Int): Byte = reach(index, false)(bytes(_, _))
  def looseByte(index: Int): Byte = reach(index, true)(bytes(_, _))
  def boolean(index: Int): Boolean = reach(index, false)(booleans(_, _))
  def looseBoolean(index: Int): Boolean = reach(index, true)(booleans(_, _))

  // The kind of a series of this kind which has been given `value`.
  private def widened(value: Any): Int =
    if Leaf.fits(kind, value) then kind else if count == 0 then Leaf.References else Leaf.Mixed

  private[proscenium] def appended(value: Any): SeriesTree[Any] =
    val next = widened(value)
    val last = tail
    val length = tailLength

    if last == null || length == 0 then
      new SeriesTree[Any]
        ( count + 1, next, head, headStart, headLength, root, shift, offset, treeSize, relaxed,
          Leaf.single(next, value), 1 )
    else if length < Leaf.Width then
      val claim = back
      val end = count - tailStart

      // The place after the last is free in this array, and no other series made from it has
      // taken it: it is written where it is. A series which holds the array reads it only as
      // far as its own length, so none sees the write, and the new series, whose fields are
      // final, is published with it.
      if claim != null && next == kind && kind != Leaf.Mixed
        && Leaf.length(last, kind) > end && claim.compareAndSet(end, end + 1)
      then
        Leaf.write(last, kind, end, value)

        new SeriesTree[Any](count + 1, meta, tailStart, bias, head, root, last, claim, front)
      else
        val room = SeriesTree.room(length)

        if tailStart > 0 then
          new SeriesTree[Any]
            ( count + 1, kinded(next), tailStart, bias, head, root,
              Leaf.appended(last, kind, length, value, room), new SeriesTree.Claim(length + 1),
              front )
        else if tailStart == 0 then
          new SeriesTree[Any]
            ( count + 1, kinded(next), 0, bias, head, root,
              Leaf.appended(last, kind, length, value, room), new SeriesTree.Claim(length + 1),
              null )
        else
          // The one leaf does not begin at the first place of its array, so it has been added
          // to at its start: as many of the unused places before it are kept as there is room
          // for, since it may be added to there again.
          val spare = Leaf.Width - length - room
          val before = if -tailStart < spare then -tailStart else spare

          new SeriesTree[Any]
            ( count + 1, kinded(next), -before, bias, head, root,
              Leaf.extended(last, kind, -tailStart, length, before, room, before + length, value),
              new SeriesTree.Claim(before + length + 1),
              if before > 0 then new SeriesTree.Claim(before) else null )
    else
      // The tail is full: it is an array of thirty-two, and becomes a leaf of the tree.
      val trunk = root
      var node: AnyRef | Null = null
      var height = shift
      var start = offset

      if trunk == null then
        node = SeriesNode.path(5, last, null)
        height = 5
        start = 0
      else if relaxed then
        val pushed = SeriesNode.pushLast(trunk, shift, treeSize, last, Leaf.Width, null)

        if pushed != null then node = pushed else
          height = shift + 5

          node =
            SeriesNode.pair(trunk, treeSize, SeriesNode.path(shift, last, null), Leaf.Width, height)
              ( null )
      else
        val end = offset + treeSize

        if (end >>> shift) < Leaf.Width then node = SeriesNode.place(trunk, shift, end, last, null)
        else if offset >= (1 << shift) then
          // There is room before the first child of the root: its children are moved back
          // into half of it.
          val moved = ((offset >>> shift) + 1) >>> 1
          start = offset - (moved << shift)

          node =
            SeriesNode.place
              ( SeriesNode.shifted(trunk, shift, -moved, null), shift, start + treeSize, last, null )
        else
          height = shift + 5
          node = SeriesNode.above(trunk, SeriesNode.path(shift, last, null), null)

      new SeriesTree[Any]
        ( count + 1, next, head, headStart, headLength, node, height, start,
          treeSize + Leaf.Width, relaxed, Leaf.single(next, value), 1, null,
          if lone then null else front )

  private[proscenium] def prepended(value: Any): SeriesTree[Any] =
    val next = widened(value)
    val first = head
    val only = tail

    if count == 0 then SeriesTree.small[Any](next, Leaf.single(next, value), 1)
    else if tailStart <= 0 && count < Leaf.Width && only != null then
      // The series is one leaf, which is not full, and stays one: an element which is put
      // before the first is still in the tail, where a read looks first.
      val from = -tailStart
      val claim = front

      // As `appended` does at the other end: the place before the first is free, and is taken.
      if claim != null && next == kind && kind != Leaf.Mixed && from > 0
        && claim.compareAndSet(from, from - 1)
      then
        Leaf.write(only, kind, from - 1, value)

        new SeriesTree[Any](count + 1, meta, tailStart + 1, bias, head, root, only, back, claim)
      else
        val room = SeriesTree.room(count)
        val free = if back == null then 0 else Leaf.length(only, kind) - from - count
        val spare = Leaf.Width - count - room
        val after = if free < spare then free else spare

        // The unused places after the last are kept, as far as there is room for them, since
        // the series may be added to there again.
        if after <= 0 then
          new SeriesTree[Any]
            ( count + 1, kinded(next), 1 - room, bias, head, root,
              Leaf.prepended(only, kind, from, count, value, room), null,
              new SeriesTree.Claim(room - 1) )
        else
          new SeriesTree[Any]
            ( count + 1, kinded(next), 1 - room, bias, head, root,
              Leaf.extended(only, kind, from, count, room, after, room - 1, value),
              new SeriesTree.Claim(room + count), new SeriesTree.Claim(room - 1) )
    else if first == null || headLength == 0 then
      new SeriesTree[Any]
        ( count + 1, next, Leaf.single(next, value), 0, 1, root, shift, offset, treeSize, relaxed,
          tail, tailLength )
    else if headLength < Leaf.Width then
      val claim = front

      // As `appended` does at the other end: the place before the first is free, and is taken.
      if claim != null && next == kind && kind != Leaf.Mixed && headStart > 0
        && claim.compareAndSet(headStart, headStart - 1)
      then
        Leaf.write(first, kind, headStart - 1, value)

        new SeriesTree[Any]
          ( count + 1, meta + SeriesTree.Fronted, tailStart + 1, bias - 1, first, root, tail, back,
            claim )
      else
        val room = SeriesTree.room(headLength)

        new SeriesTree[Any]
          ( count + 1, next, Leaf.prepended(first, kind, headStart, headLength, value, room),
            room - 1, headLength + 1, root, shift, offset, treeSize, relaxed, tail, tailLength,
            back, new SeriesTree.Claim(room - 1) )
    else
      // The head is full: it is an array of thirty-two, and becomes a leaf of the tree.
      val trunk = root
      var node: AnyRef | Null = null
      var height = shift
      var start = offset

      if trunk == null then
        node = SeriesNode.path(5, first, null)
        height = 5
        start = 0
      else if relaxed then
        val pushed = SeriesNode.pushFirst(trunk, shift, treeSize, first, Leaf.Width, null)

        if pushed != null then node = pushed else
          height = shift + 5

          node =
            SeriesNode.pair(SeriesNode.path(shift, first, null), Leaf.Width, trunk, treeSize, height)
              ( null )
      else if offset >= Leaf.Width then
        start = offset - Leaf.Width
        node = SeriesNode.place(trunk, shift, start, first, null)
      else
        val used = ((treeSize - 1) >>> shift) + 1

        if used < Leaf.Width then
          // There is room after the last child of the root: its children are moved on into
          // half of it.
          val moved = (Leaf.Width + 1 - used) >>> 1
          start = (moved << shift) - Leaf.Width

          node =
            SeriesNode.place(SeriesNode.shifted(trunk, shift, moved, null), shift, start, first, null)
        else
          height = shift + 5
          start = (1 << height) - Leaf.Width
          node = SeriesNode.place(SeriesNode.above(null, trunk, null), height, start, first, null)

      new SeriesTree[Any]
        ( count + 1, next, Leaf.single(next, value), 0, 1, node, height, start,
          treeSize + Leaf.Width, relaxed, tail, tailLength, back, null )

  private[proscenium] def revised(index: Int, value: Any): SeriesTree[element] =
    val inner = index - headLength
    val next = if Leaf.fits(kind, value) then kind else Leaf.Mixed

    if inner < 0 then
      if index < 0 then throw new java.lang.IndexOutOfBoundsException(index)

      new SeriesTree[element]
        ( count, next,
          Leaf.updated(Universal.cast[AnyRef](head), kind, headStart, headLength, index, value), 0,
          headLength, root, shift, offset, treeSize, relaxed, tail, tailLength, back )
    else if inner < treeSize then
      val revised =
        SeriesNode.revise
          ( Universal.cast[AnyRef](root), shift, offset + treeSize, kind, offset + inner, value, null )

      new SeriesTree[element]
        ( count, kinded(next), tailStart, bias, head, revised, tail, back, front )
    else
      val last = inner - treeSize
      if last >= tailLength then throw new java.lang.IndexOutOfBoundsException(index)

      new SeriesTree[element]
        ( count, kinded(next), if tailStart < 0 then 0 else tailStart, bias, head, root,
          Leaf.updated(Universal.cast[AnyRef](tail), kind, tailFrom, tailLength, last, value), null,
          if lone then null else front )

  // All but the first element, of which there is one.
  private[proscenium] def rest: SeriesTree[element] =
    // The head begins one place on, which is what adding to its start does, undone.
    if headLength > 1 then
      new SeriesTree[element]
        ( count - 1, meta - SeriesTree.Fronted, tailStart - 1, bias + 1, head, root, tail, back,
          front )
    else slice(1, count)

  // All but the last element, of which there is one.
  private[proscenium] def most: SeriesTree[element] =
    if tailLength > 1
    then new SeriesTree[element](count - 1, meta, tailStart, bias, head, root, tail, back, front)
    else slice(0, count - 1)

  // The elements from `from` until `until`, or as many of them as there are. No element is
  // copied: a leaf which is cut is kept as it is, as the head or the tail of what is left,
  // with a note of the part of it which is wanted.
  private[proscenium] def slice(from: Int, until: Int): SeriesTree[element] =
    val low = if from < 0 then 0 else from
    val high = if until > count then count else until

    if low >= high then SeriesTree.empty[element](if kind == Leaf.Mixed then Leaf.References else kind)
    else if low == 0 && high == count then this
    else if lone then
      // A part of the one leaf is the same array, begun and ended elsewhere.
      new SeriesTree[element](high - low, meta, tailStart - low, bias, head, root, tail, back, front)
    else
      var first: AnyRef | Null = null
      var firstStart = 0
      var firstLength = 0
      var last: AnyRef | Null = null
      var lastLength = 0
      var node: AnyRef | Null = null
      var height = 0
      var start = 0
      var size = 0
      var loose = false

      if low < headLength then
        first = head
        firstStart = headStart + low
        firstLength = (if high < headLength then high else headLength) - low

      val treeEnd = headLength + treeSize

      if high > treeEnd then
        val begin = if low > treeEnd then low - treeEnd else 0

        if begin == 0 then
          last = tail
          lastLength = high - treeEnd
        else
          // Nothing is wanted but a part of the tail, which does not begin at its beginning:
          // a head may begin anywhere.
          first = tail
          firstStart = begin
          firstLength = high - treeEnd - begin

      // The part of the tree which is wanted, from `inner` until `outer`.
      var inner = if low > headLength then low - headLength else 0
      var outer = if high - headLength < treeSize then high - headLength else treeSize

      if inner < outer then
        val trunk = Universal.cast[AnyRef](root)

        if relaxed then
          // [construction-fresh] made here, and written only here
          val found: SeriesNode.Found^ = new SeriesNode.Found()

          if inner > 0 then
            SeriesNode.locate(trunk, shift, treeSize, inner, found)

            if found.start != inner then
              // The leaf is cut: what is wanted of it is the new head.
              val end = if outer < found.start + found.length then outer else found.start + found.length
              first = found.leaf
              firstStart = inner - found.start
              firstLength = end - inner
              inner = end

          if inner < outer && outer < treeSize then
            SeriesNode.locate(trunk, shift, treeSize, outer - 1, found)

            if found.start + found.length != outer then
              // The leaf is cut: what is wanted of it is the new tail.
              last = found.leaf
              lastLength = outer - found.start
              outer = found.start

          if inner < outer then
            node = trunk
            height = shift
            size = treeSize
            loose = true

            if outer < size then
              node = SeriesNode.keep(Universal.cast[AnyRef](node), height, size, outer, null)
              size = outer

            if inner > 0 then
              node = SeriesNode.drop(Universal.cast[AnyRef](node), height, size, inner, null)
              size -= inner

            // Terminated by a branch with more than one child, or by the branch above the
            // leaves.
            while height > 5 && SeriesNode.arity(Universal.cast[AnyRef](node), height, size) == 1 do
              node = SeriesNode.child(Universal.cast[AnyRef](node), 0)
              height -= 5
        else
          if (inner & 31) != 0 then
            // The leaf is cut: what is wanted of it is the new head.
            val whole = (inner | 31) + 1
            val end = if outer < whole then outer else whole
            first = SeriesNode.leaf(trunk, shift, offset + inner)
            firstStart = inner & 31
            firstLength = end - inner
            inner = end

          if inner < outer && (outer & 31) != 0 then
            // The leaf is cut: what is wanted of it is the new tail.
            last = SeriesNode.leaf(trunk, shift, offset + outer - 1)
            lastLength = outer & 31
            outer = outer & ~31

          if inner < outer then
            node = trunk
            height = shift
            start = offset + inner
            size = outer - inner

            if outer < treeSize then
              node =
                SeriesNode.keep
                  ( Universal.cast[AnyRef](node), height, offset + treeSize, offset + outer, null )

            if inner > 0 then node = SeriesNode.trim(Universal.cast[AnyRef](node), height, start)

            // Terminated by a branch whose elements are in more than one child, or by the
            // branch above the leaves.
            while height > 5 && (start >>> height) == ((start + size - 1) >>> height) do
              val slot = start >>> height
              node = SeriesNode.child(Universal.cast[AnyRef](node), slot)
              start -= slot << height
              height -= 5

      if node == null && last == null then
        // Nothing is left but a part of one leaf, which is the tail of the series it makes.
        new SeriesTree[element]
          ( high - low, SeriesTree.word(0, false, kind, 0, 0), -firstStart, 0, null, null, first,
            null, null )
      else
        new SeriesTree[element]
          ( high - low, kind, first, firstStart, firstLength, node, height, start, size, loose,
            last, lastLength )

  // The tail as a leaf of exactly its length.
  private def tailLeaf: AnyRef =
    val leaf = Universal.cast[AnyRef](tail)
    if Leaf.length(leaf, kind) == tailLength then leaf else Leaf.range(leaf, kind, tailFrom, tailEnd)

  // The head as a leaf of exactly its length.
  private def headLeaf: AnyRef =
    val leaf = Universal.cast[AnyRef](head)

    if headStart == 0 && Leaf.length(leaf, kind) == headLength then leaf
    else Leaf.range(leaf, kind, headStart, headStart + headLength)

  // The tree as one which begins at its beginning, as one which is joined to another must.
  private def settled: AnyRef =
    val trunk = Universal.cast[AnyRef](root)
    if offset == 0 then trunk else SeriesNode.compact(trunk, shift, offset, offset + treeSize)

  // This series and then `that`.
  private[proscenium] def joined(that: SeriesTree[Any]): SeriesTree[Any] =
    if that.count == 0 then this
    else if count == 0 then that
    else if root == null && that.root == null && headLength == 0 && that.headLength == 0
      && kind == that.kind && kind != Leaf.Mixed
    then
      // Two leaves of one kind and no more. If they fit one leaf, that is the series; if the
      // first is full, it is the one leaf of a tree, and the second is the tail as it
      // stands; and if not, it is filled from the second, whose remainder is the tail.
      if count + that.count <= Leaf.Width then
        val leaf =
          Leaf.spaced(Universal.cast[AnyRef](tail), kind, tailFrom, tailLength, 0, that.count, false)

        Leaf.move(Universal.cast[AnyRef](that.tail), that.tailFrom, leaf, tailLength, that.count)
        SeriesTree.small[Any](kind, leaf, count + that.count)
      else if tailLength == Leaf.Width then
        new SeriesTree[Any]
          ( count + that.count, kind, null, 0, 0, SeriesNode.path(5, tailLeaf, null), 5, 0,
            Leaf.Width, false, if that.tailFrom == 0 then that.tail else that.tailLeaf,
            that.tailLength )
      else
        val taken = Leaf.Width - tailLength
        val theirs = that.tailFrom

        val leaf =
          Leaf.spaced(Universal.cast[AnyRef](tail), kind, tailFrom, tailLength, 0, taken, false)

        val other = Universal.cast[AnyRef](that.tail)
        Leaf.move(other, theirs, leaf, tailLength, taken)

        new SeriesTree[Any]
          ( count + that.count, kind, null, 0, 0, SeriesNode.path(5, leaf, null), 5, 0,
            Leaf.Width, false, Leaf.range(other, kind, theirs + taken, theirs + that.count),
            that.count - taken )
    else if that.root == null then
      // A few elements: each is added in place to a sequence which begins as this series.
      val sequence: Sequence[Any]^ = new Sequence[Any](kind)
      sequence.adopt(this)
      val walk = SeriesTree.walk[Any](that)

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
      var node: AnyRef = settled
      var height = shift
      var size = treeSize

      // A leaf is put after the last, as the tail of a series is.
      def push(leaf: AnyRef, length: Int): Unit =
        val pushed = SeriesNode.pushLast(node, height, size, leaf, length, null)

        if pushed != null then node = pushed else
          node = SeriesNode.pair(node, size, SeriesNode.path(height, leaf, null), length, height + 5)(null)
          height += 5

        size += length

      if tailLength > 0 then push(tailLeaf, tailLength)
      if that.headLength > 0 then push(that.headLeaf, that.headLength)
      val top = if height > that.shift then height + 5 else that.shift + 5
      val merged = SeriesNode.merge(node, height, size, that.settled, that.shift, that.treeSize, both)
      size += that.treeSize

      if SeriesNode.arity(merged, top, size) == 1 then
        node = SeriesNode.child(merged, 0)
        height = top - 5
      else
        node = merged
        height = top

      new SeriesTree[Any]
        ( count + that.count, both, head, headStart, headLength, node, height, 0, size, true,
          that.tail, that.tailLength )

  private[proscenium] def mapped[element2](lambda: Any => Any, target: Int): SeriesTree[element2] =
    val trunk = root

    new SeriesTree[element2]
      ( count,
        target,
        if headLength == 0 then null
        else Leaf.mapped(Universal.cast[AnyRef](head), kind, headStart, headLength, lambda, target),
        0,
        headLength,
        if trunk == null then null
        else SeriesNode.map(trunk, shift, offset, offset + treeSize, kind, lambda, target),
        shift,
        offset,
        treeSize,
        relaxed,
        if tailLength == 0 then null
        else Leaf.mapped(Universal.cast[AnyRef](tail), kind, tailFrom, tailLength, lambda, target),
        tailLength )

  private[proscenium] def each(lambda: Any => Unit): Unit =
    val trunk = root

    if headLength > 0
    then Leaf.each(Universal.cast[AnyRef](head), kind, headStart, headLength, lambda)

    if trunk != null then SeriesNode.each(trunk, shift, offset, offset + treeSize, kind, lambda)
    if tailLength > 0
    then Leaf.each(Universal.cast[AnyRef](tail), kind, tailFrom, tailLength, lambda)

  // The elements in the opposite order: each leaf is found once, from the last to the first,
  // and read from its end.
  private[proscenium] def reversed: SeriesTree[element] =
    if treeSize == 0 && headLength == 0 && kind != Leaf.Mixed then turned else
      val sequence: Sequence[element]^ =
        new Sequence[element](if kind == Leaf.Mixed then Leaf.References else kind)

      reverse(sequence)
      sequence.result()

  // A series of one leaf, in the opposite order, as one leaf.
  private def turned: SeriesTree[element] =
    if count < 2 then this
    else
      SeriesTree.small[element]
        ( kind, Leaf.turned(Universal.cast[AnyRef](tail), kind, tailFrom, count), count )

  private def reverse(sequence: Sequence[element]^): Unit =
    val from = tailFrom
    var index = tailLength - 1

    // Terminated by the first element of the tail.
    while index >= 0 do
      sequence.add:
        Universal.cast[element](Leaf.read(Universal.cast[AnyRef](tail), kind, from + index))

      index -= 1

    if treeSize > 0 then
      val trunk = Universal.cast[AnyRef](root)
      // [construction-fresh] made here, and written only here
      val found: SeriesNode.Found^ = new SeriesNode.Found()
      var position = treeSize - 1

      // Terminated by the first leaf of the tree.
      while position >= 0 do
        SeriesNode.locate(trunk, shift, offset + treeSize, offset + position, found)
        val leaf = found.leaf
        index = found.length - 1

        // Terminated by the first element of the leaf.
        while index >= 0 do
          sequence.add(Universal.cast[element](Leaf.read(leaf, kind, index)))
          index -= 1

        position = found.start - offset - 1

    index = headLength - 1

    // Terminated by the first element of the head.
    while index >= 0 do
      sequence.add:
        Universal.cast[element](Leaf.read(Universal.cast[AnyRef](head), kind, headStart + index))

      index -= 1

  // Whether any element is `value`, as `==` has it.
  private[proscenium] def holds(value: Any): Boolean =
    if treeSize == 0 then
      headLength > 0
      && Leaf.has(Universal.cast[AnyRef](head), kind, headStart, headLength, value)
      || tailLength > 0
         && Leaf.has(Universal.cast[AnyRef](tail), kind, tailFrom, tailLength, value)
    else sought(value)

  private def sought(value: Any): Boolean =
    val walk = SeriesTree.walk[Any](this)
    var found = false

    // Terminated by the series's end, or by the element.
    while !found && walk.left > 0 do
      val run = walk.run
      found = Leaf.has(walk.leaf, kind, walk.at, run, value)
      walk.advance(run)

    found

  protected def universallyEqual(that: scala.Any): scala.Boolean =
    that.isInstanceOf[SeriesTree[?]] && locally:
      val other = Universal.cast[SeriesTree[Any]](that)

      Universal.eq(this, other) || count == other.count && locally:
        // Two series of one leaf each are compared as those leaves.
        if count == tailLength && count == other.tailLength then
          count == 0 || Leaf.equal
            ( Universal.cast[AnyRef](tail), kind, tailFrom, Universal.cast[AnyRef](other.tail),
              other.kind, other.tailFrom, count )
        else matches(other)

  // Leaf by leaf: the two series need not be cut into leaves at the same places, so as many
  // elements are compared at once as the leaf each has reached still has.
  private def matches(other: SeriesTree[Any]): Boolean =
    val left = SeriesTree.walk[Any](this)
    val right = SeriesTree.walk[Any](other)
    var same = true

    // Terminated by the series's end: the two are of one length.
    while same && left.left > 0 do
      val first = left.run
      val second = right.run
      val run = if first < second then first else second
      same = Leaf.equal(left.leaf, kind, left.at, right.leaf, other.kind, right.at, run)
      left.advance(run)
      right.advance(run)

    same

  protected def universalHash: scala.Int =
    if treeSize == 0 then
      var hash = 1

      if headLength > 0
      then hash = Leaf.hash(Universal.cast[AnyRef](head), kind, headStart, headLength, hash)

      if tailLength > 0
      then hash = Leaf.hash(Universal.cast[AnyRef](tail), kind, tailFrom, tailLength, hash)

      hash
    else hashed

  private def hashed: Int =
    val walk = SeriesTree.walk[Any](this)
    var hash = 1

    // Terminated by the series's end.
    while walk.left > 0 do
      val run = walk.run
      hash = Leaf.hash(walk.leaf, kind, walk.at, run, hash)
      walk.advance(run)

    hash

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
//
// The tail is always the sequence's own, an array filled from its first place: of thirty-two,
// but for the first a sequence makes, which begins as one of eight and is doubled as it fills.
// The head is the sequence's own if it is `fresh`: an array of thirty-two filled from its
// last place back, so that an element is put before the first as one is put after the last.
// A head which is not is a series's, and is copied before it is written.
final class Sequence[element] private[proscenium] (initial: Int) extends scala.caps.Mutable:
  private var token: AnyRef | Null = null
  private var count: Int = 0
  private var kind: Int = initial
  private var head: AnyRef | Null = null
  private var headStart: Int = 0
  private var headLength: Int = 0
  private var fresh: Boolean = false
  private var root: AnyRef | Null = null
  private var shift: Int = 0
  private var offset: Int = 0
  private var treeSize: Int = 0
  private var relaxed: Boolean = false
  private var tail: AnyRef | Null = null
  private var tailLength: Int = 0

  // The leaves which `clear` kept: arrays of thirty-two which were the sequence's own, in an
  // array of them, of which the first `spares` are waiting to be used again.
  private var kept: AnyRef | Null = null
  private var spares: Int = 0

  def size: Int = count

  // The token, which is made when a branch is first made or asked about: a sequence which
  // never grows past its tail, as most do not, has no need of one.
  private update def mark(): AnyRef =
    val held = token

    if held != null then held else
      val made = new java.lang.Object()
      token = made
      made

  // The element at `index`, or `absent` if the sequence has none there: the total read, which
  // the `at` extension in rudiments calls with `Unset`.
  def probe[absent](index: Int, absent: absent): element | absent =
    if index < 0 || index >= count then absent else read(index)

  // The leaf which holds `index`, and the place in it, given to `read`: expanded once for a
  // read of any kind and once for each primitive type, and of the shape it has in
  // `SeriesTree`, for the reasons given there.
  private inline def reach[result](index: Int)(inline read: (AnyRef, Int) => result): result =
    if index < 0 || index >= count then throw new java.lang.IndexOutOfBoundsException(index)
    var at = index - headLength
    var leaf: AnyRef | Null = null

    if at < 0 then
      leaf = head
      at = index + headStart
    else if at < treeSize then
      var node = Universal.cast[AnyRef](root)
      // A relaxed tree begins at its beginning, so this is nothing for one.
      at += offset

      var level = shift
      // No height is as great as this, so a relaxed tree is read by the loop.
      if relaxed then level += 256

      if level == 5 then leaf = SeriesNode.below(node, at >>> 5)
      else if level == 10 then
        leaf = SeriesNode.below(SeriesNode.below(node, at >>> 10), (at >>> 5) & 31)
      else
        level = level & 255

        // Terminated by the level of the leaves. A strict branch has no table of sizes, and
        // its child is found by the position alone.
        while level > 0 do
          val table = SeriesNode.table(node)
          var slot = at >>> level

          if table == null then at -= slot << level else
            // Terminated by the child which holds the position: a child holds no more than a
            // full one does, so it is this one or a later one.
            while table(slot) <= at do slot += 1
            if slot > 0 then at -= table(slot - 1)

          node = SeriesNode.below(node, slot)
          level -= 5

        leaf = node

      at = at & 31
    else
      at -= treeSize
      leaf = tail

    read(Universal.cast[AnyRef](leaf), at)

  // The element at `index`, which is one the sequence has. A sequence whose elements are
  // statically of a primitive type reads them from their array, with nothing boxed.
  inline def read(index: Int): element =
    inline scala.compiletime.erasedValue[element] match
      case _: Int     => Universal.cast[element](readInt(index))
      case _: Long    => Universal.cast[element](readLong(index))
      case _: Double  => Universal.cast[element](readDouble(index))
      case _: Float   => Universal.cast[element](readFloat(index))
      case _: Short   => Universal.cast[element](readShort(index))
      case _: Char    => Universal.cast[element](readChar(index))
      case _: Byte    => Universal.cast[element](readByte(index))
      case _: Boolean => Universal.cast[element](readBoolean(index))
      case _          => fetch(index)

  private[proscenium] def fetch(index: Int): element =
    val own = kind
    Universal.cast[element](reach(index)(Leaf.read(_, own, _)))

  private[proscenium] def readInt(index: Int): Int = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Int]] then Universal.cast[scala.Array[Int]](leaf)(at)
    else Universal.cast[java.lang.Integer](Universal.cast[Leaf.Slots](leaf)(at)).intValue

  private[proscenium] def readLong(index: Int): Long = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Long]] then Universal.cast[scala.Array[Long]](leaf)(at)
    else Universal.cast[java.lang.Long](Universal.cast[Leaf.Slots](leaf)(at)).longValue

  private[proscenium] def readDouble(index: Int): Double = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Double]] then Universal.cast[scala.Array[Double]](leaf)(at)
    else Universal.cast[java.lang.Double](Universal.cast[Leaf.Slots](leaf)(at)).doubleValue

  private[proscenium] def readFloat(index: Int): Float = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Float]] then Universal.cast[scala.Array[Float]](leaf)(at)
    else Universal.cast[java.lang.Float](Universal.cast[Leaf.Slots](leaf)(at)).floatValue

  private[proscenium] def readShort(index: Int): Short = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Short]] then Universal.cast[scala.Array[Short]](leaf)(at)
    else Universal.cast[java.lang.Short](Universal.cast[Leaf.Slots](leaf)(at)).shortValue

  private[proscenium] def readChar(index: Int): Char = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Char]] then Universal.cast[scala.Array[Char]](leaf)(at)
    else Universal.cast[java.lang.Character](Universal.cast[Leaf.Slots](leaf)(at)).charValue

  private[proscenium] def readByte(index: Int): Byte = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Byte]] then Universal.cast[scala.Array[Byte]](leaf)(at)
    else Universal.cast[java.lang.Byte](Universal.cast[Leaf.Slots](leaf)(at)).byteValue

  private[proscenium] def readBoolean(index: Int): Boolean = reach(index): (leaf, at) =>
    if leaf.isInstanceOf[scala.Array[Boolean]] then Universal.cast[scala.Array[Boolean]](leaf)(at)
    else Universal.cast[java.lang.Boolean](Universal.cast[Leaf.Slots](leaf)(at)).booleanValue

  // Says that the sequence has been given a value its leaves cannot keep unboxed.
  // An empty sequence begins again with leaves of references, and gives up the tail it had
  // emptied, which is not one.
  private update def widen(): Unit =
    if count > 0 then kind = Leaf.Mixed else
      kind = Leaf.References
      tail = null

  // Puts `element` after the last. A sequence whose elements are statically of a primitive
  // type is given one as it is, and writes it to its array without a box between.
  inline update def add(element: element): Unit =
    inline scala.compiletime.erasedValue[element] match
      case _: Int     => addInt(Universal.cast[Int](element))
      case _: Long    => addLong(Universal.cast[Long](element))
      case _: Double  => addDouble(Universal.cast[Double](element))
      case _: Float   => addFloat(Universal.cast[Float](element))
      case _: Short   => addShort(Universal.cast[Short](element))
      case _: Char    => addChar(Universal.cast[Char](element))
      case _: Byte    => addByte(Universal.cast[Byte](element))
      case _: Boolean => addBoolean(Universal.cast[Boolean](element))
      case _          => append(element)

  private[proscenium] update def addInt(value: Int): Unit =
    val leaf =
      roomy(Leaf.Ints)(Universal.cast[scala.Array[Int]](_).length)
        ( size => Leaf.seal(new scala.Array[Int](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Int]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Int]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def addLong(value: Long): Unit =
    val leaf =
      roomy(Leaf.Longs)(Universal.cast[scala.Array[Long]](_).length)
        ( size => Leaf.seal(new scala.Array[Long](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Long]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Long]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def addDouble(value: Double): Unit =
    val leaf =
      roomy(Leaf.Doubles)(Universal.cast[scala.Array[Double]](_).length)
        ( size => Leaf.seal(new scala.Array[Double](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Double]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Double]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def addFloat(value: Float): Unit =
    val leaf =
      roomy(Leaf.Floats)(Universal.cast[scala.Array[Float]](_).length)
        ( size => Leaf.seal(new scala.Array[Float](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Float]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Float]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def addShort(value: Short): Unit =
    val leaf =
      roomy(Leaf.Shorts)(Universal.cast[scala.Array[Short]](_).length)
        ( size => Leaf.seal(new scala.Array[Short](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Short]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Short]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def addChar(value: Char): Unit =
    val leaf =
      roomy(Leaf.Chars)(Universal.cast[scala.Array[Char]](_).length)
        ( size => Leaf.seal(new scala.Array[Char](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Char]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Char]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def addByte(value: Byte): Unit =
    val leaf =
      roomy(Leaf.Bytes)(Universal.cast[scala.Array[Byte]](_).length)
        ( size => Leaf.seal(new scala.Array[Byte](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Byte]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Byte]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def addBoolean(value: Boolean): Unit =
    val leaf =
      roomy(Leaf.Booleans)(Universal.cast[scala.Array[Boolean]](_).length)
        ( size => Leaf.seal(new scala.Array[Boolean](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[scala.Array[Boolean]](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[scala.Array[Boolean]^](leaf)(tailLength) = value
      tailLength += 1
      count += 1
    else grow(Universal.cast[element](value))

  private[proscenium] update def append(element: element): Unit =
    // A tail of references keeps anything, and is most of what is added to.
    val leaf =
      roomy(Leaf.References)(Universal.cast[Leaf.Slots](_).length)
        ( size => Leaf.seal(new scala.Array[AnyRef | Null](size)) )
        ( (leaf, size) => java.util.Arrays.copyOf(Universal.cast[Leaf.Slots](leaf), size).nn )

    if leaf != null then
      // [ownership] the tail of a sequence is its own
      Universal.cast[Leaf.Slots^](leaf)(tailLength) = Universal.cast[AnyRef | Null](element)
      tailLength += 1
      count += 1
    else grow(element)

  // The tail, if every leaf is of `own` and the tail has room for another element, or can be
  // given it here; `length` is that of such an array, `make` a new one, and `enlarge` a
  // longer copy of one. The first tail a sequence makes is a short one, which is copied into
  // one of twice the length when it is full, until it is as long as a leaf is: so a sequence
  // of a few elements, as most are, is no more than a short array.
  //
  // It is expanded into each of the methods which add an element, and what it does it does
  // without a call which is given the sequence. That matters more than it seems to: a
  // sequence which is made, filled and read in one method, and is given to no method which
  // is not compiled into that one, need never be made at all, and its fields are then
  // local variables. `grow` is too long to be compiled in, and so is called only for what a
  // short sequence never needs.
  private inline update def roomy(inline own: Int)(inline length: AnyRef => Int)
    ( inline make: Int => AnyRef )
    ( inline enlarge: (AnyRef, Int) => AnyRef )
  :   AnyRef | Null =

    val leaf = tail

    if kind != own then null
    else if leaf == null then
      if treeSize != 0 || spares != 0 then null else
        val made = make(Sequence.Starter)
        tail = made
        made
    else
      val room = length(leaf)

      if tailLength < room then leaf else if room >= Sequence.Full then null else
        val made = enlarge(leaf, room << 1)
        tail = made
        made

  // Puts `element` after the last, when `roomy` has no place for it: the tail is full, and
  // goes into the tree, or is one which cannot keep the element, or is one which was kept.
  private update def grow(element: element): Unit =
    if tailLength == Leaf.Width then flush()
    val held = tail
    var leaf: AnyRef = Universal.cast[AnyRef](held)

    if held == null || tailLength == 0 && !Leaf.fits(Leaf.actual(held, kind), element) then
      if !Leaf.fits(kind, element) then widen()
      val own = if kind == Leaf.Mixed then Leaf.References else kind

      leaf =
        if treeSize == 0 && headLength == 0 && spares == 0 then Leaf.allocate(own, Sequence.Starter)
        else blank(own)
    else
      val own = Leaf.actual(held, kind)
      val fit = Leaf.fits(own, element)
      val room = Leaf.length(held, own)

      if !fit || tailLength == room then
        val wider = if fit && (room << 1) < Leaf.Width then room << 1 else Leaf.Width
        leaf = Leaf.spaced(held, kind, 0, tailLength, 0, wider - tailLength, !fit)
        if !fit then widen()

    tail = leaf
    Leaf.write(leaf, kind, tailLength, element)
    tailLength += 1
    count += 1

  // Puts the tail, which is full, into the tree.
  private update def flush(): Unit =
    val leaf = Universal.cast[AnyRef](tail)
    val trunk = root

    if trunk == null then
      root = SeriesNode.path(5, leaf, mark())
      shift = 5
      offset = 0
    else if relaxed then
      val pushed = SeriesNode.pushLast(trunk, shift, treeSize, leaf, Leaf.Width, mark())

      if pushed != null then root = pushed else
        root =
          SeriesNode.pair(trunk, treeSize, SeriesNode.path(shift, leaf, mark()), Leaf.Width, shift + 5)
            ( mark() )

        shift += 5
    else
      val end = offset + treeSize

      if (end >>> shift) < Leaf.Width then root = SeriesNode.place(trunk, shift, end, leaf, mark())
      else if offset >= (1 << shift) then
        // There is room before the first child of the root: its children are moved back into
        // half of it.
        val moved = ((offset >>> shift) + 1) >>> 1
        offset -= moved << shift

        root =
          SeriesNode.place
            ( SeriesNode.shifted(trunk, shift, -moved, mark()), shift, offset + treeSize, leaf, mark() )
      else
        root = SeriesNode.above(trunk, SeriesNode.path(shift, leaf, mark()), mark())
        shift += 5

    treeSize += Leaf.Width
    tail = null
    tailLength = 0

  // Puts `element` before the first.
  update def prepend(element: element): Unit =
    val leaf = head

    if leaf != null && fresh && headLength > 0 && headLength < Leaf.Width
       && Leaf.fits(Leaf.actual(leaf, kind), element)
    then
      headStart -= 1
      Leaf.write(leaf, kind, headStart, element)
      headLength += 1
      count += 1
    else precede(element)

  // Puts `element` before the first, when the head is not the sequence's own, or has no room
  // for it, or cannot keep it.
  private update def precede(element: element): Unit =
    val held = head

    if held != null && headLength > 0 && headLength < Leaf.Width then
      // A copy which is the sequence's, with room before it, and of references if need be.
      val fit = Leaf.fits(Leaf.actual(held, kind), element)
      val leaf = Leaf.spaced(held, kind, headStart, headLength, Leaf.Width - headLength, 0, !fit)
      if !fit then widen()
      headStart = Leaf.Width - headLength - 1
      Leaf.write(leaf, kind, headStart, element)
      head = leaf
      headLength += 1
    else
      if held != null && headLength == Leaf.Width then
        // The head is full: it becomes a leaf of the tree, as the sequence's own.
        val leaf = if fresh then held else Leaf.spaced(held, kind, 0, Leaf.Width, 0, 0, false)
        val trunk = root

        if trunk == null then
          root = SeriesNode.path(5, leaf, mark())
          shift = 5
          offset = 0
        else if relaxed then
          val pushed = SeriesNode.pushFirst(trunk, shift, treeSize, leaf, Leaf.Width, mark())

          if pushed != null then root = pushed else
            root =
              SeriesNode.pair(SeriesNode.path(shift, leaf, mark()), Leaf.Width, trunk, treeSize, shift + 5)
                ( mark() )

            shift += 5
        else if offset >= Leaf.Width then
          offset -= Leaf.Width
          root = SeriesNode.place(trunk, shift, offset, leaf, mark())
        else
          val used = ((treeSize - 1) >>> shift) + 1

          if used < Leaf.Width then
            // There is room after the last child of the root: its children are moved on into
            // half of it.
            val moved = (Leaf.Width + 1 - used) >>> 1
            offset = (moved << shift) - Leaf.Width

            root =
              SeriesNode.place(SeriesNode.shifted(trunk, shift, moved, mark()), shift, offset, leaf, mark())
          else
            shift += 5
            offset = (1 << shift) - Leaf.Width
            root = SeriesNode.place(SeriesNode.above(null, trunk, mark()), shift, offset, leaf, mark())

        treeSize += Leaf.Width

      if !Leaf.fits(kind, element) then widen()
      val leaf = blank(if kind == Leaf.Mixed then Leaf.References else kind)
      Leaf.write(leaf, kind, Leaf.Width - 1, element)
      head = leaf
      headStart = Leaf.Width - 1
      headLength = 1

    fresh = true
    count += 1

  // Puts `element` in place of the one at `index`, which is one the sequence has.
  inline update def update(index: Int, element: element): Unit =
    inline scala.compiletime.erasedValue[element] match
      case _: Int     => updateInt(index, Universal.cast[Int](element))
      case _: Long    => updateLong(index, Universal.cast[Long](element))
      case _: Double  => updateDouble(index, Universal.cast[Double](element))
      case _: Float   => updateFloat(index, Universal.cast[Float](element))
      case _: Short   => updateShort(index, Universal.cast[Short](element))
      case _: Char    => updateChar(index, Universal.cast[Char](element))
      case _: Byte    => updateByte(index, Universal.cast[Byte](element))
      case _: Boolean => updateBoolean(index, Universal.cast[Boolean](element))
      case _          => revise(index, element)

  private[proscenium] update def updateInt(index: Int, value: Int): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Ints && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Int]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Int]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def updateLong(index: Int, value: Long): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Longs && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Long]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Long]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def updateDouble(index: Int, value: Double): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Doubles && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Double]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Double]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def updateFloat(index: Int, value: Float): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Floats && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Float]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Float]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def updateShort(index: Int, value: Short): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Shorts && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Short]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Short]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def updateChar(index: Int, value: Char): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Chars && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Char]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Char]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def updateByte(index: Int, value: Byte): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Bytes && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Byte]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Byte]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def updateBoolean(index: Int, value: Boolean): Unit =
    val inner = index - headLength
    var written = false

    if kind == Leaf.Booleans && inner >= 0 then
      if inner < treeSize then
        if !relaxed then
          val position = inner + offset
          val above = SeriesNode.parent(Universal.cast[AnyRef](root), shift, position)
          val slot = (position >>> 5) & 31

          if SeriesNode.holds(above, mark(), slot) then
            // [ownership] the leaf is marked as the sequence's own
            Universal.cast[scala.Array[Boolean]^](SeriesNode.child(above, slot))(position & 31) = value
            written = true
      else if inner - treeSize < tailLength then
        // [ownership] the tail of a sequence is its own
        Universal.cast[scala.Array[Boolean]^](tail)(inner - treeSize) = value
        written = true

    if !written then revise(index, Universal.cast[element](value))

  private[proscenium] update def revise(index: Int, element: element): Unit =
    val inner = index - headLength

    if inner < 0 then
      if index < 0 then throw new java.lang.IndexOutOfBoundsException(index)
      val held = Universal.cast[AnyRef](head)
      val fit = Leaf.fits(Leaf.actual(held, kind), element)

      if fresh && fit then Leaf.write(held, kind, headStart + index, element) else
        // A copy which is the sequence's, and of references if need be.
        val leaf = Leaf.spaced(held, kind, headStart, headLength, Leaf.Width - headLength, 0, !fit)
        if !fit then widen()
        headStart = Leaf.Width - headLength
        Leaf.write(leaf, kind, headStart + index, element)
        head = leaf
        fresh = true
    else if inner < treeSize then
      val trunk = Universal.cast[AnyRef](root)

      if relaxed then
        if !Leaf.fits(kind, element) then widen()
        root = SeriesNode.revise(trunk, shift, treeSize, kind, inner, element, mark())
      else
        // A leaf which is the sequence's own is under a branch which is, and is written where
        // it is; any other is copied, with the branches above it which are not.
        val position = inner + offset
        val above = SeriesNode.parent(trunk, shift, position)
        val slot = (position >>> 5) & 31
        val leaf = SeriesNode.child(above, slot)

        if SeriesNode.holds(above, mark(), slot) && Leaf.fits(Leaf.actual(leaf, kind), element)
        then Leaf.write(leaf, kind, position & 31, element)
        else
          if !Leaf.fits(kind, element) then widen()

          root =
            SeriesNode.revise(trunk, shift, offset + treeSize, kind, position, element, mark())
    else
      val last = inner - treeSize
      if last >= tailLength then throw new java.lang.IndexOutOfBoundsException(index)
      var leaf = Universal.cast[AnyRef](tail)

      if !Leaf.fits(Leaf.actual(leaf, kind), element) then
        leaf = Leaf.spaced(leaf, kind, 0, tailLength, 0, Leaf.Width - tailLength, true)
        tail = leaf
        widen()

      Leaf.write(leaf, kind, last, element)

  // Takes the last element away, and gives it back: the sequence has one.
  update def pull(): element =
    if count == 0 then throw new java.util.NoSuchElementException("pull from an empty sequence")
    val end = tail

    // The last element is nearly always in the tail, and is read from it without a search.
    val last =
      if tailLength > 0 && end != null
      then Universal.cast[element](Leaf.read(Universal.cast[AnyRef](end), kind, tailLength - 1))
      else read(count - 1)

    if tailLength > 0 then
      tailLength -= 1
      count -= 1
    else if treeSize > 0 && !relaxed then
      // The last leaf of the tree is taken back as the tail. One which is the sequence's own
      // is taken as it is, and the tree gives it up; any other is a series's, and is copied.
      val trunk = Universal.cast[AnyRef](root)
      val position = offset + treeSize - Leaf.Width
      val above = SeriesNode.parent(trunk, shift, position)
      val slot = (position >>> 5) & 31
      val leaf = SeriesNode.child(above, slot)

      tail =
        if SeriesNode.holds(above, mark(), slot) then leaf
        else Leaf.spaced(leaf, kind, 0, Leaf.Width, 0, 0, false)

      treeSize -= Leaf.Width

      // The tree is cut back to what is left of it: its branches which are the sequence's
      // own are written where they are, and the rest copied.
      if treeSize > 0
      then root = SeriesNode.keep(trunk, shift, position + Leaf.Width, position, mark())
      else
        root = null
        shift = 0
        offset = 0

      tailLength = Leaf.Width - 1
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
    val removed = read(index)
    val whole = current()

    if index == whole.count - 1 then adopt(whole.slice(0, index))
    else if index == 0 then adopt(whole.slice(1, whole.count))
    else adopt(whole.slice(0, index).joined(whole.slice(index + 1, whole.count)))

    removed

  // Keeps the first `size` elements, and no others.
  update def truncate(size: Int): Unit = if size < count then adopt(current().slice(0, size))

  // Whether any element is `value`.
  def has(value: element)(using discernible: element is Discernible): Boolean =
    Series.has[element](Series.of(current()), value)

  // The position of the first element which `predicate` holds for, or less than none if
  // there is none: what the `where` and `seek` extensions in rudiments ask.
  def position(predicate: element => Boolean): Int =
    val walk = SeriesTree.walk[element](current())
    var index = 0
    var found = -1

    // Terminated by the sequence's end, or by the element.
    while found < 0 && walk.hasNext do
      if predicate(walk.next()) then found = index
      index += 1

    found

  // Copies every element, in order, into `target` from its place `from`: a leaf at a time,
  // where the leaf and the array hold their elements alike.
  def copy(target: scala.Array[element]^, from: Int): Unit =
    val last = tail
    val wanted = Leaf.kind(target)

    // A sequence which is no more than its tail is copied as the one array it is.
    if treeSize == 0 && headLength == 0 && last != null && Leaf.kind(last) == wanted
    then java.lang.System.arraycopy(last, 0, target, from, tailLength)
    else transcribe(target, from, wanted)

  private def transcribe(target: scala.Array[element]^, from: Int, wanted: Int): Unit =
    val walk = SeriesTree.walk[element](current())
    var to = from

    // Terminated by the sequence's end.
    while walk.left > 0 do
      val run = walk.run
      val leaf = walk.leaf

      if Leaf.kind(leaf) == wanted then java.lang.System.arraycopy(leaf, walk.at, target, to, run)
      else
        val own = Leaf.kind(leaf)
        var index = 0

        // Terminated by the run.
        while index < run do
          target(to + index) = Universal.cast[element](Leaf.read(leaf, own, walk.at + index))
          index += 1

      walk.advance(run)
      to += run

  // The elements as a new array.
  def array()(using scala.reflect.ClassTag[element]): scala.Array[element]^ =
    val result: scala.Array[element]^ = new scala.Array[element](count)
    copy(result, 0)
    result

  // Puts the `length` elements of `source` from its place `from` after the last: as many at
  // once as the tail has room for, where the tail and the array hold their elements alike.
  update def extend(source: scala.Array[element]^{caps.any.rd}, from: Int, length: Int): Unit =
    val alike = Leaf.kind(source)
    val end = from + length
    var index = from

    // Terminated by the end of what is added.
    while index < end do
      val leaf = tail
      val room = if leaf != null && Leaf.kind(leaf) == alike then Leaf.length(leaf, alike) - tailLength else 0

      if leaf != null && room > 0 then
        val run = if end - index < room then end - index else room
        java.lang.System.arraycopy(source, index, leaf, tailLength, run)
        tailLength += run
        count += run
        index += run
      else
        append(source(index))
        index += 1

  // Puts every element of `series` after the last. A long series is joined as two series
  // are, with its tree shared; a short one is added an element at a time.
  update def extend(series: Series[element]): Unit =
    val tree = Series.tree(series)

    if count == 0 then adopt(tree)
    else if tree.count > 2*Leaf.Width then adopt(current().joined(tree))
    else
      val walk = SeriesTree.walk[element](tree)

      // Terminated by the end of the series.
      while walk.hasNext do append(walk.next())

  // Gives every element, boxed if it is primitive, to `lambda` as an array which it may
  // rearrange, and then holds what the array holds, in its order: how a sequence is sorted.
  update def rearrange(lambda: scala.Array[AnyRef]^ => Unit): Unit =
    val size = count
    val scratch: scala.Array[AnyRef]^ = new scala.Array[AnyRef](size)
    var index = 0
    val walk = SeriesTree.walk[element](current())

    // Terminated by the sequence's end.
    while walk.hasNext do
      scratch(index) = Universal.cast[AnyRef](walk.next())
      index += 1

    lambda(scratch)
    clear()
    index = 0

    // Terminated by the size.
    while index < size do
      append(Universal.cast[element](scratch(index)))
      index += 1

  // A leaf of thirty-two of `own`, which is not `Mixed`: one which `clear` kept, if it kept
  // one of that kind, and a new one if not.
  private update def blank(own: Int): AnyRef =
    val held = kept

    if spares > 0 && held != null && own == initial then
      spares -= 1
      // [ownership] the leaves which were kept are the sequence's own
      val stack = Universal.cast[Leaf.Slots^](held)
      val leaf = Universal.cast[AnyRef](stack(spares))
      stack(spares) = null
      leaf
    else Leaf.allocate(own, Leaf.Width)

  // Keeps `leaf`, which is the sequence's own, to be used again, if it is one a new leaf
  // could be: an array of thirty-two of the kind the sequence began with. A leaf of
  // references is emptied, so that it keeps nothing alive.
  private update def keep(leaf: AnyRef | Null, stack: Leaf.Slots^): Unit =
    if leaf != null && spares < stack.length && Leaf.kind(leaf) == initial
      && Leaf.length(leaf, initial) == Leaf.Width
    then
      if initial == Leaf.References then
        // [ownership] the leaf is the sequence's own
        java.util.Arrays.fill(Universal.cast[Leaf.Slots^](leaf), null)

      stack(spares) = leaf
      spares += 1

  // Empties the sequence, which is then as it was when it was made, but for the leaves it
  // had written: those are kept, and are what it next writes, so that a sequence which is
  // filled and emptied over and over makes no more arrays than it needed the first time.
  update def clear(): Unit =
    val last = tail

    // A sequence which is no more than its tail keeps it where it is.
    if root == null && headLength == 0 && kind == initial && initial != Leaf.Mixed
      && (last == null || Leaf.kind(last) == initial)
    then
      if initial == Leaf.References && last != null then
        // [ownership] the tail is the sequence's own
        java.util.Arrays.fill(Universal.cast[Leaf.Slots^](last), 0, tailLength, null)

      head = null
      headStart = 0
      fresh = false
      count = 0
      tailLength = 0
    else scrub()

  private update def scrub(): Unit =
    if initial != Leaf.Mixed then
      val wanted = spares + (treeSize >>> 5) + 2
      val held = kept

      // [ownership] the array of leaves which were kept is the sequence's own
      val stack: Leaf.Slots^ =
        if held != null && Universal.cast[Leaf.Slots](held).length >= wanted
        then Universal.cast[Leaf.Slots^](held)
        else
          val larger: Leaf.Slots^ = new scala.Array[AnyRef | Null](wanted)
          if held != null then java.lang.System.arraycopy(held, 0, larger, 0, spares)
          larger

      if tailLength > 0 || tail != null then keep(tail, stack)
      if fresh then keep(head, stack)
      val trunk = root

      if trunk != null then
        spares = SeriesNode.reclaim(trunk, shift, mark(), initial, stack, spares)

        if initial == Leaf.References then
          var index = 0

          // Terminated by the leaves which were kept.
          while index < spares do
            // [ownership] the leaves which were kept are the sequence's own
            java.util.Arrays.fill(Universal.cast[Leaf.Slots^](stack(index)), null)
            index += 1

      // [transfer] the array is the sequence's own, and is held by nothing else
      kept = caps.unsafe.unsafeAssumePure(stack)

    token = null
    count = 0
    kind = initial
    head = null
    headStart = 0
    headLength = 0
    fresh = false
    root = null
    shift = 0
    offset = 0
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
    if first != null && headLength > 0 then Leaf.each(first, kind, headStart, headLength, visit)
    if trunk != null then SeriesNode.each(trunk, shift, offset, offset + treeSize, kind, visit)
    if last != null && tailLength > 0 then Leaf.each(last, kind, 0, tailLength, visit)

  // The elements as they stand, as an immutable series, which later writes to the sequence
  // leave as it was. Nothing is copied but the last few elements: the sequence gives up what
  // it has written so far, and copies a part of it only if it writes there again.
  update def snapshot(): Series[element] =
    val series = result()
    val last = tail

    if last != null
    then tail = Leaf.spaced(last, kind, 0, tailLength, 0, Leaf.Width - tailLength, false)

    Series.of(series)

  // Begins again as `series`, whose tree is shared, and is copied where it is written.
  private[proscenium] update def adopt(series: SeriesTree[Any]): Unit =
    count = series.count
    kind = series.kind
    head = series.head
    headStart = series.headStart
    headLength = series.headLength
    fresh = false
    root = series.root
    shift = series.shift
    offset = series.offset
    treeSize = series.treeSize
    relaxed = series.relaxed
    val last = series.tail

    tail =
      if last == null || series.tailLength == 0 then null
      else
        Leaf.spaced
          ( last, kind, series.tailFrom, series.tailLength, 0, Leaf.Width - series.tailLength,
            false )

    tailLength = series.tailLength

  // The sequence as a series, which shares everything it has. The token is given up: no
  // branch is the sequence's after this, nor is its head, so nothing it does can be seen in
  // the series.
  private[proscenium] update def result(): SeriesTree[element] =
    token = null
    fresh = false
    current()

  // The sequence as a series which goes no further than the operation which asks for it: the
  // token is kept, and what the sequence has written is still its own.
  private def current(): SeriesTree[element] =
    new SeriesTree[element]
      ( count, kind, head, headStart, headLength, root, shift, offset, treeSize, relaxed, tail,
        tailLength )

object Sequence:
  // The length of the first tail a sequence makes, and of one which is as long as a leaf is:
  // constants, but not `inline` ones, since they are named in a method which is itself
  // expanded into many others.
  private[proscenium] final val Starter = 8
  private[proscenium] final val Full = 32

  // A new, empty sequence, to hold and to write.
  def apply[element]()(using shape: Series.Shape[element]): Sequence[element]^ =
    new Sequence[element](shape.kind)
