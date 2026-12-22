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

// The instances for values made of other values: a list or a sequence, compared element by
// element in order; a set or a map, compared without regard to order; a tuple, compared field
// by field; and a union of one type with types which have a single value each, such as an
// `Optional` or a nullable type. Each is made from the instances of its parts, which may be
// those of supertypes of the parts' types, so that a list of one variant of a sum is compared
// by the sum's instance.
//
// The canonical form of each is the words of its parts and then how many there were, so that
// one structure is never a prefix of another; a set's or a map's parts are summed, and not
// folded, since they come in no order. An instance all of whose parts agree with `==` and `##`
// agrees with them itself, and says so, so that a map keyed by such structures is the table
// it would be without them.
object Aggregate:
  type Part[part] = Discernible { type Self >: part }

  private inline def erased(instance: Discernible): Discernible.Derived[Any] =
    scala.Universal.cast[Discernible.Derived[Any]](instance)

  // A `List`, a `Sequence` or a `Ledger`: each is one of the standard library's collections
  // beneath, read here in the order it yields its elements. `agrees` says whether that is
  // also how the collection's own `equals` compares it, which a ledger's is not: the map
  // beneath it is equal to one with the same entries in another order.
  final class Sequential[self] private[proscenium] (part: Discernible, agrees: Boolean)
  extends Discernible.Derived[self]:
    private[proscenium] def this(part: Discernible) = this(part, true)

    private val each = erased(part)

    // A `Ledger` is a table of its own, a `Chain` a cell of its own and a `Sequence` a tree of
    // its own; anything else is one of the standard library's.
    private def elements(value: self): Iterator[Any] =
      if value.isInstanceOf[MapTable[?, ?]]
      then scala.Universal.cast[MapTable[Any, Any]](value).iterator
      else if value.isInstanceOf[ListCell[?]]
      then ListCell.iterator(scala.Universal.cast[ListCell[Any]](value))
      else if value.isInstanceOf[Chain[?]]
      then scala.Universal.cast[Chain[Any]](value).iterator
      else if value.isInstanceOf[SequenceTree[?]]
      then Sequence.iterator(Sequence.of(scala.Universal.cast[SequenceTree[Any]](value)))
      else scala.Universal.cast[sci.Iterable[Any]](value).iterator

    def digest(value: self): Long =
      val iterator = elements(value)
      var state = 0L
      var count = 0L

      while iterator.hasNext do
        state = Discernible.step(state, each.digest(iterator.next()))
        count += 1L

      Discernible.step(state, count)

    def hash(value: self): Long = Discernible.finish(digest(value))

    def hash(value: self, seed: Long): Long =
      val iterator = elements(value)
      var state = seed
      var count = 0L

      while iterator.hasNext do
        state = Discernible.step(state, each.hash(iterator.next(), seed))
        count += 1L

      Discernible.finish(Discernible.step(state, count))

    def equal(left: self, right: self): Boolean =
      scala.Universal.eq(scala.Universal.cast[AnyRef](left), scala.Universal.cast[AnyRef](right)) ||
        locally:
        val lefts = elements(left)
        val rights = elements(right)
        var same = true

        while same && lefts.hasNext && rights.hasNext
        do same = each.equal(lefts.next(), rights.next())

        same && !lefts.hasNext && !rights.hasNext

    def residual(left: self, right: self): Boolean = equal(left, right)
    private[proscenium] override def native: Boolean = agrees && each.native

  // An array which can no longer be written: its elements in order, as a `List`'s are. An
  // array of bytes is folded eight to a word, and compared as the JVM compares one. An array
  // has the JVM's identity for its `==`, so an instance for arrays never agrees with it.
  final class Indexed[self] private[proscenium] (part: Discernible)
  extends Discernible.Derived[self]:
    private val each = erased(part)

    private def fold(value: self, seed: Long, seeded: Boolean): Long =
      scala.Universal.cast[Matchable](value) match
        case bytes: scala.Array[Byte] =>
          val length = bytes.length
          var state = seed
          var index = 0

          while index + 8 <= length do
            var word = 0L
            var offset = 0

            while offset < 8 do
              word = (word << 8) | (bytes(index + offset) & 0xffL)
              offset += 1

            state = Discernible.step(state, word)
            index += 8

          var last = 0L

          while index < length do
            last = (last << 8) | (bytes(index) & 0xffL)
            index += 1

          Discernible.step(Discernible.step(state, last), length.toLong)

        case _ =>
          val other = scala.Universal.cast[AnyRef](value)
          val length = scala.runtime.ScalaRunTime.array_length(other)
          var state = seed
          var index = 0

          while index < length do
            val element = scala.runtime.ScalaRunTime.array_apply(other, index)
            val word = if seeded then each.hash(element, seed) else each.digest(element)
            state = Discernible.step(state, word)
            index += 1

          Discernible.step(state, length.toLong)

    def digest(value: self): Long = fold(value, 0L, false)
    def hash(value: self): Long = Discernible.finish(fold(value, 0L, false))
    def hash(value: self, seed: Long): Long = Discernible.finish(fold(value, seed, true))

    def equal(left: self, right: self): Boolean =
      val first = scala.Universal.cast[AnyRef](left)
      val second = scala.Universal.cast[AnyRef](right)

      scala.Universal.eq(first, second) || locally:
        (scala.Universal.cast[Matchable](first), scala.Universal.cast[Matchable](second)) match
          case (first: scala.Array[Byte], second: scala.Array[Byte]) =>
            java.util.Arrays.equals(first, second)

          case _ =>
            val length = scala.runtime.ScalaRunTime.array_length(first)

            length == scala.runtime.ScalaRunTime.array_length(second) && locally:
              var index = 0
              var same = true

              while same && index < length do
                same =
                  each.equal
                    ( scala.runtime.ScalaRunTime.array_apply(first, index),
                      scala.runtime.ScalaRunTime.array_apply(second, index) )

                index += 1

              same

    def residual(left: self, right: self): Boolean = equal(left, right)

  // A `Set`. Whether a set has an element is the set's own answer: the two sets are the same
  // if they are the same size and each element of one is an element of the other.
  final class Unordered[self] private[proscenium] (part: Discernible)
  extends Discernible.Derived[self]:
    private val each = erased(part)

    private def elements(value: self): SetTable[Any] = scala.Universal.cast[SetTable[Any]](value)

    def digest(value: self): Long =
      val iterator = elements(value).iterator
      var sum = 0L
      var count = 0L

      while iterator.hasNext do
        sum += each.hash(iterator.next())
        count += 1L

      Discernible.step(sum, count)

    def hash(value: self): Long = Discernible.finish(digest(value))

    def hash(value: self, seed: Long): Long =
      val iterator = elements(value).iterator
      var sum = 0L
      var count = 0L

      while iterator.hasNext do
        sum += each.hash(iterator.next(), seed)
        count += 1L

      Discernible.finish(Discernible.step(Discernible.step(seed, sum), count))

    def equal(left: self, right: self): Boolean =
      val lefts = elements(left)
      val rights = elements(right)
      lefts.size == rights.size && lefts.forall(rights.contains(_))

    def residual(left: self, right: self): Boolean = equal(left, right)
    private[proscenium] override def native: Boolean = each.native

  // A `Map`: the same keys, by the maps' own account of what a key is, each with the same
  // value.
  final class Keyed[self] private[proscenium] (key: Discernible, value: Discernible)
  extends Discernible.Derived[self]:
    private val keys = erased(key)
    private val values = erased(value)

    private def entries(map: self): MapTable[Any, Any] =
      scala.Universal.cast[MapTable[Any, Any]](map)

    def digest(map: self): Long =
      val iterator = entries(map).iterator
      var sum = 0L
      var count = 0L

      while iterator.hasNext do
        val entry = iterator.next()

        val state =
          Discernible.step(Discernible.step(0L, keys.digest(entry(0))), values.digest(entry(1)))

        sum += Discernible.finish(state)
        count += 1L

      Discernible.step(sum, count)

    def hash(map: self): Long = Discernible.finish(digest(map))

    def hash(map: self, seed: Long): Long =
      val iterator = entries(map).iterator
      var sum = 0L
      var count = 0L

      while iterator.hasNext do
        val entry = iterator.next()

        val state =
          Discernible.step
            ( Discernible.step(seed, keys.hash(entry(0), seed)), values.hash(entry(1), seed) )

        sum += Discernible.finish(state)
        count += 1L

      Discernible.finish(Discernible.step(Discernible.step(seed, sum), count))

    def equal(left: self, right: self): Boolean =
      val lefts = entries(left)
      val rights = entries(right)

      // One read for each entry, against a default which is no value, so that no `Option`
      // is made.
      lefts.size == rights.size && lefts.forallEntry: (key, value) =>
        val other = rights.getOrElse[Any](key, MapTable.Missing)

        !scala.Universal.eq(scala.Universal.cast[AnyRef](other), MapTable.Missing) &&
          values.equal(value, other)

    def residual(left: self, right: self): Boolean = equal(left, right)
    private[proscenium] override def native: Boolean = keys.native && values.native

  // A tuple, by the instance of each of its fields in turn. The instances are in a list of
  // our own, walked cell by cell: a standard-library `Vector` here would be linked into every
  // Scala.js program which compares a tuple, and it is 150 KB of one (#2815).
  final class Fieldwise[self] private[proscenium] (parts: List[Discernible])
  extends Discernible.Derived[self]:
    private val each: ListCell[Discernible.Derived[Any]] = ListCell.map(List.cell(parts), erased(_))

    private def field(value: self, index: Int): Any =
      scala.Universal.cast[scala.Product](value).productElement(index)

    def digest(value: self): Long =
      var state = 0L
      var index = 0
      var cell = each

      // Terminated by the list's end.
      while !cell.isEmpty do
        state = Discernible.step(state, cell.head.digest(field(value, index)))
        index += 1
        cell = cell.tail

      state

    def hash(value: self): Long = Discernible.finish(digest(value))

    def hash(value: self, seed: Long): Long =
      var state = seed
      var index = 0
      var cell = each

      // Terminated by the list's end.
      while !cell.isEmpty do
        state = Discernible.step(state, cell.head.hash(field(value, index), seed))
        index += 1
        cell = cell.tail

      Discernible.finish(state)

    def equal(left: self, right: self): Boolean =
      var same = true
      var index = 0
      var cell = each

      // Terminated by the list's end.
      while same && !cell.isEmpty do
        same = cell.head.equal(field(left, index), field(right, index))
        index += 1
        cell = cell.tail

      same

    def residual(left: self, right: self): Boolean = equal(left, right)

    private[proscenium] override def native: Boolean =
      @scala.annotation.tailrec
      def recur(cell: ListCell[Discernible.Derived[Any]]): Boolean =
        cell.isEmpty || cell.head.native && recur(cell.tail)

      recur(each)

  // A union of types which have one value each — `null`, an object, the value of a type which
  // is `Sole` — and at most one other type, which has an instance, `rest`. A value which is
  // one of the single values is itself and nothing else; any other is compared as `rest`
  // compares it.
  final class Alternative[self] @scala.annotation.publicInBinary private[proscenium]
    ( rest: Discernible | Null, objects: List[AnyRef], soles: List[Discernible.Sole],
      nulls: Boolean )
  extends Discernible.Derived[self]:
    private val other: Discernible.Derived[Any] | Null =
      scala.Universal.cast[Discernible.Derived[Any] | Null](rest)

    private val singles: ListCell[AnyRef | Null] =
      ListCell.concat[AnyRef | Null]
        ( List.cell(objects),
          ListCell.map(List.cell(soles), sole => scala.Universal.cast[AnyRef | Null](sole.value)) )

    private val nullable: Boolean = nulls || holds(null)

    // Whether one of the single values is this very reference.
    private def holds(reference: AnyRef | Null): Boolean =
      var found = false
      var cell = singles

      // Terminated by the list's end.
      while !found && !cell.isEmpty do
        found = scala.Universal.eq(reference, cell.head)
        cell = cell.tail

      found

    private def single(value: Any): Boolean =
      val reference = scala.Universal.cast[AnyRef | Null](value)
      nullable && reference == null || holds(reference)

    private def identity(value: Any): Long =
      Discernible.step(1L, System.identityHashCode(value).toLong)

    def digest(value: self): Long =
      if other == null || single(value) then identity(value) else other.nn.digest(value)

    def hash(value: self): Long = Discernible.finish(digest(value))

    def hash(value: self, seed: Long): Long =
      if other == null || single(value)
      then Discernible.finish(Discernible.step(seed, identity(value)))
      else other.nn.hash(value, seed)

    def equal(left: self, right: self): Boolean =
      if other == null || single(left) || single(right)
      then
        scala.Universal.eq
          ( scala.Universal.cast[AnyRef | Null](left), scala.Universal.cast[AnyRef | Null](right) )
      else
        other.nn.equal(left, right)

    def residual(left: self, right: self): Boolean = equal(left, right)

    // A single value is equal to itself by `==` too, and the table for `==` and `##` never
    // asks this instance for a hash: it agrees with them exactly when `rest` does.
    private[proscenium] override def native: Boolean = other == null || other.nn.native

  // A union of types which each have an instance and which are told apart by their runtime
  // classes, none a subclass of another: two values are equal when they are of one member and
  // that member's instance says so, and a value's hash is its member's, stepped by its index.
  // Values of different members are never equal, even where `==` on `Any` would say so, as
  // for `1: Byte` and `1: Int` in a `Byte | Int`.
  final class Union[self] @scala.annotation.publicInBinary private[proscenium]
    ( classes: List[Class[?]], parts: List[Discernible] )
  extends Discernible.Derived[self]:
    private val types: ListCell[Class[?]] = List.cell(classes)

    private val instances: ListCell[Discernible.Derived[Any]] =
      ListCell.map(List.cell(parts), erased(_))

    // The index of the member a value is of, or -1 if it is of none.
    private def member(value: Any): Int =
      @scala.annotation.tailrec
      def recur(cell: ListCell[Class[?]], index: Int): Int =
        if cell.isEmpty then -1 else if cell.head.isInstance(value) then index
        else recur(cell.tail, index + 1)

      recur(types, 0)

    def digest(value: self): Long =
      val index = member(value)
      Discernible.step(index.toLong, ListCell.at(instances, index).digest(value))

    def hash(value: self): Long = Discernible.finish(digest(value))

    def hash(value: self, seed: Long): Long =
      Discernible.finish(Discernible.step(seed, digest(value)))

    def equal(left: self, right: self): Boolean =
      val index = member(left)
      index == member(right) && ListCell.at(instances, index).equal(left, right)

    def residual(left: self, right: self): Boolean = equal(left, right)

  object Uuids extends Discernible.Derived[java.util.UUID]:
    def digest(value: java.util.UUID): Long =
      Discernible.step(value.getMostSignificantBits, value.getLeastSignificantBits)

    def hash(value: java.util.UUID): Long = Discernible.finish(digest(value))

    def hash(value: java.util.UUID, seed: Long): Long =
      Discernible.finish(Discernible.step(seed, digest(value)))

    def equal(left: java.util.UUID, right: java.util.UUID): Boolean =
      left.getMostSignificantBits == right.getMostSignificantBits &&
        left.getLeastSignificantBits == right.getLeastSignificantBits

    def residual(left: java.util.UUID, right: java.util.UUID): Boolean = equal(left, right)

  object Units extends Discernible.Exact[Unit]:
    def word(value: Unit): Long = 0L
    private[proscenium] override def native: Boolean = true

  // A set of the standard library's, by its elements whatever their order: equal when each
  // element of one has an equal element in the other and they are as many. The elements are
  // bucketed by their hashes, so that a comparison is linear.
  final class Unsorted[self] private[proscenium] (part: Discernible)
  extends Discernible.Derived[self]:
    private val each = erased(part)

    private def elements(value: self): sci.Iterable[Any] =
      scala.Universal.cast[sci.Iterable[Any]](value)

    def digest(value: self): Long =
      val all = elements(value)

      val sum = all.foldLeft(0L): (sum, element) => sum + Discernible.finish(each.digest(element))

      Discernible.step(sum, all.size.toLong)

    def hash(value: self): Long = Discernible.finish(digest(value))

    def hash(value: self, seed: Long): Long =
      Discernible.finish(Discernible.step(seed, digest(value)))

    def equal(left: self, right: self): Boolean =
      val lefts = elements(left)
      val rights = elements(right)

      lefts.size == rights.size && locally:
        val buckets = scala.collection.mutable.LongMap[sci.List[Any]]()

        rights.foreach: element =>
          val code = each.hash(element)
          buckets(code) = element :: buckets.getOrElse(code, sci.Nil)

        lefts.forall: element =>
          buckets.getOrElse(each.hash(element), sci.Nil).exists(each.equal(element, _))

    def residual(left: self, right: self): Boolean = equal(left, right)

  // A map of the standard library's, by its entries whatever their order.
  final class Associative[self] private[proscenium] (key: Discernible, value: Discernible)
  extends Discernible.Derived[self]:
    private val keys = erased(key)
    private val values = erased(value)

    private def entries(map: self): sci.Map[Any, Any] =
      scala.Universal.cast[sci.Map[Any, Any]](map)

    def digest(map: self): Long =
      val all = entries(map)

      val sum = all.foldLeft(0L): (sum, entry) =>
        sum + Discernible.finish(Discernible.step(keys.digest(entry(0)), values.digest(entry(1))))

      Discernible.step(sum, all.size.toLong)

    def hash(map: self): Long = Discernible.finish(digest(map))
    def hash(map: self, seed: Long): Long = Discernible.finish(Discernible.step(seed, digest(map)))

    def equal(left: self, right: self): Boolean =
      val lefts = entries(left)
      val rights = entries(right)

      lefts.size == rights.size && locally:
        val buckets = scala.collection.mutable.LongMap[sci.List[(Any, Any)]]()

        rights.foreach: entry =>
          val code = keys.hash(entry(0))
          buckets(code) = entry :: buckets.getOrElse(code, sci.Nil)

        lefts.forall: (key, value) =>
          buckets.getOrElse(keys.hash(key), sci.Nil).exists: entry =>
            keys.equal(key, entry(0)) && values.equal(value, entry(1))

    def residual(left: self, right: self): Boolean = equal(left, right)

  // The standard library's `Option`: empty, or its one element.
  final class Optioned[self] private[proscenium] (part: Discernible)
  extends Discernible.Derived[self]:
    private val each = erased(part)

    private def option(value: self): scala.Option[Any] =
      scala.Universal.cast[scala.Option[Any]](value)

    def digest(value: self): Long = option(value) match
      case scala.Some(element) => Discernible.step(1L, each.digest(element))
      case _                   => 0L

    def hash(value: self): Long = Discernible.finish(digest(value))

    def hash(value: self, seed: Long): Long =
      Discernible.finish(Discernible.step(seed, digest(value)))

    def equal(left: self, right: self): Boolean = (option(left), option(right)) match
      case (scala.Some(left), scala.Some(right)) => each.equal(left, right)
      case (scala.Some(_), _)                    => false
      case (_, scala.Some(_))                    => false
      case _                                     => true

    def residual(left: self, right: self): Boolean = equal(left, right)

// The tuples' instances and `Unit`'s, which have no companion of their own to be given in:
// `Discernible`'s companion inherits them, and prefers what it gives itself.
trait Aggregate:
  import Aggregate.{Part, Fieldwise}

  given tuple1: [a] => (a: Part[a]) => (scala.Tuple1[a] is Discernible) =
    Fieldwise(List(a))

  given tuple2: [a, b] => (a: Part[a], b: Part[b]) => ((a, b) is Discernible) =
    Fieldwise(List(a, b))

  given tuple3: [a, b, c] => (a: Part[a], b: Part[b], c: Part[c]) => ((a, b, c) is Discernible) =
    Fieldwise(List(a, b, c))

  given tuple4: [a, b, c, d] => (a: Part[a], b: Part[b], c: Part[c], d: Part[d])
  =>  ( (a, b, c, d) is Discernible ) =

    Fieldwise(List(a, b, c, d))

  given tuple5: [a, b, c, d, e] => (a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e])
  =>  ( (a, b, c, d, e) is Discernible ) =

    Fieldwise(List(a, b, c, d, e))

  given tuple6: [a, b, c, d, e, f]
  =>  ( a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f] )
  =>  ( (a, b, c, d, e, f) is Discernible ) =

    Fieldwise(List(a, b, c, d, e, f))

  given tuple7: [a, b, c, d, e, f, g]
  =>  ( a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f], g: Part[g] )
  =>  ( (a, b, c, d, e, f, g) is Discernible ) =

    Fieldwise(List(a, b, c, d, e, f, g))

  given tuple8: [a, b, c, d, e, f, g, h]
  =>  ( a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f], g: Part[g],
      h: Part[h] )
  =>  ( (a, b, c, d, e, f, g, h) is Discernible ) =

    Fieldwise(List(a, b, c, d, e, f, g, h))

  given tuple9: [a, b, c, d, e, f, g, h, i]
  =>  ( a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f], g: Part[g],
      h: Part[h], i: Part[i] )
  =>  ( (a, b, c, d, e, f, g, h, i) is Discernible ) =

    Fieldwise(List(a, b, c, d, e, f, g, h, i))

  given tuple10: [a, b, c, d, e, f, g, h, i, j]
  =>  ( a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f], g: Part[g],
      h: Part[h], i: Part[i], j: Part[j] )
  =>  ( (a, b, c, d, e, f, g, h, i, j) is Discernible ) =

    Fieldwise(List(a, b, c, d, e, f, g, h, i, j))

  given tuple11: [a, b, c, d, e, f, g, h, i, j, k]
  =>  ( a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f], g: Part[g],
      h: Part[h], i: Part[i], j: Part[j], k: Part[k] )
  =>  ( (a, b, c, d, e, f, g, h, i, j, k) is Discernible ) =

    Fieldwise(List(a, b, c, d, e, f, g, h, i, j, k))

  given tuple12: [a, b, c, d, e, f, g, h, i, j, k, l]
  =>  ( a: Part[a], b: Part[b], c: Part[c], d: Part[d], e: Part[e], f: Part[f], g: Part[g],
      h: Part[h], i: Part[i], j: Part[j], k: Part[k], l: Part[l] )
  =>  ( (a, b, c, d, e, f, g, h, i, j, k, l) is Discernible ) =

    Fieldwise(List(a, b, c, d, e, f, g, h, i, j, k, l))

  // The standard library's immutable collections, and a few of its and the JDK's value types,
  // for code at a boundary with them: a sequence element by element in order, a set and a
  // map whatever their order, an `Option` by its element. `BigInt`, `BigDecimal`, a `Charset`
  // and a file's `Path` are values whose own `equals` and `hashCode` are trusted.
  given stdlibSeq: [element, sequence <: sci.Seq[element]] => (element: Part[element])
  =>  ( sequence is Discernible ) =

    new Aggregate.Sequential[sequence](element)

  given stdlibSet: [element, set <: sci.Set[element]] => (element: Part[element])
  =>  ( set is Discernible ) =

    new Aggregate.Unsorted[set](element)

  given stdlibMap: [key, value, map <: sci.Map[key, value]]
  =>  ( key: Part[key], value: Part[value] )
  =>  ( map is Discernible ) =

    new Aggregate.Associative[map](key, value)

  given stdlibOption: [element, option <: scala.Option[element]] => (element: Part[element])
  =>  ( option is Discernible ) =

    new Aggregate.Optioned[option](element)

  // `None` alone has one value, and no element type from which `stdlibOption` could be made.
  given stdlibNone: (scala.None.type is Discernible) =
    scala.Universal.cast[scala.None.type is Discernible](Equatable.Universal)

  given bigInt: (scala.math.BigInt is Discernible) =
    scala.Universal.cast[scala.math.BigInt is Discernible](Equatable.Universal)

  given bigDecimal: (scala.math.BigDecimal is Discernible) =
    scala.Universal.cast[scala.math.BigDecimal is Discernible](Equatable.Universal)

  given charset: [charset <: java.nio.charset.Charset] => (charset is Discernible) =
    scala.Universal.cast[charset is Discernible](Equatable.Universal)

  // A class is one object, and its `equals` is `eq`.
  given javaClass: [cls <: java.lang.Class[?]] => (cls is Discernible) =
    scala.Universal.cast[cls is Discernible](Equatable.Universal)

  given filePath: [path <: java.nio.file.Path] => (path is Discernible) =
    scala.Universal.cast[path is Discernible](Equatable.Universal)

  // A UUID is its two halves, the most significant first.
  // Typed as an instance for `UUID`, not as the object's singleton type, which the universal
  // instance would otherwise tie with wherever the other is not more specific.
  given uuid: (java.util.UUID is Discernible) = Aggregate.Uuids

  // An instant is a value of the JDK whose `equals` and `hashCode` compare its seconds and
  // nanoseconds, and are trusted as `BigInt`'s are.
  given instant: (java.time.Instant is Discernible) =
    scala.Universal.cast[java.time.Instant is Discernible](Equatable.Universal)
