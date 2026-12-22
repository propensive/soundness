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

// The leaves of a `Sequence`: each is an array of no more than thirty-two elements, and is an
// array of references or of one of the eight primitive types, so that a sequence of `Int`s
// holds no boxes. A leaf is known here only as an `AnyRef`, and every operation on one says
// which kind of array it is: the kind a tree records for all its leaves, or, for a tree whose
// leaves differ (`Mixed`), the kind each leaf's own class says.
//
// A leaf is written only by `write` and by the copies made here, and only while it is new, or
// belongs to the one exclusive `Buffer` that is filling it: that is what the two kinds of
// cast below assert, and nothing outside this object writes an element.
private[proscenium] object Leaf:
  inline val References = 0
  inline val Ints = 1
  inline val Longs = 2
  inline val Doubles = 3
  inline val Floats = 4
  inline val Shorts = 5
  inline val Chars = 6
  inline val Bytes = 7
  inline val Booleans = 8
  inline val Mixed = 9

  inline val Width = 32

  type Slots = scala.Array[AnyRef | Null]

  // [transfer] freeze: the leaf was made by the operation which has finished writing it
  def seal(consume leaf: AnyRef^): AnyRef = caps.unsafe.unsafeAssumePure(leaf)

  // The kind a leaf's own class says it is.
  def kind(leaf: AnyRef^{caps.any.rd}): Int =
    if leaf.isInstanceOf[scala.Array[AnyRef]] then References
    else if leaf.isInstanceOf[scala.Array[Int]] then Ints
    else if leaf.isInstanceOf[scala.Array[Long]] then Longs
    else if leaf.isInstanceOf[scala.Array[Double]] then Doubles
    else if leaf.isInstanceOf[scala.Array[Float]] then Floats
    else if leaf.isInstanceOf[scala.Array[Short]] then Shorts
    else if leaf.isInstanceOf[scala.Array[Char]] then Chars
    else if leaf.isInstanceOf[scala.Array[Byte]] then Bytes
    else Booleans

  // The kind of one leaf of a tree of `kind`.
  inline def actual(leaf: AnyRef, kind: Int): Int = if kind == Mixed then Leaf.kind(leaf) else kind

  // Whether `value` can be kept in a leaf of `kind` as it is. The kinds which are asked about
  // most are asked about first, and the rest left to a method of their own, so that this one
  // is small enough to be compiled into whatever calls it.
  def fits(kind: Int, value: Any): Boolean =
    kind == References || (if kind == Ints then value.isInstanceOf[java.lang.Integer] else suits(kind, value))

  private def suits(kind: Int, value: Any): Boolean = (kind: @scala.annotation.switch) match
    case Longs    => value.isInstanceOf[java.lang.Long]
    case Doubles  => value.isInstanceOf[java.lang.Double]
    case Floats   => value.isInstanceOf[java.lang.Float]
    case Shorts   => value.isInstanceOf[java.lang.Short]
    case Chars    => value.isInstanceOf[java.lang.Character]
    case Bytes    => value.isInstanceOf[java.lang.Byte]
    case Booleans => value.isInstanceOf[java.lang.Boolean]
    case _        => true

  // A new leaf of `kind`, which is not `Mixed`, with room for `length` elements.
  def allocate(kind: Int, length: Int): AnyRef =
    val leaf: AnyRef^ = (kind: @scala.annotation.switch) match
      case Ints     => new scala.Array[Int](length)
      case Longs    => new scala.Array[Long](length)
      case Doubles  => new scala.Array[Double](length)
      case Floats   => new scala.Array[Float](length)
      case Shorts   => new scala.Array[Short](length)
      case Chars    => new scala.Array[Char](length)
      case Bytes    => new scala.Array[Byte](length)
      case Booleans => new scala.Array[Boolean](length)
      case _        => new scala.Array[AnyRef | Null](length)

    // [construction-fresh] the array is made here and written only before it is shared
    caps.unsafe.unsafeAssumePure(leaf)

  // The length of the array.
  def length(leaf: AnyRef, kind: Int): Int =
    if kind == References then Universal.cast[Slots](leaf).length else extent(leaf, kind)

  private def extent(leaf: AnyRef, kind: Int): Int = (actual(leaf, kind): @scala.annotation.switch) match
    case Ints     => Universal.cast[scala.Array[Int]](leaf).length
    case Longs    => Universal.cast[scala.Array[Long]](leaf).length
    case Doubles  => Universal.cast[scala.Array[Double]](leaf).length
    case Floats   => Universal.cast[scala.Array[Float]](leaf).length
    case Shorts   => Universal.cast[scala.Array[Short]](leaf).length
    case Chars    => Universal.cast[scala.Array[Char]](leaf).length
    case Bytes    => Universal.cast[scala.Array[Byte]](leaf).length
    case Booleans => Universal.cast[scala.Array[Boolean]](leaf).length
    case _        => Universal.cast[Slots](leaf).length

  // The element at `index`, boxed if the leaf is of primitives.
  def read(leaf: AnyRef, kind: Int, index: Int): Any =
    if kind == References then Universal.cast[Slots](leaf)(index)
    else if kind == Ints then Universal.cast[scala.Array[Int]](leaf)(index)
    else other(leaf, kind, index)

  private def other(leaf: AnyRef, kind: Int, index: Int): Any =
    (actual(leaf, kind): @scala.annotation.switch) match
      case Ints     => Universal.cast[scala.Array[Int]](leaf)(index)
      case Longs    => Universal.cast[scala.Array[Long]](leaf)(index)
      case Doubles  => Universal.cast[scala.Array[Double]](leaf)(index)
      case Floats   => Universal.cast[scala.Array[Float]](leaf)(index)
      case Shorts   => Universal.cast[scala.Array[Short]](leaf)(index)
      case Chars    => Universal.cast[scala.Array[Char]](leaf)(index)
      case Bytes    => Universal.cast[scala.Array[Byte]](leaf)(index)
      case Booleans => Universal.cast[scala.Array[Boolean]](leaf)(index)
      case _        => Universal.cast[Slots](leaf)(index)

  // Writes `value`, which fits, at `index` of a leaf which is new or owned.
  def write(leaf: AnyRef, kind: Int, index: Int, value: Any): Unit =
    // [ownership] the leaf is new, or belongs to the exclusive buffer which is writing it
    if kind == References then
      Universal.cast[Slots^](leaf)(index) = Universal.cast[AnyRef | Null](value)
    else if kind == Ints then
      Universal.cast[scala.Array[Int]^](leaf)(index) = Universal.cast[Int](value)
    else put(leaf, kind, index, value)

  private def put(leaf: AnyRef, kind: Int, index: Int, value: Any): Unit =
    (actual(leaf, kind): @scala.annotation.switch) match
      // [ownership] the leaf is new, or belongs to the exclusive buffer which is writing it
      case Ints =>
        Universal.cast[scala.Array[Int]^](leaf)(index) = Universal.cast[Int](value)

      case Longs =>
        Universal.cast[scala.Array[Long]^](leaf)(index) = Universal.cast[Long](value)

      case Doubles =>
        Universal.cast[scala.Array[Double]^](leaf)(index) = Universal.cast[Double](value)

      case Floats =>
        Universal.cast[scala.Array[Float]^](leaf)(index) = Universal.cast[Float](value)

      case Shorts =>
        Universal.cast[scala.Array[Short]^](leaf)(index) = Universal.cast[Short](value)

      case Chars =>
        Universal.cast[scala.Array[Char]^](leaf)(index) = Universal.cast[Char](value)

      case Bytes =>
        Universal.cast[scala.Array[Byte]^](leaf)(index) = Universal.cast[Byte](value)

      case Booleans =>
        Universal.cast[scala.Array[Boolean]^](leaf)(index) = Universal.cast[Boolean](value)

      case _ =>
        Universal.cast[Slots^](leaf)(index) = Universal.cast[AnyRef | Null](value)

  // Copies `count` elements between two leaves of one kind; the target is new or owned.
  def move(source: AnyRef, from: Int, target: AnyRef, to: Int, count: Int): Unit =
    java.lang.System.arraycopy(source, from, target, to, count)

  // The `length` elements from `start`, in a new leaf with `before` unused places in front of
  // them and `after` behind: a leaf of the same kind, or, if `references`, of references.
  def spaced
    ( leaf:       AnyRef,
      kind:       Int,
      start:      Int,
      length:     Int,
      before:     Int,
      after:      Int,
      references: Boolean )
  :   AnyRef =

    val own = actual(leaf, kind)

    if references && own != References then
      val result = allocate(References, before + length + after)
      var index = 0

      // Terminated by the length.
      while index < length do
        put(result, References, before + index, other(leaf, own, start + index))
        index += 1

      result
    else
      val result = allocate(own, before + length + after)
      move(leaf, start, result, before, length)
      result

  // The `length` elements from `start` of a leaf, which is not `Mixed`, in the opposite order.
  def turned(leaf: AnyRef, kind: Int, start: Int, length: Int): AnyRef =
    val result = allocate(kind, length)
    val end = start + length - 1
    var index = 0

    if kind == References then
      val source = Universal.cast[Slots](leaf)
      // [ownership] the leaf is new, and written only here
      val target = Universal.cast[Slots^](result)

      // Terminated by the length.
      while index < length do
        target(index) = source(end - index)
        index += 1
    else if kind == Ints then
      val source = Universal.cast[scala.Array[Int]](leaf)
      // [ownership] the leaf is new, and written only here
      val target = Universal.cast[scala.Array[Int]^](result)

      // Terminated by the length.
      while index < length do
        target(index) = source(end - index)
        index += 1
    else
      // Terminated by the length.
      while index < length do
        put(result, kind, index, other(leaf, kind, end - index))
        index += 1

    result

  // The elements from `from` until `until`, as a leaf of exactly that length and the same
  // kind.
  def range(leaf: AnyRef, kind: Int, from: Int, until: Int): AnyRef =
    if kind == References
    then java.util.Arrays.copyOfRange(Universal.cast[Slots](leaf), from, until).nn
    else if kind == Ints
    then java.util.Arrays.copyOfRange(Universal.cast[scala.Array[Int]](leaf), from, until).nn
    else spaced(leaf, kind, from, until - from, 0, 0, false)

  // A leaf of the one element: of `kind`, if the element fits, and of references if not.
  def single(kind: Int, value: Any): AnyRef =
    if kind == References || kind == Mixed then
      val result: Slots^ = new scala.Array[AnyRef | Null](1)
      result(0) = Universal.cast[AnyRef | Null](value)
      seal(result)
    else
      val own = if fits(kind, value) then kind else References
      val result = allocate(own, 1)
      put(result, own, 0, value)
      result

  // The first `length` elements and then `value`: of the same kind if the value fits, and of
  // references if it does not.
  def appended(leaf: AnyRef, kind: Int, length: Int, value: Any, room: Int): AnyRef =
    if kind == References then
      val result: Slots^ = new scala.Array[AnyRef | Null](length + room)
      java.lang.System.arraycopy(Universal.cast[Slots](leaf), 0, result, 0, length)
      result(length) = Universal.cast[AnyRef | Null](value)
      seal(result)
    else if kind == Ints && value.isInstanceOf[java.lang.Integer] then
      val result: scala.Array[Int]^ = new scala.Array[Int](length + room)
      java.lang.System.arraycopy(Universal.cast[scala.Array[Int]](leaf), 0, result, 0, length)
      result(length) = Universal.cast[Int](value)
      seal(result)
    else
      val own = actual(leaf, kind)
      val fit = fits(own, value)
      val result = spaced(leaf, own, 0, length, 0, room, !fit)
      put(result, if fit then own else References, length, value)
      result

  // `value` and then the `length` elements from `start`, with `room` places for the two: the
  // value is in the last of them, and those before it are unused.
  def prepended(leaf: AnyRef, kind: Int, start: Int, length: Int, value: Any, room: Int): AnyRef =
    if kind == References then
      val result: Slots^ = new scala.Array[AnyRef | Null](length + room)
      java.lang.System.arraycopy(Universal.cast[Slots](leaf), start, result, room, length)
      result(room - 1) = Universal.cast[AnyRef | Null](value)
      seal(result)
    else if kind == Ints && value.isInstanceOf[java.lang.Integer] then
      val result: scala.Array[Int]^ = new scala.Array[Int](length + room)
      java.lang.System.arraycopy(Universal.cast[scala.Array[Int]](leaf), start, result, room, length)
      result(room - 1) = Universal.cast[Int](value)
      seal(result)
    else
      val own = actual(leaf, kind)
      val fit = fits(own, value)
      val result = spaced(leaf, own, start, length, room, 0, !fit)
      put(result, if fit then own else References, room - 1, value)
      result

  // The `length` elements from `start`, with `before` unused places in front of them and
  // `after` behind, and `value` in the place `at` of the new leaf: of the same kind if the
  // value fits, and of references if it does not.
  def extended
    ( leaf:   AnyRef,
      kind:   Int,
      start:  Int,
      length: Int,
      before: Int,
      after:  Int,
      at:     Int,
      value:  Any )
  :   AnyRef =

    val own = actual(leaf, kind)
    val fit = fits(own, value)
    val result = spaced(leaf, own, start, length, before, after, !fit)
    put(result, if fit then own else References, at, value)
    result

  // The `length` elements from `start`, with `value` in place of the one `index` places on.
  def updated(leaf: AnyRef, kind: Int, start: Int, length: Int, index: Int, value: Any): AnyRef =
    if kind == References then
      val result: Slots^ =
        java.util.Arrays.copyOfRange(Universal.cast[Slots](leaf), start, start + length).nn

      result(index) = Universal.cast[AnyRef | Null](value)
      seal(result)
    else if kind == Ints && value.isInstanceOf[java.lang.Integer] then
      val result: scala.Array[Int]^ =
        java.util.Arrays.copyOfRange(Universal.cast[scala.Array[Int]](leaf), start, start + length).nn

      result(index) = Universal.cast[Int](value)
      seal(result)
    else
      val own = actual(leaf, kind)
      val fit = fits(own, value)
      val result = spaced(leaf, own, start, length, 0, 0, !fit)
      put(result, if fit then own else References, index, value)
      result

  // The `length` elements from `start`, each put through `lambda`, as a leaf of `target`. A
  // function from a primitive to a primitive is called as one, so that nothing is boxed
  // between a leaf of the one and a leaf of the other.
  def mapped
    ( leaf: AnyRef, kind: Int, start: Int, length: Int, lambda: Any => Any, target: Int )
  :   AnyRef =

    val own = actual(leaf, kind)
    var index = 0

    if target == References then
      val result: Slots^ = new scala.Array[AnyRef | Null](length)

      if own == References then
        val array = Universal.cast[Slots](leaf)

        // Terminated by the length.
        while index < length do
          result(index) = Universal.cast[AnyRef | Null](lambda(array(start + index)))
          index += 1
      else
        // Terminated by the length.
        while index < length do
          result(index) = Universal.cast[AnyRef | Null](lambda(other(leaf, own, start + index)))
          index += 1

      seal(result)
    else if target == Ints then
      val result: scala.Array[Int]^ = new scala.Array[Int](length)

      if own == Ints then
        val array = Universal.cast[scala.Array[Int]](leaf)
        val typed = Universal.cast[Int => Int](lambda)

        // Terminated by the length.
        while index < length do
          result(index) = typed(array(start + index))
          index += 1
      else
        // Terminated by the length.
        while index < length do
          result(index) = Universal.cast[Int](lambda(other(leaf, own, start + index)))
          index += 1

      seal(result)
    else if target == Longs then
      val result: scala.Array[Long]^ = new scala.Array[Long](length)

      if own == Longs then
        val array = Universal.cast[scala.Array[Long]](leaf)
        val typed = Universal.cast[Long => Long](lambda)

        // Terminated by the length.
        while index < length do
          result(index) = typed(array(start + index))
          index += 1
      else if own == Ints then
        val array = Universal.cast[scala.Array[Int]](leaf)
        val typed = Universal.cast[Int => Long](lambda)

        // Terminated by the length.
        while index < length do
          result(index) = typed(array(start + index))
          index += 1
      else
        // Terminated by the length.
        while index < length do
          result(index) = Universal.cast[Long](lambda(other(leaf, own, start + index)))
          index += 1

      seal(result)
    else if target == Doubles then
      val result: scala.Array[Double]^ = new scala.Array[Double](length)

      if own == Doubles then
        val array = Universal.cast[scala.Array[Double]](leaf)
        val typed = Universal.cast[Double => Double](lambda)

        // Terminated by the length.
        while index < length do
          result(index) = typed(array(start + index))
          index += 1
      else if own == Ints then
        val array = Universal.cast[scala.Array[Int]](leaf)
        val typed = Universal.cast[Int => Double](lambda)

        // Terminated by the length.
        while index < length do
          result(index) = typed(array(start + index))
          index += 1
      else
        // Terminated by the length.
        while index < length do
          result(index) = Universal.cast[Double](lambda(other(leaf, own, start + index)))
          index += 1

      seal(result)
    else
      val result = allocate(target, length)

      // Terminated by the length.
      while index < length do
        put(result, target, index, lambda(other(leaf, own, start + index)))
        index += 1

      result

  // The `length` elements from `start`, each handed to `lambda`: as a primitive, if the leaf
  // is of one a function can take unboxed.
  def each(leaf: AnyRef, kind: Int, start: Int, length: Int, lambda: Any => Unit): Unit =
    val own = actual(leaf, kind)
    val end = start + length
    var index = start

    if own == References then
      val array = Universal.cast[Slots](leaf)

      // Terminated by the end.
      while index < end do
        lambda(array(index))
        index += 1
    else if own == Ints then
      val array = Universal.cast[scala.Array[Int]](leaf)
      val typed = Universal.cast[Int => Unit](lambda)

      // Terminated by the end.
      while index < end do
        typed(array(index))
        index += 1
    else if own == Longs then
      val array = Universal.cast[scala.Array[Long]](leaf)
      val typed = Universal.cast[Long => Unit](lambda)

      // Terminated by the end.
      while index < end do
        typed(array(index))
        index += 1
    else if own == Doubles then
      val array = Universal.cast[scala.Array[Double]](leaf)
      val typed = Universal.cast[Double => Unit](lambda)

      // Terminated by the end.
      while index < end do
        typed(array(index))
        index += 1
    else
      // Terminated by the end.
      while index < end do
        lambda(other(leaf, own, index))
        index += 1

  // Whether two leaves of one primitive type, `array`, hold the same `length` elements from
  // their starts, as `same` compares one of each. It is a loop written here, since the
  // comparison of two ranges which Java has is not in every platform's library.
  private inline def alike[array]
    ( left: AnyRef, leftStart: Int, right: AnyRef, rightStart: Int, length: Int )
    ( inline same: (array, array, Int, Int) => Boolean )
  :   Boolean =

    val first = Universal.cast[array](left)
    val second = Universal.cast[array](right)
    var index = 0
    var matched = true

    // Terminated by the length, or by a difference.
    while matched && index < length do
      matched = same(first, second, leftStart + index, rightStart + index)
      index += 1

    matched

  // Whether `length` elements of one leaf, from `leftStart`, are equal to as many of another,
  // from `rightStart`, each to each, as `==` has it. Two leaves of one integral kind are
  // compared as arrays; floating-point elements are compared one by one, since `==` and the
  // comparison of arrays differ over a NaN and over the two zeros.
  def equal
    ( left:       AnyRef,
      leftKind:   Int,
      leftStart:  Int,
      right:      AnyRef,
      rightKind:  Int,
      rightStart: Int,
      length:     Int )
  :   Boolean =

    val own = actual(left, leftKind)
    var index = 0
    var same = true

    if own != actual(right, rightKind) then
      val second = actual(right, rightKind)

      // Terminated by the length, or by a difference.
      while same && index < length do
        same = Universal.equal(other(left, own, leftStart + index), other(right, second, rightStart + index))
        index += 1

      same
    else (own: @scala.annotation.switch) match
      case Ints =>
        alike[scala.Array[Int]](left, leftStart, right, rightStart, length): (first, second, at, to) =>
          first(at) == second(to)

      case Longs =>
        alike[scala.Array[Long]](left, leftStart, right, rightStart, length): (first, second, at, to) =>
          first(at) == second(to)

      case Shorts =>
        alike[scala.Array[Short]](left, leftStart, right, rightStart, length): (first, second, at, to) =>
          first(at) == second(to)

      case Chars =>
        alike[scala.Array[Char]](left, leftStart, right, rightStart, length): (first, second, at, to) =>
          first(at) == second(to)

      case Bytes =>
        alike[scala.Array[Byte]](left, leftStart, right, rightStart, length): (first, second, at, to) =>
          first(at) == second(to)

      case Booleans =>
        alike[scala.Array[Boolean]](left, leftStart, right, rightStart, length): (first, second, at, to) =>
          first(at) == second(to)

      case References =>
        val first = Universal.cast[Slots](left)
        val second = Universal.cast[Slots](right)

        // Terminated by the length, or by a difference.
        while same && index < length do
          same = Universal.equal(first(leftStart + index), second(rightStart + index))
          index += 1

        same

      case _ =>
        // Terminated by the length, or by a difference.
        while same && index < length do
          same = Universal.equal(other(left, own, leftStart + index), other(right, own, rightStart + index))
          index += 1

        same

  // The hash of the elements before these, `seed`, carried over the `length` elements from
  // `start`. An `Int` is its own hash.
  def hash(leaf: AnyRef, kind: Int, start: Int, length: Int, seed: Int): Int =
    val own = actual(leaf, kind)
    val end = start + length
    var index = start
    var hash = seed

    if own == Ints then
      val array = Universal.cast[scala.Array[Int]](leaf)

      // Terminated by the end.
      while index < end do
        hash = hash*31 + array(index)
        index += 1
    else if own == References then
      val array = Universal.cast[Slots](leaf)

      // Terminated by the end.
      while index < end do
        hash = hash*31 + Universal.hash(array(index))
        index += 1
    else
      // Terminated by the end.
      while index < end do
        hash = hash*31 + Universal.hash(other(leaf, own, index))
        index += 1

    hash

  // Whether any of the `length` elements from `start` is `value`, as `==` has it.
  def has(leaf: AnyRef, kind: Int, start: Int, length: Int, value: Any): Boolean =
    val own = actual(leaf, kind)
    val end = start + length
    var index = start
    var found = false

    if own == Ints && value.isInstanceOf[java.lang.Integer] then
      val array = Universal.cast[scala.Array[Int]](leaf)
      val sought = Universal.cast[Int](value)

      // Terminated by the end, or by the element.
      while !found && index < end do
        found = array(index) == sought
        index += 1
    else if own == References then
      val array = Universal.cast[Slots](leaf)

      // Terminated by the end, or by the element.
      while !found && index < end do
        found = Universal.equal(array(index), value)
        index += 1
    else
      // Terminated by the end, or by the element.
      while !found && index < end do
        found = Universal.equal(other(leaf, own, index), value)
        index += 1

    found

// The branches of a `Sequence`, and the operations on the tree they make. A branch is an array
// of thirty-four places: thirty-two for its children; one for its *sizes*, if it has them;
// and one which says whose it is.
//
// A branch at `level` (5 for one whose children are leaves, 10 for the one above, and so on)
// is *strict* if it has no sizes. Every child of a strict branch but the last then holds
// exactly `1 << level` elements, so that the child which holds a position is found by a shift
// alone. A branch which is *relaxed* has an array of thirty-three integers: the number of
// elements in its children up to and including each, and, last, how many children it has.
// Its children hold whatever those say. Appending keeps a tree strict; taking the front off
// one, adding to the front, or joining two makes relaxed branches where they are needed.
//
// A tree none of whose branches has sizes is strict throughout, and every leaf of one is full.
// Such a tree may begin part of the way along its first branches, at a position its sequence
// records (its *offset*), with nothing in the places before: that is how elements are added
// before the first of one, and taken from there, with every branch left strict. The operations
// here which are given the size of a strict branch are given where it ends, as if the places
// before its first element were filled. A tree which is not strict begins at its beginning.
//
// A branch is immutable once it is part of a `Sequence`. A `Buffer` writes the branches it
// made itself: each carries the buffer's *token* in its last place, and a branch above
// leaves carries with it the set of its leaves which are also the buffer's. Every operation
// here takes a token: with one, it writes the branches and leaves which carry it and copies
// the rest; with `null`, it copies whatever it changes, and what it makes carries none.
private[proscenium] object SequenceNode:
  inline val Width = 32
  inline val Sizes = 32
  inline val Owner = 33
  inline val Places = 34

  // The place in a branch's sizes which holds the number of its children.
  inline val Arity = 32

  type Branch = scala.Array[AnyRef | Null]
  type Table = scala.Array[Int]

  // Whose a branch is, and which of its leaves are that owner's too.
  final class Mark(val token: AnyRef):
    // [aliased-graph] written only by the one exclusive buffer whose token this is
    @caps.unsafe.untrackedCaptures var leaves: Int = 0

  // [transfer] freeze: the branch was made, or is owned, by the operation which has finished
  // writing it
  def seal(consume branch: Branch^): AnyRef = caps.unsafe.unsafeAssumePure(branch)

  // [transfer] freeze: the table was made by the operation which has finished writing it
  def settle(consume table: Table^): AnyRef = caps.unsafe.unsafeAssumePure(table)

  def branch(node: AnyRef | Null): Branch = Universal.cast[Branch](node)
  def child(node: AnyRef, slot: Int): AnyRef = Universal.cast[AnyRef](branch(node)(slot))
  def sizes(node: AnyRef): Table | Null = Universal.cast[Table | Null](branch(node)(Sizes))

  // The same two, written where they are used: the reads of a sequence are compiled into the
  // loops which call them, and a method called on a path which is seldom taken is left as a
  // call there, which costs the path beside it more than it costs its own.
  inline def below(inline node: AnyRef, inline slot: Int): AnyRef =
    Universal.cast[AnyRef](Universal.cast[Branch](node)(slot))

  inline def table(inline node: AnyRef): Table | Null =
    Universal.cast[Table | Null](Universal.cast[Branch](node)(Sizes))

  // The branch at the fourth level of a strict tree higher than that which holds `position`.
  def ancestor(root: AnyRef, shift: Int, position: Int): AnyRef =
    var node = root
    var level = shift

    // Terminated by the fourth level.
    while level > 15 do
      node = child(node, (position >>> level) & 31)
      level -= 5

    node

  def owned(node: AnyRef, token: AnyRef | Null): Boolean =
    token != null && locally:
      val mark = branch(node)(Owner)
      mark != null && Universal.eq(Universal.cast[Mark](mark).token, token)

  // Whether the leaf at `slot` of a branch above leaves is the token's.
  def holds(node: AnyRef, token: AnyRef | Null, slot: Int): Boolean =
    owned(node, token) && (Universal.cast[Mark](branch(node)(Owner)).leaves & (1 << slot)) != 0

  // Says that the leaf at `slot` of a branch which is the token's is the token's too.
  def claim(node: Branch^, token: AnyRef | Null, slot: Int): Unit =
    if token != null then
      val mark = Universal.cast[Mark](node(Owner))
      mark.leaves = mark.leaves | (1 << slot)

  // Every leaf beneath `node` which is the token's, and is an array of thirty-two of `kind`,
  // put into `into` from its place `count` for as long as there is room: how many it then
  // holds. A branch which is not the token's has nothing beneath it which is.
  def reclaim(node: AnyRef, level: Int, token: AnyRef | Null, kind: Int, into: Leaf.Slots^, count: Int)
  :   Int =

    var held = count

    if owned(node, token) then
      val own = branch(node)
      var slot = 0

      if level > 5 then
        // Terminated by the places of a branch.
        while slot < 32 do
          val below = own(slot)
          if below != null then held = reclaim(below, level - 5, token, kind, into, held)
          slot += 1
      else
        val leaves = Universal.cast[Mark](own(Owner)).leaves

        // Terminated by the places of a branch.
        while slot < 32 do
          val leaf = own(slot)

          if leaf != null && (leaves & (1 << slot)) != 0 && held < into.length
            && Leaf.kind(leaf) == kind && Leaf.length(leaf, kind) == Leaf.Width
          then
            into(held) = leaf
            held += 1

          slot += 1

    held

  def blank(token: AnyRef | Null): Branch^ =
    val result: Branch^ = new scala.Array[AnyRef | Null](Places)
    if token != null then result(Owner) = new Mark(token)
    result

  // The branch, to be written: itself if it is the token's, and a copy which is, if not. A
  // copy made for a token has sizes of its own, if it has any, and none of its leaves.
  def edit(node: AnyRef, token: AnyRef | Null): Branch^ =
    // [ownership] a branch which carries the token of an exclusive buffer is written by it
    if owned(node, token) then Universal.cast[Branch^](node) else
      val result: Branch^ = java.util.Arrays.copyOf(branch(node), Places).nn

      if token == null then result(Owner) = null else
        result(Owner) = new Mark(token)
        val table = sizes(node)
        if table != null then result(Sizes) = settle(java.util.Arrays.copyOf(table, 33).nn)

      result

  // The sizes of a branch which is being written, to be written themselves: its own if the
  // branch is the token's, and a copy, which the branch is given, if not.
  def tabulate(node: Branch^, token: AnyRef | Null): Table^ =
    val table = Universal.cast[Table](node(Sizes))

    // [ownership] the sizes of a branch which carries a token were copied for it by `edit`
    if token != null then Universal.cast[Table^](table) else
      val result: Table^ = java.util.Arrays.copyOf(table, 33).nn
      // [ownership] the copy is written only by the caller, which made the branch
      node(Sizes) = Universal.cast[AnyRef](result)
      Universal.cast[Table^](result)

  // How many children a branch of `size` elements has.
  def arity(node: AnyRef, level: Int, size: Int): Int =
    val table = sizes(node)
    if table == null then ((size - 1) >>> level) + 1 else table(Arity)

  // How many elements the children up to and including `slot` hold.
  def through(node: AnyRef, level: Int, size: Int, slot: Int): Int =
    val table = sizes(node)

    if table != null then table(slot) else
      val full = (slot + 1) << level
      if full < size then full else size

  def before(node: AnyRef, level: Int, size: Int, slot: Int): Int =
    if slot == 0 then 0 else through(node, level, size, slot - 1)

  // The child of a branch at `level` which holds `position`.
  def seat(node: AnyRef, level: Int, position: Int): Int =
    val table = sizes(node)

    if table == null then position >>> level else
      var slot = position >>> level

      // Terminated by the child which holds the position: a child holds no more than a full
      // one does, so it is this one or a later one.
      while table(slot) <= position do slot += 1
      slot

  // The sizes a strict branch of `count` children and `size` elements would have, with room
  // for more.
  def strict(level: Int, size: Int, count: Int): Table^ =
    val table: Table^ = new scala.Array[Int](33)
    var slot = 0

    // Terminated by the count.
    while slot < count do
      val full = (slot + 1) << level
      table(slot) = if full < size then full else size
      slot += 1

    table(Arity) = count
    table

  // Gives a branch being written sizes, if it is strict, so that it may cease to be.
  def relax(node: Branch^, level: Int, size: Int, count: Int): Unit =
    if node(Sizes) == null then node(Sizes) = settle(strict(level, size, count))

  // Takes the sizes from a branch being written if it does not need them: if every child but
  // the last is full.
  def tighten(node: Branch^, level: Int): Unit =
    val table = Universal.cast[Table | Null](node(Sizes))

    if table != null then
      val count = table(Arity)
      var slot = 0
      var dense = true

      // Terminated by the count.
      while dense && slot < count - 1 do
        dense = table(slot) == (slot + 1) << level
        slot += 1

      if dense then node(Sizes) = null

  // The leaf of a strict tree which holds `position`.
  // The branch above the leaf of a strict tree which holds `position`. The three least
  // depths, which hold a million elements between them, are written out: a loop over the
  // levels, inside a loop over positions, keeps the compiler from treating the outer one as
  // the counted loop it is, and costs more than the descent itself.
  def parent(root: AnyRef, shift: Int, position: Int): AnyRef =
    var node = root

    if shift != 5 then
      if shift != 10 then
        if shift != 15 then
          var level = shift

          // Terminated by the fourth level.
          while level > 15 do
            node = child(node, (position >>> level) & 31)
            level -= 5

        node = child(node, (position >>> 15) & 31)

      node = child(node, (position >>> 10) & 31)

    node

  // The leaf of a strict tree which holds `position`.
  def leaf(root: AnyRef, shift: Int, position: Int): AnyRef =
    child(parent(root, shift, position), (position >>> 5) & 31)

  // A strict branch of the two children, either of which may be missing.
  def above(first: AnyRef | Null, second: AnyRef | Null, token: AnyRef | Null): AnyRef =
    val result = blank(token)
    result(0) = first
    result(1) = second
    seal(result)

  // A strict branch at `level` with its children `by` places further on, or, if `by` is
  // negative, as many further back: the places they are moved into are empty.
  def shifted(node: AnyRef, level: Int, by: Int, token: AnyRef | Null): AnyRef =
    val result = blank(token)

    if by > 0 then java.lang.System.arraycopy(branch(node), 0, result, by, Width - by)
    else java.lang.System.arraycopy(branch(node), -by, result, 0, Width + by)

    if token != null && level == 5 && owned(node, token) then
      // The leaves have moved with their places, and are still the token's.
      val leaves = Universal.cast[Mark](branch(node)(Owner)).leaves
      Universal.cast[Mark](result(Owner)).leaves = if by > 0 then leaves << by else leaves >>> -by

    seal(result)

  // The strict tree with `leaf`, which is full, at `position`, which is within it and empty:
  // the branches on the way there are made if they are missing.
  def place
    ( node: AnyRef | Null, level: Int, position: Int, leaf: AnyRef, token: AnyRef | Null )
  :   AnyRef =

    val result = if node == null then blank(token) else edit(node, token)
    val slot = (position >>> level) & 31

    if level == 5 then
      result(slot) = leaf
      claim(result, token, slot)
    else result(slot) = place(result(slot), level - 5, position, leaf, token)

    seal(result)

  // The strict branch without what it holds before `position`, which is the first of a leaf
  // and is not the first position of the branch.
  def trim(node: AnyRef, level: Int, position: Int): AnyRef =
    val at = position >>> level
    val start = at << level
    val result = edit(node, null)
    var cleared = 0

    // Terminated by the child which holds the position.
    while cleared < at do
      result(cleared) = null
      cleared += 1

    if level > 5 && start != position
    then result(at) = trim(child(node, at), level - 5, position - start)

    seal(result)

  // A strict branch which begins at `from`, and not at its beginning, as one which begins at
  // its first child and says what each holds: the form in which it may be joined to another.
  def compact(node: AnyRef, level: Int, from: Int, size: Int): AnyRef =
    val first = from >>> level
    val count = ((size - 1) >>> level) + 1
    val left = count - first
    val start = first << level
    val result = blank(null)
    val table: Table^ = new scala.Array[Int](33)
    java.lang.System.arraycopy(branch(node), first, result, 0, left)

    if level > 5 && from != start then
      val end = start + (1 << level)

      result(0) =
        compact(child(node, first), level - 5, from - start, (if size < end then size else end) - start)

    var slot = 0

    // Terminated by the number of children left.
    while slot < left do
      val full = (first + slot + 1) << level
      table(slot) = (if full < size then full else size) - from
      slot += 1

    table(Arity) = left
    result(Sizes) = settle(table)
    tighten(result, level)
    seal(result)

  // A branch at `level` which holds the one leaf, at the end of a line of only children.
  def path(level: Int, leaf: AnyRef, token: AnyRef | Null): AnyRef =
    val result = blank(token)

    if level == 5 then
      result(0) = leaf
      claim(result, token, 0)
    else result(0) = path(level - 5, leaf, token)

    seal(result)

  // The tree with `leaf` after its last, or `null` if it has no room for one at this height.
  def pushLast
    ( node: AnyRef, level: Int, size: Int, leaf: AnyRef, length: Int, token: AnyRef | Null )
  :   AnyRef | Null =

    val count = arity(node, level, size)
    // Whether every child is full, so that one more leaves a strict branch strict.
    val dense = sizes(node) == null && size == count << level

    if level == 5 then
      if count == Width then null else
        val result = edit(node, token)
        result(count) = leaf
        claim(result, token, count)

        if !dense then
          relax(result, level, size, count)
          val table = tabulate(result, token)
          table(count) = size + length
          table(Arity) = count + 1
          tighten(result, level)

        seal(result)
    else
      val start = before(node, level, size, count - 1)
      val pushed = pushLast(child(node, count - 1), level - 5, size - start, leaf, length, token)

      if pushed != null then
        val result = edit(node, token)
        result(count - 1) = pushed
        if result(Sizes) != null then tabulate(result, token)(count - 1) = size + length
        seal(result)
      else if count == Width then null
      else
        val result = edit(node, token)
        result(count) = path(level - 5, leaf, token)

        if !dense then
          relax(result, level, size, count)
          val table = tabulate(result, token)
          table(count) = size + length
          table(Arity) = count + 1
          tighten(result, level)

        seal(result)

  // A branch one level above two trees of the same height, which are its children.
  def pair(first: AnyRef, firstSize: Int, second: AnyRef, secondSize: Int, level: Int)
    ( token: AnyRef | Null )
  :   AnyRef =

    val result = blank(token)
    val table: Table^ = new scala.Array[Int](33)
    result(0) = first
    result(1) = second
    table(0) = firstSize
    table(1) = firstSize + secondSize
    table(Arity) = 2
    result(Sizes) = settle(table)
    tighten(result, level)
    seal(result)

  // The tree with `leaf` before its first, or `null` if it has no room for one at this height.
  def pushFirst
    ( node: AnyRef, level: Int, size: Int, leaf: AnyRef, length: Int, token: AnyRef | Null )
  :   AnyRef | Null =

    val count = arity(node, level, size)

    if level == 5 then
      if count == Width then null else insertFirst(node, level, size, count, leaf, length, token)
    else
      val pushed =
        pushFirst(child(node, 0), level - 5, through(node, level, size, 0), leaf, length, token)

      if pushed != null then
        val result = edit(node, token)
        relax(result, level, size, count)
        val table = tabulate(result, token)
        result(0) = pushed
        var slot = 0

        // Terminated by the count.
        while slot < count do
          table(slot) += length
          slot += 1

        tighten(result, level)
        seal(result)
      else if count == Width then null
      else insertFirst(node, level, size, count, path(level - 5, leaf, token), length, token)

  // The branch with `first`, which holds `length` elements, before its children.
  private def insertFirst
    ( node:   AnyRef,
      level:  Int,
      size:   Int,
      count:  Int,
      first:  AnyRef,
      length: Int,
      token:  AnyRef | Null )
  :   AnyRef =

    val mine = owned(node, token)
    val leaves = if mine then Universal.cast[Mark](branch(node)(Owner)).leaves else 0
    val result = edit(node, token)
    relax(result, level, size, count)
    val table = tabulate(result, token)
    java.lang.System.arraycopy(result, 0, result, 1, count)
    result(0) = first
    var slot = count

    // Terminated by the first place.
    while slot > 0 do
      table(slot) = table(slot - 1) + length
      slot -= 1

    table(0) = length
    table(Arity) = count + 1

    if token != null then
      // The leaves have each moved one place along, and the new one is the token's.
      Universal.cast[Mark](result(Owner)).leaves = if level == 5 then (leaves << 1) | 1 else 0

    tighten(result, level)
    seal(result)

  // The tree with `value` at `position`. The leaf which is written is the token's own, or is
  // a copy; `kind` is the kind of the tree's leaves, and a value which does not fit one makes
  // the leaf one of references.
  def revise
    ( node:     AnyRef,
      level:    Int,
      size:     Int,
      kind:     Int,
      position: Int,
      value:    Any,
      token:    AnyRef | Null )
  :   AnyRef =

    val at = seat(node, level, position)
    val start = before(node, level, size, at)
    val span = through(node, level, size, at) - start
    val below = child(node, at)

    if level == 5 then
      if holds(node, token, at) && Leaf.fits(Leaf.actual(below, kind), value) then
        Leaf.write(below, kind, position - start, value)
        node
      else
        val result = edit(node, token)
        result(at) = Leaf.updated(below, kind, 0, span, position - start, value)
        claim(result, token, at)
        seal(result)
    else
      val revised = revise(below, level - 5, span, kind, position - start, value, token)

      if Universal.eq(revised, below) then node else
        val result = edit(node, token)
        result(at) = revised
        seal(result)

  // The first `keep` elements of a tree, where `keep` is more than none of them and fewer
  // than all, and the last of them is the last of its leaf.
  def keep(node: AnyRef, level: Int, size: Int, keep: Int, token: AnyRef | Null): AnyRef =
    val at = seat(node, level, keep - 1)
    val start = before(node, level, size, at)
    val end = through(node, level, size, at)
    val count = arity(node, level, size)
    val result = edit(node, token)
    var cleared = at + 1

    // Terminated by the count.
    while cleared < count do
      result(cleared) = null
      cleared += 1

    if end != keep then
      result(at) = SequenceNode.keep(child(node, at), level - 5, end - start, keep - start, token)

    if result(Sizes) != null then
      val table = tabulate(result, token)
      table(at) = keep
      table(Arity) = at + 1

    if token != null && level == 5 then
      val mark = Universal.cast[Mark](result(Owner))
      mark.leaves = mark.leaves & ((2 << at) - 1)

    seal(result)

  // The elements of a tree after its first `drop`, where `drop` is more than none of them and
  // fewer than all, and the first which is left is the first of its leaf.
  def drop(node: AnyRef, level: Int, size: Int, drop: Int, token: AnyRef | Null): AnyRef =
    val at = seat(node, level, drop)
    val start = before(node, level, size, at)
    val count = arity(node, level, size)
    val left = count - at
    val result = blank(token)
    val table: Table^ = new scala.Array[Int](33)
    java.lang.System.arraycopy(branch(node), at, result, 0, left)

    if start != drop then
      val span = through(node, level, size, at) - start
      result(0) = SequenceNode.drop(child(node, at), level - 5, span, drop - start, token)

    var slot = 0

    // Terminated by the number of children left.
    while slot < left do
      table(slot) = through(node, level, size, at + slot) - drop
      slot += 1

    table(Arity) = left
    result(Sizes) = settle(table)

    if token != null && level == 5 && owned(node, token) then
      val leaves = Universal.cast[Mark](branch(node)(Owner)).leaves
      Universal.cast[Mark](result(Owner)).leaves = leaves >>> at

    tighten(result, level)
    seal(result)

  // The leaf which holds `position`, with where it starts and how long it is put in `found`.
  def locate(root: AnyRef, shift: Int, size: Int, position: Int, found: Found^): Unit =
    var node = root
    var level = shift
    var span = size
    var index = position

    // Terminated by the level of the leaves.
    while level > 0 do
      val at = seat(node, level, index)
      val start = before(node, level, span, at)
      span = through(node, level, span, at) - start
      index -= start
      node = child(node, at)
      level -= 5

    found.leaf = node
    found.start = position - index
    found.length = span

  // Where a leaf was found: the leaf, the position of its first element, and its length.
  final class Found extends caps.Mutable:
    private var held: AnyRef | Null = null
    private var first: Int = 0
    private var count: Int = 0

    def leaf: AnyRef = Universal.cast[AnyRef](held)
    def start: Int = first
    def length: Int = count
    update def leaf_=(leaf: AnyRef): Unit = held = leaf
    update def start_=(start: Int): Unit = first = start
    update def length_=(length: Int): Unit = count = length

  // Every element of a tree in turn. A strict tree which does not begin at its beginning
  // begins at `skip`.
  def each(node: AnyRef, level: Int, skip: Int, size: Int, kind: Int, lambda: Any => Unit): Unit =
    val count = arity(node, level, size)
    var slot = skip >>> level
    var start = before(node, level, size, slot)

    // Terminated by the count.
    while slot < count do
      val end = through(node, level, size, slot)

      if level == 5 then Leaf.each(child(node, slot), kind, 0, end - start, lambda)
      else
        each
          ( child(node, slot), level - 5, if skip > start then skip - start else 0, end - start,
            kind, lambda )

      start = end
      slot += 1

  // A tree of the same shape, each of whose elements is one of this tree's put through
  // `lambda`, in leaves of `target`.
  def map
    ( node:   AnyRef,
      level:  Int,
      skip:   Int,
      size:   Int,
      kind:   Int,
      lambda: Any => Any,
      target: Int )
  :   AnyRef =

    val count = arity(node, level, size)
    val result = blank(null)
    var slot = skip >>> level
    var start = before(node, level, size, slot)

    // Terminated by the count.
    while slot < count do
      val end = through(node, level, size, slot)

      result(slot) =
        if level == 5 then Leaf.mapped(child(node, slot), kind, 0, end - start, lambda, target)
        else
          map
            ( child(node, slot), level - 5, if skip > start then skip - start else 0, end - start,
              kind, lambda, target )

      start = end
      slot += 1

    result(Sizes) = branch(node)(Sizes)
    seal(result)

  // The two trees as one. What comes back is a branch one level above the taller of them,
  // which has one child or two: the caller takes an only child as the tree.
  def merge
    ( left:       AnyRef,
      leftLevel:  Int,
      leftSize:   Int,
      right:      AnyRef,
      rightLevel: Int,
      rightSize:  Int,
      kind:       Int )
  :   AnyRef =

    if leftLevel == 0 && rightLevel == 0 then pair(left, leftSize, right, rightSize, 5)(null)
    else if leftLevel > rightLevel then
      val count = arity(left, leftLevel, leftSize)
      val start = before(left, leftLevel, leftSize, count - 1)

      val centre =
        merge
          ( child(left, count - 1), leftLevel - 5, leftSize - start, right, rightLevel, rightSize,
            kind )

      balance(leftLevel, kind, left, leftSize, count - 1, centre, leftSize - start + rightSize, null, 0)
    else if leftLevel < rightLevel then
      val first = through(right, rightLevel, rightSize, 0)

      val centre =
        merge(left, leftLevel, leftSize, child(right, 0), rightLevel - 5, first, kind)

      balance(rightLevel, kind, null, 0, 0, centre, leftSize + first, right, rightSize)
    else
      val count = arity(left, leftLevel, leftSize)
      val start = before(left, leftLevel, leftSize, count - 1)
      val first = through(right, rightLevel, rightSize, 0)
      val last = child(left, count - 1)
      val next = child(right, 0)

      // Two leaves stand side by side as they are; two branches may, if joining them left
      // them as they were.
      val centre =
        if leftLevel == 5 then null
        else merge(last, leftLevel - 5, leftSize - start, next, rightLevel - 5, first, kind)

      val apart =
        centre == null || arity(centre, leftLevel, leftSize - start + first) == 2
        && Universal.eq(child(centre, 0), last) && Universal.eq(child(centre, 1), next)

      val spliced = if apart then splice(leftLevel, left, leftSize, right, rightSize) else null

      if spliced != null then spliced else
        balance
          ( leftLevel,
            kind,
            left,
            leftSize,
            count - 1,
            if centre != null then centre else pair(last, leftSize - start, next, first, 5)(null),
            leftSize - start + first,
            right,
            rightSize )

  // Two branches at `level` as one tree, without a child of either being changed, if there
  // are few enough of them for what they hold; `null` if there are too many, and they are to
  // be made fewer. As `merge`, what comes back is a branch above, of one child or two.
  private def splice(level: Int, left: AnyRef, leftSize: Int, right: AnyRef, rightSize: Int)
  :   AnyRef | Null =

    val leftCount = arity(left, level, leftSize)
    val rightCount = arity(right, level, rightSize)
    val total = leftCount + rightCount
    var places = leftSize + rightSize
    var slot = 0

    if level > 5 then
      places = 0

      // Terminated by the left's children.
      while slot < leftCount do
        val span = through(left, level, leftSize, slot) - before(left, level, leftSize, slot)
        places += arity(child(left, slot), level - 5, span)
        slot += 1

      slot = 0

      // Terminated by the right's children.
      while slot < rightCount do
        val span = through(right, level, rightSize, slot) - before(right, level, rightSize, slot)
        places += arity(child(right, slot), level - 5, span)
        slot += 1

    if total > ((places - 1) >>> 5) + 3 then null else
      val above = blank(null)
      val table: Table^ = new scala.Array[Int](33)

      if total > Width then
        above(0) = left
        above(1) = right
        table(0) = leftSize
        table(1) = leftSize + rightSize
        table(Arity) = 2
      else
        above(0) = adjoin(level, left, leftSize, leftCount, right, rightSize, rightCount)
        table(0) = leftSize + rightSize
        table(Arity) = 1

      above(Sizes) = settle(table)
      seal(above)

  // One branch of the children of two.
  private def adjoin
    ( level:      Int,
      left:       AnyRef,
      leftSize:   Int,
      leftCount:  Int,
      right:      AnyRef,
      rightSize:  Int,
      rightCount: Int )
  :   AnyRef =

    val node = blank(null)
    val table: Table^ = new scala.Array[Int](33)
    java.lang.System.arraycopy(branch(left), 0, node, 0, leftCount)
    java.lang.System.arraycopy(branch(right), 0, node, leftCount, rightCount)
    var slot = 0

    // Terminated by the left's children.
    while slot < leftCount do
      table(slot) = through(left, level, leftSize, slot)
      slot += 1

    slot = 0

    // Terminated by the right's children.
    while slot < rightCount do
      table(leftCount + slot) = leftSize + through(right, level, rightSize, slot)
      slot += 1

    table(Arity) = leftCount + rightCount
    node(Sizes) = settle(table)
    tighten(node, level)
    seal(node)

  // The children of `left` before its last, those of `centre`, and those of `right` after
  // its first, as the children of one branch at `level` or of two, under a branch above them.
  // Too many children which are not full are first made fewer: that is what keeps a tree
  // which has been joined many times as shallow as one which has not.
  private def balance
    ( level:      Int,
      kind:       Int,
      left:       AnyRef | Null,
      leftSize:   Int,
      taken:      Int,
      centre:     AnyRef,
      centreSize: Int,
      right:      AnyRef | Null,
      rightSize:  Int )
  :   AnyRef =

    val centred = arity(centre, level, centreSize)
    val after = if right == null then 0 else arity(right, level, rightSize) - 1
    val total = taken + centred + after
    val items: Branch^ = new scala.Array[AnyRef | Null](total)
    val spans: Table^ = new scala.Array[Int](total)
    var filled = 0
    var slot = 0

    if left != null then
      // Terminated by the number of children taken.
      while slot < taken do
        items(filled) = child(left, slot)
        spans(filled) = through(left, level, leftSize, slot) - before(left, level, leftSize, slot)
        filled += 1
        slot += 1

    slot = 0

    // Terminated by the centre's children.
    while slot < centred do
      items(filled) = child(centre, slot)
      spans(filled) = through(centre, level, centreSize, slot) - before(centre, level, centreSize, slot)
      filled += 1
      slot += 1

    if right != null then
      slot = 1

      // Terminated by the right's children.
      while slot <= after do
        items(filled) = child(right, slot)
        spans(filled) = through(right, level, rightSize, slot) - before(right, level, rightSize, slot)
        filled += 1
        slot += 1

    // How many places each child fills, and a plan of how many each should.
    val counts: Table^ = new scala.Array[Int](total)
    val plan: Table^ = new scala.Array[Int](total)
    var places = 0
    slot = 0

    // Terminated by the number of children.
    while slot < total do
      val held = if level == 5 then spans(slot) else arity(child2(items, slot), level - 5, spans(slot))
      counts(slot) = held
      plan(slot) = held
      places += held
      slot += 1

    val optimal = ((places - 1) >>> 5) + 1
    var planned = total
    var at = 0

    // Terminated by the number of children planned, which each pass makes one fewer.
    while planned > optimal + 2 do
      // Terminated by a child which is not full: there is one, and room after it for all it
      // holds, while there are more children than would hold their places.
      while plan(at) == Width do at += 1
      var remaining = plan(at)

      // Terminated by the places of the child which is being emptied, which the children
      // after it have room for.
      while remaining > 0 do
        val next = plan(at + 1)
        val least = if remaining + next < Width then remaining + next else Width
        plan(at) = least
        remaining = remaining + next - least
        at += 1

      var moved = at

      // Terminated by the number of children planned.
      while moved < planned - 1 do
        plan(moved) = plan(moved + 1)
        moved += 1

      planned -= 1
      at -= 1

    // The children the plan asks for: one which is as it should be is kept, and any other is
    // made from the places of those it is drawn from.
    val made: Branch^ = new scala.Array[AnyRef | Null](planned)
    val sums: Table^ = new scala.Array[Int](planned)
    var source = 0
    var offset = 0
    var target = 0

    // Terminated by the number of children planned.
    while target < planned do
      val wanted = plan(target)

      if offset == 0 && counts(source) == wanted then
        made(target) = items(source)
        sums(target) = spans(source)
        source += 1
      else if level == 5 then
        // A leaf of the kind its sources share, or of references if they do not.
        var own = -1
        var probe = source
        var probed = offset
        var needed = wanted

        // Terminated by the places wanted.
        while needed > 0 do
          val held = Leaf.kind(child2(items, probe))
          own = if own == -1 || own == held then held else Leaf.References
          val taking = if counts(probe) - probed < needed then counts(probe) - probed else needed
          needed -= taking
          probe += 1
          probed = 0

        val leaf = Leaf.allocate(own, wanted)
        var put = 0

        // Terminated by the places wanted.
        while put < wanted do
          val from = child2(items, source)
          val taking = if counts(source) - offset < wanted - put then counts(source) - offset else wanted - put

          if Leaf.kind(from) == own then Leaf.move(from, offset, leaf, put, taking) else
            var index = 0

            // Terminated by the places taken.
            while index < taking do
              Leaf.write(leaf, own, put + index, Leaf.read(from, Leaf.Mixed, offset + index))
              index += 1

          put += taking
          offset += taking

          if offset == counts(source) then
            source += 1
            offset = 0

        made(target) = leaf
        sums(target) = wanted
      else
        made(target) = compose(items, spans, counts, source, offset, wanted, level, sums, target)
        var left = wanted

        // Terminated by the places wanted.
        while left > 0 do
          val taking = if counts(source) - offset < left then counts(source) - offset else left
          left -= taking
          offset += taking

          if offset == counts(source) then
            source += 1
            offset = 0

      target += 1

    // One branch of them all, or two, under a branch above.
    val first = if planned < Width then planned else Width
    val one = gather(made, sums, 0, first, level)
    val above = blank(null)
    val table: Table^ = new scala.Array[Int](33)
    var sum = 0
    slot = 0

    // Terminated by the first branch's children.
    while slot < first do
      sum += sums(slot)
      slot += 1

    above(0) = one
    table(0) = sum

    if planned > first then
      above(1) = gather(made, sums, first, planned, level)

      // Terminated by the second branch's children.
      while slot < planned do
        sum += sums(slot)
        slot += 1

      table(1) = sum
      table(Arity) = 2
    else table(Arity) = 1

    above(Sizes) = settle(table)
    seal(above)

  // A branch below `level` of `wanted` children, drawn from those of `items` from the child
  // at `offset` of the one at `source`; how many elements it holds is put in `sums`.
  private def compose
    ( items:  Branch^{caps.any.rd},
      spans:  Table^{caps.any.rd},
      counts: Table^{caps.any.rd},
      source: Int,
      offset: Int,
      wanted: Int,
      level:  Int,
      sums:   Table^,
      target: Int )
  :   AnyRef =

    val node = blank(null)
    val table: Table^ = new scala.Array[Int](33)
    var from = source
    var at = offset
    var put = 0
    var sum = 0

    // Terminated by the places wanted.
    while put < wanted do
      val item = child2(items, from)
      val span = spans(from)
      node(put) = child(item, at)
      sum += through(item, level - 5, span, at) - before(item, level - 5, span, at)
      table(put) = sum
      put += 1
      at += 1

      if at == counts(from) then
        from += 1
        at = 0

    table(Arity) = wanted
    node(Sizes) = settle(table)
    tighten(node, level - 5)
    sums(target) = sum
    seal(node)

  private def child2(items: Branch^{caps.any.rd}, slot: Int): AnyRef =
    Universal.cast[AnyRef](items(slot))

  // A branch at `level` of the children from `from` until `until`.
  private def gather
    ( made: Branch^{caps.any.rd}, sums: Table^{caps.any.rd}, from: Int, until: Int, level: Int )
  :   AnyRef =

    val node = blank(null)
    val table: Table^ = new scala.Array[Int](33)
    var slot = from
    var sum = 0

    // Terminated by the last of the children.
    while slot < until do
      node(slot - from) = made(slot)
      sum += sums(slot)
      table(slot - from) = sum
      slot += 1

    table(Arity) = until - from
    node(Sizes) = settle(table)
    tighten(node, level)
    seal(node)
