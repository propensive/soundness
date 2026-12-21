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

// A long, fixed run of operations applied both to a `Series` and to a standard-library
// `Vector`, which must agree after every one: in size, in what a position reads, and, every so
// often, in everything they hold, with the tree's own invariants checked beside them. It can
// be written here, and nowhere outside this package, since it reads the tree beneath a series.
object SeriesProbe:
  // Whether the tree beneath `node` is well made: every branch has between one child and
  // thirty-two, the sizes of a relaxed branch are those of its children, every child of a
  // strict branch but the last is full, and the leaves hold `size` elements between them.
  def sound(node: AnyRef, level: Int, size: Int, kind: Int): Boolean =
    if level == 0 then Leaf.length(node, kind) == size && size > 0 && size <= 32 else
      val count = SeriesNode.arity(node, level, size)
      var slot = 0
      var start = 0
      var good = count >= 1 && count <= 32

      // Bounded by the count.
      while good && slot < count do
        val end = SeriesNode.through(node, level, size, slot)
        val below = SeriesNode.branch(node)(slot)

        good = below != null && end > start && end - start <= (1 << level)
          && (SeriesNode.sizes(node) != null || slot == count - 1 || end - start == (1 << level))
          && sound(Universal.cast[AnyRef](below), level - 5, end - start, kind)

        start = end
        slot += 1

      good && start == size

  // Whether a strict tree is well made: no branch has sizes, a full leaf is at every position
  // from `from` until `until`, and nothing is anywhere else.
  def strict(node: AnyRef | Null, level: Int, from: Int, until: Int, kind: Int): Boolean =
    node != null && SeriesNode.sizes(node) == null && locally:
      var slot = 0
      var good = true

      // Bounded by the width of a branch.
      while good && slot < 32 do
        val low = slot << level
        val high = low + (1 << level)
        val below = SeriesNode.branch(node)(slot)

        good =
          if high <= from || low >= until then below == null
          else if level == 5
          then below != null && from <= low && high <= until && Leaf.length(below, kind) == 32
          else
            strict
              ( below, level - 5, if from > low then from - low else 0,
                (if until < high then until else high) - low, kind )

        slot += 1

      good

  def sound(series: Series[Any]): Boolean =
    val tree = Series.tree(series)

    tree.count == tree.headLength + tree.treeSize + tree.tailLength
    && ( tree.headLength == 0
         || Leaf.length(Universal.cast[AnyRef](tree.head), tree.kind) >= tree.headStart + tree.headLength )
    && ( tree.tailLength == 0
         || Leaf.length(Universal.cast[AnyRef](tree.tail), tree.kind) >= tree.tailEnd
            && tree.tailEnd <= 32 )
    && (tree.tailFrom == 0 || tree.headLength == 0 && tree.treeSize == 0)
    && ( if tree.treeSize == 0 then tree.root == null && !tree.relaxed
         else if tree.relaxed then
           tree.offset == 0 && tree.shift >= 5
           && sound(Universal.cast[AnyRef](tree.root), tree.shift, tree.treeSize, tree.kind)
         else
           tree.shift >= 5 && (tree.offset & 31) == 0 && (tree.treeSize & 31) == 0
           && ((tree.offset + tree.treeSize - 1) >>> tree.shift) < 32
           && strict(tree.root, tree.shift, tree.offset, tree.offset + tree.treeSize, tree.kind) )

  def same(series: Series[Any], model: scala.collection.immutable.Vector[Any]): Boolean =
    Series.size(series) == model.length
    && Series.iterator(series).sameElements(model.iterator)
    && locally:
      var index = 0
      var good = true
      Series.visit(series): element =>
        good = good && Universal.equal(element, model(index))
        index += 1

      good && index == model.length
    && Universal.equal(series, Series.from[Any](model))
    && Universal.hash(series) == Universal.hash(Series.from[Any](model))

  // A value for the step: an integer, or, if `mixed`, sometimes a string.
  private def value(state: Long, mixed: Boolean): Any =
    val number = (state >>> 40).toInt
    if mixed && (number & 7) == 0 then "v"+number else number

  // A batch of edits in place, on a sequence which begins as the series: what it is frozen
  // to, the model beside it, and whether the two agreed throughout.
  private def edited
    ( series: Series[Any], start: scala.collection.immutable.Vector[Any], state: Long, element: Any )
  :   (Series[Any], scala.collection.immutable.Vector[Any], Boolean) =

    var model = start
    var good = true
    val sequence: Sequence[Any]^ = Series.thaw(series)
    val before = series
    val kept = model
    var count = ((state >>> 50) & 127L).toInt + 1
    var local = state

    // Bounded by the count.
    while count > 0 do
      local = local*6364136223846793005L + 1442695040888963407L
      val length = model.length
      val place = if length == 0 then 0 else (((local >>> 13) & 0x7fffffffL) % length).toInt

      ((local >>> 33) % 19).toInt match
        case 0 | 1 | 2 | 3 | 4 =>
          sequence.add(element)
          model = model :+ element

        case 5 | 6 =>
          if length > 0 then
            sequence(place) = element
            model = model.updated(place, element)

        case 7 =>
          sequence.prepend(element)
          model = element +: model

        case 8 =>
          sequence.insert(place, element)
          model = model.patch(place, scala.List(element), 0)

        case 9 =>
          if length > 0 then
            good = good && Universal.equal(sequence.remove(place), model(place))
            model = model.patch(place, scala.Nil, 1)

        case 10 =>
          if length > 0 then
            good = good && Universal.equal(sequence.pull(), model.last)
            model = model.init

        case 11 =>
          // A run of elements from an array, which crosses leaves.
          val run = ((local >>> 20) & 63L).toInt
          val source = new scala.Array[Any](run + 3)
          java.util.Arrays.fill(Universal.cast[scala.Array[AnyRef | Null]](source), element)
          sequence.extend(source, 2, run)
          model = model ++ scala.collection.immutable.Vector.fill(run)(element)

        case 12 =>
          // A series, short or long, put after the last.
          val more = if (local & 64L) == 0L || length > 20000 then Series.slice(before, 0, 9) else before
          sequence.extend(more)
          model = model ++ Series.stdlib(more)

        case 13 =>
          // Rearranged as an array: here, turned about.
          if length < 20000 then sequence.rearrange: scratch =>
            var low = 0
            var high = scratch.length - 1

            // Terminated by the middle.
            while low < high do
              val swapped = scratch(low)
              scratch(low) = scratch(high)
              scratch(high) = swapped
              low += 1
              high -= 1

          if length < 20000 then model = model.reverse

        case 14 =>
          // Copied out, and searched.
          val copied = sequence.array()(using scala.reflect.ClassTag.Any)
          good = good && copied.length == model.length
          var at = 0

          // Bounded by the length.
          while good && at < copied.length do
            good = Universal.equal(copied(at), model(at))
            at += 1

          good = good && sequence.position(Universal.equal(_, element)) == model.indexOf(element)

        case 15 | 16 =>
          // Many taken from the end, across leaves.
          var taken = ((local >>> 20) & 127L).toInt

          // Bounded by the count, and by the length.
          while taken > 0 && model.nonEmpty do
            good = good && Universal.equal(sequence.pull(), model.last)
            model = model.init
            taken -= 1

        case 17 =>
          // Emptied, and filled again with what it held, from the leaves it kept.
          if length < 400 then
            val held = model
            sequence.clear()
            good = good && sequence.size == 0
            held.foreach(sequence.add(_))

        case _ =>
          // A snapshot, which later writes must leave as it was.
          val taken = sequence.snapshot()
          val prior = model
          sequence.add(element)
          model = model :+ element
          if length > 0 then
            sequence(place) = element
            model = model.updated(place, element)

          good = good && same(taken, prior)

      good = good && sequence.size == model.length
        && (model.length == 0 || Universal.equal(sequence.read(place % model.length), model(place % model.length)))

      count -= 1

    val frozen = Series.freeze(sequence)
    // The series the sequence began as is as it was.
    good = good && same(before, kept)
    (frozen, model, good)

  // The operations of an immutable series, each beside the vector's own.
  def agrees(seed: Long, steps: Int, mixed: Boolean)(using shape: Series.Shape[Any]): Boolean =
    var series: Series[Any] = Series.empty[Any]
    var model = scala.collection.immutable.Vector[Any]()
    var state = seed
    var step = 0
    var good = true

    // Bounded by the steps.
    while good && step < steps do
      state = state*6364136223846793005L + 1442695040888963407L
      val choice = ((state >>> 33) % 24).toInt
      val size = model.length
      val index = if size == 0 then 0 else (((state >>> 13) & 0x7fffffffL) % size).toInt
      val other = if size == 0 then 0 else (((state >>> 3) & 0x7fffffffL) % (size + 1)).toInt
      val element = value(state, mixed)

      choice match
        case 0 | 1 | 2 | 3 | 4 | 5 =>
          // A run of appends, long enough to cross leaves.
          var count = ((state >>> 50) & 63L).toInt + 1

          // Bounded by the count.
          while count > 0 do
            series = Series.append(series, element)
            model = model :+ element
            count -= 1

        case 6 | 7 | 8 =>
          var count = ((state >>> 50) & 63L).toInt + 1

          // Bounded by the count.
          while count > 0 do
            series = Series.prepend(series, element)
            model = element +: model
            count -= 1

        case 9 | 10 =>
          if size > 0 then
            series = Series.define(series, index, element)
            model = model.updated(index, element)

        case 11 | 12 =>
          val from = if index < other then index else other
          val until = if index < other then other else index
          series = Series.slice(series, from, until)
          model = model.slice(from, until)

        case 13 =>
          series = Series.drop(series, other)
          model = model.drop(other)

        case 14 =>
          if size > 0 then
            series = Series.tail(series)
            model = model.tail

        case 15 =>
          if size > 0 then
            series = Series.lead(series)
            model = model.init

        case 16 | 17 =>
          // Joined to a part of itself, at either end.
          val part = Series.slice(series, index, other)
          val piece = model.slice(index, other)

          if (state & 1L) == 0L then
            series = Series.concat(series, part)
            model = model ++ piece
          else
            series = Series.concat(part, series)
            model = piece ++ model

        case 18 =>
          // The middle taken out, and a few elements put in its place.
          val few = Series.from[Any](scala.collection.immutable.Vector.fill(((state >>> 50) & 7L).toInt)(element))
          series = Series.concat(Series.concat(Series.slice(series, 0, index), few), Series.drop(series, index))
          model = model.slice(0, index) ++ Series.stdlib(few) ++ model.drop(index)

        case 19 =>
          series = Series.map[Any, Any](series, { element => (element, 1) })(using Series.Shape.boxed[Any])
          model = model.map { element => (element, 1) }
          // Back to what they were, and to unboxed leaves if every element is of their kind.
          series =
            Series.map[Any, Any](series, { element => Universal.cast[(Any, Int)](element)(0) })
              ( using if mixed then Series.Shape.boxed[Any] else shape )

          model = model.map { element => Universal.cast[(Any, Int)](element)(0) }

        case 20 =>
          if size < 4096 then
            series = Series.invert(series)
            model = model.reverse

        case 21 | 22 =>
          val result = edited(series, model, state, element)
          series = result(0)
          model = result(1)
          good = good && result(2)

        case _ =>
          if size > 60000 then
            series = Series.slice(series, index/2, index/2 + 20000)
            model = model.slice(index/2, index/2 + 20000)

      good = good && Series.size(series) == model.length
        && (model.length == 0 || Universal.equal(Series.at(series, index % model.length), model(index % model.length)))
        && sound(series)

      if good && step % 16 == 0 then good = same(series, model)

      step += 1

    good && same(series, model)

  // Many series made from one another, kept side by side: each step takes one of them, makes
  // another from it by adding or removing at an end or by changing an element, and puts it
  // in place of one of them. Every one of them must still be what it was made as, however
  // many others were since made from it: adding at an end writes into room which the leaf
  // of the series it was added to has to spare, and two series may not be given one place.
  def branches(seed: Long, steps: Int, mixed: Boolean)(using shape: Series.Shape[Any]): Boolean =
    val width = 12
    val series = new scala.Array[Series[Any]](width)
    val models = new scala.Array[scala.collection.immutable.Vector[Any]](width)
    var state = seed
    var good = true
    var index = 0

    // Bounded by the width.
    while index < width do
      series(index) = Series.empty[Any]
      models(index) = scala.collection.immutable.Vector.empty[Any]
      index += 1

    var step = 0

    // Bounded by the steps.
    while good && step < steps do
      state = state*6364136223846793005L + 1442695040888963407L
      val from = ((state >>> 33)%width).toInt
      val into = ((state >>> 37)%width).toInt
      val choice = ((state >>> 41)%16).toInt
      val element = value(state, mixed)
      val source = series(from)
      val model = models(from)

      if choice < 6 then
        series(into) = Series.append(source, element)
        models(into) = model :+ element
      else if choice < 11 then
        series(into) = Series.prepend(source, element)
        models(into) = element +: model
      else if choice == 11 && model.nonEmpty then
        series(into) = Series.lead(source)
        models(into) = model.init
      else if choice == 12 && model.nonEmpty then
        series(into) = Series.tail(source)
        models(into) = model.tail
      else if choice == 13 && model.nonEmpty then
        val place = ((state >>> 45)%model.length).toInt
        series(into) = Series.define(source, place, element)
        models(into) = model.updated(place, element)
      else if choice == 14 && model.length + models(into).length < 4000 then
        series(into) = Series.concat(source, series(into))
        models(into) = model ++ models(into)
      else if choice == 15 && model.length > 600 then
        series(into) = Series.slice(source, 3, 40)
        models(into) = model.slice(3, 40)

      if step%64 == 0 || step == steps - 1 then
        index = 0

        // Bounded by the width.
        while index < width do
          good = good && sound(series(index)) && same(series(index), models(index))
          index += 1

      step += 1

    good

  // As `branches`, but of series which are kept short, so that most are one leaf: one which
  // is added to at either end, or cut at either, is the same array begun or ended elsewhere,
  // and each which is made from it must still leave the others as they were.
  def brief(seed: Long, steps: Int, mixed: Boolean)(using shape: Series.Shape[Any]): Boolean =
    val width = 12
    val series = new scala.Array[Series[Any]](width)
    val models = new scala.Array[scala.collection.immutable.Vector[Any]](width)
    var state = seed
    var good = true
    var index = 0

    // Bounded by the width.
    while index < width do
      series(index) = Series.empty[Any]
      models(index) = scala.collection.immutable.Vector.empty[Any]
      index += 1

    var step = 0

    // Bounded by the steps.
    while good && step < steps do
      state = state*6364136223846793005L + 1442695040888963407L
      val from = ((state >>> 33)%width).toInt
      val into = ((state >>> 37)%width).toInt
      val choice = ((state >>> 41)%20).toInt
      val element = value(state, mixed)
      val source = series(from)
      val model = models(from)
      val size = model.length
      val place = if size == 0 then 0 else ((state >>> 46)%size).toInt
      val other = if size == 0 then 0 else ((state >>> 52)%(size + 1)).toInt

      if size > 44 then
        // Cut back to a few elements, from anywhere in it.
        series(into) = Series.slice(source, place, place + 5)
        models(into) = model.slice(place, place + 5)
      else if choice < 5 then
        series(into) = Series.append(source, element)
        models(into) = model :+ element
      else if choice < 10 then
        series(into) = Series.prepend(source, element)
        models(into) = element +: model
      else if choice < 12 && size > 0 then
        series(into) = Series.lead(source)
        models(into) = model.init
      else if choice < 14 && size > 0 then
        series(into) = Series.tail(source)
        models(into) = model.tail
      else if choice == 14 && size > 0 then
        series(into) = Series.define(source, place, element)
        models(into) = model.updated(place, element)
      else if choice == 15 || choice == 16 then
        val low = if place < other then place else other
        val high = if place < other then other else place
        series(into) = Series.slice(source, low, high)
        models(into) = model.slice(low, high)
      else if choice == 17 then
        series(into) = Series.concat(source, series(into))
        models(into) = model ++ models(into)
      else if choice == 18 then
        series(into) = Series.invert(source)
        models(into) = model.reverse
      else if choice == 19 then
        series(into) =
          Series.map[Any, Any](source, { element => element })
            ( using if mixed then Series.Shape.boxed[Any] else shape )

        models(into) = model

      if step%8 == 0 || step == steps - 1 then
        index = 0

        // Bounded by the width.
        while index < width do
          val held = series(index)
          val known = models(index)
          good = good && sound(held) && same(held, known)
          var at = 0

          // Bounded by the length.
          while at < known.length do
            good = good && Universal.equal(Series.at(held, at), known(at))
            at += 1

          good = good && Series.tree(held).holds(element) == known.contains(element)
          index += 1

      step += 1

    good

  // The sizes at which a tree gains a leaf, a branch or a level, built each way.
  def boundaries(using shape: Series.Shape[Int]): Boolean =
    val sizes = scala.List(0, 1, 31, 32, 33, 63, 64, 65, 1023, 1024, 1025, 1056, 1057, 32767, 32768, 32769, 33825)

    sizes.forall: size =>
      val model = scala.collection.immutable.Vector.tabulate(size)(identity)
      var appended: Series[Int] = Series.empty[Int]
      var prepended: Series[Int] = Series.empty[Int]
      var index = 0

      // Bounded by the size.
      while index < size do
        appended = Series.append(appended, index)
        prepended = Series.prepend(prepended, size - 1 - index)
        index += 1

      val built = Series.build[Int] { sequence => model.foreach(sequence.add(_)) }
      val half = size/2
      val joined = Series.concat(Series.slice(built, 0, half), Series.slice(built, half, size))

      same(appended, model) && sound(appended) && same(prepended, model) && sound(prepended)
      && same(built, model) && sound(built) && same(joined, model) && sound(joined)
      && same(Series.from[Int](model), model)
