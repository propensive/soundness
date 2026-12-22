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

import scala.reflect.ClassTag

// A growable array of primitives (or anything), appended to and indexed by position: the
// unboxed replacement for `scm.ArrayBuffer[Int]`, whose backing store is an `Object[]` of
// references to boxed elements, filled by one boxed append per element and read back by one
// unboxing subscript per element. The sibling of `Scribe`, which confines its indices to a
// branded extent and is minted inside a lender; a scroll is for the descriptor builders and
// style stacks that write at computed positions and are reused across parses, so it is
// publicly constructible, `clear`able, and indexed by plain `Int`, checked against its length.
//
// As `Scribe`, the carrier holds the buffer untyped, with inline accessors that cast it to
// `scala.Array[element]`, so a scroll of a concrete element type reads and writes a primitive
// array directly: `scroll.append(1)` is an `iastore`. The element class comes from the array
// itself when it grows, not from a `ClassTag` summoned per append.
opaque type Scroll[element] = Scroll.Core

object Scroll:
  final class Core private[rudiments] (buffer0: AnyRef):
    // Untracked, as `Scribe.Core`'s: a scroll is a plain builder reached through its holder,
    // and `Stateful` would force capability typing onto every field that holds one.
    // [field-purity] growable AnyRef buffer in scroll core
    @scala.caps.unsafe.untrackedCaptures
    var buffer: AnyRef = buffer0

    // [field-purity] length cursor in scroll core
    @scala.caps.unsafe.untrackedCaptures
    var length: Int = 0

  def apply[element: ClassTag](capacity: Int = 16): Scroll[element] =
    // The cast forgets the fresh array's capture: it is reached only through this scroll.
    val buffer: scala.Array[element]^ = new scala.Array[element](capacity.max(16))
    new Core(Universal.cast[AnyRef](buffer))

  // Doubling, as `Scribe.reserve`: the bigger array takes its element class from the buffer.
  private[rudiments] def reserve[element](core: Core, extra: Int): Unit =
    val target = Universal.cast[scala.Array[element]^](core.buffer)
    val required = core.length + extra

    if required > target.length then
      var capacity = target.length*2
      while capacity < required do capacity *= 2

      val bigger: scala.Array[element]^ =
        Universal.cast[scala.Array[element]^]:
          java.lang.reflect.Array.newInstance(runtimeClass(target).getComponentType.nn, capacity)

      System.arraycopy(target, 0, bigger, 0, core.length)
      core.buffer = Universal.cast[AnyRef](bigger)

  // Forgets every element. A scroll of references lets go of what it held, so that a scroll
  // kept between parses keeps none of the last one's values alive; a scroll of primitives has
  // nothing to let go, and only its length is reset.
  private[rudiments] def reset(core: Core): Unit =
    core.buffer match
      case references: scala.Array[AnyRef | Null] @unchecked =>
        java.util.Arrays.fill(references, 0, core.length, null)

      case _ =>
        ()

    core.length = 0

  // One more element of a scroll which is not known to hold primitives. Appending is written
  // out in place for a scroll of a primitive type, where it is a few instructions; for any
  // other it is this one call, so that a parser which appends in dozens of places does not
  // grow by the whole of it at each: jacinta's tracked parse ran a fifth slower when it did.
  // The scroll may yet hold primitives, if its element type was a parameter where it was
  // written to, and then the array is written by reflection, as it would have been.
  def add(core: Core, value: Any): Unit =
    core.buffer match
      case references: scala.Array[Any] @unchecked if core.length < references.length =>
        // The cast restores the write the pattern's pure type forgets: the buffer is reached
        // only through this scroll.
        Universal.cast[scala.Array[Any]^](references)(core.length) = value
        core.length += 1

      case _ =>
        reserve[Any](core, 1)
        scala.runtime.ScalaRunTime.array_update(core.buffer, core.length, value)
        core.length += 1

  // Gives the elements so far, boxed if they are primitive, to `lambda` as an array which it
  // may rearrange, and then holds what the array holds, in its order.
  private[rudiments] def shuffle(core: Core, lambda: scala.Array[AnyRef]^ => Unit): Unit =
    val size = core.length
    val scratch: scala.Array[AnyRef]^ = new scala.Array[AnyRef](size)

    if core.buffer.isInstanceOf[scala.Array[AnyRef]] then
      System.arraycopy(core.buffer, 0, scratch, 0, size)
      lambda(scratch)
      System.arraycopy(scratch, 0, core.buffer, 0, size)
    else
      var index = 0

      // Bounded by the size.
      while index < size do
        scratch(index) = java.lang.reflect.Array.get(core.buffer, index).nn
        index += 1

      lambda(scratch)
      index = 0

      // Bounded by the size.
      while index < size do
        java.lang.reflect.Array.set(core.buffer, index, scratch(index))
        index += 1

  private def outOfBounds(index: Int, length: Int): Nothing =
    throw IndexOutOfBoundsException(s"index $index of a scroll of length $length")

  extension [element](scroll: Scroll[element])
    inline def length: Int = Universal.cast[Core](scroll).length
    inline def isEmpty: Boolean = Universal.cast[Core](scroll).length == 0

    inline def apply(index: Int): element =
      val core = Universal.cast[Core](scroll)
      if index < 0 || index >= core.length then Scroll.outOfBounds(index, core.length)
      Universal.cast[scala.Array[element]](core.buffer)(index)

    inline def update(index: Int, value: element): Unit =
      val core = Universal.cast[Core](scroll)
      if index < 0 || index >= core.length then Scroll.outOfBounds(index, core.length)
      Universal.cast[scala.Array[element]^](core.buffer)(index) = value

    inline def last: element =
      val core = Universal.cast[Core](scroll)
      if core.length == 0 then Scroll.outOfBounds(-1, 0)
      Universal.cast[scala.Array[element]](core.buffer)(core.length - 1)

    inline def append(value: element): Unit =
      inline scala.compiletime.erasedValue[element] match
        case _: (Int | Long | Double | Float | Short | Char | Byte | Boolean) =>
          val core = Universal.cast[Core](scroll)

          if core.length == Universal.cast[scala.Array[element]](core.buffer).length
          then Scroll.reserve[element](core, 1)

          Universal.cast[scala.Array[element]^](core.buffer)(core.length) = value
          core.length += 1

        case _ =>
          Scroll.add(Universal.cast[Core](scroll), value)

    // The elements of another scroll, in order.
    @scala.annotation.targetName("appendScroll")
    inline def append(other: Scroll[element]): Unit =
      val source = Universal.cast[Core](other)
      scroll.append(Universal.cast[scala.Array[element]](source.buffer), 0, source.length)

    // A window of an array.
    inline def append(source: scala.Array[element]^{scala.caps.any.rd}, from: Int, count: Int)
    :   Unit =

      if count > 0 then
        val core = Universal.cast[Core](scroll)
        Scroll.reserve[element](core, count)

        System.arraycopy
          ( Universal.cast[scala.Array[element]](source),
            from,
            Universal.cast[scala.Array[element]^](core.buffer),
            core.length,
            count )

        core.length += count

    // Forgets the last `count` elements, or all of them; the capacity is kept.
    inline def retract(count: Int): Unit =
      val core = Universal.cast[Core](scroll)
      core.length = (core.length - count).max(0)

    inline def clear(): Unit = Scroll.reset(Universal.cast[Core](scroll))

    // Forgets the last element and gives it back.
    inline def pull(): element =
      val core = Universal.cast[Core](scroll)
      if core.length == 0 then Scroll.outOfBounds(-1, 0)
      core.length -= 1
      Universal.cast[scala.Array[element]](core.buffer)(core.length)

    // The elements so far, written into `target` from `offset` on.
    inline def copy(target: scala.Array[element]^, offset: Int): Unit =
      val core = Universal.cast[Core](scroll)
      System.arraycopy(core.buffer, 0, target, offset, core.length)

    // Gives the elements so far to `lambda` as an array of references which it may rearrange,
    // and then holds them in the order it left them: how a scroll is sorted.
    def rearrange(lambda: scala.Array[AnyRef]^ => Unit): Unit =
      Scroll.shuffle(Universal.cast[Core](scroll), lambda)

    // The elements so far, in an exact-size frozen array; the scroll is unchanged.
    inline def freeze: Array[element]^{} =
      val core = Universal.cast[Core](scroll)
      val source = Universal.cast[scala.Array[element]](core.buffer)

      val exact: scala.Array[element]^ =
        Universal.cast[scala.Array[element]^]:
          java.lang.reflect.Array.newInstance(runtimeClass(source).getComponentType.nn, core.length)

      System.arraycopy(source, 0, exact, 0, core.length)
      Universal.cast[Array[element]^{}](exact)
