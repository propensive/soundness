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

import denominative.*
import prepositional.*

// The write-side counterpart of confined reading (issue #1666), as a builder-lender: an
// opaque handle over a freshly-allocated array that grants writes (and read-back) only
// through `Ordinal`s branded to the handle's identity, so no index it accepts can be out of
// range. `Array.scribe` allocates, lends the scribe with its branded extent, and freezes the
// result — the only writer is statically retired when the lender returns, so the freeze is
// sound by construction, exactly as `Array.freeze`'s `consume` form. Not to be confused with
// gossamer's `Array.build`, which lends the raw mutable array instead: gossamer sits below
// this module and cannot reach a `Scribe`, so it keeps a lender of its own.
//
// A scribe is written through the branded extent it is lent with, `extent.each { i =>
// scribe(i) = ... }`, or a part of it. The confined-scan family (`iterate`, `spot`, `lead`,
// `pare`, `retrace`) does not apply to it: a scribe is a capability, which is boxed where it is
// taken for a type parameter, and the `Countable` instance is for a `Scribe`, not a boxed one.
//
// The accessors live in the companion (found through implicit scope) rather than at the top
// level, so same-named extensions imported by wildcard cannot shadow them.
// The carrier holds the buffer untyped, as `Region`/`Slate` (an opaque alias of `scala.Array`
// directly would be mutable-classified by the mutalias patch, annotating every in-module
// signature with `^{any.rd}` and breaking capture-free summons across the boundary), plus the
// append cursor. The casts are sound: a scribe is minted only over the array `Array.scribe`
// just allocated.
opaque type Scribe[element] = Scribe.Core

object Scribe:
  // Public (with a package-private constructor routed through `apply`) because the inline
  // lender and accessors expand in caller packages, which must be able to reference the
  // carrier and its members. Minting a scribe grants only bounds-confined access to the
  // array, so the public mint is not a safety hole; the freeze soundness argument belongs
  // to `Array.scribe`, which confines the scribe it mints to one lambda.
  final class Core private[rudiments] (buffer0: AnyRef, val growable: Boolean):
    // Untracked: the cursor is reached only through the scribe, which the lender confines
    // to one lambda; `Stateful` would force capability typing onto a transient builder.
    // [hidden-state] scribe cursor in transient non-Stateful builder
    @scala.caps.unsafe.untrackedCaptures
    var mark: Int = 0

    // Reassignable, which is the whole of what growth needed: a branded `Ordinal` stays valid
    // when the array only ever grows, so the brand is a lower bound on validity rather than an
    // exact claim, and nothing about the confinement argument changes. A scribe whose size was
    // given is NOT growable — `Array.scribe` promises an array of exactly that size, and its
    // callers rely on it — so `append` and `place` still clamp there, and only the unsized
    // lender extends.
    // [hidden-state] growable AnyRef buffer in non-Stateful scribe core
    @scala.caps.unsafe.untrackedCaptures
    var buffer: AnyRef = buffer0
  // Written out (not a SAM lambda): the lambda form infers a capture-annotated `Self`
  // (`Scribe[element]^{any.rd}`), which then fails to match capture-free summons.
  given countable: [element] => Scribe[element] is Countable:
    def size(self: Scribe[element]): Int =
      Universal.cast[scala.Array[element]](Universal.cast[Core](self).buffer).length

  def apply[element](buffer: scala.Array[element]^): Scribe[element] =
    new Core(Universal.cast[AnyRef](buffer), false)

  private[rudiments] def growing[element](buffer: scala.Array[element]): Scribe[element] =
    new Core(Universal.cast[AnyRef](buffer), true)

  // The LEB128 length of `value`, read as an unsigned 64-bit quantity: 1 to 10 bytes.
  def varintLength(value: Long): Int =
    (63 - java.lang.Long.numberOfLeadingZeros(value | 1))/7 + 1

  // Writes `value` as LEB128 at `from`, returning the position after it; the caller has
  // checked `varintLength(value)` bytes of room.
  @scala.annotation.tailrec
  def varintInto(target: scala.Array[Byte]^, from: Int, value: Long): Int =
    if (value & ~0x7fL) == 0L then
      target(from) = value.toByte
      from + 1
    else
      target(from) = ((value & 0x7f) | 0x80).toByte
      varintInto(target, from + 1, value >>> 7)

  // The length of `string`'s UTF-8 encoding, without encoding it: counted char by char, a
  // surrogate pair being one four-byte sequence and a lone surrogate the one byte of its
  // replacement, `?`, as the JDK's encoder substitutes.
  def utf8Length(string: String): Int = utf8Length(string, 0, 0)

  @scala.annotation.tailrec
  private def utf8Length(string: String, index: Int, total: Int): Int =
    if index >= Primitive.length(string) then total else
      val char = Primitive.charAt(string, index)

      if char < 0x80 then utf8Length(string, index + 1, total + 1)
      else if char < 0x800 then utf8Length(string, index + 1, total + 2)
      else if Character.isHighSurrogate(char) && index + 1 < Primitive.length(string) &&
        Character.isLowSurrogate(Primitive.charAt(string, index + 1))
      then utf8Length(string, index + 2, total + 4)
      else if Character.isSurrogate(char) then utf8Length(string, index + 1, total + 1)
      else utf8Length(string, index + 1, total + 3)

  // Encodes `string` as UTF-8 at `from`, returning the position after it; the caller has
  // checked `utf8Length(string)` bytes of room. A lone surrogate encodes as `?`, as the
  // JDK's encoder substitutes. ASCII — the common case — runs in a loop of its own, small
  // enough for the JIT to inline the char reads into; the general encoder takes over at the
  // first other char.
  @scala.annotation.tailrec
  def utf8Into(target: scala.Array[Byte]^, from: Int, string: String, index: Int): Int =
    if index >= Primitive.length(string) then from else
      val char = Primitive.charAt(string, index)

      if char < 0x80 then
        target(from) = char.toByte
        utf8Into(target, from + 1, string, index + 1)
      else
        utf8IntoGeneral(target, from, string, index)

  @scala.annotation.tailrec
  private def utf8IntoGeneral(target: scala.Array[Byte]^, from: Int, string: String, index: Int)
  :   Int =

    if index >= Primitive.length(string) then from else
      val char = Primitive.charAt(string, index)

      if char < 0x80 then
        target(from) = char.toByte
        utf8IntoGeneral(target, from + 1, string, index + 1)
      else if char < 0x800 then
        target(from) = (0xc0 | (char >> 6)).toByte
        target(from + 1) = (0x80 | (char & 0x3f)).toByte
        utf8IntoGeneral(target, from + 2, string, index + 1)
      else if Character.isHighSurrogate(char) && index + 1 < Primitive.length(string) &&
        Character.isLowSurrogate(Primitive.charAt(string, index + 1))
      then
        val codepoint = Character.toCodePoint(char, Primitive.charAt(string, index + 1))
        target(from) = (0xf0 | (codepoint >> 18)).toByte
        target(from + 1) = (0x80 | ((codepoint >> 12) & 0x3f)).toByte
        target(from + 2) = (0x80 | ((codepoint >> 6) & 0x3f)).toByte
        target(from + 3) = (0x80 | (codepoint & 0x3f)).toByte
        utf8IntoGeneral(target, from + 4, string, index + 2)
      else if Character.isSurrogate(char) then
        target(from) = '?'.toByte
        utf8IntoGeneral(target, from + 1, string, index + 1)
      else
        target(from) = (0xe0 | (char >> 12)).toByte
        target(from + 1) = (0x80 | ((char >> 6) & 0x3f)).toByte
        target(from + 2) = (0x80 | (char & 0x3f)).toByte
        utf8IntoGeneral(target, from + 3, string, index + 1)

  // Doubling, so appending n elements costs O(n) rather than O(n²). Only reached from a
  // growable scribe. The bigger array takes its element class from the buffer itself rather
  // than a `ClassTag`: an inline `append` would otherwise materialize its tag — a
  // `ClassValue` lookup — on every call, ahead of the growth test it is only needed behind.
  private[rudiments] def reserve[element](core: Core, extra: Int): Unit =
    val target = Universal.cast[scala.Array[element]^](core.buffer)
    val required = core.mark + extra

    if required > target.length then
      var capacity = (target.length*2).max(16)
      while capacity < required do capacity *= 2

      val bigger: scala.Array[element]^ =
        Universal.cast[scala.Array[element]^]:
          java.lang.reflect.Array.newInstance(runtimeClass(target).getComponentType.nn, capacity)

      System.arraycopy(target, 0, bigger, 0, core.mark)
      core.buffer = Universal.cast[AnyRef](bigger)

  private[rudiments] inline def over[element, result](buffer: scala.Array[element]^)
    ( inline lambda: (scribe: Scribe[element]^) =>
        (Interval in scribe.type) ->{scala.caps.any, scribe} result )
  :   result =

    val scribe = Scribe[element](buffer)
    lambda(scribe)(Universal.cast[Interval in scribe.type](Interval.initial(buffer.length)))

  extension [element](scribe: Scribe[element]^)
    inline def update(index: Ordinal in scribe.type, value: element): Unit =
      val ordinal: Ordinal = index
      // The cast re-asserts the exclusivity the carrier forgot: the array is reached only
      // through this scribe, which the lender confines to one lambda.
      Universal.cast[scala.Array[element]^](Universal.cast[Core](scribe).buffer)(ordinal.n0) = value

    inline def apply(index: Ordinal in scribe.type): element =
      val ordinal: Ordinal = index
      Universal.cast[scala.Array[element]](Universal.cast[Core](scribe).buffer)(ordinal.n0)

    // Sequential writes for data-dependent positions: each `append` writes at the scribe's own
    // cursor and advances it, clamping silently at the end of the buffer, so no position a
    // caller can reach is out of range. The dominant safe form for compaction and filtering
    // loops, whose write index advances irregularly while the read index scans.
    inline def append(value: element): Unit =
      val core = Universal.cast[Core](scribe)
      if core.growable then Scribe.reserve[element](core, 1)
      val target = Universal.cast[scala.Array[element]^](core.buffer)

      if core.mark < target.length then
        target(core.mark) = value
        core.mark += 1

    // Bulk append at the cursor. `place` cannot serve here: it takes an `Ordinal in
    // scribe.type`, and an unsized scribe hands out no branded extent to draw one from. This is
    // the operation `ByteArrayOutputStream.write(bytes)` was reached for, and the reason the
    // class was used at all — one `arraycopy` per chunk rather than a byte at a time.
    @targetName("appendArray")
    inline def append(source: Array[element]^{}): Unit =
      val core = Universal.cast[Core](scribe)
      val count = source.length
      if core.growable then Scribe.reserve[element](core, count)
      val target = Universal.cast[scala.Array[element]^](core.buffer)
      val room = count.min(target.length - core.mark)

      if room > 0 then
        System.arraycopy(Universal.cast[scala.Array[element]](source), 0, target, core.mark, room)
        core.mark += room

    // A window of the source, for framing formats which append a slice of a larger block.
    inline def append(source: Array[element]^{}, from: Int, count: Int): Unit =

      val core = Universal.cast[Core](scribe)
      if core.growable then Scribe.reserve[element](core, count)
      val target = Universal.cast[scala.Array[element]^](core.buffer)
      val room = count.min(target.length - core.mark)

      if room > 0 then
        System.arraycopy
          ( Universal.cast[scala.Array[element]](source), from, target, core.mark, room )

        core.mark += room

    // The number of elements appended so far.
    inline def mark: Int = Universal.cast[Core](scribe).mark

    // Bulk copy of a whole frozen array into the scribe at `at`, clamped to the space that
    // remains: the confined form of `place`. Returns the count copied.
    inline def place(source: Array[element]^{}, at: Ordinal in scribe.type): Int =

      val ordinal: Ordinal = at
      val core = Universal.cast[Core](scribe)

      if core.growable then Scribe.reserve[element](core, ordinal.n0 + source.length - core.mark)

      val target: scala.Array[element]^ = Universal.cast[scala.Array[element]^](core.buffer)
      val count = source.length.min(target.length - ordinal.n0)

      System.arraycopy
        ( Universal.cast[scala.Array[element]](source), 0, target, ordinal.n0, count )

      count

// Bulk writes for the byte scribes behind binary formats: a value is written with one capacity
// check rather than one per byte, which is what the per-byte `append` costs a varint or a
// string. The exact-size scribe (`Array.scribe`) clamps as `append` does: a value that does
// not fit is dropped whole.
extension (scribe: Scribe[Byte]^)
  // A LEB128 varint of `value` as an unsigned 64-bit quantity: one to ten bytes. A one-byte
  // value — a tag, a short length, a small number — is the common case, appended as the byte
  // it is.
  inline def appendVarint(value: Long): Unit =
    if (value & ~0x7fL) == 0L then scribe.append(value.toByte) else
      val core = Universal.cast[Scribe.Core](scribe)
      val count = Scribe.varintLength(value)
      if core.growable then Scribe.reserve[Byte](core, count)
      val target = Universal.cast[scala.Array[Byte]^](core.buffer)

      if core.mark + count <= target.length
      then core.mark = Scribe.varintInto(target, core.mark, value)

  // The UTF-8 encoding of `string`, encoded straight into the buffer: no intermediate array.
  inline def appendUtf8(string: String): Unit =
    val core = Universal.cast[Scribe.Core](scribe)
    val count = Scribe.utf8Length(string)
    if core.growable then Scribe.reserve[Byte](core, count)
    val target = Universal.cast[scala.Array[Byte]^](core.buffer)

    if core.mark + count <= target.length
    then core.mark = Scribe.utf8Into(target, core.mark, string, 0)

extension (companion: Array.type)
  // Allocate, lend, freeze — with no size given, so the scribe grows as it is written and the
  // result is exactly what was written, not a capacity. This is what
  // `java.io.ByteArrayOutputStream` was used for across a dozen libraries: never as a stream,
  // always as a buffer whose total is not known in advance. Unlike that class, nothing here is
  // synchronized (the buffer is owned by the block that builds it), nothing declares an
  // `IOException` it cannot throw, and the terminal freeze does not copy when the buffer was
  // filled exactly, where `toByteArray` copied on every call.
  //
  // The lambda receives no branded extent, because there is no fixed extent to brand: an
  // unsized scribe is written through `append` and `place`, whose positions are its own.
  // A plain `def`, not `inline`: inlining it reduces `Scribe[element]` to its representation in
  // the expansion, so a caller's lambda is asked for `Scribe.Core` and does not conform. There
  // is no dependent branded type here to justify inlining, as there is for `scribe`.
  def collect[element: ClassTag](hint: Int = 16)(lambda: Scribe[element]^ => Unit)
  :   Array[element]^{} =

    val scribe: Scribe[element]^ = Scribe.growing[element](new scala.Array[element](hint.max(16)))
    lambda(scribe)

    val core = Universal.cast[Scribe.Core](scribe)
    val written = core.mark
    val target = Universal.cast[scala.Array[element]](core.buffer)

    // No copy when the buffer was filled exactly.
    if written == target.length then Universal.cast[Array[element]^{}](target)
    else
      val exact = Array.allocate[element](written)
      System.arraycopy(target, 0, exact.raw, 0, written)
      Array.freeze(exact)

  // Allocate, lend, freeze: `lambda` receives the scribe and its branded extent, and the
  // frozen result is returned once the only writer has been retired.
  inline def scribe[element: ClassTag](size: Int)
    ( inline lambda: (scribe: Scribe[element]^) =>
        (Interval in scribe.type) ->{scala.caps.any, scribe} Unit )
  :   Array[element]^{} =

    val buffer = Array.allocate[element](size.max(0))
    Scribe.over[element, Unit](buffer.raw)(lambda)
    Array.freeze(buffer)