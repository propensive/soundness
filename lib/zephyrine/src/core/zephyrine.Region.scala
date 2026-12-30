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
package zephyrine

import scala.caps

import anticipation.*
import denominative.*
import prepositional.*
import vacuous.*

// A `Region` is a bounds-safe fragment of a medium's backing storage (issue #1666): an opaque
// reference to the storage that grants no direct access — no `length`, no raw indexed read.
// The valid extent travels separately as an `Interval` branded to the region's identity
// (`Interval in region.type`), and the only producers of branded `Ordinal`s are the trusted
// combinators below, so `apply` is total: no bounds check, no `Optional`. A region plus its
// extent is one reference and one `Long` — allocation-free, replacing the unsafe
// `(storage, offset, length)` triples previously threaded through streams and ducts.
//
// `Slate` is the writable counterpart, for duct output storage: `update` in place of `apply`,
// with the same branding discipline.
//
// Both erase to an untyped `AnyRef` carrier; since `Addressable` instances are unique per
// medium, the casts back to `addressable.Storage` are sound — the same argument as
// `Stream.storage0`. Validity is temporal (a region is valid until the lender's next refill or
// reuse), which branding alone cannot express; that remains the single-owner discipline, and
// the lender shape below is the hook by which separation checking will later enforce it.
//
// Within the trusted kernel, a brand must be widened away (`val interval: Interval = range`)
// before the opaque type's own inline ops apply: the inliner's opaque transparency does not
// see through the refinement `Interval { type Form = region.type }`.

@unexported
opaque type Region[medium] = AnyRef

object Region:
  // The trusted boundary constructor: binds the region to a stable name and lends the caller
  // its branded extent, clamped to the storage's true extent so the totality invariant is
  // established by construction. The brand is sound because storage length is fixed at
  // allocation and `region` cannot be rebound.
  inline def over[medium, result](using addressable: medium is Addressable)
    ( storage: addressable.Storage^{caps.any.rd}, offset: Int, limit: Int )
    ( inline lambda: (region: Region[medium]^{caps.any.rd}) =>
                       (Interval in region.type) ->{caps.any, region} result )
  :   result =

    val size = addressable.storageSize(storage)
    val start = offset.max(0).min(size)
    val end = limit.max(start).min(size)
    val region: Region[medium] = Universal.cast[AnyRef](storage)
    lambda(region)(Universal.cast[Interval in region.type](Interval.zerary(start, end)))

  // The whole of an array of a primitive type as a region, for a consumer which holds an
  // array and not a stream or a cursor (Phalanx's loops over a `Data`, or over an array of
  // numbers). Any reference which may read the array will do, and nothing of it is kept once
  // the lambda has returned. No `Addressable` is needed: the extent is the array's own.
  inline def spanning[element <: AnyVal, result](array: Array[element]^{caps.any.rd})
    ( inline lambda: (region: Region[Array[element]^{}]^{caps.any.rd}) =>
                       (Interval in region.type) ->{caps.any, region} result )
  :   result =

    spanning[element, result](array, 0, array.length)(lambda)

  // A stretch of such an array as a region: the elements from `offset` up to `limit`, each
  // clamped to the array's own extent, as `over` clamps them, so that the interval is in
  // range whatever is asked for. A row of a matrix which is held as one array is such a
  // stretch.
  inline def spanning[element <: AnyVal, result]
    ( array: Array[element]^{caps.any.rd}, offset: Int, limit: Int )
    ( inline lambda: (region: Region[Array[element]^{}]^{caps.any.rd}) =>
                       (Interval in region.type) ->{caps.any, region} result )
  :   result =

    val size = array.length
    val start = offset.max(0).min(size)
    val end = limit.max(start).min(size)
    // [java-boundary] the region is read, never written, and the array is not retained
    val region: Region[Array[element]^{}] = scala.Universal.cast[AnyRef](Array.unsafeJvm(array))
    lambda(region)(scala.Universal.cast[Interval in region.type](Interval.zerary(start, end)))

  extension [medium](region: Region[medium]^{caps.any.rd})(using addressable: medium is Addressable)
    // Total: only branded ordinals are accepted, and only the trusted combinators produce them.
    inline def apply(index: Ordinal in region.type): addressable.Operand =
      val ordinal: Ordinal = index
      addressable.storageAddress(Universal.cast[addressable.Storage](region), ordinal.n0)

    inline def visit(range: Interval in region.type)
      ( inline lambda: (Ordinal in region.type) => Unit )
    :   Unit =

      val interval: Interval = range
      var index: Int = interval.start.n0
      val end: Int = interval.limit.n0

      while index < end do
        lambda(region.ordinal(index))
        index += 1

    // The derived-index answer for unrolled hot loops (`stepUtf8`'s `bytes(src + 7)`): the
    // `+1`..`+7` arithmetic lives here, proven once, and user code only ever sees branded
    // ordinals. `whole` receives eight consecutive in-range ordinals; `rest` mops up the tail.
    inline def visit8(range: Interval in region.type)
      ( inline whole: ( Ordinal in region.type, Ordinal in region.type,
                        Ordinal in region.type, Ordinal in region.type,
                        Ordinal in region.type, Ordinal in region.type,
                        Ordinal in region.type, Ordinal in region.type ) => Unit )
      ( inline rest: (Ordinal in region.type) => Unit )
    :   Unit =

      val interval: Interval = range
      var index: Int = interval.start.n0
      val end: Int = interval.limit.n0

      while index + 8 <= end do
        whole
          ( region.ordinal(index), region.ordinal(index + 1), region.ordinal(index + 2),
            region.ordinal(index + 3), region.ordinal(index + 4), region.ordinal(index + 5),
            region.ordinal(index + 6), region.ordinal(index + 7) )

        index += 8

      while index < end do
        rest(region.ordinal(index))
        index += 1

    // Bulk operations, for the `arraycopy`/`materialize`-shaped consumers: each wraps one
    // `Addressable` primitive with the extent's bounds, so no caller ever re-derives offsets.
    inline def materialize(range: Interval in region.type): medium =
      val interval: Interval = range

      addressable.materialize
        ( Universal.cast[addressable.Storage](region), interval.start.n0, interval.size )

    inline def cloneTo(range: Interval in region.type)(target: addressable.Target): Unit =
      val interval: Interval = range

      addressable.cloneStorage
        (Universal.cast[addressable.Storage](region), interval.start.n0, interval.size)(target)

    // Copies as much of `range` as fits in `space` — the minimum of the two sizes, returned —
    // so the operation is total by construction.
    inline def transfer(range: Interval in region.type)(slate: Slate[medium])
      ( space: Interval in slate.type )
    :   Int =

      val source: Interval = range
      val dest: Interval = space
      val count = source.size.min(dest.size)

      addressable.transfer
        ( Universal.cast[addressable.Storage](region), source.start.n0,
          Universal.cast[addressable.Storage](slate), dest.start.n0, count )

      count

    // The escape hatch for kernels whose index arithmetic outruns the combinators (compressor
    // back-references and the like): the raw storage, behind `Unsafe`, with the caller taking
    // back responsibility for bounds. Unannotated, like `Stream.storage`: the cast launders
    // the capture, and the `Unsafe` gate marks the responsibility boundary.
    inline def unsafeRaw(using Unsafe): addressable.Storage =
      Universal.cast[addressable.Storage](region)

    // The only branded-ordinal producer, for the trusted combinators above.
    private inline def ordinal(inline n: Int): Ordinal in region.type =
      Universal.cast[Ordinal in region.type](Ordinal.zerary(n))

  // A bounded borrow of a byte region's raw storage, for the JDK and engine APIs that take an
  // `(array, offset, length)` triple — `OutputStream.write`, `ByteBuffer.wrap`,
  // `Deflater.setInput`, a digest's `update`. The offset and length are the branded interval's,
  // so the triple is in range by construction and no `Unsafe` is needed; the array is visible
  // only for the duration of the call, which must neither retain it nor index outside the
  // triple (a kernel whose index arithmetic outruns the triple takes `unsafeRaw` instead).
  extension (region: Region[Data]^{caps.any.rd})
    inline def borrow[result](range: Interval in region.type)
      ( inline lambda: (scala.Array[Byte], Int, Int) => result )
    :   result =

      val interval: Interval = range
      lambda(scala.Universal.cast[scala.Array[Byte]](region), interval.start.n0, interval.size)

  // The same borrow, of a region over an array of any other primitive type. Such a region is
  // only ever made by `spanning`, of the array itself: the media whose storage is not their
  // own array are of references, which the bound excludes.
  extension [element <: AnyVal](region: Region[Array[element]^{}]^{caps.any.rd})
    inline def borrow[result](range: Interval in region.type)
      ( inline lambda: (scala.Array[element], Int, Int) => result )
    :   result =

      val interval: Interval = range
      lambda(scala.Universal.cast[scala.Array[element]](region), interval.start.n0, interval.size)
