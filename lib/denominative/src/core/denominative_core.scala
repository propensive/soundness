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
package denominative

import anticipation.*
import prepositional.*
import vacuous.*

final val Prim: Ordinal = Ordinal.zerary(0)
final val Sec: Ordinal = Ordinal.zerary(1)
final val Ter: Ordinal = Ordinal.zerary(2)
final val Quat: Ordinal = Ordinal.zerary(3)
final val Quin: Ordinal = Ordinal.zerary(4)
final val Sen: Ordinal = Ordinal.zerary(5)
final val Sept: Ordinal = Ordinal.zerary(6)

extension (inline cardinal: Int)
  inline def z: Ordinal = Ordinal.zerary(cardinal)
  inline def u: Ordinal = Ordinal.uniary(cardinal)

extension [populable: Vacuiscible](value: populable)
  inline def nil: Boolean = populable.nil(value)

extension [countable: Countable](value: countable)
  // `Countable` carries the dysasymptotic gating, so `list.size` demands the
  // `Dysasymptotic.LinearSize` acknowledgement and `chain.size` the `Dysasymptotic.UnboundedSize`
  // one, exactly as `gamut` and `limit` already do.
  inline def size: Int = countable.size(value)

  inline def gamut: Interval = Interval.initial(countable.size(value))

  // The whole extent as a branded interval: `gamut`, confined to this value. Sound for
  // immutable receivers on stable paths, like `within` and `confine`; a mutable countable
  // that shrinks after the brand is minted invalidates it.
  inline def extent: Interval in value.type =
    Universal.cast[Interval in value.type](Interval.initial(countable.size(value)))

  inline def iterate(inline lambda: (Ordinal in value.type) => Unit): Unit =
    var index: Int = 0

    while index < countable.size(value) do
      lambda(Universal.cast[Ordinal in value.type](Ordinal.zerary(index)))
      index += 1

  // As `iterate`, over a branded sub-interval: a sub-interval of a valid extent is itself
  // valid, so its ordinals share the brand.
  inline def iterate(range: Interval in value.type)
    ( inline lambda: (Ordinal in value.type) => Unit )
  :   Unit =

    val interval: Interval = range
    var index: Int = interval.start.n0
    val end: Int = interval.limit.n0

    while index < end do
      lambda(Universal.cast[Ordinal in value.type](Ordinal.zerary(index)))
      index += 1

  // The collecting counterpart of `iterate`: one element per ordinal, in order, so building a
  // sequence from a value's own confined indexes stays inside the proof machinery rather than
  // falling back to `zipWithIndex` (a raw `Int`) or a mutable accumulator.
  inline def tabulate[element](inline lambda: (Ordinal in value.type) => element)
  :   Sequence[element] =

    val shape = scala.compiletime.summonInline[Sequence.Shape[element]]
    val builder = Sequence.gathering[element](using shape).newBuilder
    iterate: ordinal => builder += lambda(ordinal)
    builder.result()

  // The first index satisfying the predicate, confined to this value, or `Unset`: the safe
  // form of a guarded forward scan whose caller consumes the stopping index.
  inline def spot(inline predicate: (Ordinal in value.type) => Boolean)
  :   Optional[Ordinal in value.type] =

    var index: Int = 0
    val size: Int = countable.size(value)
    var found: Int = -1

    while found < 0 && index < size do
      if predicate(Universal.cast[Ordinal in value.type](Ordinal.zerary(index))) then found = index
      else index += 1

    if found < 0 then Unset else Universal.cast[Ordinal in value.type](Ordinal.zerary(found))

  // As `spot`, scanning from the limit of an already-scanned branded interval: the resume
  // point of a two-phase scan. A branded interval's limit is a safe scan START (the loop
  // re-checks `index < size`), though not itself a safe index.
  inline def spot(after: Interval in value.type)
    ( inline predicate: (Ordinal in value.type) => Boolean )
  :   Optional[Ordinal in value.type] =

    var index: Int = (after: Interval).limit.n0
    val size: Int = countable.size(value)
    var found: Int = -1

    while found < 0 && index < size do
      if predicate(Universal.cast[Ordinal in value.type](Ordinal.zerary(index))) then found = index
      else index += 1

    if found < 0 then Unset else Universal.cast[Ordinal in value.type](Ordinal.zerary(found))

  // The longest prefix whose every index satisfies the predicate, as a branded interval —
  // possibly empty, possibly the whole extent. Its `limit` is the stopping index, so
  // `value.prefix(...)` replaces `while i < size && p(i) do i += 1` loops whose callers then
  // slice or resume from `i`.
  // Named `prefix`, not `lead`: `lead` is the complement of `last` (everything but the final
  // element), and two extensions of one name on the same receiver are ambiguous.
  inline def prefix(inline predicate: (Ordinal in value.type) => Boolean)
  :   Interval in value.type =

    var index: Int = 0
    val size: Int = countable.size(value)

    while index < size && predicate(Universal.cast[Ordinal in value.type](Ordinal.zerary(index)))
    do index += 1

    Universal.cast[Interval in value.type](Interval.zerary(0, index))

  // As `prefix`, resuming from the limit of `after`: EXTENDS `after` by the longest run
  // satisfying the predicate — the second and subsequent stages of a multi-stage scan
  // (spaces, then digits, then a terminator). The result is cumulative, not just the new
  // run, because `Interval` normalizes every empty interval to position zero: an empty run
  // could not carry its anchor, and a chained scan would silently restart from the start.
  // Cumulatively, the limit is ALWAYS the resume point (an empty run returns `after`
  // unchanged), and each stage's own run is recoverable from consecutive limits.
  inline def prefix(after: Interval in value.type)
    ( inline predicate: (Ordinal in value.type) => Boolean )
  :   Interval in value.type =

    val interval: Interval = after
    var index: Int = interval.limit.n0
    val size: Int = countable.size(value)

    while index < size && predicate(Universal.cast[Ordinal in value.type](Ordinal.zerary(index)))
    do index += 1

    Universal.cast[Interval in value.type](Interval.zerary(interval.start.n0, index))

  // The interval remaining after dropping the longest suffix whose indexes satisfy the
  // predicate, never shrinking below `floor` elements: the trailing-trim shape
  // (`while count > 1 && result(count - 1) == 0 do count -= 1` becomes `pare(1)(...)`).
  inline def pare(inline floor: Int)(inline predicate: (Ordinal in value.type) => Boolean)
  :   Interval in value.type =

    var count: Int = countable.size(value)
    val least: Int = floor.max(0)

    while count > least &&
      predicate(Universal.cast[Ordinal in value.type](Ordinal.zerary(count - 1)))
    do count -= 1

    Universal.cast[Interval in value.type](Interval.zerary(0, count))

  // As `iterate`, in reverse: from the last index down to the first.
  inline def retrace(inline lambda: (Ordinal in value.type) => Unit): Unit =
    var index: Int = countable.size(value) - 1

    while index >= 0 do
      lambda(Universal.cast[Ordinal in value.type](Ordinal.zerary(index)))
      index -= 1

// The size of a branded interval. `size` on a bare `Interval` is an extension inside `internal`,
// which the refinement `Interval in form` does not reach, so a window lent by a stream would
// otherwise need widening (`(window: Interval).size`) to be measured.
extension [form](range: Interval in form)
  inline def size: Int =
    val interval: Interval = range
    interval.size

// Iteration over an interval's ordinals. The two overloads live here, at package level, rather
// than in `internal` beside `fuse`: inside `internal` the opaque `Interval` is transparently a
// `Long`, so the refinement `Interval in form` collapses and the brand never reaches a caller
// outside. They must also share one scope, or the unbranded alternative — reachable through the
// opaque type's implicit scope — outranks the branded one and silently strips the brand.
extension (interval: Interval)
  inline def each(inline lambda: Ordinal => Unit): Unit =
    var index: Int = interval.start.n0
    val end: Int = interval.limit.n0

    while index < end do
      lambda(Ordinal.zerary(index))
      index += 1

// The branded twin: a confined interval yields confined ordinals, so a read inside the loop is
// total and returns a bare element rather than an `Optional`. This is the combinator that
// replaces `var i = 0; while i < xs.length do ... i += 1`.
extension [form](range: Interval in form)
  inline def each(inline lambda: (Ordinal in form) => Unit): Unit =
    val interval: Interval = range
    var index: Int = interval.start.n0
    val end: Int = interval.limit.n0

    while index < end do
      lambda(Universal.cast[Ordinal in form](Ordinal.zerary(index)))
      index += 1

// Whether every ordinal of the interval satisfies the predicate, stopping at the first that does
// not; the same two overloads, so that a confined extent's predicate reads totally.
extension (interval: Interval)
  inline def all(inline predicate: Ordinal => Boolean): Boolean =
    var index: Int = interval.start.n0
    val end: Int = interval.limit.n0
    var result = true

    while result && index < end do
      result = predicate(Ordinal.zerary(index))
      index += 1

    result

extension [form](range: Interval in form)
  inline def all(inline predicate: (Ordinal in form) => Boolean): Boolean =
    val interval: Interval = range
    var index: Int = interval.start.n0
    val end: Int = interval.limit.n0
    var result = true

    while result && index < end do
      result = predicate(Universal.cast[Ordinal in form](Ordinal.zerary(index)))
      index += 1

    result

// The collecting counterpart of `each`, with the same two overloads for the same reason: the
// branded one yields a confined ordinal per element, so `range.tabulate { i => xs(i) }` reads
// bare elements over any sub-interval (`capped`, `beyond`, `thru`) of a branded extent.
extension (interval: Interval)
  inline def tabulate[element](inline lambda: Ordinal => element): Sequence[element] =
    val shape = scala.compiletime.summonInline[Sequence.Shape[element]]
    val builder = Sequence.gathering[element](using shape).newBuilder
    interval.each: ordinal => builder += lambda(ordinal)
    builder.result()

extension [form](range: Interval in form)
  inline def tabulate[element](inline lambda: (Ordinal in form) => element): Sequence[element] =
    val shape = scala.compiletime.summonInline[Sequence.Shape[element]]
    val builder = Sequence.gathering[element](using shape).newBuilder
    range.each: ordinal => builder += lambda(ordinal)
    builder.result()

// `thru` and `till` bound an interval from two ordinals. Both overloads live here, at package
// level, for the same reason `each` does: the unbranded alternative would otherwise be reached
// through the opaque type's implicit scope and outrank the branded one, silently returning an
// unbranded `Interval` and discarding the proof the caller had. Two ordinals confined to the
// same value bound an interval confined to it too, since every ordinal between two valid
// indexes is itself valid — which is the only way to build a branded interval that does not
// start at the beginning.
extension (ordinal: Ordinal)
  inline infix def thru (right: Ordinal): Interval =
    Interval.sized(ordinal.n0, right.n0 - ordinal.n0 + 1)

  inline infix def till (right: Ordinal): Interval =
    Interval.sized(ordinal.n0, right.n0 - ordinal.n0)

extension [form](ordinal: Ordinal in form)
  inline infix def thru (right: Ordinal in form): Interval in form =
    Universal.cast[Interval in form](Interval.sized(ordinal.n0, right.n0 - ordinal.n0 + 1))

  inline infix def till (right: Ordinal in form): Interval in form =
    Universal.cast[Interval in form](Interval.sized(ordinal.n0, right.n0 - ordinal.n0))

// Brand-preserving narrowing: a sub-interval of a valid extent is itself valid, so clamping
// preserves the brand. `capped` keeps at most the first `count` indexes of the extent.
extension [form](range: Interval in form)
  inline def capped(count: Int): Interval in form =
    val interval: Interval = range

    Universal.cast[Interval in form]:
      Interval.sized(interval.start.n0, interval.size.min(count.max(0)))

  // The complement of `capped`: drop the first `count` indexes rather than keep them. Named
  // `beyond` because `skip`, `keep` and `after` are rudiments' segment vocabulary, and a
  // toplevel name in `package soundness` may be owned by only one module. Together the two
  // bound a window at both ends without an `Optional` in the way, which is what a scan over
  // part of a collection needs.
  inline def beyond(count: Int): Interval in form =
    val interval: Interval = range
    val dropped: Int = count.max(0).min(interval.size)

    Universal.cast[Interval in form]:
      Interval.sized(interval.start.n0 + dropped, interval.size - dropped)

export denominative.internal.{Ordinal, Interval, Span, Coextent}

infix type aka [subject, label <: Label] = denominative.protointernal.Tagged[subject, label]

extension (any: Any)
  inline def aka[label <: Label]: any.type aka label = denominative.protointernal.Tagged[label](any)

package ordinalTextualizables:
  given nominalOrdinal: Ordinal is Textualizable =
    case Prim    => "prim".tt
    case Sec     => "sec".tt
    case Ter     => "ter".tt
    case Quat    => "quat".tt
    case Quin    => "quin".tt
    case Sen     => "sen".tt
    case Sept    => "sept".tt
    case ordinal => (""+ordinal+".z").tt

  given uniaryOrdinal: Ordinal is Textualizable = ordinal => ""+ordinal.n1+"♭"
  given zeraryOrdinal: Ordinal is Textualizable = ordinal => ""+ordinal.n0+"♯"
  given unmarkedUniaryOrdinal: Ordinal is Textualizable = ordinal => ""+ordinal.n1
  given unmarkedZeraryOrdinal: Ordinal is Textualizable = ordinal => ""+ordinal.n0

  given intermediateOrdinal: Ordinal is Textualizable =
    ordinal => "⌞"+ordinal.n0+"⌟|⌞"+ordinal.n1+"⌟"

  given englishOrdinal: Ordinal is Textualizable = ordinal =>
    ordinal.n1%100 match
      case 11 | 12 | 13 => ordinal.n1.tt.s+"th"

      case _ =>
        (ordinal.n1%10) match
          case 1 => ordinal.n1.tt.s+"st"
          case 2 => ordinal.n1.tt.s+"nd"
          case 3 => ordinal.n1.tt.s+"rd"
          case _ => ordinal.n1.tt.s+"th"

  given englishSuperscriptOrdinal: Ordinal is Textualizable = ordinal =>
    ordinal.n1%100 match
      case 11 | 12 | 13 => ordinal.n1.tt.s+"ᵗʰ"

      case _ =>
        (ordinal.n1%10) match
          case 1 => ordinal.n1.tt.s+"ˢᵗ"
          case 2 => ordinal.n1.tt.s+"ⁿᵈ"
          case 3 => ordinal.n1.tt.s+"ʳᵈ"
          case _ => ordinal.n1.tt.s+"ᵗʰ"

  given frenchOrdinal: Ordinal is Textualizable = ordinal =>
    if ordinal.n1 == 1 then "1ᵉʳ" else s"${ordinal.n1}ᵉ"

  given italianOrdinal: Ordinal is Textualizable = ordinal => s"${ordinal.n1}ᵒ"
  given spanishOrdinal: Ordinal is Textualizable = ordinal => s"${ordinal.n1}.ᵒ"
  given russianOrdinal: Ordinal is Textualizable = ordinal => s"${ordinal.n1}-й"
