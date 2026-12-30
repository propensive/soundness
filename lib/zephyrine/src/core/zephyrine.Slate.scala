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

// The writable counterpart of `Region`, for duct output storage: `update` in place of
// `apply`, with the same branding discipline. See `zephyrine.Region.scala` for the design.
// The accessors live in the companion (found through implicit scope) rather than at the top
// level: top-level extensions in separate files of one package cannot overload `Region`'s.
@unexported
opaque type Slate[medium] = AnyRef

object Slate:
  // As `Region.over`, but lending write access: the storage must be exclusive.
  inline def over[medium, result](using addressable: medium is Addressable)
    ( storage: addressable.Storage^{caps.any}, offset: Int, limit: Int )
    ( inline lambda: (slate: Slate[medium]) => (Interval in slate.type) => result )
  :   result =

    // The cast erases the exclusive capture for the read-only size query: passing an
    // exclusive reference into a `{caps.any.rd}` parameter is rejected when `Storage` is
    // abstract, and nothing of the reference is retained.
    val size = addressable.storageSize(Universal.cast[addressable.Storage](storage))
    val start = offset.max(0).min(size)
    val end = limit.max(start).min(size)
    val slate: Slate[medium] = Universal.cast[AnyRef](storage)
    lambda(slate)(Universal.cast[Interval in slate.type](Interval.zerary(start, end)))

  // The whole of an exclusive array of a primitive type as a slate: the writable twin of
  // `Region.spanning`.
  inline def spanning[element <: AnyVal, result](array: Array[element]^)
    ( inline lambda: (slate: Slate[Array[element]^{}]) => (Interval in slate.type) => result )
  :   result =

    spanning[element, result](array, 0, array.length)(lambda)

  // A stretch of an exclusive array as a slate: the writable twin of `Region.spanning` with
  // an offset and a limit, clamped as it clamps them.
  inline def spanning[element <: AnyVal, result](array: Array[element]^, offset: Int, limit: Int)
    ( inline lambda: (slate: Slate[Array[element]^{}]) => (Interval in slate.type) => result )
  :   result =

    val size = array.length
    val start = offset.max(0).min(size)
    val end = limit.max(start).min(size)
    val slate: Slate[Array[element]^{}] = scala.Universal.cast[AnyRef](array.raw)
    lambda(slate)(scala.Universal.cast[Interval in slate.type](Interval.zerary(start, end)))

  extension [medium](slate: Slate[medium])(using addressable: medium is Addressable)
    inline def update(index: Ordinal in slate.type, operand: addressable.Operand): Unit =
      val ordinal: Ordinal = index
      addressable.storageUpdate(Universal.cast[addressable.Storage^](slate), ordinal.n0, operand)

    inline def visit(range: Interval in slate.type)
      ( inline lambda: (Ordinal in slate.type) => Unit )
    :   Unit =

      val interval: Interval = range
      var index: Int = interval.start.n0
      val end: Int = interval.limit.n0

      while index < end do
        lambda(Universal.cast[Ordinal in slate.type](Ordinal.zerary(index)))
        index += 1

    inline def unsafeRaw(using Unsafe): addressable.Storage^ =
      Universal.cast[addressable.Storage^](slate)

  // The writable twin of `Region#borrow`: the raw array, exclusive, with the branded interval's
  // offset and length, for the APIs that fill an `(array, offset, length)` triple —
  // `Deflater.deflate`, `InputStream.read`, an engine's `deliver`.
  extension (slate: Slate[Data])
    inline def borrow[result](space: Interval in slate.type)
      ( inline lambda: (scala.Array[Byte]^, Int, Int) => result )
    :   result =

      val interval: Interval = space
      lambda(scala.Universal.cast[scala.Array[Byte]^](slate), interval.start.n0, interval.size)

  // The same borrow, of a slate over an array of any other primitive type, which only
  // `spanning` makes.
  extension [element <: AnyVal](slate: Slate[Array[element]^{}])
    inline def borrow[result](space: Interval in slate.type)
      ( inline lambda: (scala.Array[element]^, Int, Int) => result )
    :   result =

      val interval: Interval = space
      lambda(scala.Universal.cast[scala.Array[element]^](slate), interval.start.n0, interval.size)
