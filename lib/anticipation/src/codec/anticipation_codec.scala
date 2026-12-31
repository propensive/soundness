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
package anticipation

import prepositional.*

object Data:
  // Inline, so that the bytes are not gathered into a list to be passed on: that would link the
  // standard library's `LinearSeq` and `LazyList` into a Scala.js program (#2815).
  inline def apply(inline xs: Byte*): Data = Array(xs*)

  // A literal length brands the result `Sized[n]`; a stable but non-literal one does not (see
  // `Array.fill`).
  transparent inline def build[length <: Int & Singleton](count: length)
    ( lambda: scala.Array[Byte]^ => Unit )
    ( using DummyImplicit )
  :   Data =

    inline scala.compiletime.constValueOpt[length] match
      case Some(_) => Universal.cast[Data & Sized[length]](build(count: Int)(lambda))
      case None    => build(count: Int)(lambda)

  def build(count: Int)(lambda: scala.Array[Byte]^ => Unit): Data =
    val array: scala.Array[Byte]^ = new scala.Array[Byte](count)
    lambda(array)
    Universal.cast[Data](array)

  // A literal length brands the result `Sized[n]`; a stable but non-literal one does not (see
  // `Array.fill`).
  transparent inline def fill[length <: Int & Singleton](count: length)(lambda: Int => Byte)
    ( using DummyImplicit )
  :   Data =

    inline scala.compiletime.constValueOpt[length] match
      case Some(_) => Universal.cast[Data & Sized[length]](fill(count: Int)(lambda))
      case None    => fill(count: Int)(lambda)

  def fill(count: Int)(lambda: Int => Byte): Data = build(count): array =>
    var index = 0

    while index < count do
      array(index) = lambda(index)
      index += 1

type Data = Array[Byte]^{}

extension [encodable: Encodable in Data](value: encodable)
  def bytestream: Data = encodable.encode(value)

// The value-level counterpart of the type-level `is Encodable in Form`: `value.in[Json]`
// encodes `value` into the named carrier/protocol type, replacing `.encode` and the per-format
// `.json`/`.xml`/… shorthands.
extension [value](value: value)
  def in[format](using encodable: value is Encodable in format): format =
    encodable.encoded(value)
