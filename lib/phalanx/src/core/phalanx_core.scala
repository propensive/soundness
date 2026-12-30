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
package phalanx

import scala.compiletime.summonFrom

import denominative.*
import prepositional.*
import zephyrine.*

// The binder. It takes one collection into a loop and names one of its elements, as a `Lane`,
// for the lambda; a binder inside another's lambda adds its collection to the same loop, so
// that a nest of them is a single loop body, written once in terms of lanes. A lane may be
// read, and it may be stored into, `x() = x + y`: which of its collections a loop writes is
// read from its body, and only those are asked for an exclusive reference.
//
// What a nest gives is what its innermost lambda gives: nothing, a reduction such as
// `(x*y).total` or `(x == 0).first`, or a tuple of reductions. The loop runs over as many
// elements as the shortest collection in it holds.
//
// The outermost binder is the macro. An inner one finds the `Scope` which the outer lambda
// supplies, and leaves only a marker for the outer one to read.
//
// A collection whose lane is stored into must be `Updatable`, which is asked of it only then.
// A frozen collection cannot be stored into: capture checking finds that where the collection
// is lent to the loop, since `Updatable#entrust` takes an exclusive reference.
//
// A loop is compiled for the `Simd.Backend` in scope, which is one of `simdBackends`: there is
// no loop without one.
extension [collection](inline source: collection^)
  transparent inline def simd[element, result]
    ( using inline vectorizable: Vectorizable.For[collection, element],
            inline backend:      Simd.Backend )
    ( inline body: phalanx.internal.Scope ?=> Lane[element] => result )
  :   Any =

    summonFrom:
      case scope: phalanx.internal.Scope =>
        phalanx.internal.bound[collection, element, result](source, vectorizable)(body)

      case _ =>
        phalanx.internal.binding[collection, element, result](source, vectorizable, backend)(body)

// The binder for a window which has been lent: a `Region` with the interval of it which may
// be read, as a cursor, a stream or a duct lends of bytes, and as `Region.spanning` makes of
// an array of any primitive type, or of a stretch of one. The window is one more kind of
// collection, which a loop can read and cannot store into.
extension [element <: AnyVal](region: Region[Array[element]^{}]^{scala.caps.any.rd})
  transparent inline def simd[result](range: Interval in region.type)
    ( using inline backend: Simd.Backend )
    ( inline body: phalanx.internal.Scope ?=> Lane[element] => result )
  :   Any =

    phalanx.internal.Window.Reading[element](region)(range).simd[element, result](body)

// The binder for a window which has been lent to be written: a `Slate` with the interval of
// it which may be, as a duct is given for its output, and as `Slate.spanning` makes of an
// array of any primitive type, or of a stretch of one. A loop can store into it.
extension [element <: AnyVal](slate: Slate[Array[element]^{}])
  @targetName("simdSlate")
  transparent inline def simd[result](space: Interval in slate.type)
    ( using inline backend: Simd.Backend )
    ( inline body: phalanx.internal.Scope ?=> Lane[element] => result )
  :   Any =

    phalanx.internal.Window.Writing[element](slate)(space).simd[element, result](body)

// A duct made from a lambda: a stage of a stream, each element of whose output is what the
// lambda makes of the element at the same place in its input. The lambda is read as a loop
// body is, and every step of the duct is one loop, over as much as it is given at a time.
extension (duct: Duct.type)
  transparent inline def simd[element](using inline backend: Simd.Backend)
    ( inline body: Lane[element] => Lane[element] )
  :   Any =

    ${phalanx.protointernal.duct('body, 'backend)}

package simdPermits:
  given permitReassociation: Reassociation = Reassociation()

package simdBackends:
  given jdkIncubatorVector: Simd.Backend.JdkIncubatorVector = Simd.Backend.JdkIncubatorVector()
  given soundnessSimd: Simd.Backend.Soundness = Simd.Backend.Soundness()
  given adaptiveSimd: Simd.Backend.Adaptive = Simd.Backend.Adaptive()
