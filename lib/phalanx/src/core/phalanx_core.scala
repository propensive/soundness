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

import scala.compiletime.{summonFrom, summonInline}

import anticipation.*
import prepositional.*

// The binder. It takes one collection into a loop and names one of its elements, as a `Lane`,
// for the lambda; a binder inside another's lambda adds its collection to the same loop, so
// that a nest of them is a single loop body, written once in terms of lanes. A lane may be
// read, and it may be stored into, `x() = x + y`: which of its collections a loop writes is
// read from its body, and only those are asked for an exclusive reference.
//
// What a nest gives is what its innermost lambda gives: nothing, a reduction such as
// `(x*y).sum` or `(x == 0).first`, or a tuple of reductions. The loop runs over as many
// elements as the shortest collection in it holds.
//
// The outermost binder is the macro. An inner one finds the `Scope` which the outer lambda
// supplies, and leaves only a marker for the outer one to read. Either way, the collection's
// `Processable` instance goes with it if there is one, for the loop to use if it stores. (The
// backticks keep the type pattern from binding type variables of its own.)
//
// A frozen collection cannot be stored into: capture checking finds that where the collection
// is lent to the loop, since the instance's `entrust` takes an exclusive reference.
extension [collection](inline source: collection)
  transparent inline def simd[element, result]
    ( using inline vectorizable: collection is Vectorizable by element in Data )
    ( inline body: phalanx.internal.Scope ?=> Lane[element] => result )
  :   Any =

    summonFrom:
      case scope: phalanx.internal.Scope =>
        summonFrom:
          case _: (`collection` is Processable by `element` in Data) =>
            phalanx.internal.writable[collection, element, result]
              ( source,
                vectorizable,
                summonInline[collection is Processable by element in Data] )
              ( body )

          case _ =>
            phalanx.internal.readable[collection, element, result](source, vectorizable)(body)

      case _ =>
        summonFrom:
          case _: (`collection` is Processable by `element` in Data) =>
            phalanx.internal.writing[collection, element, result]
              ( source,
                vectorizable,
                summonInline[collection is Processable by element in Data] )
              ( body )

          case _ =>
            phalanx.internal.reading[collection, element, result](source, vectorizable)(body)
