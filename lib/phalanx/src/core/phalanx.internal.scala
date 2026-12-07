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

import anticipation.*
import prepositional.*

object internal:
  // What a binder's lambda supplies to the binders inside it, which is how each of them knows
  // that it is not the outermost.
  final class Scope private[phalanx] ()

  // The body of everything which is read by the macro and so is never run.
  def phantom: Nothing =
    throw java.lang.IllegalStateException("phalanx: a lane was used outside a loop")

  // A vector kernel is the body of a `Kernel`, and so is compiled into a class of its own. A
  // class which holds a loop therefore names nothing of the Vector API itself, and still loads
  // and verifies on a JVM which was started without `jdk.incubator.vector`.
  trait Kernel[+result]:
    def run(): result

  // How a collected lane leaves its loop: see `protointernal.loop`.
  final class Collected(val data: Data)

  // The markers which the inner binders leave. They hold what the outermost binder needs of
  // each: the collection, its instance for reading, its instance for writing if it has one,
  // and the lambda.
  def readable[collection, element, result]
    ( source: collection, vectorizable: collection is Vectorizable by element in Data )
    ( body: Scope ?=> Lane[element] => result )
  :   result =

    phantom

  def writable[collection, element, result]
    ( source:       collection,
      vectorizable: collection is Vectorizable by element in Data,
      processable:  collection is Processable by element in Data )
    ( body: Scope ?=> Lane[element] => result )
  :   result =

    phantom

  transparent inline def reading[collection, element, result]
    ( inline source:       collection,
      inline vectorizable: collection is Vectorizable by element in Data )
    ( inline body: Scope ?=> Lane[element] => result )
  :   Any =

    ${protointernal.loop('{readable[collection, element, result](source, vectorizable)(body)})}

  transparent inline def writing[collection, element, result]
    ( inline source:       collection,
      inline vectorizable: collection is Vectorizable by element in Data,
      inline processable:  collection is Processable by element in Data )
    ( inline body: Scope ?=> Lane[element] => result )
  :   Any =

    $ {
        protointernal.loop:
          '{writable[collection, element, result](source, vectorizable, processable)(body)}
      }
