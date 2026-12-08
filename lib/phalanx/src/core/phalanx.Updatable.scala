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

import prepositional.*
import zephyrine.*

// What a SIMD loop can store into: a collection whose lane is the target of `x() = value`.
// `Operand` is the element. A loop which stores into a collection is lent its array
// exclusively, with the offset and the length of the stretch it may write, only for as long
// as it runs; an instance gets them from one of Zephyrine's windows, a `Slate`, so that the
// stretch is in range by construction.
//
// It is a typeclass of its own, apart from `Vectorizable`, because what can be read cannot
// always be written: a source which arrives in parts is read and gone, and a window which was
// lent to be read has nothing to write through. Such a type has no instance, and a store into
// its lane does not compile. An instance is asked for only where a loop stores, so a loop
// which just reads needs none.
//
// The reference to the collection must be exclusive, which is what keeps a frozen array from
// being stored into: an array's type does not say whether it is frozen, so that is left to
// capture checking, where the collection is lent.
object Updatable:
  // An array of any primitive type.
  given primitives: [element <: AnyVal] => Array[element] is Updatable:
    type Operand = element

    def entrust[result](collection: Array[element]^)
      ( lambda: (scala.Array[element]^, Int, Int) => result )
    :   result =

      Slate.spanning[element, result](collection): slate =>
        space => slate.borrow[result](space)(lambda)

  // The instance which a store asks for: one for the collection's type, or for a type which
  // that one refines, as an array made with a literal length refines `Array` by being `Sized`.
  type For[collection, element] = Updatable { type Self >: collection; type Operand = element }

trait Updatable extends Typeclass, Operable:
  def entrust[result](collection: Self^)(lambda: (scala.Array[Operand]^, Int, Int) => result)
  :   result
