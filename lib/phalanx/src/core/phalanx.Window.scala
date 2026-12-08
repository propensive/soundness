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

import scala.caps

import anticipation.*
import denominative.*
import prepositional.*
import zephyrine.*

// A window of bytes as a collection of a loop: one of Zephyrine's windows, a `Region` or a
// `Slate`, together with the interval of it which was lent with it. Zephyrine keeps the two
// apart, so that a window is a reference and a `Long` and never an object; a loop is given
// them together, by `region.simd(range)` and `slate.simd(space)`, which make one of these for
// as long as the loop runs. The interval is branded to its window, so that what the loop
// reaches is in range by construction, as it is for whoever lent the window.
object Window:
  object Reading:
    given vectorizable: Reading is Vectorizable.Contiguous:
      type Operand = Byte

      def lend[result](window: Reading^{caps.any.rd})
        ( lambda: (scala.Array[Byte], Int, Int) => result )
      :   result =

        window.region.borrow[result](window.range)(lambda)

  // A window which was lent to be read. It is `Vectorizable` and not `Updatable`: there is
  // nothing to write through.
  final class Reading(val region: Region[Data])(val range: Interval in region.type)

  object Writing:
    given vectorizable: Writing is Vectorizable.Contiguous:
      type Operand = Byte

      def lend[result](window: Writing^{caps.any.rd})
        ( lambda: (scala.Array[Byte], Int, Int) => result )
      :   result =

        window.slate.borrow[result](window.space)(lambda(_, _, _))

    given updatable: Writing is Updatable:
      type Operand = Byte

      def entrust[result](window: Writing^)(lambda: (scala.Array[Byte]^, Int, Int) => result)
      :   result =

        window.slate.borrow[result](window.space)(lambda)

  // A window which was lent to be written. A loop may store into it, and may read what is
  // there, which is whatever was left in it.
  final class Writing(val slate: Slate[Data])(val space: Interval in slate.type)
