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

import prepositional.*

object Viewable:
  // An offheap is lent as it is: whoever holds it has already mapped it.
  given offheap: [captures^, offheap <: Offheap^{captures}] => offheap is Viewable:
    def view[result](value: offheap)(lambda: Offheap^ => result): result = lambda(value)

    // An offheap which is a holding is lent as one.
    override def hold[result](value: offheap)(lambda: Holding^ => result)(otherwise: => result)
    :   result =

      value match
        case holding: Holding => lambda(holding)
        case _                => otherwise

// A value whose bytes can be lent as an `Offheap` for the length of a block: a file, which is
// mapped into memory for it and unmapped after; an image which is already on the heap; or a
// offheap which is already in hand. A format which is read in place is opened from any of them
// alike, through this typeclass, without knowing which it has.
trait Viewable extends Typeclass:
  def view[result](value: Self)(lambda: Offheap^ => result): result

  // Lends the value's bytes for changing where they lie, as a `Holding`, for the length of a
  // block, if they can be changed at all: a file can, and is mapped for writing under an
  // exclusive lock; a holding which is already in hand can; bytes which are immutable cannot,
  // and for them, as for anything which does not say otherwise, the answer is `otherwise`.
  def hold[result](value: Self)(lambda: Holding^ => result)(otherwise: => result): result =
    otherwise

  // As `hold`, for a block which makes the value's bytes anew, and must keep more while it
  // works than it would keep on the heap: it is lent two holdings besides, which are empty,
  // and are nothing once the block has ended. Beside a file they are files, which are deleted
  // afterwards; for anything else, they are on the heap after all.
  def rebuild[result](value: Self)(lambda: (Holding^, Holding^, Holding^) => result)
    ( otherwise: => result )
  :   result =

    hold(value)(lambda(_, Holding(), Holding()))(otherwise)
