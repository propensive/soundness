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
package obligatory

import anticipation.*
import contingency.*
import murmuration.Iterator
import prepositional.*
import symbolism.*
import vacuous.*
import zephyrine.*

object LengthPrefix:
  // Prefix one record for the wire: its length as four big-endian bytes, then the record. The
  // inverse of `framable` below, and the half every caller of it needs, since a framed stream has
  // to be written by somebody.
  def encode(record: Data): Data =
    val length = record.length

    val header: Data =
      Array
        ( (length >>> 24).toByte,
          (length >>> 16).toByte,
          (length >>> 8).toByte,
          length.toByte )

    header + record

  // See `CarriageReturn.framable`: explicit `new` (the Scala.js pipeline mis-infers the SAM
  // lambda's `this`) plus a relabel of the local cursor's reachability of `input`.
  given framable: (tactic: Tactic[Framing.Error])
  =>  ( (Data is Framable by LengthPrefix)^{tactic} ) = new Framable:
    type Self = Data
    type Operand = LengthPrefix

    def frames(input: Iterator[Data]^): Iterator[Data]^{input, this} =
      def fail() = abort(Framing.Error(Framing.Error.Reason.ShortRead))

      val cursor = Cursor(input)

      def length: Optional[Int] =
        cursor.lay(Unset): byte0 =>
          cursor.next()

          cursor.lay(fail()): byte1 =>
            cursor.next()

            cursor.lay(fail()): byte2 =>
              cursor.next()

              cursor.lay(fail()): byte3 =>
                cursor.next()
                // Each byte is masked before it is shifted: `Data`'s operand is a SIGNED `Byte`,
                // so a length byte of 128 or more would sign-extend on widening and corrupt the
                // length — every record longer than 127 bytes among them.
                (Universal.cast[Byte](byte0) & 0xff) << 24 |
                  (Universal.cast[Byte](byte1) & 0xff) << 16 |
                  (Universal.cast[Byte](byte2) & 0xff) << 8 |
                  (Universal.cast[Byte](byte3) & 0xff)

      val framed =
        Framable.frames[Data]:
          length.let: length =>
            // The inline `take` expansion re-infers a fresh `any.rd` on the frozen chunk;
            // the cast reasserts the frozen form, which `take` already guarantees.
            Universal.cast[Data](cursor.take(fail())(length))

      Universal.cast[Iterator[Data]^{input, this}](framed)

sealed trait LengthPrefix
