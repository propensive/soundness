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
package inimitable

import java.util as ju

import scala.caps

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import prepositional.*
import rudiments.*
import spectacular.*
import vacuous.*

object Uuid extends Extractor[Text, Uuid]:
  // Decoding a `Uuid` from `Text`, kept in `Uuid`'s companion for the same reason as
  // `Fqcn.decodable`: distillate need not depend on inimitable.
  given decodable: (tactic: Tactic[Uuid.Error]^)
  =>  ( (Uuid is Decodable in Text)^{tactic, caps.any} ) =
    Uuid.parse(_)

  // In `Uuid`'s own companion rather than `Showable`'s, so that `spectacular` need not depend on
  // `inimitable`; being companion-to-companion, this is the same implicit scope as before.
  given showable: Uuid is Showable = _.text

  // The canonical hyphenated form shows both halves of the UUID in full, and its shape makes it
  // unmistakable, so the debug rendering is the same text; it needs no context, so it delegates
  // to `showable` by name rather than by summoning `Uuid is Showable`.
  given inspectable: [uuid <: Uuid] => uuid is Inspectable = showable.text(_)

  def parse(text: Text): Uuid raises Uuid.Error =
    extract(text).lest(Uuid.Error(text))

  // `UUID.fromString` reads each group as a number, so it accepts one with digits missing; the
  // canonical 8-4-4-4-12 shape is checked first.
  def extract(text: Text): Optional[Uuid] =
    if !Primitive.matches(text, "\\p{XDigit}{8}(-\\p{XDigit}{4}){3}-\\p{XDigit}{12}")
    then Unset
    else safely:
      ju.UUID.fromString(text).nn.pipe: uuid =>
        Uuid(uuid.getMostSignificantBits, uuid.getLeastSignificantBits)

  // A random (version 4) UUID, from the `Random` in scope: 122 bits drawn from it, with the
  // version and the variant set. Its randomness is that source's, so one which is to be hard to
  // guess, as a session's is, is drawn under a secure `Randomization`.
  def apply()(using random: capricious.Random): Uuid =
    Uuid
      ( (random.long() & 0xffffffffffff0fffL) | 0x0000000000004000L,
        (random.long() & 0x3fffffffffffffffL) | 0x8000000000000000L )

  given communicable: Uuid is Communicable = uuid => Message(uuid.text)
  given encodable: Uuid is Encodable in Text = _.text

  // The sixteen bytes of the UUID, most significant half first, each half big-endian; obtained
  // as `uuid.in[Data]`, since `.encode` would be ambiguous with the `Text` form.
  given encodableInData: Uuid is Encodable in Data = uuid =>
    val high = uuid.msb.bytestream
    val low = uuid.lsb.bytestream
    val buffer = Array.allocate[Byte](high.length + low.length)
    buffer.place(high)
    buffer.place(low, 0, high.length, low.length)
    Array.freeze(buffer)

  // UuidError → Uuid.Error
  case class Error(badUuid: Text)(using Diagnostics)
  extends fulminate.Error(47, 1, 0)(m"$badUuid is not a valid UUID") derives Discernible

case class Uuid(msb: Long, lsb: Long) derives Discernible:
  def java: ju.UUID = ju.UUID(msb, lsb)
  def text: Text = Universal.toString(this.java)

  @targetName("invert")
  def `unary_~`: Uuid = Uuid(~msb, ~lsb)

  @targetName("xor")
  infix def ^ (right: Uuid): Uuid = Uuid(msb ^ right.msb, lsb ^ right.lsb)
