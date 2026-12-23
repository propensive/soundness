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
package locomotion

import scala.caps

import anticipation.*
import contingency.*

@unexported
object ProtobufReader:
  // Only locomotion's read path (`Protobuf.parseDirect`) constructs readers,
  // so the resolution scope of the carried tactic is preserved by construction. The reader
  // takes the parser over: it is consumed, so nothing else can read through it while the
  // reader lives.
  private[locomotion] def apply(consume parser: ProtobufParser^, tactic: Tactic[Protobuf.Error])
  :   ProtobufReader^ =

    new ProtobufReader(parser, tactic)

// The public, restricted rim of the Protobuf wire parser, handed to
// `Protobuf.Parsable` instances so they can consume fields straight off the
// input without the intermediate number-keyed `Protobuf` map. A `parse` call
// receives the reader with its *window* set to the value's payload (the
// whole input at the top level; one field's wire value in a field position)
// and must consume to the window's end. The reader carries its own
// `Tactic[Protobuf.Error]`, so instance `parse` bodies need no error
// vocabulary: malformed input aborts through the read call's ambient tactic.
//
// An exclusive, stateful capability, like the parser it wraps: it is owned
// by one `Protobuf.Parsable.parse` call at a time, for the duration of that
// call, and nothing of it may be retained afterwards.
final class ProtobufReader private (val parser: ProtobufParser^, tactic: Tactic[Protobuf.Error])
extends caps.ExclusiveCapability, caps.Stateful:
  // `parser` is the conduit for generated parsers, which are spliced into user modules and
  // read through `ProtobufParser`'s direct rim without this class's per-field forwarders.
  // Public, because an accessor synthesized for a package-private member would hide the
  // reader it is given; what it yields is as exclusive as the reader it is read from.

  // ── The message steps: the next field's tag while the window has
  // content, then per-field reads. `enterField` narrows the window to one
  // field's wire value (returning the token `leaveField` restores). ──
  update def more: Boolean = !parser.directAtLimit
  update def tag(): Int = parser.directTag()(using tactic)
  update def enterField(code: Int): Int = parser.directEnterField(code)(using tactic)
  update def leaveField(saved: Int): Unit = parser.directLeaveField(saved)(using tactic)
  update def skipField(code: Int): Unit = parser.directSkipField(code)(using tactic)

  // ── Scalars, reading the window's content exactly as the AST accessors
  // interpret a field's recorded payload — for hand-written instances that
  // compose over one wire value. ──
  update def varint(): Long = parser.directVarint()(using tactic)
  update def fixed32(): Int = parser.directFixed32()(using tactic)
  update def fixed64(): Long = parser.directFixed64()(using tactic)
  update def text(): Text = parser.directStringWindow()(using tactic).tt
  update def data(): Data = parser.directDataWindow()(using tactic)

  // ── The fallback seam: one field's wire value (for gathered occurrences
  // decoded through a `Decodable in Protobuf`), or the remaining window as
  // a message (for `Parsable.fromDecodable`). ──
  update def wire(code: Int): Protobuf = parser.directWire(code)(using tactic)
  update def message(): Protobuf = parser.directMessage()(using tactic)
