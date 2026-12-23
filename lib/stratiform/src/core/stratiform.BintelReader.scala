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
package stratiform

import scala.caps

import anticipation.*
import contingency.*

@unexported
object BintelReader:
  // Only stratiform's read path (`Bintel.parse`) constructs readers, so the
  // resolution scope of the carried tactic is preserved by construction. The
  // reader takes the parser over: it is consumed, so nothing else can read
  // through it while the reader lives.
  private[stratiform] def apply(consume parser: BintelParser^, tactic: Tactic[Bintel.Error])
  :   BintelReader^ =

    new BintelReader(parser, tactic)

// The public, restricted rim of the BinTEL body parser, handed to
// `Bintel.Parsable` instances so they can consume elements straight off the
// input without the intermediate `Tel.Element` tree, its `Tel`
// presentation, or the text-format decode that follows. The structure is
// count-driven: a `parse` call is invoked positioned at a struct body (a
// child count, then that many `keyword-index`-prefixed elements) and must
// consume it in full. The reader carries its own `Tactic[Bintel.Error]`, so
// malformed input aborts through the read call's ambient tactic; *decode*
// errors (mistyped or absent values) accrue through the read site's
// `Tactic[Tel.Error]` and `Foci`, exactly as the AST path's text-format
// decode.
//
// An exclusive, stateful capability, like the parser it wraps: it is owned
// by one `Bintel.Parsable.parse` call at a time, for the duration of that
// call, and nothing of it may be retained afterwards.
final class BintelReader private (val parser: BintelParser^, val tactic: Tactic[Bintel.Error])
extends caps.ExclusiveCapability, caps.Stateful:
  // `parser` and `tactic` are the conduit for generated parsers, which are spliced into
  // user modules and step through `BintelParser`'s direct rim without this class's per-step
  // forwarders. Public, because an accessor synthesized for a package-private member would
  // hide the reader it is given; the parser is as exclusive as the reader it is read from.

  // ── The struct-body steps: the child count, then per child a keyword
  // index — the flat position of the member it fills, matching the
  // members' declaration order — and the member-typed payload. ──
  update def count(): Int = parser.directCount()(using tactic)
  update def index(): Int = parser.directCount()(using tactic)

  // ── One scalar payload, as text: BinTEL scalars are the TEL atom's
  // UTF-8 bytes, so a leaf's value semantics are the text format's. ──
  update def scalar(): Text = parser.directScalar()(using tactic).tt
  update def skipScalar(): Unit = parser.directSkipScalar()(using tactic)
