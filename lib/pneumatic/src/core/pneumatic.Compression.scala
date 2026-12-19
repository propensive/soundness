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
package pneumatic

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import prepositional.*
import vacuous.*
import zephyrine.*

object Compression:
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case Corrupt(detail)     => m"it is corrupt: $detail"
        case Truncated           => m"it ends before the compressed stream is complete"
        case Unsupported(detail) => m"it uses $detail, which is not supported"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case Corrupt(detail: Text)     extends Reason(1)
      case Truncated                 extends Reason(2)
      case Unsupported(detail: Text) extends Reason(3)

  // Raised when data which is being decompressed is not what its format requires: bytes which
  // were never compressed in that format, a stream which was cut short or damaged, or one
  // which uses a part of the format which is not implemented.
  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(149, 1, reason.number)
    ( m"the data could not be decompressed because $reason" )

private[pneumatic] object Corruption:
  def corrupt(detail: String): Nothing =
    throw Corruption(Compression.Error.Reason.Corrupt(detail.tt))

  def truncated(): Nothing = throw Corruption(Compression.Error.Reason.Truncated)

  def unsupported(detail: String): Nothing =
    throw Corruption(Compression.Error.Reason.Unsupported(detail.tt))

  inline def guard[result](tactic: Tactic[Compression.Error])(inline body: result): result =
    try body catch case error: Corruption => tactic.abort(Compression.Error(error.reason))

  // A chain which a decoder produces lazily, each of whose cells is evaluated under the guard:
  // the decoder runs when a cell is forced, which is long after the chain was made.
  // The result retains the tactic, since a cell may raise through it whenever it is evaluated.
  def guarded(chain: => Chain[Data]^)(using tactic: Tactic[Compression.Error])
  :   Chain[Data]^{chain, tactic} =

    Chain.defer:
      // The decoder runs when the chain is taken apart, so that is what the guard encloses.
      val cell: Optional[(Data, Chain[Data]^{chain})] = guard(tactic):
        chain match
          case head #:: tail => (head, tail)
          case _             => Unset

      cell.lay(Chain.empty): (head, tail) => head #:: guarded(tail)

// How a decoder reports data it cannot read. A decoder is a state machine deep inside a tight
// loop, and has no tactic of its own: it throws this, which carries no stack trace, and the
// `Guarded` stage it runs within catches it at the next step and raises it as a
// `Compression.Error` through the tactic the decompressor was made with. It never leaves
// pneumatic.
private[pneumatic] final class Corruption(val reason: Compression.Error.Reason)
extends RuntimeException(null, null, false, false)

// Mixed into a decompressing stage, so that data its engine cannot read is raised through the
// tactic in scope where the decompressor was made, and not thrown.
private[pneumatic] trait Guarded(using tactic: Tactic[Compression.Error]) extends Duct[Data, Data]:
  abstract override update def step(source: Region[Data]^{scala.caps.any.rd})
    ( range: Interval in source.type )
    (target: Slate[Data])(space: Interval in target.type)
  :   Duct.Progress =

    Corruption.guard(tactic)(super.step(source)(range)(target)(space))

  abstract override update def flush(target: Slate[Data])(space: Interval in target.type): Int =
    Corruption.guard(tactic)(super.flush(target)(space))

trait Compression:
  type Self <: Compressor

  // The `Chain` forms, driven through the same ducts as the streaming
  // stages: adapt the chunk list to a pull endpoint, run it through the
  // format's duct, and materialize one output chunk per refill — no staging
  // buffer, and byte-for-byte agreement with the stream and whole-value forms.
  def compress(stream: Chain[Data]): Chain[Data] =
    Stream(stream).viaDuct(compressor()).chain

  def decompress(stream: Chain[Data])(using tactic: Tactic[Compression.Error])
  :   Chain[Data]^{tactic} =

    Stream(stream).viaDuct(decompressor()).chain

  // Streaming stages for the same transformations, applied with
  // `stream.compress[Gzip]`/`stream.decompress[Gzip]` on a pull endpoint.
  def compressor()(using Buffering): (Duct[Data, Data] {
    type Transport = Credit
    type Upstream = Credit })^

  def decompressor()(using Buffering, Tactic[Compression.Error]): (Duct[Data, Data] {
    type Transport = Credit
    type Upstream = Credit })^
