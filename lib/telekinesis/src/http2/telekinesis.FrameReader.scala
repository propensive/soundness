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
package telekinesis

import scala.caps

import anticipation.{Data as Bytes, *}
import contingency.*
import denominative.capped
import gossamer.*
import prepositional.*
import symbolism.*
import vacuous.*
import Http2.Error.Reason
import Http2.Frame
import zephyrine.{Slate, Stream, Credit, Buffering, Substrate}

// Pulls whole HTTP/2 frames from a connection's pull endpoint, whose bytes arrive
// in arbitrary chunks (a socket). Buffers leftover bytes between reads and blocks
// (by refilling the endpoint) until a full frame — its 9-byte header plus declared
// payload — is available. Returns `Unset` at end of stream. The reader consumes the
// endpoint: it is the connection's single reader.
object FrameReader:
  // Only a method may declare `consume`: the factory takes ownership of the
  // endpoint and moves it into the reader as a neutral carrier.
  def apply(consume input: (Stream[Bytes] over Credit)^)(using Buffering): FrameReader^ =
    new FrameReader(Universal.cast[AnyRef](input))

// An exclusive, stateful capability, like a parser: it owns the connection's read
// endpoint and its own reassembly buffer.
class FrameReader private (input0: AnyRef)(using buffering: Buffering)
extends caps.ExclusiveCapability, caps.Stateful:
  private inline def input: (Stream[Bytes] over Credit)^ =
    Universal.cast[(Stream[Bytes] over Credit)^](input0)

  private val demand: Credit = Credit(buffering.capacity(Substrate.Bytes))

  // The reassembly buffer: reached only through this (exclusive) reader, and every `slice`
  // copies out of it.
  private var buffer: scala.Array[Byte]^ = new scala.Array(0)
  private var pos: Int = 0

  // Ensure at least `n` unread bytes are buffered; false if the stream ends first.
  private update def ensure(n: Int): Boolean =
    var ended = false

    while buffer.length - pos < n && !ended do input.refill(demand) match
      case count: Int =>
        if count > 0 then
          absorb(count)
          input.skip(count)
          pos = 0

      case _ =>
        ended = true

    buffer.length - pos >= n

  // Out of line: the fresh array is minted and assigned to the field within one method body,
  // which the checker cannot allow inside `ensure`'s loop.
  private update def absorb(count: Int): Unit =
    val remaining = buffer.length - pos
    val grown = new scala.Array[Byte](remaining + count)
    System.arraycopy(buffer, pos, grown, 0, remaining)

    input.lend: region =>
      range =>
        Slate.over[Bytes, Int](grown, remaining, remaining + count): slate =>
          space => region.transfer(range.capped(count))(slate)(space)

    buffer = grown

  private update def slice(n: Int): Bytes =
    val out = Array.allocate[Byte](n)
    System.arraycopy(buffer, pos, out.raw, 0, n)
    pos += n
    Array.freeze(out)

  // Consume and validate the given connection preface (RFC 7540 §3.5) ahead of
  // the first frame — the server role's first read on a new connection. A
  // mismatch (or a stream ending mid-preface) is a protocol error.
  update def expectPreface(preface: Bytes)(using Tactic[Http2.Error]): Unit =
    if !ensure(preface.length) then abort(Http2.Error(Reason.Protocol(t"bad connection preface")))

    val read: Bytes = slice(preface.length)
    var index: Int = 0

    while index < preface.length do
      if read.readUnchecked(index) != preface.readUnchecked(index)
      then abort(Http2.Error(Reason.Protocol(t"bad connection preface")))

      index += 1

  // Read the next frame, and if it begins a header block which it does not end, the
  // `CONTINUATION` frames which do (RFC 9113 §6.10): the result is then one `HEADERS` frame
  // with the whole block. Nothing may come between them, on any stream.
  update def message()(using Tactic[Http2.Error]): Optional[Frame] =
    next().let:
      case Frame.Headers(stream, block, endStream, false) => gather(stream, block, endStream)
      case frame                                          => frame

  private update def gather(stream: Int, first: Bytes, endStream: Boolean)
    ( using Tactic[Http2.Error] )
  :   Frame =

    var block: Bytes = first
    var continue = true

    while continue do next() match
      case Frame.Continuation(`stream`, fragment, endHeaders) =>
        // No more than a header list may be, by far: a block without end is an attack.
        if block.length + fragment.length > 1048576 then abort(Http2.Error(Reason.FrameTooLarge))
        block = block + fragment
        continue = !endHeaders

      case _ =>
        abort(Http2.Error(Reason.Protocol(t"a header block was interrupted")))

    Frame.Headers(stream, block, endStream, true)

  // Read the next frame, or `Unset` at clean end of stream. The tactic is a plain
  // using-parameter: a context-function result may not hide `this`.
  update def next()(using Tactic[Http2.Error]): Optional[Frame] =
    if !ensure(9) then Unset else
      val header = slice(9)
      val length = Frame.uint24(header, 0)
      if !ensure(length) then abort(Http2.Error(Reason.Truncated))
      val whole: Bytes = header + slice(length)
      Frame.decode(whole, 0)(0)
