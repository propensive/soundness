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
package octogenarian

import scala.caps

import anticipation.*
import contingency.*
import gossamer.*
import prepositional.*
import rudiments.*
import turbulence.*
import vacuous.*
import zephyrine.*

// The pkt-line framing of git's wire protocols: each packet is four hexadecimal digits giving
// its whole length, then its bytes; the lengths 0, 1 and 2 are the flush, delimiter and
// response-end packets, which carry nothing.
private[octogenarian] object Pktline:
  import Git.Error.Reason as Reason

  enum Packet:
    case Line(data: Data)
    case Flush, Delim, End

    def text: Text = this match
      case Line(data) => Objects.text(data)
      case Flush      => t""
      case Delim      => t""
      case End        => t""

  private val truncated: Text = t"the stream ended mid-packet"

  def flush: Data = Objects.bytes(t"0000")
  def delim: Data = Objects.bytes(t"0001")
  def end: Data = Objects.bytes(t"0002")

  def line(text: Text): Data = frame(Objects.bytes(text))

  def frame(data: Data): Data =
    val length = data.length + 4
    val digits = String.format("%04x", Integer.valueOf(length)).nn.tt
    Store.concatenate(Objects.bytes(digits), data)

  // Pieces, in groups, concatenated into one request body.
  def concatenate(groups: List[List[Data]]): Data =
    val output = java.io.ByteArrayOutputStream()

    def write(parts: List[Data]): Unit = parts match
      case part :: rest => output.write(Universal.cast[scala.Array[Byte]](part)); write(rest)
      case _            => ()

    groups.each(write(_))
    Universal.cast[Data](output.toByteArray.nn)

  object Reader:
    // A reader over a pull endpoint, which it alone drains.
    def from(consume stream: (Stream[Data] over Credit)^)(using Buffering): Streamed^ =
      Streamed(stream.inputStream)

    // A reader over a lazy sequence of chunks, each evaluated when the reader reaches it. The
    // reader reads the chain without taking it over, so it retains what the chain does.
    def over(source: Chain[Data]^): Reader^{source, caps.any} = Chunked(Iterator.over(source))

    // Reads from a byte stream, blocking as the stream does.
    class Streamed(input: java.io.InputStream^) extends Reader:
      update def underlying: java.io.InputStream^{input} = input

      update def exactly(count: Int)(using Tactic[Git.Error]): Optional[Data] =
        // The buffer travels through the recursion rather than being captured by it.
        def recur(buffer: scala.Array[Byte]^, position: Int): Optional[Data] =
          if position >= count then Universal.cast[Data](buffer) else
            val read = input.read(buffer, position, count - position)

            if read < 0 then
              if position == 0 then Unset else abort(Git.Error(Reason.Unexpected, truncated))
            else
              recur(buffer, position + read)

        recur(new scala.Array[Byte](count), 0)

      update def close(): Unit = input.close()

    // Reads from a source of chunks, keeping its place in the chunk it has reached.
    class Chunked(chunks: Iterator[Data]^) extends Reader:
      private var chunk: Data = Data()
      private var offset: Int = 0

      // Moves to the next chunk which has any bytes, if there is one.
      private update def advance(): Boolean =
        // Found first and kept after: a continuation writing this reader's fields would overlap
        // the iterator it captures.
        val next: Optional[Data] = chunks.seek(_.length > 0)(Unset)(identity(_))

        next.let: data =>
          chunk = data
          offset = 0

        next.present

      update def exactly(count: Int)(using Tactic[Git.Error]): Optional[Data] =
        // The buffer travels through the recursion rather than being captured by it.
        def recur(consume buffer: Array[Byte]^, position: Int): Optional[Data] =
          if position >= count then Array.freeze(buffer)
          else if offset < chunk.length then
            val size = (chunk.length - offset).min(count - position)
            buffer.place(chunk, offset, position, size)
            offset += size
            recur(buffer, position + size)
          else if advance() then recur(buffer, position)
          else if position == 0 then Unset
          else abort(Git.Error(Reason.Unexpected, truncated))

        recur(Array.allocate[Byte](count), 0)

      update def close(): Unit = ()

  // Reads packets from a live source of bytes, so a reader is a stateful, exclusive capability.
  abstract class Reader extends caps.Stateful, caps.ExclusiveCapability:
    // Exactly `count` bytes, or none if the source ended first.
    update def exactly(count: Int)(using Tactic[Git.Error]): Optional[Data]

    update def next()(using Tactic[Git.Error]): Optional[Packet] = exactly(4).let(decode(_))

    private update def decode(header: Data)(using Tactic[Git.Error]): Packet =
      val length = java.lang.Integer.parseInt(Objects.text(header).s, 16)

      if length == 0 then Packet.Flush
      else if length == 1 then Packet.Delim
      else if length == 2 then Packet.End
      else if length < 4 then abort(Git.Error(Reason.Unexpected, t"a packet of length $length"))
      else
        val body = exactly(length - 4).or(abort(Git.Error(Reason.Unexpected, truncated)))
        Packet.Line(body)

    // The lines up to the next flush (or delimiter, or the end of the stream), without it.
    update def section()(using Tactic[Git.Error]): List[Packet.Line] =
      def recur(acc: List[Packet.Line]): List[Packet.Line] = next() match
        case Packet.Line(data) => recur(Packet.Line(data) :: acc)
        case _                 => acc.reverse

      recur(Nil)

    update def close(): Unit
