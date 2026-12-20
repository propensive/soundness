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
package turbulence

import java.io as ji
import java.nio as jn

import scala.caps

import anticipation.*
import contingency.*
import hieroglyph.*
import prepositional.*
import rudiments.*
import vacuous.*
// The kernel `.stream` constructor is excluded from the wildcard so it does not
// shadow this module's own `HttpStreams.Body.stream` extension (a same-module
// package member). That extension is deliberately not exported to `soundness`, where
// zephyrine's `stream` is the only one; it is reached with `import turbulence.*`.
import zephyrine.{stream as _, *}

// A value which can be opened as a pull endpoint: a demand-aware `Stream`
// over a mutable buffer (formerly a `Chain`; the kernel shape was
// incubated as `Source`, which remains as an alias). Instances needing
// buffers or error contexts capture them as contextual values of the given
// (`Buffering`, `Tactic[Truncation.Error]`), so the typeclass itself remains a
// single abstract method.
object Streamable:
  given bytes: Data is Streamable by Data over Credit = Stream(_)

  // A `Sized` block streams as itself; its own instance for the reason `Encodable.sizedBytes`
  // gives (a `[data <: Data]` widening acquires `any.rd`).
  given sizedBytes: [length <: Int] => (Data & Sized[length]) is Streamable by Data over Credit =
    Stream(_)

  // Bytes tagged with the format they carry, as `play.in[Data over Protobuf]` writes them, read
  // back as they are. (Text needs no counterpart: `text` below admits any subtype.)
  given transported: [transport] => (Data over transport) is Streamable by Data over Credit =
    value => Stream(value)

  given text: [textual <: Text] => textual is Streamable by Text over Credit =
    value => Stream(value)

  // A `Text` value streamed as bytes, through the encoder duct.
  given textData: (encoder: Codepage, buffering: Buffering)
  =>  Text is Streamable by Data over Credit =
    value => Universal.cast[(Stream[Data] over Credit)^](Stream(value).via(encoder))

  // A lazy chain of chunks is a source, though its production is beyond
  // demand control; demand bounds only the exposure of each chunk.
  given chainData: Chain[Data] is Streamable by Data over Credit = Stream(_)

  given chainText: Chain[Text] is Streamable by Text over Credit = Stream(_)

  // The HTTP-body interchange protocol is itself a pull source, so a
  // request or response body can be `read` directly.
  given httpBody: Buffering => HttpStreams.Body is Streamable by Data over Credit = _.stream

  // A spring mints a fresh endpoint per call, so it can be `read` (or handed to a parser)
  // as it is: a request's body, a multipart part's.
  given spring: (tactic: Tactic[Truncation.Error])
  =>  ( (Stream.Source[Data] is Streamable by Data over Credit)^{tactic} ) =
    _()

  given inputStream: [input <: ji.InputStream]
  =>  ( tactic: Tactic[Truncation.Error], buffering: Buffering )
  =>  ( (input is Streamable by Data over Credit)^{tactic} ) =
    // Laundered for the Scala.js pipeline, as `Sink.outputStream` (see #1520).
    // [anon-fresh-field] scala.js SAM anonymous class hides tactic evidence
    val t: () -> AnyRef = caps.unsafe.unsafeAssumePure: () => Universal.cast[AnyRef](tactic)

    value =>
      Streamable.stream(jn.channels.Channels.newChannel(value).nn)
        ( using Universal.cast[Tactic[Truncation.Error]^](t()), summon[Buffering] )

  given channel: (tactic: Tactic[Truncation.Error], buffering: Buffering)
  =>  ( (jn.channels.ReadableByteChannel is Streamable by Data over Credit)^{tactic} ) =
    // Laundered for the Scala.js pipeline, as `Sink.outputStream` (see #1520).
    // [anon-fresh-field]
    val t: () -> AnyRef = caps.unsafe.unsafeAssumePure: () => Universal.cast[AnyRef](tactic)

    value =>
      Streamable.stream(value)
        ( using Universal.cast[Tactic[Truncation.Error]^](t()), summon[Buffering] )

  given reader: [input <: ji.Reader] => (tactic: Tactic[Truncation.Error], buffering: Buffering)
  =>  ( (input is Streamable by Text over Credit)^{tactic} ) =
    // Laundered for the Scala.js pipeline, as `Sink.outputStream` (see #1520).
    // [anon-fresh-field]
    val t: () -> AnyRef = caps.unsafe.unsafeAssumePure: () => Universal.cast[AnyRef](tactic)

    value =>
      new Stream[Text]:
        type Transport = Credit

        private val capacity: Int = summon[Buffering].capacity(Substrate.Chars)
        private val storage: scala.Array[Char] = new scala.Array[Char](capacity)
        private var start0: Int = 0
        private var limit0: Int = 0
        private var total: Long = 0
        private var ended: Boolean = false

        protected def storage0: AnyRef = Universal.cast[AnyRef](storage)
        def start: Int = start0
        def limit: Int = limit0
        update def skip(count: Int): Unit = start0 += count

        update def refill(demand: Credit): Optional[Int] =
          if limit0 > start0 then limit0 - start0
          else if ended then Unset
          else
            val granted = summon[Credit is Regulation].grant(demand)

            if granted == 0 then 0 else
              start0 = 0
              limit0 = 0

              try value.read(storage, 0, capacity.min(granted)) match
                case -1 =>
                  ended = true
                  value.close()
                  Unset

                case count =>
                  total += count
                  limit0 = count
                  count

              catch case error: ji.IOException =>
                ended = true
                try value.close() catch case _: Exception => ()

                { val received: Long = total

                abort(Truncation.Error(received.b))
                  ( using Universal.cast[Tactic[Truncation.Error]^](t()) ) }

        override update def close(): Unit =
          ended = true
          try value.close() catch case _: Exception => ()

  // The byte pump underlying `inputStream` and `channel` sources: reads
  // directly into the stream's own storage, at most one granted block at a
  // time.
  private def stream(input: jn.channels.ReadableByteChannel)
    ( using tactic: Tactic[Truncation.Error], buffering: Buffering )
  :   (Stream[Data] over Credit)^{tactic, caps.any} =

    new Stream[Data]:
      type Transport = Credit

      private val capacity: Int = buffering.capacity(Substrate.Bytes)
      private val storage: scala.Array[Byte] = new scala.Array[Byte](capacity)
      private val buffer: jn.ByteBuffer = jn.ByteBuffer.wrap(storage).nn
      private var start0: Int = 0
      private var limit0: Int = 0
      private var total: Long = 0
      private var ended: Boolean = false

      protected def storage0: AnyRef = Universal.cast[AnyRef](storage)
      def start: Int = start0
      def limit: Int = limit0
      update def skip(count: Int): Unit = start0 += count

      update def refill(demand: Credit): Optional[Int] =
        if limit0 > start0 then limit0 - start0
        else if ended then Unset
        else
          val granted = summon[Credit is Regulation].grant(demand)

          if granted == 0 then 0 else
            start0 = 0
            limit0 = 0
            buffer.clear()
            buffer.limit(capacity.min(granted))

            try input.read(buffer) match
              case -1 =>
                ended = true
                try input.close() catch case _: Exception => ()
                Unset

              case 0 =>
                0

              case count =>
                total += count
                limit0 = count
                count

            catch case error: Exception =>
              ended = true
              try input.close() catch case _: Exception => ()
              { val received: Long = total; abort(Truncation.Error(received.b)) }

      override update def close(): Unit =
        ended = true
        try input.close() catch case _: Exception => ()


trait Streamable extends Typeclass, Operable:
  type Transport
  def stream(value: Self): (Stream[Operand] over Transport)^

  def contramap[self2](lambda: self2 => Self)
  :   (self2 is Streamable by Operand over Transport)^{this, lambda} =

    value => stream(lambda(value))
