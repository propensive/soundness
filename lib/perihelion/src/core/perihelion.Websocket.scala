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
package perihelion

import scala.caps

import anticipation.*
import coaxial.*
import contingency.*
import fulminate.*
import gastronomy.*
import gossamer.*
import hieroglyph.*
import hypotenuse.*
import monotonous.*
import parasite.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import telekinesis.*
import turbulence.*
import vacuous.*
import zephyrine.*
import Control.*
import alphabets.base64Standard
import codepages.utf8Codepage
import cryptoPermits.permitDeprecatedCrypto
import providers.javaBaseProvider

object Websocket:
  val magic: Text = t"258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

  // A scoped WebSocket session: the connection — handshake completed, frame pump running —
  // is lent to the lambda for free-form `send`/`messages` use, and closed (with a `1000`
  // Close frame) when the scope ends. For state-machine-style consumption, `url.react` and
  // `url.exchange` remain the natural forms; the session serves interactions that do not
  // fit a per-message handler. A named instance class rather than an anonymous given: an
  // anonymous subclass would freshen the capability types in its inferred `Result` member.
  class Sessional
    ( using duplexable:
              ((Websocket.Url is Duplexable) { type Output     = Data
                                               type Connection = Websocket.Connection })^,
            monitor:     Monitor,
            socketError: Tactic[Socket.Error] )
  extends aperture.Sessional:
    type Self = Websocket.Url

    // A fresh capability (`^`, not `^{caps.any}`): each `session` call's handle is its own
    // existential, so returning it (or anything capturing it) from the block is a level
    // violation the capture checker rejects.
    type Result = Websocket.Connection^

    def session[result](target: Websocket.Url)(lambda: (session: Result) ?=> result): result =
      val connection = duplexable.connect(target, Unset)
      try lambda(using connection) finally connection.close()

  // A websocket retains its handler, and the monitor its task runs under.
  given servable: [message, state, cap^] => (Websocket[message, state]^{cap}) is Servable:
    def serve(websocket: Websocket[message, state]^{cap}): Http.Response =
      given accept: ("secWebsocketAccept" is Directive of Text) = identity(_)
      given version: ("secWebsocketVersion" is Directive of Int) = _.show

      val acceptKey: Text =
        t"${websocket.key}${Websocket.magic}".digest[Sha1].serialize[Base64].keep(28)

      Http.Response
        ( Http.SwitchingProtocols,
          secWebsocketAccept  = acceptKey,
          secWebsocketVersion = 13,
          connection          = t"Upgrade",
          upgrade             = t"websocket" )
        // The channel's reader endpoint is a singleton: the upgrade body is
        // materialized exactly once, by the server's response writer.
        ( Http.Body.Flowing:
            new Stream.Source[Data]:
              def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                websocket.channel.stream )

  // The `Sec-WebSocket-Key` of a request to upgrade, which the handshake's response answers.
  // The header is the client's to send, so a request without it (or with an empty one) is bad
  // input rather than a broken invariant: RFC 6455 §4.2.1 has a server answer it with `400`.
  def key(request: Http.Request): Text raises Websocket.Error =
    given key0: ("secWebsocketKey" is Directive of Text) = identity(_)

    request.headers.secWebsocketKey.head.let(_.trim).or(t"") match
      case t"" =>
        abort(Error(Error.Reason.Handshake(t"the request had no Sec-WebSocket-Key")))

      case key: Text =>
        key

  // WsUrl → Websocket.Url
  // A `ws://` or `wss://` URL. `Url` decoding is scheme-generic, so a `Websocket.Url` parses
  // with no bespoke scheme machinery; the port defaults to 80 (`ws`) or 443 (`wss`) when the
  // authority omits it. A `wss://` connection is opened over TLS (via Coaxial's
  // `SecureEndpoint`), configured by the `Tls` capability in scope (system trust store and
  // hostname verification by default).
  type Url = urticose.Url["ws" | "wss"]

  // WebsocketError → Websocket.Error
  object Error:
    // Each reason carries the RFC 6455 close code the server sends before closing.
    enum Reason(val number: Int, val closeCode: Int) extends Clarification derives Discernible:
      case Unmasked                extends Reason(1, 1002)
      case BadOpcode(code: Int)    extends Reason(2, 1002)
      case BadControl              extends Reason(3, 1002)
      case BadFragmentation        extends Reason(4, 1002)
      case TooLarge(size: Long)    extends Reason(5, 1009)
      case InvalidText             extends Reason(6, 1007)
      case ReservedBits            extends Reason(7, 1002)
      case BadClose                extends Reason(8, 1002)
      case Masked                  extends Reason(9, 1002)
      case Handshake(detail: Text) extends Reason(10, 1002)
      case Truncated               extends Reason(11, 1006)

    given communicable: Reason is Communicable =
      case Reason.Unmasked          => m"the client sent an unmasked frame"
      case Reason.BadOpcode(code)   => m"the frame used the reserved opcode $code"
      case Reason.BadControl        => m"a control frame was fragmented or exceeded 125 bytes"
      case Reason.BadFragmentation  => m"the message fragmentation was invalid"
      case Reason.TooLarge(size)    => m"the frame payload of $size bytes exceeded the limit"
      case Reason.InvalidText       => m"a text frame contained invalid UTF-8"
      case Reason.ReservedBits      => m"a reserved header bit (RSV1/2/3) was set"
      case Reason.BadClose          => m"the close frame had a malformed payload or invalid code"
      case Reason.Masked            => m"the server sent a masked frame"
      case Reason.Handshake(detail) => m"the WebSocket handshake failed because $detail"
      case Reason.Truncated         => m"the connection closed before the frame was complete"

  case class Error(reason: Websocket.Error.Reason)(using Diagnostics)
  extends fulminate.Error(115, 1, reason.number)
    ( m"the WebSocket protocol was violated because $reason" )

  // WebsocketEvent → Websocket.Event
  object Event:
    given communicable: Websocket.Event is Communicable =
      case Sent(bytes)     => m"sent a $bytes-byte websocket message"
      case Received(bytes) => m"received a $bytes-byte websocket message"
      case Closed(code)    => m"closed the websocket connection with code $code"

  enum Event:
    case Sent(bytes: Int) extends Websocket.Event, Log.Network, Log.Protocol
    case Received(bytes: Int) extends Websocket.Event, Log.Network, Log.Protocol
    case Closed(code: Int) extends Websocket.Event, Log.Network, Log.Protocol

  // WsConnection → Websocket.Connection
  // A live WebSocket client connection: the underlying byte `Duplex`, the outgoing frame
  // `Channel` (masking each frame with `Masking.Client`), the reassembled inbound frame
  // stream left after the `101` handshake, and the background pump copying spooled frames
  // onto the socket. It is the `Connection` type of the `Websocket.Url is Duplexable` instance
  // (`wsClient`), so a client is driven by Coaxial's `react`/`exchange` — or lent directly
  // by a session scope (`url.session`), whose free-form send-and-read style these methods
  // serve.
  class Connection
    ( private[perihelion] val duplex:  Duplex,
      private[perihelion] val channel: Channel,
      private[perihelion] val masking: Masking,
      // The connection's pull endpoint (a neutral `AnyRef` carrier for the exclusive
      // `Stream[Data] over Credit`), already advanced past the `101` handshake.
      private[perihelion] val inbound: AnyRef,
      private[perihelion] val pump:    Daemon ):

    // The reassembled inbound messages, one element per complete message: Ping/Pong and
    // Close are handled by the shared `Reader`, and chunk boundaries frame messages.
    def messages(using Tactic[Websocket.Error]): (Stream[Data] over Credit)^{this, caps.any} =
      given Masking = masking

      val spring: Stream.Source[Data]^ = new Stream.Source[Data]:
        def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
          Universal.cast[(Stream[Data] over Credit)^](inbound)

      val stream = Reader(spring, channel).messages.map(_.bytes)

      Stream(stream)

    // Sends one message as one complete frame, masked at the `Channel` boundary.
    def send(consume message: (Stream[Data] over Credit)^): Unit =
      channel.enqueue(message.memoize)

    def close()(using Monitor^): Unit =
      given Masking = masking
      safely(channel.enqueue(Frame.Close(1000, Data()).encode))
      channel.stop()
      safely(pump.attend())
      duplex.close()

  // Frame → Websocket.Frame
  object Frame:
    // A per-frame payload cap (16 MiB); larger frames close the connection (1009).
    val maxPayload: Long = 1L << 24
    val maxControlPayload: Int = 125

    def closeData(code: Int, reason: Data): Data =
      Data((code >> 8).toByte, code.toByte) + reason

    // Close codes a client may legitimately send (RFC 6455 §7.4.1 plus the
    // registered application range). Everything else — including 1004/1005/1006,
    // which never appear on the wire, and the unassigned 1012–2999 band — is a
    // protocol error.
    def validCloseCode(code: Int): Boolean =
      (code >= 1000 && code <= 1003) || (code >= 1007 && code <= 1011) ||
        (code >= 3000 && code <= 4999)

    // Decode one frame off `cursor` — consuming exactly its bytes and unmasking the
    // payload — or `Unset` at a clean end of stream. The byte-level counterpart of
    // `Frame.encode`. `Masking` fixes the direction: a server requires the frame to be
    // masked (a client's), a client requires it to be unmasked (a server's). Uses
    // `peek`/`advance`/`take` (not `lay`/`seek`), which don't reference the cursor's
    // erased `Operand` type, so it works on a bare `Cursor[Data, ?]` parameter.
    // Header bytes are consumed with `advance()` rather than `next()`: `next`'s
    // trailing `more` forces a blocking refill, so for a zero-payload unmasked frame
    // (an empty server→client Ping/Pong/Close, whose last byte is `byte1`) it would
    // stall the completed frame until the peer happened to send another (issue #1301).
    // Blocking is intended only at the head of a frame — the `finished` guard below.
    def parse(cursor: Cursor[Data, {}]^)(using masking: Masking)
      ( using Tactic[Websocket.Error] )
    :   Optional[Frame] =

      if cursor.finished then Unset else
        val byte0 = cursor.peek.asInt
        cursor.advance()
        val fin = (byte0 & 0x80) != 0

        // RFC 6455 §5.2: RSV1/2/3 must be zero unless an extension negotiated them,
        // and we negotiate none.
        if (byte0 & 0x70) != 0 then abort(Websocket.Error(Websocket.Error.Reason.ReservedBits))

        val opcode = byte0 & 0x0f

        val byte1 = cursor.peek.asInt
        cursor.advance()
        val masked = (byte1 & 0x80) != 0

        // RFC 6455 §5.1: a server must reject an unmasked client frame; a client must
        // likewise reject a masked server frame.
        if masking.inbound && !masked then abort(Websocket.Error(Websocket.Error.Reason.Unmasked))
        if !masking.inbound && masked then abort(Websocket.Error(Websocket.Error.Reason.Masked))

        val length: Long = (byte1 & 0x7f) match
          case 126 => B16(cursor.take(Data())(2)).u16.long
          case 127 => B64(cursor.take(Data())(8)).s64.long
          case n   => n.toLong

        // A 64-bit length with the high bit set decodes negative; treat it, and any
        // length past the cap, as too large to buffer.
        if length < 0 || length > maxPayload
        then abort(Websocket.Error(Websocket.Error.Reason.TooLarge(length)))

        // Control frames must not be fragmented and carry at most 125 bytes.
        if opcode >= 0x8 && (!fin || length > maxControlPayload)
        then abort(Websocket.Error(Websocket.Error.Reason.BadControl))

        val mask = if masked then cursor.take(Data())(4) else Data()
        val payload = unmask(cursor.take(Data())(length.toInt), mask)

        opcode match
          case 0x0 => Continuation(fin, payload)
          case 0x1 => Text(fin, payload)
          case 0x2 => Binary(fin, payload)
          case 0x9 => Ping(payload)
          case 0xa => Pong(payload)

          case 0x8 =>
            // A close payload is either empty or a 2-byte code plus an optional
            // reason; a lone byte is malformed. `1005` is the internal "no code
            // present" sentinel and must never travel on the wire.
            if payload.length == 1 then abort(Websocket.Error(Websocket.Error.Reason.BadClose))

            val code =
              if payload.length >= 2 then B16(payload.keep(2)).u16.int else 1005

            if payload.length >= 2 && !validCloseCode(code)
            then abort(Websocket.Error(Websocket.Error.Reason.BadClose))

            val reason = if payload.length > 2 then payload.skip(2) else Data()
            Close(code, reason)

          case other => abort(Websocket.Error(Websocket.Error.Reason.BadOpcode(other)))

    // Eight bytes at a time, as little-endian words: every word starts at a multiple of eight,
    // so a key of four bytes repeated twice lines up with each, and the bytes after the last
    // whole word take the key's byte at their index modulo four. Masking is its own inverse, so
    // this also masks a client's frames.
    def unmask(bytes: Data, mask: Data): Data =
      if mask.length == 0 then bytes else
        val length = bytes.length
        val out = Array.allocate[Byte](length)

        val key =
          (mask.readUnchecked(0) & 0xff) | ((mask.readUnchecked(1) & 0xff) << 8) |
            ((mask.readUnchecked(2) & 0xff) << 16) | ((mask.readUnchecked(3) & 0xff) << 24)

        val repeated = (key & 0xffffffffL) | (key.toLong << 32)
        val last = length - 8
        var index = 0

        // Every word starts at `index <= length - 8`, so all eight of its bytes are in range.
        while index <= last do
          out.writeWord(index, bytes.readWordUnchecked(index) ^ repeated)
          index += 8

        // Below `length` by the loop's condition.
        while index < length do
          out(index) = (bytes.readUnchecked(index) ^ (key >>> ((index & 3)*8))).toByte
          index += 1

        Array.freeze(out)

  enum Frame(val opcode: Int, val payload: Data):
    case Continuation(last: Boolean, data: Data) extends Frame(0x0, data)
    case Text(last: Boolean, data: Data)         extends Frame(0x1, data)
    case Binary(last: Boolean, data: Data)       extends Frame(0x2, data)
    case Close(code: Int, reason: Data)          extends Frame(0x8, Frame.closeData(code, reason))
    case Ping(data: Data)                        extends Frame(0x9, data)
    case Pong(data: Data)                        extends Frame(0xa, data)

    def fin: Boolean = this match
      case Continuation(last, _) => last
      case Text(last, _)         => last
      case Binary(last, _)       => last
      case _                     => true

    // Encode as a server-to-client (unmasked) frame.
    def encode: Data =
      val length = payload.length
      val flags = ((if fin then 0x80 else 0x00) | opcode).toByte

      val header: Data =
        if length <= 125 then Data(flags, length.toByte)
        else if length <= 0xffff then Data(flags, 126.toByte, (length >> 8).toByte, length.toByte)
        else
          Data
            ( flags, 127.toByte, 0.toByte, 0.toByte, 0.toByte, 0.toByte, (length >> 24).toByte,
              (length >> 16).toByte, (length >> 8).toByte, length.toByte )

      // Sealed: see `closeData`.
      header + payload

  // Which side of a WebSocket connection this endpoint is, and hence how frames are
  // masked. RFC 6455 §5.3: a client MUST mask every frame it sends with a fresh 32-bit
  // key; a server MUST send unmasked and reject an unmasked client frame, and — the
  // mirror image — a client MUST reject a masked server frame. Masking is applied once,
  // on the outgoing side, at the `Channel` boundary (every element spooled there is
  // already exactly one complete, unmasked frame); the incoming side (`Frame.parse`)
  // enforces the expected direction.
  object Masking:
    import java.security.SecureRandom
    import anticipation.*
    import rudiments.*
    import symbolism.*

    // The server side: send unmasked, require inbound frames to be masked.
    object Server extends Masking:
      def outbound(frame: Data): Data = frame
      def inbound: Boolean = true

    // The client side: mask each outgoing frame with a fresh key, and reject a masked
    // inbound (server) frame. One `SecureRandom` is kept per connection for the keys.
    class Client() extends Masking:
      private val random: SecureRandom = SecureRandom()

      def inbound: Boolean = false

      def outbound(frame: Data): Data =
        // A frame we generated is unmasked, so its header is 2 bytes plus the 0/2/8 bytes
        // of extended length; the mask bit (byte 1, high bit) is clear. Set it, splice in
        // a fresh 4-byte key, and XOR the payload (`Frame.unmask` is its own inverse).
        val headerLength = (frame.readUnchecked(1).toInt & 0x7f) match
          case 126 => 4
          case 127 => 10
          case _   => 2

        val key: Data =
          val bytes = Array.allocate[Byte](4)
          random.nextBytes(bytes.raw)
          Array.freeze(bytes)

        val header: Data = Data.fill(headerLength): index =>
          if index == 1 then (frame.readUnchecked(1).toInt | 0x80).toByte
          else frame.readUnchecked(index)

        val prefix: Data = header + key
        val unmasked = Websocket.Frame.unmask(frame.skip(headerLength), key)
        prefix + unmasked

  trait Masking:
    import anticipation.*

    // Mask a complete, self-generated (and therefore well-formed and unmasked) frame, or
    // return it unchanged for the server. `inbound` reports whether frames read from the
    // peer must be masked.
    def outbound(frame: Data): Data
    def inbound: Boolean

  object Message:
    // A formal `Message is Ingressive`, so the raw `Message` type satisfies the
    // `Ingressive` requirement `webSocket` places on its message type. A `Message`
    // channel is decoded by identity — the reader already produced the `Message` — so
    // this is never actually applied; it could not recover the Text/Binary distinction
    // from raw bytes anyway. In the companion, so it resolves with no import.
    given ingressive: Message is Ingressive = Message.Binary(_)

    // A `Message` serialises to a complete (unmasked) WebSocket frame, so it can
    // flow through Coaxial's `Control.Reply`/`Conclude` and be written verbatim.
    given transmissible: Message is Transmissible =
      case Text(text)   => zephyrine.Stream(Websocket.Frame.Text(true, text.in[Data]).encode)
      case Binary(data) => zephyrine.Stream(Websocket.Frame.Binary(true, data).encode)

  // A complete WebSocket message: text frames are reassembled and UTF-8-decoded;
  // binary frames are reassembled as raw bytes. Control frames (Ping/Pong/Close)
  // and fragmentation are handled by the library and never surface here.
  enum Message:
    case Text(text: anticipation.Text)
    case Binary(data: Data)

    // The raw payload of a message: a Text message's UTF-8 bytes, or a Binary
    // message's bytes verbatim. Used to decode an incoming message to a typed value.
    private[perihelion] def bytes: Data = this match
      case Text(text)   => text.in[Data]
      case Binary(data) => data

  // The outgoing side of a connection: a bounded, thread-safe conduit of encoded
  // frames that the server pumps to the socket as the `101` response body
  // (mirroring Coaxial's `Duplex.send`). The reader and the handler both enqueue
  // here, so a full queue backpressures every producer.
  class Channel()(using masking: Websocket.Masking, buffering: Buffering):
    // The endpoints are held at an AnyRef rim: capture sets do not ride fields of
    // a shared front-end object. Each has one owner by construction: producers
    // serialize through this object's lock, and the server or client pump is the
    // single consumer of the reader endpoint.
    // Cast whole: a tuple binding of the two exclusive endpoints would place
    // both in one inferred type, which separation checking rejects.
    private val endpoints: (AnyRef, AnyRef) = Universal.cast[(AnyRef, AnyRef)](Conduit[Data]())
    private val mutex: Mutex = Mutex()

    private def intake: (Intake[Data] over Credit)^ =
      Universal.cast[(Intake[Data] over Credit)^](endpoints(0))

    // The single reader endpoint: consumed exactly once, by the pump that writes
    // the upgraded connection's outgoing bytes.
    private[perihelion] def stream: (Stream[Data] over Credit)^ =
      Universal.cast[(Stream[Data] over Credit)^](endpoints(1))

    // Mask each frame once, here, on its way out: every frame reaching the conduit
    // is already complete and unmasked (a Reader auto-reply, a handler `Reply`, a
    // `send`, or a `close`), so a client masks it and a server passes it through.
    private[perihelion] def enqueue(frame: Data): Unit = mutex:
      intake.put(masking.outbound(frame))
      // Flushed per frame: the conduit otherwise buffers a full block before
      // publishing, but an interactive protocol must deliver each frame promptly.
      intake.flush()

    def send(message: Message): Unit logs Websocket.Event =
      Log.fine(Websocket.Event.Sent(message.bytes.length))
      // One message serializes to one complete frame; see `Transmissible`.
      enqueue(Message.transmissible.serialize(message).memoize)

    def stop(): Unit = mutex(intake.finish())

    def close(code: Int = 1000): Unit logs Websocket.Event =
      Log.info(Websocket.Event.Closed(code))
      enqueue(Websocket.Frame.Close(code, Data()).encode)
      stop()

  // Reads client frames off the connection, reassembles fragmented messages,
  // answers Ping with Pong, and ends (stopping the outgoing side) when the peer
  // sends Close. Protocol violations raise `Websocket.Error`.
  class Reader(body: Stream.Source[Data]^, channel: Channel)
    ( using Tactic[Websocket.Error], Websocket.Masking ):
    // The messages are read from the connection as they are asked for, so the chain retains
    // the reader: its body, and the tactic a protocol violation is raised through.
    def messages: Chain[Message]^{this} =
      // Deferred: constructing a stream-backed `Cursor` performs its first
      // refill, which on a live connection blocks until bytes arrive. The
      // cursor is created only when the first message is forced, so a server
      // can send its `101` response (and a client its first frame) first.
      Chain.defer:
        // A neutral reference with an inline accessor: the parsing defs below
        // close over the cursor, which a capability-typed binding would hide
        // from them under the statement rule.
        // The body cut short is the connection's abnormal closure.
        given Tactic[Truncation.Error] = summon[Tactic[Websocket.Error]].contramap: error =>
          given Diagnostics = error.diagnostics
          Websocket.Error(Websocket.Error.Reason.Truncated)

        val cursorRef: AnyRef = Universal.cast[AnyRef](Cursor[Data](body()))
        inline def cursor: Cursor[Data, {}]^ = Universal.cast[Cursor[Data, {}]^](cursorRef)

        // Validate `data` as UTF-8. `whole` marks a complete message, where a
        // trailing partial multi-byte sequence is an error; for a fragment prefix it
        // is tolerated, since a code point may straddle a fragment boundary. Used
        // incrementally so invalid bytes fail the connection at once (RFC 6455 §8.1),
        // not only once the whole message is in.
        def validUtf8(data: Data, whole: Boolean): Boolean =
          val decoder = java.nio.charset.StandardCharsets.UTF_8.nn.newDecoder().nn
          // `wrap` yields a writable buffer, but the only operation on it is `decode`, which
          // reads.
          val in = java.nio.ByteBuffer.wrap(Array.unsafeJvm(data)).nn
          val out = java.nio.CharBuffer.allocate(data.length + 1).nn
          !decoder.decode(in, out, whole).nn.isError

        def emit(text: Boolean, data: Data): Message =
          if text then Message.Text(data.utf8) else Message.Binary(data)

        // Extend a (new or in-progress) message by `data`, validating a text message
        // incrementally and emitting it once `fin` is seen.
        def extend(text: Boolean, data: Data, fin: Boolean): Chain[Message]^{this} =
          if text && !validUtf8(data, fin)
          then abort(Websocket.Error(Websocket.Error.Reason.InvalidText))

          if fin then emit(text, data) #:: recur(Unset) else recur((text, data))

        // A data frame arriving mid-message (a fragmented message is still open) is a
        // protocol violation, as is a continuation with nothing to continue.
        def started(fin: Boolean, text: Boolean, data: Data, partial: Optional[(Boolean, Data)])
        :   Chain[Message]^{this} =

          if partial.present then abort(Websocket.Error(Websocket.Error.Reason.BadFragmentation))
          else extend(text, data, fin)

        def recur(partial: Optional[(Boolean, Data)]): Chain[Message]^{this} =
          (Websocket.Frame.parse(cursor): @unchecked) match
            case Unset =>
              Chain()

            case Websocket.Frame.Ping(data) =>
              channel.enqueue(Websocket.Frame.Pong(data).encode)
              recur(partial)

            case Websocket.Frame.Pong(_) =>
              recur(partial)

            case Websocket.Frame.Close(code, reason) =>
              if !validUtf8(reason, true) then
                abort(Websocket.Error(Websocket.Error.Reason.InvalidText))

              channel.enqueue
                ( Websocket.Frame.Close(if code == 1005 then 1000 else code, Data()).encode )

              channel.stop()
              Chain()

            case Websocket.Frame.Text(fin, data)   => started(fin, true, data, partial)
            case Websocket.Frame.Binary(fin, data) => started(fin, false, data, partial)

            case Websocket.Frame.Continuation(fin, data) =>
              partial.lay(abort(Websocket.Error(Websocket.Error.Reason.BadFragmentation))):
                (text, accumulated) =>
                  extend(text, accumulated + data, fin)

        recur(Unset)

// The `Servable` carrier for a WebSocket handler. On serve it produces the `101`
// handshake response whose body is the outgoing frame stream; the handler runs
// concurrently on `task`, consuming reassembled messages and replying via
// Coaxial's `Control` until the peer closes, the handler concludes, or it errors.
class Websocket[message, state]
  ( request: Http.Request,
    val key: Text,
    initial: state,
    decode:  Websocket.Message => message,
    handle:  (state: state) ?=> message => Control[state] )
  ( using Monitor, Probate ):
  import Websocket.{Channel, Message, Reader}

  import Websocket.Masking

  // A server sends unmasked frames and requires the peer's to be masked.
  given Websocket.Masking = Websocket.Masking.Server

  val channel: Channel = Channel()

  val task: Task[state] =
    // Bound before the fiber spawns: the async body must not capture the
    // instance under construction, so everything it needs becomes a local.
    val channel0 = channel
    val bodyRef: AnyRef = Universal.cast[AnyRef](request.body)
    val initial0 = initial
    val decodeRef: AnyRef = Universal.cast[AnyRef](decode)
    // A neutral reference: a capability-typed binding of the handler would hide
    // it from the recursive loop under the statement rule. Repackaged as a plain
    // curried function since a context function cannot be bound unapplied.
    val handleRef: AnyRef =
      Universal.cast[AnyRef]: (s: state) => (m: message) => handle(using s)(m)

    async:
      recover:
        case error: Websocket.Error =>
          safely(channel0.close(error.reason.closeCode))
          initial0

      . protect:
        // Resolved locally: the class-level `Masking` given would re-capture
        // the instance under construction.
        given Websocket.Masking = Websocket.Masking.Server

        // The chain retains the reader it is read from, which `flow`, for a chain that retains
        // nothing, does not take: it is matched directly.
        def loop(messages: Chain[Message]^, state: state): state = messages match
          case next #:: more =>
            Log.fine(Websocket.Event.Received(next.bytes.length))

            Universal.cast[state => message => Control[state]](handleRef)
              (state)(Universal.cast[Message => message](decodeRef)(next)) match
              case Continue(state2) =>
                loop(more, state2.or(state))

              case Terminate =>
                channel0.stop()
                state

              case Reply(bytes, state2) =>
                channel0.enqueue(bytes)
                loop(more, state2.or(state))

              case Conclude(bytes, state2) =>
                channel0.enqueue(bytes)
                channel0.stop()
                state2.or(state)

          case _ =>
            channel0.stop() yet state

        loop(Reader(Universal.cast[Stream.Source[Data]^](bodyRef), channel0).messages, initial0)
