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

import soundness.*
import scintillate.SocketServer

import logging.silentLogging
import internetAccess.online
import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import webserverErrorPages.minimalErrorPage
import threads.virtualThreads
import probates.awaitProbate
import formatting.compactJsonFormatting
import codepages.utf8Codepage
import charsets.utf8Charset
import textSanitizers.skipSanitizer

import Control.*
import perihelion.Websocket.{Channel, Reader}

case class Ping(value: Int) derives Discernible

object Tests extends Suite("websocket", m"Perihelion tests"):
  def run(): Unit =
    // A throwaway self-signed certificate for `localhost` and the matching configurations:
    // one for a server which presents it, and a trust-all client context (used with
    // `verify = false`, since nothing vouches for the certificate).
    def tlsContexts(): (Tls, javax.net.ssl.SSLContext) =
      import cloaks.heapCloak, providers.javaBaseProvider, chronometries.unixChronometry

      val key = PrivateKey.generate[Ecdsa[256]]()
      val period = Instant(1_700_000_000_000L) ~ Instant(4_000_000_000_000L)
      val subject = Distinguished(commonName = t"localhost")

      val certificate =
        Certificate.selfSigned(subject, key, period, BigInt(1), alternatives = List(t"localhost"))

      val serverTls = Tls.keyed(Tls.Identity.certified(key, List(certificate)))

      val trustManager = new javax.net.ssl.X509TrustManager:
        type Certs = scala.Array[java.security.cert.X509Certificate | Null] | Null
        def getAcceptedIssuers: Certs = scala.Array.empty[java.security.cert.X509Certificate | Null]
        def checkClientTrusted(chain: Certs, kind: String | Null): Unit = ()
        def checkServerTrusted(chain: Certs, kind: String | Null): Unit = ()

      val clientContext = javax.net.ssl.SSLContext.getInstance("TLS").nn
      clientContext.init(null, scala.Array(trustManager), java.security.SecureRandom())

      (serverTls, clientContext)

    // Build a masked client frame (clients must mask).
    def clientFrame(opcode: Int, payload: scala.Array[Byte]): scala.Array[Byte] =
      val mask = scala.Array[Byte](0x12, 0x34, 0x56, 0x78)
      val masked = new scala.Array[Byte](payload.length)
      var i = 0
      while i < payload.length do
        masked(i) = (payload(i)^mask(i%4)).toByte
        i += 1

      val length = payload.length

      val header =
        if length <= 125 then scala.Array[Byte]((0x80|opcode).toByte, (0x80|length).toByte)
        else scala.Array[Byte]((0x80|opcode).toByte, (0x80|126).toByte, (length >> 8).toByte, length.toByte)

      header ++ mask ++ masked

    // Read one unmasked server frame: (opcode, payload).
    def serverFrame(in: java.io.InputStream): (Int, scala.Array[Byte]) =
      val opcode = in.read & 0x0f
      val length7 = in.read & 0x7f

      val length =
        if length7 == 126 then (in.read << 8) | in.read
        else if length7 == 127 then
          var value = 0
          var index = 0
          while index < 8 do { value = (value << 8) | in.read; index += 1 }
          value
        else length7

      (opcode, in.readNBytes(length).nn)

    def readHead(in: java.io.InputStream): Text =
      val builder = StringBuilder()
      while !Universal.toString(builder).endsWith("\r\n\r\n") do builder.append(in.read.toChar)
      Universal.toString(builder).tt

    def octets(text: String): scala.Array[Byte] = text.getBytes("UTF-8").nn

    // Build a frame (masked by default, as a client must); `fin` and `masked`
    // are configurable for protocol tests, with a fixed mask key.
    def frame(opcode: Int, payload: scala.Array[Byte], fin: Boolean = true, masked: Boolean = true)
    :   scala.Array[Byte] =

      val first = ((if fin then 0x80 else 0) | opcode).toByte
      val length = payload.length
      val maskBit = if masked then 0x80 else 0

      val header =
        if length <= 125 then scala.Array[Byte](first, (maskBit | length).toByte)
        else if length <= 0xffff
        then scala.Array[Byte](first, (maskBit | 126).toByte, (length >> 8).toByte, length.toByte)
        else
          scala.Array[Byte]
           ( first, (maskBit | 127).toByte, 0, 0, 0, 0, (length >> 24).toByte,
             (length >> 16).toByte, (length >> 8).toByte, length.toByte )

      if !masked then header ++ payload else
        val key = scala.Array[Byte](0x12, 0x34, 0x56, 0x78)
        val coded = new scala.Array[Byte](length)
        var i = 0

        while i < length do
          coded(i) = (payload(i)^key(i%4)).toByte
          i += 1

        header ++ key ++ coded

    def closeBytes(code: Int, reason: String): scala.Array[Byte] =
      scala.Array[Byte]((code >> 8).toByte, code.toByte) ++ octets(reason)

    def parseFrame(bytes: scala.Array[Byte]): Optional[Websocket.Frame] =
      Websocket.Frame.parse(Cursor[Data](Chain(Array.unsafeFrozen(bytes))))

    def readMessages(frames: scala.Array[Byte]*): List[perihelion.Websocket.Message] =
      val stream = Chain(frames*).map(Array.unsafeFrozen(_))
      val spring: Stream.Source[Data] = new Stream.Source[Data]:
        def apply()(using Tactic[Truncation.Error])
        :   zephyrine.Stream[Data] over zephyrine.Credit =

          zephyrine.Stream(stream)

      Reader(spring, Websocket.Channel()).messages.to[List]

    def texts(messages: List[perihelion.Websocket.Message]): List[Text] = messages.map:
      case perihelion.Websocket.Message.Text(text) => text
      case perihelion.Websocket.Message.Binary(_)  => t"<binary>"

    // The pure-codec tests below read frames as a server does (inbound frames are the
    // client's, and masked); the client direction is exercised in "Client masking".
    given Websocket.Masking = Websocket.Masking.Server

    suite(m"Websocket.Frame codec"):
      test(m"A masked text frame decodes to its payload"):
        parseFrame(frame(0x1, octets("hi"))) match
          case Websocket.Frame.Text(fin, data) => (fin, data.utf8)
          case _                     => (false, t"")
      . assert(_ == (true, t"hi"))

      test(m"A masked binary frame decodes to Binary"):
        parseFrame(frame(0x2, octets("xy"))) match
          case Websocket.Frame.Binary(fin, data) => (fin, data.utf8)
          case _                       => (false, t"")
      . assert(_ == (true, t"xy"))

      test(m"An unmasked client frame is rejected"):
        capture[Websocket.Error](parseFrame(frame(0x1, octets("x"), masked = false))).reason
      . assert(_ == Websocket.Error.Reason.Unmasked)

      test(m"A frame with a reserved bit set is rejected"):
        val bytes = frame(0x1, octets("x"))
        bytes(0) = (bytes(0) | 0x40).toByte

        capture[Websocket.Error](parseFrame(bytes)).reason
      . assert(_ == Websocket.Error.Reason.ReservedBits)

      test(m"A reserved opcode is rejected"):
        capture[Websocket.Error](parseFrame(frame(0x3, octets("x")))).reason
      . assert(_ == Websocket.Error.Reason.BadOpcode(0x3))

      test(m"A fragmented control frame is rejected"):
        capture[Websocket.Error](parseFrame(frame(0x9, octets("x"), fin = false))).reason
      . assert(_ == Websocket.Error.Reason.BadControl)

      test(m"An over-long control frame is rejected"):
        capture[Websocket.Error](parseFrame(frame(0x9, scala.Array.fill(126)(0x61.toByte)))).reason
      . assert(_ == Websocket.Error.Reason.BadControl)

      test(m"A 16-bit length frame parses fully"):
        parseFrame(frame(0x1, scala.Array.fill(200)(0x61.toByte))) match
          case Websocket.Frame.Text(_, data) => data.length
          case _                   => 0
      . assert(_ == 200)

      test(m"A close frame carries its code and reason"):
        parseFrame(frame(0x8, closeBytes(1000, "bye"))) match
          case Websocket.Frame.Close(code, reason) => (code, reason.utf8)
          case _                         => (0, t"")
      . assert(_ == (1000, t"bye"))

      test(m"A close frame with no payload yields the 1005 sentinel"):
        parseFrame(frame(0x8, scala.Array[Byte]())) match
          case Websocket.Frame.Close(code, _) => code
          case _                    => 0
      . assert(_ == 1005)

      test(m"A one-byte close payload is rejected"):
        capture[Websocket.Error](parseFrame(frame(0x8, scala.Array[Byte](0x03)))).reason
      . assert(_ == Websocket.Error.Reason.BadClose)

      test(m"An invalid close code is rejected"):
        capture[Websocket.Error](parseFrame(frame(0x8, closeBytes(1004, "")))).reason
      . assert(_ == Websocket.Error.Reason.BadClose)

      // Simulates a live connection delivering a complete zero-payload
      // unmasked control frame (a server's empty Pong: 0x8a 0x00) and then
      // nothing until some later frame. Parsing must return the frame without
      // pulling past its final byte — that pull would stall the completed
      // frame behind the peer's next transmission (issue #1301).
      test(m"An empty control frame parses without reading past its end"):
        class Live() extends Iterator[Data]:
          var pulls: Int = 0
          def advance(): Boolean = { pulls += 1; true }
          def current: Data =
            if pulls == 1 then Data(0x8a.toByte, 0x00.toByte) else Data(0x8a.toByte)

        val live = Live()
        val frame = Websocket.Frame.parse(Cursor[Data](live))(using Websocket.Masking.Client())

        val isEmptyPong = frame match
          case Websocket.Frame.Pong(payload) => payload.length == 0
          case _                   => false

        (isEmptyPong, live.pulls)
      . assert(_ == (true, 1))

    suite(m"Message reassembly"):
      test(m"A single text frame yields one message"):
        texts(readMessages(frame(0x1, octets("hello"))))
      . assert(_ == List(t"hello"))

      test(m"A fragmented text message is reassembled"):
        texts(readMessages(frame(0x1, octets("he"), fin = false), frame(0x0, octets("llo"))))
      . assert(_ == List(t"hello"))

      test(m"A ping may interleave between fragments"):
        val start = frame(0x1, octets("he"), fin = false)
        val ping = frame(0x9, octets("p"))
        val rest = frame(0x0, octets("llo"))

        texts(readMessages(start, ping, rest))
      . assert(_ == List(t"hello"))

      test(m"A new data frame mid-message is rejected"):
        capture[Websocket.Error]:
          readMessages(frame(0x1, octets("he"), fin = false), frame(0x1, octets("llo")))
        . reason
      . assert(_ == Websocket.Error.Reason.BadFragmentation)

      test(m"A continuation with nothing to continue is rejected"):
        capture[Websocket.Error](readMessages(frame(0x0, octets("x")))).reason
      . assert(_ == Websocket.Error.Reason.BadFragmentation)

      test(m"A text frame with invalid UTF-8 is rejected"):
        capture[Websocket.Error](readMessages(frame(0x1, scala.Array[Byte](0xc3.toByte, 0x28)))).reason
      . assert(_ == Websocket.Error.Reason.InvalidText)

    suite(m"Values over a transport"):
      val newYear = 1483228800000L // 2017-01-01 00:00:00 UTC

      test(m"An instant taken over another timeline is converted to it"):
        val launch: Instant over Unix = Instant.of[Unix](newYear)
        launch.over[Tai].long - newYear
      . assert(_ == LeapSeconds.tai(newYear) - newYear)

      test(m"Two instants taken over another timeline are subtracted there"):
        val launch: Instant over Unix = Instant.of[Unix](newYear)
        val landing: Instant over Unix = Instant.of[Unix](newYear + 2000L)
        (landing.over[Tai] - launch.over[Tai]).value
      . assert(_.coincides(2.0))

      test(m"A value with no way to be transferred is tagged with its transport"):
        val ping: Ping over Json = Ping(7).over[Json]
        ping.value
      . assert(_ == 7)

    suite(m"Typed messages"):
      test(m"A Ping round-trips through the composed over-Json codec"):
        val outgoing = infer[(Ping over Json) is Transmissible]
        val incoming = infer[(Ping over Json) is Ingressive]

        // `outgoing` now yields a complete (unmasked) Text frame; the reader unframes it
        // before `incoming` decodes the JSON payload.
        val frameBytes = outgoing.serialize(Ping(7).over[Json]).memoize

        val payload = Websocket.Frame.parse(Cursor[Data](Chain(frameBytes)))(using Websocket.Masking.Client()) match
          case Websocket.Frame.Text(_, data) => data
          case _                   => Data()

        incoming.deserialize(payload)
      . assert(_ == Ping(7))

    suite(m"Client masking"):
      def parseAs(masking: Websocket.Masking, bytes: Data): Optional[Websocket.Frame] =
        Websocket.Frame.parse(Cursor[Data](Chain(bytes)))(using masking)

      test(m"A client-masked frame is readable by the server"):
        val masked: Data = Websocket.Masking.Client().outbound(Websocket.Frame.Text(true, t"hi".in[Data]).encode)
        parseAs(Websocket.Masking.Server, masked) match
          case Websocket.Frame.Text(_, data) => data.utf8
          case _                   => t"?"
      . assert(_ == t"hi")

      test(m"A client masks with a fresh key each time"):
        val client = Websocket.Masking.Client()
        val frame = Websocket.Frame.Text(true, t"hello".in[Data]).encode
        client.outbound(frame) != client.outbound(frame)
      . assert(_ == true)

      // `unmask` masks eight bytes at a time: every length either side of a word, against the
      // definition, one byte at a time with the key byte at its index modulo four.
      test(m"Unmasking agrees with the definition at every length"):
        val key = Data(0x37.toByte, 0xfa.toByte, 0x21.toByte, 0x3d.toByte)

        ((0 to 40).to(scala.List) :+ 1000).count: length =>
          val payload = Data.fill(length)(index => (index*31 + index/7).toByte)
          val expected = Data.fill(length)(index => (payload.readUnchecked(index) ^ key.readUnchecked(index%4)).toByte)
          Websocket.Frame.unmask(payload, key).to[List] != expected.to[List]
      . assert(_ == 0)

      test(m"A client accepts an unmasked server frame"):
        parseAs(Websocket.Masking.Client(), Websocket.Frame.Text(true, t"hi".in[Data]).encode) match
          case Websocket.Frame.Text(_, data) => data.utf8
          case _                   => t"?"
      . assert(_ == t"hi")

      test(m"A client rejects a masked server frame"):
        val masked: Data = Websocket.Masking.Client().outbound(Websocket.Frame.Text(true, t"hi".in[Data]).encode)
        capture[Websocket.Error](parseAs(Websocket.Masking.Client(), masked)).reason
      . assert(_ == Websocket.Error.Reason.Masked)

    supervise:
      suite(m"WebSocket echo"):
        test(m"A text message is echoed back, and the handshake is accepted"):
          val server = SocketServer(0).handle:
            webSocket(): (message: perihelion.Websocket.Message) =>
              Reply(message, ())

          val port = server.port

          val socket = java.net.Socket("localhost", port)
          socket.setSoTimeout(5000)
          val out = socket.getOutputStream.nn
          val in = socket.getInputStream.nn

          val key = t"dGhlIHNhbXBsZSBub25jZQ=="

          val upgrade =
            t"GET / HTTP/1.1\r\nHost: x\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n"
            + t"Sec-WebSocket-Key: $key\r\nSec-WebSocket-Version: 13\r\n\r\n"

          out.write(upgrade.s.getBytes("US-ASCII").nn)
          out.flush()

          val head = readHead(in)

          out.write(clientFrame(0x1, "hello".getBytes("US-ASCII").nn))
          out.flush()

          val (opcode, payload) = serverFrame(in)
          val echoed = String(payload, "US-ASCII").tt

          socket.close()
          server.cancel()

          (head.contains(t"101"), opcode, echoed)

        . assert(_ == (true, 0x1, t"hello"))

      // The key is the client's to send, so a request without one is bad input: the handler is
      // told through its strategy, and the server carries on.
      suite(m"WebSocket handshake errors"):
        val keyless: Text =
          t"GET / HTTP/1.1\r\nHost: x\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n"
          + t"Sec-WebSocket-Version: 13\r\n\r\n"

        def statusLine(port: Int, request: Text): Text =
          val socket = java.net.Socket("localhost", port)
          socket.setSoTimeout(5000)
          socket.getOutputStream.nn.write(request.s.getBytes("US-ASCII").nn)
          socket.getOutputStream.nn.flush()
          val head = readHead(socket.getInputStream.nn)
          socket.close()
          head.cut(t"\r\n").head

        def request(headers: List[Http.Header]): Http.Request =
          Http.Request(Http.Get, 1.1, t"localhost".as[Host], t"/", headers,
              new Stream.Source[Data]:
                def apply()(using Tactic[Truncation.Error]): Stream[Data] over Credit =
                  Http.emptyBody())

        test(m"A request with no key raises a handshake error"):
          capture[Websocket.Error](Websocket.key(request(Nil))).reason

        . assert(_ == Websocket.Error.Reason.Handshake(t"the request had no Sec-WebSocket-Key"))

        test(m"A request with an empty key raises a handshake error"):
          capture[Websocket.Error]:
            Websocket.key(request(List(Http.Header(t"Sec-WebSocket-Key", t""))))

          . reason

        . assert(_ == Websocket.Error.Reason.Handshake(t"the request had no Sec-WebSocket-Key"))

        test(m"A request's key is read"):
          Websocket.key(request(List(Http.Header(t"Sec-WebSocket-Key", t"dGhlIHNhbXBsZSBub25jZQ=="))))

        . assert(_ == t"dGhlIHNhbXBsZSBub25jZQ==")

        test(m"An upgrade handler needs a strategy for the handshake error"):
          demilitarize:
            import strategies.throwUnsafely as _

            def handler(using Http.Request, Monitor, Probate): Unit =
              webSocket(): (message: perihelion.Websocket.Message) => Continue(())

          . nil

        . assert(_ == false)

        test(m"A handler can answer an upgrade with no key with 400"):
          val server = SocketServer(0).handle:
            recover:
              case Websocket.Error(_) => Http.Response(Http.BadRequest)()

            . protect[Http.Response]:
              webSocket(): (ping: Ping over Json) =>
                Reply(Ping(ping.value + 1).over[Json], ())

          val line = statusLine(server.port, keyless)
          server.cancel()
          line

        . assert(_.contains(t"400"))

        test(m"A server survives an upgrade with no key, and serves the next"):
          val server = SocketServer(0).handle:
            webSocket(): (message: perihelion.Websocket.Message) => Continue(())

          val first = statusLine(server.port, keyless)

          val second = statusLine
            ( server.port,
              t"GET / HTTP/1.1\r\nHost: x\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n"
              + t"Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n" )

          server.cancel()
          (first.contains(t"101"), second.contains(t"101"))

        . assert(_ == (false, true))

      suite(m"Typed echo"):
        test(m"A Ping message round-trips over the wire as JSON"):
          val server = SocketServer(0).handle:
            webSocket(): (ping: Ping over Json) =>
              Reply(Ping(ping.value + 1).over[Json], ())

          val port = server.port

          val socket = java.net.Socket("localhost", port)
          socket.setSoTimeout(5000)
          val out = socket.getOutputStream.nn
          val in = socket.getInputStream.nn

          val key = t"dGhlIHNhbXBsZSBub25jZQ=="

          val upgrade =
            t"GET / HTTP/1.1\r\nHost: x\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n"
            + t"Sec-WebSocket-Key: $key\r\nSec-WebSocket-Version: 13\r\n\r\n"

          out.write(upgrade.s.getBytes("US-ASCII").nn)
          out.flush()
          val head = readHead(in)

          out.write(clientFrame(0x1, Ping(7).in[Json].show.s.getBytes("UTF-8").nn))
          out.flush()

          val (opcode, replyBytes) = serverFrame(in)
          val reply = String(replyBytes, "UTF-8").tt.read[Json].as[Ping]

          socket.close()
          server.cancel()

          (head.contains(t"101"), opcode, reply.value)

        . assert(_ == (true, 0x1, 8))

      suite(m"WebSocket client"):
        // The client is Coaxial's `react` over the `Websocket.Url is Duplexable` transport. It
        // is reactive (it acts on inbound messages), so the server greets on connect via
        // its `Channel`, and the client decodes the typed greeting and concludes.
        test(m"A client handshakes and decodes a server-pushed typed message"):
          val server = SocketServer(0).handle:
            val websocket = webSocket(): (message: perihelion.Websocket.Message) => Continue(())
            websocket.channel.send(perihelion.Websocket.Message.Text(Ping(7).in[Json].show))
            websocket

          val port = server.port

          val url = t"ws://localhost:$port/".as[Websocket.Url]

          val value = url.react(0): (ping: Ping over Json) =>
            Conclude(Ping(ping.value + 1).over[Json], ping.value)

          server.cancel()
          value

        . assert(_ == 7)

        // The full-duplex `exchange` gives the caller a `Transmitter` before the loop, so
        // the client speaks first: it sends `Ping(7)`, the server replies `Ping(8)`.
        test(m"A client sends proactively, then reacts to the reply"):
          val server = SocketServer(0).handle:
            webSocket(): (ping: Ping over Json) =>
              Reply(Ping(ping.value + 1).over[Json], ())

          val port = server.port

          val url = t"ws://localhost:$port/".as[Websocket.Url]

          val handle: (state: Int) ?=> (Ping over Json) => Control[Int] =
            ping => Conclude(Ping(0).over[Json], ping.value)

          val value = url.exchange(0)(handle)(_.send(Ping(7).over[Json]))

          server.cancel()
          value

        . assert(_ == 8)

        // The whole client stack over TLS: a self-signed `wss://` echo server, and a client
        // that trusts it (verification off for the self-signed cert). Proves the TLS
        // `Duplex` carries the handshake and framed, masked messages.
        test(m"A wss:// client completes a TLS handshake and round-trips a message"):
          val (serverTls, clientContext) = tlsContexts()
          val server = SocketServer(0, tls = serverTls).handle:
            webSocket(): (ping: Ping over Json) =>
              Reply(Ping(ping.value + 1).over[Json], ())

          val port = server.port

          given Tls = Tls(clientContext, verify = false)
          val url = t"wss://localhost:$port/".as[Websocket.Url]

          val handle: (state: Int) ?=> (Ping over Json) => Control[Int] =
            ping => Conclude(Ping(0).over[Json], ping.value)

          val value = url.exchange(0)(handle)(_.send(Ping(7).over[Json]))

          server.cancel()
          value

        . assert(_ == 8)
