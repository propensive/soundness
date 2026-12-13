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
package scintillate

import scala.caps

import soundness.*
import soundness.sortingAlgorithms.timsort

import logging.silentLogging
import strategies.throwUnsafely
import codepages.utf8Codepage
import webserverErrorPages.minimalErrorPage
import threads.virtualThreads
import probates.awaitProbate
import denominative.dysasymptotics.linearSize
import cloaks.heapCloak
import errorDiagnostics.stackTracesDiagnostics
import providers.javaBaseProvider
import chronometries.unixChronometry

// A value served as a streaming `text/plain` body: `Servable` synthesises an
// `Http.Body.Flowing` whose source runs the text stream through the char-encoder
// duct (`.via`) — the path #1629 hung on. Kept in-module so the test needs no
// honeycomb dependency; a real `Document[Html]` is served the same way.
case class TextPage(lines: List[Text])

object TextPage:
  given media: TextPage is Media:
    extension (value: TextPage) def mediaType: MediaType = media"text/plain"(charset = "UTF-8")

  given streamable: (TextPage is Streamable by Text over Credit) =
    value => Stream(value.lines.to[Chain])

object Tests extends Suite("httpd", m"Scintillate tests"):
  import java.security.cert as jsc
  import java.util as ju
  import java.util.concurrent.atomic as juca
  import javax.net.ssl as jns

  // A throwaway identity: a fresh key under a self-signed certificate for the given names,
  // told from any other by its serial number.
  def identity(serial: Int, names: List[Text]): Tls.Identity =
    val key = PrivateKey.generate[Ecdsa[256]]()
    val period = Instant(1_700_000_000_000L) ~ Instant(4_000_000_000_000L)
    val subject = Distinguished(commonName = names.head.or(t"localhost"))

    val certificate =
      Certificate.selfSigned(subject, key, period, BigInt(serial), alternatives = names)

    Tls.Identity.certified(key, List(certificate))

  def rsaIdentity(serial: Int, names: List[Text]): Tls.Identity =
    val key = PrivateKey.generate[Rsa[2048]]()
    val period = Instant(1_700_000_000_000L) ~ Instant(4_000_000_000_000L)
    val subject = Distinguished(commonName = names.head.or(t"localhost"))

    val certificate =
      Certificate.selfSigned(subject, key, period, BigInt(serial), alternatives = names)

    Tls.Identity.certified(key, List(certificate))

  def serverTls(): Tls = Tls.keyed(identity(1, List(t"localhost")))

  // A TLS client which accepts any certificate and records the serial number of the one it
  // was presented with. A full handshake consults the trust manager; a resumed session does
  // not, so each caller has a session cache of its own.
  class Caller():
    private type Chain = scala.Array[jsc.X509Certificate | Null] | Null
    private val seen: juca.AtomicReference[Text] = juca.AtomicReference(t"")

    private def record(chain: Chain): Unit =
      if chain != null && chain.length > 0 then
        seen.set(Universal.toString(chain(0).nn.getSerialNumber.nn).tt)

    private val trustManager = new jns.X509ExtendedTrustManager:
      def getAcceptedIssuers: Chain = scala.Array.empty[jsc.X509Certificate | Null]
      def checkClientTrusted(chain: Chain, kind: String | Null): Unit = ()
      def checkServerTrusted(chain: Chain, kind: String | Null): Unit = record(chain)

      def checkClientTrusted(chain: Chain, kind: String | Null, socket: java.net.Socket | Null)
      :   Unit =
        ()

      def checkServerTrusted(chain: Chain, kind: String | Null, socket: java.net.Socket | Null)
      :   Unit =
        record(chain)

      def checkClientTrusted(chain: Chain, kind: String | Null, engine: jns.SSLEngine | Null)
      :   Unit =
        ()

      def checkServerTrusted(chain: Chain, kind: String | Null, engine: jns.SSLEngine | Null)
      :   Unit =
        record(chain)

    val context: jns.SSLContext = jns.SSLContext.getInstance("TLS").nn
    context.init(null, scala.Array(trustManager), java.security.SecureRandom())

    // The SSL parameter setters take Java arrays of nullable `String`.
    private def strings(values: List[Text]): scala.Array[String | Null] =
      val array = new scala.Array[String | Null](List.size(values))
      values.indexed.each: (value, index) => array(index.n0) = value.s
      array

    // An unconnected socket which will ask for `name`, or for no name at all.
    def socket(port: Int, name: Optional[Text], versions: List[Text], suites: List[Text])
    :   jns.SSLSocket =

      val socket = context.getSocketFactory.nn.createSocket("127.0.0.1", port).nn
      val secure = Universal.cast[jns.SSLSocket](socket)
      val parameters = secure.getSSLParameters.nn

      val names: ju.List[jns.SNIServerName] =
        name.lay(ju.List.of[jns.SNIServerName]().nn): name =>
          ju.List.of(jns.SNIHostName(name.s)).nn

      parameters.setServerNames(names)
      if !versions.nil then parameters.setProtocols(strings(versions))
      if !suites.nil then parameters.setCipherSuites(strings(suites))
      secure.setSSLParameters(parameters)
      secure

    // The serial number of the certificate a handshake for `name` is given; `resumed` if the
    // handshake resumed a session and so was given none; or how it was refused.
    def call
      ( port:     Int,
        name:     Optional[Text],
        versions: List[Text] = Nil,
        suites:   List[Text] = Nil )
    :   Text =

      seen.set(t"resumed")
      val secure = socket(port, name, versions, suites)

      try
        secure.startHandshake()
        seen.get().nn
      catch case error: jns.SSLException => t"refused: ${error.getMessage.nn}"
      finally secure.close()

  def run(): Unit =
    def rawRequest(port: Int, request: Text): Text =
      val socket = java.net.Socket("localhost", port)
      val out = socket.getOutputStream.nn
      out.write(request.s.getBytes("US-ASCII").nn)
      out.flush()
      // Half-close so a kept-alive server sees EOF once it has read our request(s)
      // and stops waiting for more; we can still read the response.
      socket.shutdownOutput()
      val response = String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII")
      socket.close()
      response.tt

    // The reactor front-end: the HTTP fast path over real sockets — accumulation,
    // end-of-head scanning, preset-cursor parsing, inline handlers and coalesced
    // writes, across lanes.
    suite(m"Reactor front-end"):
      test(m"A GET is served by the reactor"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"from the reactor"))
        val port = reactor.port
        try rawRequest(port, t"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
        finally reactor.stop()

      . assert(_.contains(t"from the reactor"))

      test(m"A fixed POST body reaches an inline handler"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(request.body().memoize.utf8)

        val port = reactor.port

        try
          rawRequest(port, t"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello")
        finally reactor.stop()

      . assert(_.contains(t"hello"))

      test(m"Two pipelined requests get two responses on one connection"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"pong"))
        val port = reactor.port

        try
          val request = t"GET /a HTTP/1.1\r\nHost: x\r\n\r\nGET /b HTTP/1.1\r\nHost: x\r\n\r\n"
          rawRequest(port, request)
        finally reactor.stop()

      . assert(_.s.split("200 OK").nn.length == 3)

      test(m"Many pipelined requests are answered in the order they were sent"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(request.target)

        val port = reactor.port

        // Forty requests in one write: more responses than one gathering write holds.
        try
          val requests = scala.List.tabulate(40): index =>
            s"GET /speech-$index HTTP/1.1\r\nHost: x\r\n\r\n"

          val response = rawRequest(port, requests.mkString.tt)
          val bodies = scala.List.tabulate(40)(index => response.s.indexOf(s"\r\n\r\n/speech-$index"))
          (response.s.split("200 OK").nn.length, bodies.forall(_ >= 0), bodies == bodies.sorted)
        finally reactor.stop()

      . assert(_ == (41, true, true))

      test(m"A pipelined request which escalates is answered after those before it"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(t"${request.target}:${request.body().memoize.utf8}")

        val port = reactor.port

        try
          val requests =
            "GET /first HTTP/1.1\r\nHost: x\r\n\r\nGET /second HTTP/1.1\r\nHost: x\r\n\r\n"
            + "POST /third HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n"
            + "5\r\nhello\r\n0\r\n\r\n"

          val response = rawRequest(port, requests.tt)

          val first = response.s.indexOf("/first:")
          val second = response.s.indexOf("/second:")
          val third = response.s.indexOf("/third:hello")
          first >= 0 && first < second && second < third
        finally reactor.stop()

      . assert(_ == true)

      test(m"The connection is closed once a Connection: close request is answered"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"farewell"))
        val port = reactor.port

        // The request side stays open, so the read ends only if the server closes; a server
        // which waits for the client instead leaves the read to time out.
        try
          val socket = java.net.Socket("localhost", port)
          socket.setSoTimeout(2000)
          val out = socket.getOutputStream.nn
          val request = "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
          out.write(request.getBytes("US-ASCII").nn)
          out.flush()

          try String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
          catch case _: java.net.SocketTimeoutException => t"left open"
          finally socket.close()
        finally reactor.stop()

      . assert(_.contains(t"farewell"))

      test(m"A request split across many tiny writes is accumulated and served"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"assembled"))
        val port = reactor.port

        try
          val socket = java.net.Socket("localhost", port)
          val out = socket.getOutputStream.nn
          val request = "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n".getBytes("US-ASCII").nn

          request.foreach: byte =>
            out.write(scala.Array(byte))
            out.flush()

          socket.shutdownOutput()
          val response = String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII")
          socket.close()
          response.tt
        finally reactor.stop()

      . assert(_.contains(t"assembled"))

      test(m"Concurrent connections across lanes are served independently"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(request.target)

        val port = reactor.port

        try
          val results = scala.List.tabulate(8): index =>
            rawRequest(port, t"GET /client-$index HTTP/1.1\r\nHost: x\r\n\r\n")

          results.zipWithIndex.forall: (response, index) =>
            response.contains(t"/client-$index")
        finally reactor.stop()

      . assert(_ == true)

      test(m"A chunked request body escalates to the blocking path"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(request.body().memoize.utf8)

        val port = reactor.port

        try
          rawRequest
            ( port,
              t"POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\n" )
        finally reactor.stop()

      . assert(_.contains(t"hello"))

      test(m"A body above the inline limit escalates and reaches the handler"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(t"length:${request.body().memoize.length}")

        val port = reactor.port

        try
          val body = String("x".repeat(100000).nn).tt
          rawRequest(port, t"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 100000\r\n\r\n$body")
        finally reactor.stop()

      . assert(_.contains(t"length:100000"))

      test(m"Expect: 100-continue escalates and gets an interim response"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(request.body().memoize.utf8)

        val port = reactor.port

        try
          rawRequest
            ( port,
              t"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nExpect: 100-continue\r\n\r\nworld" )
        finally reactor.stop()

      . assert: response =>
          response.contains(t"100 Continue") && response.contains(t"world")

      test(m"A slow reader is backpressured and still receives every response"):
        val block = String("y".repeat(32768).nn).tt

        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(block))
        val port = reactor.port

        try
          // Pipeline 64 requests (2 MiB of responses, far past the high-water mark)
          // without reading a byte, so the connection's write queue fills, its read
          // interest is withdrawn, and service resumes only as we drain.
          val socket = java.net.Socket("localhost", port)
          val out = socket.getOutputStream.nn
          val request = "GET / HTTP/1.1\r\nHost: x\r\n\r\n".getBytes("US-ASCII").nn

          var index = 0
          while index < 64 do
            out.write(request)
            index += 1

          out.flush()
          Thread.sleep(200)
          socket.shutdownOutput()
          val response = String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII")
          socket.close()
          response.tt

        finally reactor.stop()

      . assert(_.s.split("200 OK").nn.length == 65)

      test(m"SocketServer.handle serves through the reactor when selected"):
        import frontends.reactiveFrontend

        supervise:
          val service = SocketServer(0).handle(Http.Response(Http.Ok)(t"via frontend"))
          try rawRequest(service.port, t"GET / HTTP/1.1\r\nHost: x\r\n\r\n")
          finally service.cancel()

      . assert(_.contains(t"via frontend"))

      test(m"An oversized head is refused with 431"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"no"))
        val port = reactor.port

        try
          val padding = String("x".repeat(80000).nn)
          rawRequest(port, t"GET / HTTP/1.1\r\nHost: x\r\nPad: ${padding.tt}\r\n\r\n")
        finally reactor.stop()

      . assert(_.contains(t"431"))

    suite(m"Native socket server"):
      test(m"GET returns the handler's response body"):
        supervise:
          val server = SocketServer(0).handle(Http.Response(Http.Ok)(t"hello from native"))
          val port = server.port
          val response = rawRequest(port, t"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
          server.cancel()
          response

      . assert(_.contains(t"hello from native"))

      test(m"Status line carries the handler's status"):
        supervise:
          val server = SocketServer(0).handle(Http.Response(Http.NotFound)(t"nope"))
          val port = server.port
          val response = rawRequest(port, t"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")
          server.cancel()
          response.cut(t"\r\n").head

      . assert(_ == t"HTTP/1.1 404 Not Found")

      test(m"Request method and target reach the handler"):
        supervise:
          val server = SocketServer(0).handle:
            Http.Response(Http.Ok)(t"${request.method.show} ${request.target}")

          val port = server.port

          val response = rawRequest(port, t"GET /verona/romeo HTTP/1.1\r\nHost: localhost\r\n\r\n")
          server.cancel()
          response

      . assert(_.contains(t"GET /verona/romeo"))

      // As a client leaves it: the connection stays open after the body, so a body framed as the
      // connection's remainder is never complete, and the read of the response times out.
      def openRequest(port: Int, request: Text): Text =
        val socket = java.net.Socket("localhost", port)
        socket.setSoTimeout(5000)
        val out = socket.getOutputStream.nn
        out.write(request.s.getBytes("US-ASCII").nn)
        out.flush()
        val buffer = new scala.Array[Byte](4096)

        val length: Int =
          try socket.getInputStream.nn.read(buffer)
          catch case _: java.net.SocketTimeoutException => -1

        socket.close()
        if length <= 0 then t"" else String(buffer, 0, length, "US-ASCII").tt

      test(m"An h2c upgrade offer does not change how a POST body is framed"):
        supervise:
          val server = SocketServer(0).handle:
            Http.Response(Http.Ok)(request.body().memoize.utf8)

          val port = server.port

          val response = openRequest(port, t"POST / HTTP/1.1\r\nHost: x\r\n"+
              t"Connection: Upgrade, HTTP2-Settings\r\nUpgrade: h2c\r\n"+
              t"HTTP2-Settings: AAMAAABkAAQAAP__\r\nContent-Length: 5\r\n\r\nhello")

          server.cancel()
          response
      . assert(_.contains(t"hello"))

      test(m"A POST body is available to the handler"):
        supervise:
          val server = SocketServer(0).handle:
            Http.Response(Http.Ok)(request.body().memoize.utf8)

          val port = server.port

          val response =
            rawRequest(port, t"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello")

          server.cancel()
          response

      . assert(_.contains(t"hello"))

      test(m"A chunked request body is decoded for the handler"):
        supervise:
          val server = SocketServer(0).handle:
            Http.Response(Http.Ok)(request.body().memoize.utf8)

          val port = server.port

          val response =
            rawRequest
              ( port,
                t"POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n"
                + t"5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n" )

          server.cancel()
          response

      . assert(_.contains(t"hello world"))

      test(m"Two pipelined requests get two responses on one connection"):
        supervise:
          val server = SocketServer(0).handle(Http.Response(Http.Ok)(t"ok"))
          val port = server.port

          val response =
            rawRequest
              ( port,
                t"GET /a HTTP/1.1\r\nHost: x\r\n\r\nGET /b HTTP/1.1\r\nHost: x\r\n\r\n" )

          server.cancel()
          response.cut(t"HTTP/1.1 200 OK").size

      . assert(_ == 3)

      test(m"Connection: close stops after one response"):
        supervise:
          val server = SocketServer(0).handle(Http.Response(Http.Ok)(t"bye"))
          val port = server.port

          val response =
            rawRequest(port, t"GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n")

          server.cancel()
          response

      . assert(_.contains(t"connection: close"))

      test(m"A 101 response upgrades to a raw bidirectional stream"):
        supervise:
          // Echo upgrade: the response body is the post-handshake request stream,
          // piped straight back out with no HTTP framing.
          val server = SocketServer(0).handle:
            // The upgraded response's stream reads the live connection for the rest
            // of the exchange; the handler result type `Http.Response^{connection}`
            // expresses that retention honestly, so no seal is needed.
            Http.Response(Http.SwitchingProtocols):
              Http.Body.Flowing:
                new Spring[Data]:
                  def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                    request.body()

          val port = server.port

          val response =
            rawRequest
              ( port,
                t"GET / HTTP/1.1\r\nHost: x\r\nConnection: Upgrade\r\nUpgrade: echo\r\n\r\nPING" )

          server.cancel()
          response

      . assert(r => r.contains(t"101 Switching Protocols") && r.ends(t"PING"))

      test(m"A streaming Text body via the char-encoder is returned (#1629)"):
        supervise:
          // Serve a `Streamable by Text` value: `Servable` wraps it as an
          // `Http.Body.Flowing` whose source pipes the text through the
          // char-encoder duct. #1629 hung here (a self-referential `given
          // encoder = summonInline[Codepage]` in `Servable` spun at 100% CPU).
          val page = TextPage(List.tabulate(4000)(i => t"line-$i\n"))
          val server = SocketServer(0).handle(Http.Response(Http.Ok)(page))
          val port = server.port

          val socket = java.net.Socket("localhost", port)
          socket.setSoTimeout(5000)
          val out = socket.getOutputStream.nn
          out.write(t"GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n".s.getBytes("US-ASCII").nn)
          out.flush()
          socket.shutdownOutput()

          val response =
            try String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
            catch case _: java.net.SocketTimeoutException => t"<timed out>"

          socket.close()
          server.cancel()
          response

      . assert(r => r.contains(t"line-0\n") && r.contains(t"line-3999\n"))

      test(m"A streaming body from an async producer is fully returned"):
        supervise:
          // A body produced on a *separate fiber* and drained through the
          // producer's bounded queue: larger than the window (window*block) so
          // `put` must block, making the producer genuinely depend on the
          // connection draining it concurrently — the async-producer streaming
          // path the native server previously had no coverage for.
          // Sealed with `unsafeAssumePure` exactly as the `Servable.serve` API
          // boundary seals the monitor the async producer captures (its return
          // type is an unadorned `Http.Response`); this is what lets a real
          // honeycomb page compile through `.handle`.
          // [test-harness] test server handler with async producer
          val server = scala.caps.unsafe.unsafeAssumeSeparate:
           SocketServer(0).handle:
            // [test-harness] test response sealed mimicking Servable.serve boundary
            caps.unsafe.unsafeAssumePure:
              Http.Response(Http.Ok):
                Http.Body.Flowing:
                  new Spring[Data]:
                    def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                      val producer = Producer[Data]()
                      val output = producer.iterator

                      producer.transfer: (producer, _, _) ?=>
                        var i = 0
                        while i < 4000 do
                          producer().put(t"line-$i\n".in[Data])
                          i += 1
                        producer().finish()

                      Stream(output)

          val port = server.port

          // A read timeout turns a serving deadlock into a fast failure rather
          // than a hung suite.
          val socket = java.net.Socket("localhost", port)
          socket.setSoTimeout(5000)
          val out = socket.getOutputStream.nn
          out.write(t"GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n".s.getBytes("US-ASCII").nn)
          out.flush()
          socket.shutdownOutput()

          val response =
            try String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
            catch case _: java.net.SocketTimeoutException => t"<timed out>"

          socket.close()
          server.cancel()
          response

      . assert(r => r.contains(t"line-0\n") && r.contains(t"line-3999\n"))

    suite(m"Loopback load over real sockets"):
      val clients = 32
      val perClient = 300

      test(m"Concurrent clients pipelining keep-alive requests all succeed"):
        supervise:
          val server = SocketServer(0).handle(Http.Response(Http.Ok)(t"pong"))
          val port = server.port
          // Frozen, so the client tasks share it as a plain value.
          val payload: Data =
            Array.unsafeFrozen((t"GET / HTTP/1.1\r\nHost: x\r\n\r\n"*perClient).s.getBytes("US-ASCII").nn)

          val start = java.lang.System.nanoTime()

          // Handles collected for concurrent await: sealed per the pure-façade convention
          // (D6; the `Seq[Task].sequence` shape).
          val tasks = List.tabulate(clients): _ =>
            // [fresh-in-lambda] async task minted inside tabulate lambda
            caps.unsafe.unsafeAssumePure:
              async:
                val socket = java.net.Socket("localhost", port)
                val out = socket.getOutputStream.nn
                out.write(Array.unsafeJvm(payload))
                out.flush()
                socket.shutdownOutput()
                val response = String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
                socket.close()
                response.cut(t"HTTP/1.1 200 OK").size - 1

          val total = tasks.map(_.await()).fold(0)(_ + _)
          val millis = (java.lang.System.nanoTime() - start)/1000000.0
          server.cancel()

          val rate = (total/millis*1000).toLong

          // Through the system stdio, not `java.lang.System.out` directly, so a host running
          // this suite in-process can catch the line and keep its display intact.
          import stdios.javaLangSystemStdio
          import termcapDefinitions.basicTermcap
          Out.println(t"Loopback: $total requests across $clients clients in ${millis.toLong}ms ($rate req/s)")

          total

      . assert(_ == clients*perClient)

    suite(m"TLS"):
      test(m"The server serves a request over TLS"):
        supervise:
          val server =
            SocketServer(0, tls = serverTls()).handle(Http.Response(Http.Ok)(t"secure"))

          val port = server.port

          // A client that trusts any certificate, so the self-signed one is accepted.
          val trustManager = new javax.net.ssl.X509TrustManager:
            type Certs = scala.Array[java.security.cert.X509Certificate | Null] | Null

            def getAcceptedIssuers: Certs =
              scala.Array.empty[java.security.cert.X509Certificate | Null]

            def checkClientTrusted(chain: Certs, kind: String | Null): Unit = ()
            def checkServerTrusted(chain: Certs, kind: String | Null): Unit = ()

          val clientContext = javax.net.ssl.SSLContext.getInstance("TLS").nn
          clientContext.init(null, scala.Array(trustManager), java.security.SecureRandom())
          val socket = clientContext.getSocketFactory.nn.createSocket("localhost", port).nn
          val out = socket.getOutputStream.nn
          val request = t"GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
          out.write(request.s.getBytes("US-ASCII").nn)
          out.flush()
          val response = String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
          socket.close()
          server.cancel()
          response

      . assert(_.contains(t"secure"))

    suite(m"Certificates chosen by server name"):
      val elsinore = identity(11, List(t"elsinore.example"))
      val dunsinane = identity(12, List(t"dunsinane.example"))
      val verona = identity(13, List(t"*.verona.example"))
      val fallback = identity(14, List(t"localhost"))

      // Runs `scope` against a server presenting the identities of `store`.
      def serving[result](store: Tls.Identities)(scope: Int => result): result =
        supervise:
          val server = SocketServer(0, tls = Tls.keyed(store)).handle(Http.Response(Http.Ok)(t"served"))
          try scope(server.port) finally server.cancel()

      def store(fallback: Optional[Tls.Identity]): Tls.Identities =
        val store = Tls.Identities(fallback)
        store(host"elsinore.example") = elsinore
        store(host"dunsinane.example") = dunsinane
        store.add(verona)
        store

      test(m"Each name is given its own certificate"):
        serving(store(Unset)): port =>
          List(Caller().call(port, t"elsinore.example"), Caller().call(port, t"dunsinane.example"))
      . assert(_ == List(t"11", t"12"))

      test(m"A name is matched whatever its case"):
        serving(store(Unset)): port =>
          Caller().call(port, t"ELSINORE.Example")
      . assert(_ == t"11")

      test(m"A wildcard certificate covers a name of one more label"):
        serving(store(Unset)): port =>
          Caller().call(port, t"www.verona.example")
      . assert(_ == t"13")

      test(m"A wildcard certificate does not cover the name beneath the wildcard"):
        serving(store(fallback)): port =>
          Caller().call(port, t"verona.example")
      . assert(_ == t"14")

      test(m"A wildcard certificate does not cover a name of two more labels"):
        serving(store(fallback)): port =>
          Caller().call(port, t"juliet.capulet.verona.example")
      . assert(_ == t"14")

      test(m"A name registered by hand outranks a wildcard which covers it"):
        val identities = store(Unset)
        identities(host"romeo.verona.example") = elsinore
        serving(identities)(Caller().call(_, t"romeo.verona.example"))
      . assert(_ == t"11")

      test(m"An identity serves a name its certificate covers without being registered under it"):
        val identities = Tls.Identities()
        identities.add(elsinore)
        serving(identities)(Caller().call(_, t"elsinore.example"))
      . assert(_ == t"11")

      test(m"A client which sends no name is given the fallback"):
        serving(store(fallback))(Caller().call(_, Unset))
      . assert(_ == t"14")

      test(m"A client which sends no name is refused when there is no fallback"):
        serving(store(Unset))(Caller().call(_, Unset))
      . assert(_.starts(t"refused"))

      test(m"An unknown name is given the fallback"):
        serving(store(fallback))(Caller().call(_, t"arden.example"))
      . assert(_ == t"14")

      test(m"An unknown name is refused as unrecognized when there is no fallback"):
        serving(store(Unset))(Caller().call(_, t"arden.example"))
      . assert(_.contains(t"unrecognized_name"))

      test(m"A single identity is presented whatever name is asked for"):
        supervise:
          val server = SocketServer(0, tls = Tls.keyed(elsinore)).handle(Http.Response(Http.Ok)(t"served"))

          try
            List
              ( Caller().call(server.port, t"elsinore.example"),
                Caller().call(server.port, t"arden.example"),
                Caller().call(server.port, Unset) )
          finally server.cancel()
      . assert(_ == List(t"11", t"11", t"11"))

      test(m"A replaced identity is presented to the next handshake"):
        val identities = store(Unset)

        serving(identities): port =>
          val before = Caller().call(port, t"elsinore.example")
          identities(host"elsinore.example") = identity(21, List(t"elsinore.example"))
          (before, Caller().call(port, t"elsinore.example"))
      . assert(_ == (t"11", t"21"))

      test(m"A replaced fallback is presented to the next handshake"):
        val identities = store(fallback)

        serving(identities): port =>
          val before = Caller().call(port, Unset)
          identities.fallback = identity(22, List(t"localhost"))
          (before, Caller().call(port, Unset))
      . assert(_ == (t"14", t"22"))

      test(m"A removed identity is no longer presented"):
        val identities = store(Unset)

        serving(identities): port =>
          val before = Caller().call(port, t"elsinore.example")
          val removed = identities.remove(host"elsinore.example")
          (before, removed.present, Caller().call(port, t"elsinore.example"))
      . assert: (before, removed, after) =>
          before == t"11" && removed && after.contains(t"unrecognized_name")

      test(m"A connection open when its identity is replaced carries on"):
        val identities = store(Unset)

        serving(identities): port =>
          val caller = Caller()
          val socket = caller.socket(port, t"elsinore.example", Nil, Nil)

          try
            socket.startHandshake()
            identities(host"elsinore.example") = identity(23, List(t"elsinore.example"))
            val replaced = Caller().call(port, t"elsinore.example")
            val request = t"GET / HTTP/1.1\r\nHost: elsinore.example\r\nConnection: close\r\n\r\n"
            socket.getOutputStream.nn.write(request.s.getBytes("US-ASCII").nn)
            socket.getOutputStream.nn.flush()
            val response = String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
            val peer = socket.getSession.nn.getPeerCertificates.nn(0).nn
            val number = Universal.cast[jsc.X509Certificate](peer).getSerialNumber.nn
            val serial = Universal.toString(number).tt
            (replaced, serial, response.contains(t"served"))
          finally socket.close()
      . assert(_ == (t"23", t"11", true))

      // JSSE asks the key manager once for each kind of key the client can verify. An identity
      // whose key is of another kind is passed over for one which fits.
      val ecdsaOnly = List(t"TLS_ECDHE_ECDSA_WITH_AES_128_GCM_SHA256")
      val rsaOnly = List(t"TLS_ECDHE_RSA_WITH_AES_128_GCM_SHA256")

      test(m"An identity whose key the handshake cannot use is not chosen"):
        val identities = Tls.Identities(rsaIdentity(31, List(t"localhost")))
        identities(host"elsinore.example") = elsinore

        serving(identities): port =>
          List
            ( Caller().call(port, t"elsinore.example", List(t"TLSv1.2"), ecdsaOnly),
              Caller().call(port, t"elsinore.example", List(t"TLSv1.2"), rsaOnly) )
      . assert(_ == List(t"11", t"31"))

      test(m"A handshake no identity's key suits is refused"):
        serving(store(Unset)): port =>
          Caller().call(port, t"elsinore.example", List(t"TLSv1.2"), rsaOnly)
      . assert(_.starts(t"refused"))

      test(m"An RSA identity is chosen by name"):
        val identities = Tls.Identities()
        identities(host"elsinore.example") = rsaIdentity(32, List(t"elsinore.example"))
        serving(identities)(Caller().call(_, t"elsinore.example"))
      . assert(_ == t"32")

      test(m"Identities replaced while handshakes are made are each presented whole"):
        val identities = store(Unset)
        val other = identity(41, List(t"elsinore.example"))

        serving(identities): port =>
          val running = juca.AtomicBoolean(true)

          val writer = java.lang.Thread.ofVirtual.nn.start: () =>
            var count = 0

            while running.get() do
              identities(host"elsinore.example") = if count%2 == 0 then other else elsinore
              count += 1
              java.lang.Thread.sleep(1)

          val seen = java.util.concurrent.ConcurrentLinkedQueue[Text]()

          val readers = List.range(0, 4).map: _ =>
            java.lang.Thread.ofVirtual.nn.start: () =>
              List.range(0, 25).each: _ =>
                seen.add(Caller().call(port, t"elsinore.example"))

          readers.each(_.nn.join())
          running.set(false)
          writer.nn.join()
          var others = 0
          seen.forEach { serial => if serial != t"11" && serial != t"41" then others += 1 }
          (seen.size, others)
      . assert(_ == (100, 0))

      test(m"The server's TLS versions are those its configuration allows"):
        supervise:
          val tls = Tls.keyed(elsinore).copy(versions = List(t"TLSv1.3"))
          val server = SocketServer(0, tls = tls).handle(Http.Response(Http.Ok)(t"served"))

          try
            ( Caller().call(server.port, t"elsinore.example", List(t"TLSv1.3")),
              Caller().call(server.port, t"elsinore.example", List(t"TLSv1.2")).starts(t"refused") )
          finally server.cancel()
      . assert(_ == (t"11", true))

      test(m"HTTP/2 is negotiated on a connection whose certificate was chosen by name"):
        serving(store(Unset)): port =>
          val socket = Caller().socket(port, t"dunsinane.example", Nil, Nil)

          try
            val parameters = socket.getSSLParameters.nn
            parameters.setApplicationProtocols(scala.Array[String | Null]("h2", "http/1.1"))
            socket.setSSLParameters(parameters)
            socket.startHandshake()
            socket.getApplicationProtocol.nn.tt
          finally socket.close()
      . assert(_ == t"h2")

      test(m"A request is served over a connection whose certificate was chosen by name"):
        serving(store(Unset)): port =>
          val socket = Caller().socket(port, t"dunsinane.example", Nil, Nil)

          try
            val request = t"GET / HTTP/1.1\r\nHost: dunsinane.example\r\nConnection: close\r\n\r\n"
            socket.getOutputStream.nn.write(request.s.getBytes("US-ASCII").nn)
            socket.getOutputStream.nn.flush()
            String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
          finally socket.close()
      . assert(_.contains(t"served"))

    suite(m"Native HTTP/2 server"):
      // A client SSL context that trusts any certificate.
      def trustAllContext(): javax.net.ssl.SSLContext =
        val trustManager = new javax.net.ssl.X509TrustManager:
          type Certs = scala.Array[java.security.cert.X509Certificate | Null] | Null
          def getAcceptedIssuers: Certs = scala.Array.empty[java.security.cert.X509Certificate | Null]
          def checkClientTrusted(chain: Certs, kind: String | Null): Unit = ()
          def checkServerTrusted(chain: Certs, kind: String | Null): Unit = ()

        val context = javax.net.ssl.SSLContext.getInstance("TLS").nn
        context.init(null, scala.Array(trustManager), java.security.SecureRandom())
        context

      // The JDK HTTP client negotiates ALPN and speaks HTTP/2 automatically
      // over TLS, so it exercises our server against a reference h2 client.
      test(m"serves an HTTP/2 request negotiated by ALPN"):
        supervise:
          val server =
            SocketServer(0, tls = serverTls()).handle(Http.Response(Http.Ok)(t"h2-secure"))

          val port = server.port

          val client = java.net.http.HttpClient.newBuilder.nn
            . sslContext(trustAllContext()).nn
            . version(java.net.http.HttpClient.Version.HTTP_2).nn
            . build.nn

          val request = java.net.http.HttpRequest.newBuilder.nn
            . uri(java.net.URI.create(s"https://localhost:$port/").nn).nn
            . build.nn

          val response = client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString.nn).nn
          server.cancel()
          (Universal.toString(response.version.nn).nn.tt, response.body.nn.tt)

      . assert(_ == (t"HTTP_2", t"h2-secure"))

      test(m"serves several HTTP/2 requests on one multiplexed connection"):
        supervise:
          val server = SocketServer(0, tls = serverTls()).handle:
            Http.Response(Http.Ok)(t"multiplexed")

          val port = server.port

          val client = java.net.http.HttpClient.newBuilder.nn
            . sslContext(trustAllContext()).nn
            . version(java.net.http.HttpClient.Version.HTTP_2).nn
            . build.nn

          def fetch(): Text =
            val request = java.net.http.HttpRequest.newBuilder.nn
              . uri(java.net.URI.create(s"https://localhost:$port/").nn).nn
              . build.nn

            client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString.nn).nn.body.nn.tt

          val results = List(fetch(), fetch(), fetch())
          server.cancel()
          results

      . assert(_ == List(t"multiplexed", t"multiplexed", t"multiplexed"))

      test(m"a session shares per-connection state across its streams"):
        supervise:
          // The scope sets up a per-connection counter, shared by every stream
          // handled on that connection; capture checking keeps it from leaking
          // to another connection.
          val server = SocketServer(0, tls = serverTls()).handleSession: session ?=>
            val counter = java.util.concurrent.atomic.AtomicInteger(0)

            session.handle:
              Http.Response(Http.Ok)(t"${counter.incrementAndGet}")

          val port = server.port

          val client = java.net.http.HttpClient.newBuilder.nn
            . sslContext(trustAllContext()).nn
            . version(java.net.http.HttpClient.Version.HTTP_2).nn
            . build.nn

          def fetch(): Int =
            val request = java.net.http.HttpRequest.newBuilder.nn
              . uri(java.net.URI.create(s"https://localhost:$port/").nn).nn
              . build.nn

            client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString.nn).nn.body.nn.toInt

          // Three requests reuse the one pooled HTTP/2 connection, so the shared
          // counter yields three distinct values.
          val results = List(fetch(), fetch(), fetch())
          server.cancel()
          results.sort

      . assert(_ == List(1, 2, 3))

    // Drive the connection loop entirely in memory — no socket, no threads — by
    // feeding request bytes through `serveConnection` and capturing the response.
    def inProcess(handler: Http.Connection ?=> Http.Response, request: Text): Text =
      val in = java.io.ByteArrayInputStream(request.s.getBytes("US-ASCII").nn)
      val out = java.io.ByteArrayOutputStream()
      SocketServer(0).serveConnection(handler)(in, out)
      String(out.toByteArray.nn, "US-ASCII").tt

    suite(m"In-process connection loop"):
      test(m"A request is served entirely in-process with no socket"):
        inProcess(Http.Response(Http.Ok)(t"in-process"), t"GET / HTTP/1.1\r\nHost: x\r\n\r\n")

      . assert(_.contains(t"in-process"))

      test(m"1000 pipelined requests produce 1000 responses"):
        val many = t"GET / HTTP/1.1\r\nHost: x\r\n\r\n"*1000
        inProcess(Http.Response(Http.Ok)(t"ok"), many).cut(t"HTTP/1.1 200 OK").size

      . assert(_ == 1001)

      test(m"Every truncation of a valid request is handled without hanging"):
        val bytes = t"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello".s.getBytes("US-ASCII").nn
        var n = 0

        while n <= bytes.length do
          val in = java.io.ByteArrayInputStream(bytes, 0, n)
          SocketServer(0).serveConnection(Http.Response(Http.Ok)(t"ok"))(in, java.io.ByteArrayOutputStream())
          n += 1

        true

      . assert(_ == true)

      test(m"Random byte streams never crash or hang the loop"):
        var seed: Long = 0x2545f4914f6cdd1dL

        def next(): Int =
          seed = seed*6364136223846793005L + 1442695040888963407L
          ((seed >>> 56) & 0xff).toInt

        var iteration = 0

        while iteration < 1000 do
          val length = next()%80
          val bytes = new scala.Array[Byte](length)
          var i = 0

          while i < length do
            bytes(i) = next().toByte
            i += 1

          val in = java.io.ByteArrayInputStream(bytes)
          SocketServer(0).serveConnection(Http.Response(Http.Ok)(t"ok"))(in, java.io.ByteArrayOutputStream())
          iteration += 1

        true

      . assert(_ == true)

      test(m"Expect: 100-continue gets an interim 100 response"):
        val request =
          t"POST / HTTP/1.1\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 5\r\n\r\nhello"

        inProcess(Http.Response(Http.Ok)(t"done"), request)

      . assert(r => r.contains(t"100 Continue") && r.contains(t"done"))

      test(m"An over-long request line is rejected with 414"):
        inProcess(Http.Response(Http.Ok)(t"ok"), t"GET /${t"a"*9000} HTTP/1.1\r\nHost: x\r\n\r\n")

      . assert(_.contains(t"414"))

      test(m"Over-large headers are rejected with 431"):
        inProcess(Http.Response(Http.Ok)(t"ok"), t"GET / HTTP/1.1\r\nHost: x\r\nX-Big: ${t"a"*70000}\r\n\r\n")

      . assert(_.contains(t"431"))

      test(m"A streaming response to HTTP/1.0 is close-delimited, not chunked"):
        val body = Http.Body.Flowing:
          new Spring[Data]:
            def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
              Stream(Chain(t"Hello".in[Data], t"World".in[Data]))
        inProcess(Http.Response(Http.Ok)(body), t"GET / HTTP/1.0\r\nHost: x\r\n\r\n")

      . assert: response =>
          !response.contains(t"transfer-encoding: chunked")
          && response.contains(t"connection: close")
          && response.contains(t"HelloWorld")

      test(m"A large unconsumed body closes the connection instead of draining"):
        val request =
          t"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 70000\r\n\r\n${t"a"*70000}"
          + t"GET /second HTTP/1.1\r\nHost: x\r\n\r\n"

        inProcess(Http.Response(Http.Ok)(t"ok"), request).cut(t"HTTP/1.1 200 OK").size - 1

      . assert(_ == 1)
