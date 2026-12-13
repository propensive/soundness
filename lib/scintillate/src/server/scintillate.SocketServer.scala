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

import java.io as ji
import java.net as jn
import javax.net.ssl as jns

import anticipation.*
import coaxial.Tls
import contingency.*
import denominative.*
import gossamer.*
import hieroglyph.codepages.asciiCodepage
import parasite.*
import prepositional.*
import rudiments.*
import telekinesis.*
import turbulence.*
import urticose.*
import vacuous.*
import zephyrine.*

// A raw-TCP HTTP/1.1 server backend, built on a `java.net.ServerSocket` rather
// than `com.sun.net.httpserver`. Each accepted socket is handled on its own
// Loom virtual thread (`daemon`). The handler API is identical to `Httpd`'s
// — a `(connection: Http.Connection) ?=> Http.Response^{connection}` — so the two
// backends are interchangeable. The connection loop supports keep-alive and pipelining,
// `Content-Length` and chunked request bodies, `100-continue`, request-size
// limits, and `101` protocol upgrades. Supplying a `Tls` as `tls` serves over TLS
// instead of cleartext: `Tls.keyed(identity)` presents one certificate, and
// `Tls.keyed(identities)` chooses one for each handshake by the name its client asks for.
object SocketServer:
  private val preface: Data =
    Array.unsafeFrozen("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n".getBytes("US-ASCII").nn)

  // Whether a connection begins with the HTTP/2 preface. Its first bytes are read — no more
  // than the preface is long, and no further than they agree with it — and are put back.
  private[scintillate] def prefaced(in: ji.PushbackInputStream): Boolean =
    val bytes = new scala.Array[Byte](preface.length)
    var count = 0
    var agrees = true

    try
      while agrees && count < preface.length do
        val read = in.read(bytes, count, preface.length - count)

        if read < 0 then agrees = false else
          var index = count
          count += read

          while agrees && index < count do
            agrees = bytes(index) == preface.readUnchecked(index)
            index += 1

      in.unread(bytes, 0, count)
    catch case _: ji.IOException => agrees = false

    agrees

  // Case-insensitive substring search over the raw strings, allocation-free: the
  // header facts below are computed on every request, and `.lower` would allocate a
  // fresh `Text` per header per request.
  private[scintillate] def containsIgnoreCase(value: String, token: String): Boolean =
    val max = value.length - token.length
    var index = 0
    var found = false

    while !found && index <= max do
      if value.regionMatches(true, index, token, 0, token.length) then found = true else index += 1

    found

  // RFC 7230 §6.3: HTTP/1.1 keeps connections alive unless `Connection: close`;
  // HTTP/1.0 closes unless `Connection: keep-alive`.
  // The per-request header facts, gathered in one allocation-free pass. The former
  // helpers (`keepAlive`, `isUpgrade`, `expectsContinue`, and `requestBody`'s framing
  // scan) each rescanned the header list, lowercasing every key and value they
  // touched — a measurable share of the per-request CPU on the JFR profile.
  private[scintillate] class HeadFacts extends scala.caps.Stateful:
    var connectionClose: Boolean = false
    var connectionKeepAlive: Boolean = false
    var connectionUpgrade: Boolean = false
    var upgradePresent: Boolean = false
    var upgradeH2c: Boolean = false
    var expectContinue: Boolean = false
    var chunked: Boolean = false
    var contentLength: Optional[Int] = Unset

  private[scintillate] def factsOf(head: Http.Request.Head): HeadFacts^ =
    val facts = HeadFacts()

    head.headers.each: header =>
      val key = header.key.s

      if key.equalsIgnoreCase("connection") then
        val value = header.value.s
        if containsIgnoreCase(value, "close") then facts.connectionClose = true
        if containsIgnoreCase(value, "keep-alive") then facts.connectionKeepAlive = true
        if containsIgnoreCase(value, "upgrade") then facts.connectionUpgrade = true
      else if key.equalsIgnoreCase("upgrade") then
        facts.upgradePresent = true
        if containsIgnoreCase(header.value.s, "h2c") then facts.upgradeH2c = true
      else if key.equalsIgnoreCase("expect") then
        if containsIgnoreCase(header.value.s, "100-continue") then facts.expectContinue = true
      else if key.equalsIgnoreCase("transfer-encoding") then
        if containsIgnoreCase(header.value.s, "chunked") then facts.chunked = true
      else if key.equalsIgnoreCase("content-length") then
        // The first such header governs, as the former `.head` selection did.
        if facts.contentLength.absent
        then facts.contentLength = safely(Integer.parseInt(header.value.s.trim.nn))

    facts

  // A request asks to upgrade the protocol (e.g. to WebSocket) when it carries
  // `Connection: Upgrade` together with an `Upgrade` header. Such a request's
  // body is the unbounded remainder of the connection, so a frame reader can
  // keep receiving bytes after the handshake.
  //
  // An `Upgrade: h2c` is not one: a client such as Java's `HttpClient` offers it on every
  // cleartext request (RFC 7540 §3.2) and this server never performs it, so such a request is
  // an ordinary HTTP/1.1 one, its body framed by its `Content-Length` or its chunking.
  private[scintillate] def isUpgrade(facts: HeadFacts^): Boolean =
    facts.connectionUpgrade && facts.upgradePresent && !facts.upgradeH2c

  private[scintillate] def keepAlive(head: Http.Request.Head, facts: HeadFacts^): Boolean =
    head.version match
      case 1.1 => !facts.connectionClose
      case _   => facts.connectionKeepAlive

  // A client may withhold a request body until the server agrees to receive it
  // with an interim `100 Continue` (RFC 7231 §5.1.1).
  private[scintillate] def expectsContinue(head: Http.Request.Head, facts: HeadFacts^): Boolean =
    head.version == 1.1 && facts.expectContinue

  // Map a request-parsing failure to the status the client should see.
  private[scintillate] def errorStatus(reason: Http.Request.Error.Reason): Http.Status =
    import Http.Request.Error.Reason

    reason match
      case Reason.UriTooLong      => Http.UriTooLong
      case Reason.HeadersTooLarge => Http.RequestHeaderFieldsTooLarge
      case _                      => Http.BadRequest

case class SocketServer
  ( port: Int, local: Boolean = true, tls: Optional[Tls] = Unset )
  ( using errorPage: WebserverErrorPage )
extends RequestServable:
  import SocketServer.{HeadFacts, factsOf, keepAlive, isUpgrade,
      expectsContinue, errorStatus}

  // The error page, for a daemon which has the server only as a neutral carrier.
  private def errorPage0: WebserverErrorPage = errorPage

  // Cap on the bytes an unconsumed request body will be drained before the
  // connection is closed rather than read in full to reach the next request.
  private val drainLimit: Int = 65536

  private val continueResponse: Data = t"HTTP/1.1 100 Continue\r\n\r\n".in[Data]

  // With `flushEach` (the default), the stream is flushed after every block: a streaming
  // body (chunked response, SSE, or an upgraded WebSocket) may never end, so its bytes
  // must reach the client as they are produced rather than be forced into memory or sit
  // unflushed in the buffer. A response whose extent is known (a fixed or empty body)
  // instead passes `flushEach = false` and flushes once at the end, so its head and body
  // coalesce in the connection's write buffer into a single socket write.
  private def writeAll
    ( out: ji.OutputStream, consume stream: (Stream[Data] over Credit)^,
      flushEach: Boolean = true )
    ( using Tactic[Truncation.Error] )
  :   Unit =

    val block = summon[Buffering].transfer(Substrate.Bytes)

    // `drain`'s loop, with the byte count and the failure flag threaded through the
    // recursion: as captured `var`s they would box to an `IntRef` and a `BooleanRef` per
    // response. After a failure the stream is still drained, but nothing more is written.
    // Returns the bytes written, or `-1 - written` on failure.
    @scala.annotation.tailrec
    def loop(written: Int, failed: Boolean): Int = stream.refill(Credit(block)) match
      case count: Int =>
        val ok = !failed && stream.lend: region =>
          range =>
            val interval: Interval = range

            try
              region.borrow(range)(out.write(_, _, _))
              if flushEach then out.flush()
              true
            catch case error: ji.IOException => false

        stream.skip(count)
        loop(if ok then written + count else written, failed || !ok)

      case _ =>
        if failed then -1 - written else written

    val result = try loop(0, false) finally stream.close()
    val written = if result < 0 then -1 - result else result

    val flushed = result >= 0 && locally:
      flushEach || (try { out.flush(); true } catch case _: ji.IOException => false)

    if !flushed then abort(Truncation.Error(written.b))

  // Frame the request body off the shared connection cursor: chunked decoding
  // for `Transfer-Encoding: chunked`, otherwise `Content-Length` bytes, or empty
  // when neither is given. The framed stream stops exactly at the body's end so
  // the cursor is left at the next pipelined request.
  // Upstream #1570's kernel-stream body with this branch's cursor convention
  // (`Cursor[Data, {}]^`: a concrete cap argument, never `?`, which collapses inline
  // receiver proxies to read-only).
  private def requestBody(cursor: Cursor[Data, {}]^, facts: HeadFacts^)
  :   (Stream[Data] over Credit)^{cursor} =

    // The stream's own fresh capability is laundered into the declared result, which
    // tracks the single-owner cursor.
    // [construction-fresh] stream's fresh capability laundered into declared result
    scala.caps.unsafe.unsafeAssumePure:
      if facts.chunked then Http.Request.chunkedBody(cursor)
      else facts.contentLength.lay(Http.emptyBody())(Http.Request.fixedBody(cursor, _))

  private def streaming(response: Http.Response^): Boolean = response.body match
    case Http.Body.Flowing(_) => true
    case _                    => false

  // Drive the HTTP/1.1 keep-alive loop over an arbitrary byte source and sink,
  // independent of any socket. `handle` calls this once per accepted connection;
  // it is also the in-process entry point for tests and benchmarks, which feed a
  // `ByteArrayInputStream` of requests and capture the responses with no network
  // involvement. The caller owns the streams (closing, read timeouts).
  def serveConnection(handler: (connection: Http.Connection) ?=> Http.Response^{connection})
    ( in: ji.InputStream, sink: ji.OutputStream )
    ( using (Httpd.Event is Loggable)^ )
  :   Unit =

    // One buffered layer per connection: a fixed-extent response's head and body
    // coalesce into a single socket write (see `writeAll`), where the raw socket
    // stream would pay one syscall per block. Streaming responses flush per block
    // through it, preserving their delivery guarantees; a block at or above the
    // buffer's size bypasses it, so large bodies keep their direct, copy-free
    // writes.
    val out: ji.BufferedOutputStream = ji.BufferedOutputStream(sink, 8192)

    val closeHeader: Http.Header = Http.Header(t"connection", t"close")

    // Handle one request off the cursor; return whether to keep the connection
    // alive for a further request.
    def serveRequest(cursor: Cursor[Data, {}]^): Boolean =
      recover:
        case error: Http.Request.Error =>
          val response = Http.Response(errorStatus(error.reason))() + closeHeader
          safely(writeAll(out, Http.Response.serialize(response)))
          false

        case Truncation.Error(_) =>
          // A read error or timeout while a request is in flight: best-effort 408
          // (the socket may still be writable on a read timeout), then close.
          val response = Http.Response(Http.RequestTimeout)() + closeHeader
          safely(writeAll(out, Http.Response.serialize(response)))
          false

      . protect:
          val head = Http.Request.parseHead(cursor)
          val facts = factsOf(head)
          val upgrade = isUpgrade(facts)

          // Tell a waiting client it may send the body before we read it.
          if expectsContinue(head, facts) then writeAll(out, continueResponse.stream)

          // The framed body, minted once and lent single-owner: the handler and
          // the post-response drain share it, so the handler pulls what it
          // reads and the drain consumes the rest. A second `body()` call
          // RESUMES rather than replaying — explicit `memoize` replaces the
          // former Chain view's implicit caching.
          val bodyStream: (Stream[Data] over Credit)^{cursor} =
            // Both branches produce a stream over the same single-owner cursor.
            // [construction-fresh] body stream's fresh capability laundered
            scala.caps.unsafe.unsafeAssumePure:
              if upgrade then streamOf(cursor) else requestBody(cursor, facts)

          // Neutral carrier: the spring re-lends the same single-owner stream.
          val bodyRef: AnyRef = Universal.cast[AnyRef](bodyStream)

          val request =
            Http.Request
              ( head.method,
                head.version,
                head.host,
                head.target,
                head.headers,
                new Spring[Data]:
                  def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                    Universal.cast[Stream[Data] over Credit](bodyRef) )

          var upgraded = false
          var keep = keepAlive(head, facts)

          // The responder retains only per-request locals; no aliased writer.
          // [closure-capture] anonymous responder closes over per-request locals
          val respond: Http.Connection.Respond^ = scala.caps.unsafe.unsafeAssumeSeparate:
            new Http.Connection.Respond:
              def apply(response: Http.Response^)(using Tactic[Truncation.Error]): Unit =
                if response.status == Http.SwitchingProtocols then
                  // Switch to the upgraded protocol: write the handshake headers, then
                  // pipe its raw stream until it ends. This blocks for the lifetime of
                  // the upgraded connection (e.g. a WebSocket session).
                  upgraded = true
                  writeAll(out, Http.Response.serialize(response))
                else
                  // A streaming body to a pre-1.1 client can't be chunked, so it must
                  // be delimited by closing the connection.
                  if head.version != 1.1 && streaming(response) then keep = false
                  val response2 = if keep then response else response + closeHeader

                  val bytes =
                    Http.Response.serialize(response2, head.method != Http.Head, head.version)

                  writeAll(out, bytes, flushEach = streaming(response))

          val connection = new Http.Connection(request, tls.present, port, respond)
          Log.fine(Httpd.Event.Received(request))
          val started = System.currentTimeMillis

          // The response is produced and delivered over the same single-owner connection.
          // [by-name-receiver] response by-name captures connection it is delivered on
          scala.caps.unsafe.unsafeAssumeSeparate:
            connection.respond:
              try handler(using connection)
              catch case Survivable(throwable) => errorPage.handle(throwable, connection)

          Log.info(Httpd.Event.Processed(request, System.currentTimeMillis - started))

          if upgraded || !keep then false else
            // Drain any body the handler did not consume so the cursor reaches the
            // next request — but bound it: past `drainLimit` unread bytes, close
            // rather than read a large ignored upload. Walking already-consumed
            // (memoised) blocks doesn't move the cursor, so the position delta
            // measures only what the drain itself reads.
            val drainStart = cursor.position.n0
            val drain: (Stream[Data] over Credit)^ = Universal.cast[Stream[Data] over Credit]
              ( bodyRef )
            var intact = true
            var draining = true

            while draining do drain.refill(Credit(drainLimit)) match
              case count: Int =>
                drain.skip(count)

                if cursor.position.n0 - drainStart > drainLimit then
                  intact = false
                  draining = false

              case _ =>
                draining = false

            intact

    // A stream error tearing down the connection is logged and ends it; any other
    // unexpected failure is left to propagate out of the per-connection daemon, where
    // the `trap` installed in `handle` logs it and isolates it to this connection.
    recover:
      case Truncation.Error(length) =>
        Log.warn(Httpd.Event.BrokenStream(length))

    . protect:
      // The connection cursor pulls straight from the socket's endpoint;
      // construction is deferred until the first read (live-socket rule).
      // The recovery tactic and the socket cursor share no writer; the request loop owns
      // the cursor exclusively within this block.
      // [by-name-receiver] protect body and recovery tactic overlap
      scala.caps.unsafe.unsafeAssumeSeparate:
        val cursor = Cursor[Data](Streamable.inputStream.stream(in))
        var continue = true
        while continue && !cursor.finished do continue = serveRequest(cursor)

  // A per-request server: handle every request (HTTP/1.1) or stream (HTTP/2)
  // with `handler`. The degenerate session with no per-connection setup. The
  // `Frontend` given selects the engine: the reactive selector loop (`import
  // frontends.reactiveFrontend`), which does a TLS server's handshakes and records on
  // its lanes with an `SSLEngine`, or a virtual-thread daemon per connection.
  // `handleSession` always takes the daemon path (per-connection state is a per-thread
  // affair). Sessions aside, the two engines serve identical handlers.
  def handle(handler: (connection: Http.Connection) ?=> Http.Response^{connection})
    ( using Monitor, Probate )
    ( using (Httpd.Event is Loggable)^, Tactic[Httpd.Error] )
    ( using frontend: Frontend )
  :   Service^ =

    frontend match
      case Frontend.Reactive =>
        // The reactor (which captures the handler and log evidence for its lifetime)
        // crosses into the service's cancel thunk as a neutral carrier, so the fresh
        // `Service^` does not hide the method's parameters — the same boundary idiom
        // as the per-request `bodyRef`.
        val reactor = Reactor(port, local, tls = tls)(handler)
        val reactor0: AnyRef = Universal.cast[AnyRef](reactor)
        Service(() => Universal.cast[Reactor](reactor0).stop(), reactor.port)

      case _ =>
        handleSession: session ?=> session.handle(handler)

  // A per-connection session server: `scope` runs once when a connection is
  // established (an HTTP/2 connection, or an HTTP/1.1 keep-alive socket) and may
  // set up per-connection state before calling `session.handle` to serve that
  // connection's requests/streams with the state in scope. Capture checking
  // confines the state to its connection.
  def handleSession(scope: (session: Http2Session^) ?=> Unit)
    ( using Monitor, Probate )
    ( using (Httpd.Event is Loggable)^, Tactic[Httpd.Error] )
  :   Service^ =

    val idleTimeout: Int = 30000
    val backlog: Int = 1024

    def startServer(): jn.ServerSocket raises Httpd.Error =
      try
        val address = jn.InetAddress.getByName(if local then "localhost" else "0.0.0.0").nn

        // The listen backlog: a burst of connections beyond it has its SYNs dropped, and the
        // clients wait out a retransmit or a connect timeout. `0` would mean the JDK's default
        // of fifty — far below what a keep-alive fleet opens at once; the kernel caps it
        // (macOS `kern.ipc.somaxconn`, 128 by default; Linux 4096).
        tls.lay(jn.ServerSocket(port, backlog, address)): tls =>
          val context = tls.context.or(jns.SSLContext.getDefault.nn)

          val socket =
            context.getServerSocketFactory.nn.createServerSocket(port, backlog, address).nn

          // Offer `h2` then `http/1.1` by ALPN, so a client that speaks HTTP/2
          // negotiates it during the TLS handshake; accepted sockets inherit
          // these parameters. Plaintext servers have no ALPN. The protocols are the server's
          // own, whatever the `Tls` lists: they are the ones it can speak. Everything else the
          // `Tls` asks of a listener (its versions, a client's certificate, the names it
          // serves) is applied as a `SecurePort` applies it.
          socket match
            case secure: jns.SSLServerSocket =>
              val params = secure.getSSLParameters.nn
              params.setApplicationProtocols(scala.Array[String | Null]("h2", "http/1.1"))
              tls.constrain(params)
              secure.setSSLParameters(params)

            case _ =>
              ()

          socket
      catch case error: jn.BindException => abort(Httpd.Error(port))

    val serverSocket = startServer()

    // The server as bound: for a request of port 0, the system chose the port, and it is that
    // port which each connection reports.
    val bound: SocketServer =
      if port == 0 then copy(port = serverSocket.getLocalPort)(using errorPage) else this

    // A failure in a per-connection daemon (anything not already turned into an HTTP
    // response) is logged and accepted, isolating it to that connection: the server
    // keeps accepting, and the error neither escalates nor is dumped to stderr.
    // The containment and its protected body share only this server's own state; no
    // aliased writer.
    // [by-name-receiver] contain handler and protected body share server state
    scala.caps.unsafe.unsafeAssumeSeparate:
      contain:
        case error => Log.fail(Httpd.Event.ConnectionFailed(error)); Remedy.Accept

      . protect:
        // Daemon bodies must be pure context functions, so the server, the handler and each
        // socket cross into them as `AnyRef` rims (the `AnyRef`-rim recipe).
        val self: AnyRef = bound
        // Eta-wrapped into a capture-neutral `AnyRef => Unit` (capability-typed function
        // types re-hide when crossed through a rim; the kernel-module-sep finding), since a
        // context-function value applies itself in any non-context-function position.
        val scope1: AnyRef ->{scope} Unit =
          session => scope(using Universal.cast[Http2Session^](session))
        val scope0: AnyRef = Universal.cast[AnyRef](scope1)
        // The (capability-typed) Loggable evidence crosses as an `AnyRef` rim too.
        val loggable0: AnyRef = Universal.cast[AnyRef](summon[(Httpd.Event is Loggable)^])

        val acceptLoop = loop:
          safely(serverSocket.accept().nn).let: socket =>
            val socket0: AnyRef = socket

            daemon[Async.Error]:
              val socket1 = Universal.cast[jn.Socket](socket0)

              try
                socket1.setSoTimeout(idleTimeout)
                // Small responses must not wait on Nagle's algorithm for the previous
                // segment's ACK; every mainstream HTTP server disables it.
                socket1.setTcpNoDelay(true)

                val raw = socket1.getInputStream.nn
                val out = socket1.getOutputStream.nn
                given Httpd.Event is Loggable = Universal.cast[Httpd.Event is Loggable](loggable0)
                val scope2 = Universal.cast[AnyRef => Unit](scope0)
                val self1 = Universal.cast[SocketServer](self)

                // A TLS socket may have negotiated `h2` by ALPN; force the
                // handshake to learn the protocol, then dispatch to the native
                // HTTP/2 engine. Everything else (plaintext, or ALPN `http/1.1`)
                // takes the HTTP/1.1 keep-alive path. Either way the connection is
                // one session scope.
                val secure: Boolean = socket1 match
                  case _: jns.SSLSocket => true
                  case _                => false

                // A cleartext client which knows already that the server speaks HTTP/2 begins
                // with its preface (RFC 9113 §3.3); the first bytes are looked at, and put
                // back for whichever engine they are for.
                val in: ji.InputStream = if secure then raw else ji.PushbackInputStream(raw, 24)

                val protocol: Text = socket1 match
                  case tls: jns.SSLSocket =>
                    safely(tls.startHandshake())
                    Optional(tls.getApplicationProtocol).let(_.tt).or(t"")

                  case _ =>
                    in match
                      case pushback: ji.PushbackInputStream =>
                        if SocketServer.prefaced(pushback) then t"h2" else t""

                      case _ =>
                        t""

                given WebserverErrorPage = self1.errorPage0

                if protocol == t"h2"
                then Http2Serve.serveSession(scope0, in, out, self1.port, secure)
                else
                  // An HTTP/1.1 keep-alive connection is also a per-connection
                  // scope; its session `handle` serves the connection's requests.
                  val session: Http2Session^ = new Http2Session:
                    def handle
                      ( handler: (connection: Http.Connection) ?=> Http.Response^{connection} )
                    :   Unit =

                      self1.serveConnection(handler)(in, out)

                  scope2(Universal.cast[AnyRef](session))

              finally safely(socket1.close())

        val acceptLoop0: AnyRef = Universal.cast[AnyRef](acceptLoop)
        val acceptTask = daemon(Universal.cast[Loop](acceptLoop0).run())
        val cancel: Promise[Unit] = Promise[Unit]()

        // The loop and its canceller run under the same supervisor; no aliased writer.
        // [by-name-receiver] async body shares supervisor with accept loop
        val stopTask = scala.caps.unsafe.unsafeAssumeSeparate:
          async:
            cancel.attend()
            acceptLoop.stop()
            safely(serverSocket.close())

        Service(() => safely(cancel.fulfill(())), serverSocket.getLocalPort)

