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

import anticipation.*
import coaxial.*
import contingency.*
import denominative.*
import gossamer.*
import parasite.*
import prepositional.*
import proscenium.*
import rudiments.*
import telekinesis.*
import turbulence.*
import vacuous.*
import zephyrine.*

// Serves an HTTP/2 connection (already negotiated via ALPN) over a socket's raw
// streams, driving the same handler contract the HTTP/1.1 backend uses. Each
// client-initiated stream is handled on its own virtual thread, so requests
// multiplexed on the one connection run concurrently. Runs until the connection
// ends (client GOAWAY or socket close). Blocks the calling (accept-loop) daemon
// for the connection's lifetime, matching `serveConnection`.
object Http2Serve:
  // Serve every stream on `connection` with the request handler `handler0` (a
  // neutral `AnyRef => AnyRef` rim of the context-function handler), each on its
  // own virtual thread. Blocks until the connection ends. The per-connection
  // state a session sets up is captured by `handler0` and shared here across
  // all streams.
  private def runStreams
    ( connection: Http2.ServerConnection^, handler0: AnyRef, port: Int, secure: Boolean )
    ( using Monitor, Probate, (Httpd.Event is Loggable)^ )
    ( using errorPage: WebserverErrorPage )
  :   Unit =

    val connectionRef: AnyRef = Universal.cast[AnyRef](connection)

    connection.eachStream: stream =>
      val streamRef: AnyRef = Universal.cast[AnyRef](stream)

      // A stream's faults — a malformed request, a truncated write, an await on a cancelled
      // stream — are the daemon's own: the daemon's tactic throws them, ending that stream.
      daemon[Http2.Error | Truncation.Error | Async.Error]:
        val stream0 = Universal.cast[Http2.Stream](streamRef)
        val connection0 = Universal.cast[Http2.ServerConnection](connectionRef)
        val handler1 = Universal.cast[AnyRef => AnyRef](handler0)
        val streamId = stream0.id

        // A handler which fails is answered with the error page, as for HTTP/1.1. What fails
        // otherwise — a malformed request, or a response which could not be finished — ends
        // the stream, and the peer is told, rather than left waiting for it.
        val served = safely:
          val entries = stream0.headers.await()

          // The request body streams the stream's inbound DATA frames, per the
          // `Spring` re-lending contract.
          val body: Spring[Data]^ = new Spring[Data]:
            def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
              zephyrine.Stream(stream0.body.stream.records)

          val request = PseudoHeaders.requestOf(entries, body)

          // The response sink: frame the handler's `Http.Response` as HEADERS
          // (+ DATA), driving the body block-by-block off its pull endpoint
          // exactly as the HTTP/1.1 `writeAll` does (never `memoize`, which a
          // transforming body such as a text encoder does not terminate under).
          val respond: Http.Connection.Respond^ = new Http.Connection.Respond:
            def apply(response: Http.Response^)(using Tactic[Truncation.Error]): Unit =
              // A `Trailer` header (RFC 7230 §4.4) names response headers to be
              // sent as HTTP/2 trailers — a trailing HEADERS block after the body
              // (e.g. gRPC's `grpc-status`) — rather than in the initial block.
              val trailerNames =
                response.textHeaders
                  . filter(_.key.lower == t"trailer")
                  . flatMap(_.value.cut(t",").map(_.trim.lower))
                  . to[Set]

              val (trailerEntries, headEntries) =
                PseudoHeaders.entries(response).partition: entry => trailerNames.has(entry.name)

              val trailing: Boolean = !trailerEntries.nil

              def sendTrailers(): Unit =
                if trailing then connection0.sendTrailers(streamId, trailerEntries)

              response.body match
                case Http.Body.Empty =>
                  connection0.sendHeaders(streamId, headEntries, endStream = !trailing)
                  sendTrailers()

                case Http.Body.Fixed(data) =>
                  val headEnd = data.nil && !trailing
                  connection0.sendHeaders(streamId, headEntries, endStream = headEnd)
                  if !data.nil then connection0.sendData(streamId, data, endStream = !trailing)
                  sendTrailers()

                case Http.Body.Flowing(source) =>
                  connection0.sendHeaders(streamId, headEntries, endStream = false)

                  source().drain: region =>
                    range =>
                      connection0.sendData(streamId, region.materialize(range), endStream = false)

                  // Trailers close the stream; otherwise an empty END_STREAM DATA.
                  if trailing then sendTrailers()
                  else connection0.sendData(streamId, Array.empty[Byte], endStream = true)

          val connection1 = new Http.Connection(request, secure, port, respond)

          connection1.respond:
            try Universal.cast[Http.Response](handler1(Universal.cast[AnyRef](connection1)))
            catch case Survivable(throwable) => errorPage.handle(throwable, connection1)

        if served.absent then connection0.reset(streamId, Http2.ErrorCode.InternalError)

  // Open the HTTP/2 connection over the socket's streams and run its session
  // scope. `serve` (per-request) is the degenerate session that immediately
  // handles with no per-connection setup; `serveSession` lends the caller an
  // `Http2Session` so it can set up per-connection state first.
  private def open(in: ji.InputStream, out: ji.OutputStream)
    ( using monitor: Monitor, async: Tactic[Async.Error] )
  :   Http2.ServerConnection^{monitor} =

    // The connection is created and used under the same monitor; its fresh capability is
    // laundered into the declared result.
    // [construction-fresh] connection's fresh capability laundered into result
    scala.caps.unsafe.unsafeAssumePure:

      // A local (pure) Probate rather than one captured from the accept daemon:
      // capturing the caller's `Probate` capability would make this call — and so
      // the accept-daemon body — impure.
      import probates.cancelProbate
      // The socket's streams as a duplex, read on the connection's own reader daemon; EOF ends
      // the read side, so no truncation tactic is retained. The socket is closed by the accept
      // daemon, not the duplex.
      val connection = Http2.ServerConnection(streamsDuplex(in, out) { () => () })
      connection.start()
      connection

  def serve
    ( handler: AnyRef => AnyRef,
      in:      ji.InputStream,
      out:     ji.OutputStream,
      port:    Int,
      secure:  Boolean = true )
    ( using Monitor, Tactic[Async.Error], (Httpd.Event is Loggable)^, WebserverErrorPage )
  :   Unit =

    val connection = open(in, out)
    val probate: Probate = probates.cancelProbate
    // [by-name-receiver] connection argument aliases monitor passed alongside
    scala.caps.unsafe.unsafeAssumeSeparate:
      runStreams(connection, Universal.cast[AnyRef](handler), port, secure)(using summon, probate)

  // Serve one HTTP/2 connection as a session: `scope0` — the (rimmed) session
  // scope — runs once when the connection is established and may set up
  // per-connection state (auth, a rate limiter, …) before calling
  // `session.handle` to serve every stream with that state in scope. Capture
  // checking confines the state to this connection — the server dual of the
  // client's `Http2.Endpoint.session`. `scope0` crosses the accept daemon as an
  // `AnyRef => Unit` rim (a session-scope function value re-hides otherwise).
  def serveSession
    ( scope0: AnyRef, in: ji.InputStream, out: ji.OutputStream, port: Int, secure: Boolean = true )
    ( using Monitor, Tactic[Async.Error], (Httpd.Event is Loggable)^, WebserverErrorPage )
  :   Unit =

    val connection = open(in, out)
    val probate: Probate = probates.cancelProbate

    // The session retains only the per-connection state; no aliased writer.
    // [closure-capture] anonymous session closes over fresh connection
    val session: Http2Session^ = scala.caps.unsafe.unsafeAssumeSeparate:
      new Http2Session:
        def handle(handler: (connection: Http.Connection) ?=> Http.Response^{connection}): Unit =
          // Rim the context-function handler to a neutral `AnyRef => AnyRef`, as
          // the accept loop does for the per-request path.
          val handler0: AnyRef =
            Universal.cast[AnyRef]
              ( (ref: AnyRef) => handler(using Universal.cast[Http.Connection](ref)) )

          // [by-name-receiver] connection argument aliases monitor passed alongside
          scala.caps.unsafe.unsafeAssumeSeparate:
            runStreams(connection, handler0, port, secure)(using summon, probate)

    Universal.cast[AnyRef => Unit](scope0)(Universal.cast[AnyRef](session))

// A per-connection serve scope. Runs once when an HTTP/2 connection is
// established; `handle` registers the per-stream request handler and serves
// every stream on the connection with it (concurrently), sharing whatever state
// the enclosing scope set up. That state is confined by capture checking to the
// connection, so it cannot leak to another client's connection.
trait Http2Session:
  def handle(handler: (connection: Http.Connection) ?=> Http.Response^{connection}): Unit
