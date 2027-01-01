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

import java.io as ji
import java.net as jn
import java.net.http as jnh
import java.nio.channels as jnc
import javax.net.ssl as jns

import anticipation.*
import coaxial.*
import coaxial.socketBackends.javaBaseSockets
import contingency.*
import gigantism.*
import prepositional.*
import rudiments.*
import telekinesis.*
import turbulence.*
import urticose.*
import vacuous.*
import zephyrine.*
import murmuration.to

// Build the underlying Java client with redirect-following disabled — the
// redirect-following telekinesis given runs its own loop so it can honour
// `Http.Redirection` exactly. Java's `NORMAL` policy has its own hard-coded
// cap and would shadow the limit we summon. Java clients are immutable per
// SSL configuration, so one is built and cached for each distinct
// `TlsAcceptance` in use.
private val javaClients: Registry.Shared[TlsAcceptance, jnh.HttpClient] = Registry.Shared()

// Two threads which first ask for the same acceptance may each build a client; the first to be
// kept is the one both then use.
private def javaClient(using acceptance: TlsAcceptance): jnh.HttpClient =
  javaClients(_.at(acceptance)).or:
    val (context, parameters) = acceptance.materialize()

    val client =
      jnh.HttpClient.newBuilder.nn
      . followRedirects(jnh.HttpClient.Redirect.NEVER).nn
      . sslContext(context).nn
      . sslParameters(parameters).nn
      . build.nn

    javaClients(_.establish(acceptance)(client))

private def buildJavaRequest
  ( uri:         jn.URI,
    method:      Http.Method,
    textHeaders: List[Http.Header],
    bodyFn:      Stream.Source[Data] )
:   jnh.HttpRequest =

  val request: jnh.HttpRequest.Builder = jnh.HttpRequest.newBuilder().nn.uri(uri).nn

  // On a cleartext origin the client's default, HTTP/2, offers an `h2c` upgrade on every
  // request, which a server that does not perform it may take for a protocol switch; this
  // client never uses h2c, so a plaintext request is HTTP/1.1. Over TLS, ALPN still chooses.
  if uri.getScheme == "http" then request.version(jnh.HttpClient.Version.HTTP_1_1)

  // The publisher pulls a fresh pull endpoint each time it is subscribed (the
  // JDK may re-subscribe on retry), draining it lazily through an
  // `InputStream` so the body is never held whole in memory.
  // The JDK pulls the body on its own thread, under no tactic of ours: a pull cut short can
  // only throw there, which the JDK reports as the request's failure.
  lazy val body =
    jnh.HttpRequest.BodyPublishers.ofInputStream { () => unsafely(bodyFn().inputStream) }.nn

  method match
    case Http.Delete  => request.DELETE().nn
    case Http.Get     => request.GET().nn
    case Http.Post    => request.POST(body).nn
    case Http.Put     => request.PUT(body).nn
    case Http.Connect => request.method("CONNECT", body).nn
    case Http.Head    => request.method("HEAD", body).nn
    case Http.Options => request.method("OPTIONS", body).nn
    case Http.Patch   => request.method("PATCH", body).nn
    case Http.Trace   => request.method("TRACE", body).nn

  request.header("User-Agent", "internal/1.0.0")

  textHeaders.each:
    case Http.Header(key, value) => request.header(key, value)

  request.build().nn

// Why the JDK's client could not make a connection. It reports most such failures as a
// `ConnectException` with no message of its own, and the reason only in the chain of causes: an
// `UnresolvedAddressException` for a name which does not resolve, and a `ClosedChannelException`
// for a connection which was refused. A failure of another kind (no route to the host, say)
// keeps its own exception and message as the cause, so it is not taken for a refusal.
private def connectReason(error: ji.IOException): Connect.Error.Reason =
  import Connect.Error.Reason.*, Ssl.Reason.*

  // Bounded, since nothing stops a chain of causes from being a cycle.
  def chain(error: Throwable | Null, limit: Int): List[Throwable] = error match
    case null             => Nil
    case error: Throwable => if limit == 0 then Nil else error :: chain(error.getCause, limit - 1)

  val causes: List[Throwable] = chain(error, 8)

  def message(text: String): Boolean = causes.exists: cause =>
    cause.getMessage match
      case null            => false
      case message: String => Primitive.contains(Primitive.toLowerCase(message), text)

  error match
    case error: jns.SSLHandshakeException      => Ssl(Handshake)
    case error: jns.SSLProtocolException       => Ssl(Protocol)
    case error: jns.SSLPeerUnverifiedException => Ssl(Peer)
    case error: jns.SSLKeyException            => Ssl(Key)

    case _ =>
      val unresolved: Boolean = causes.exists:
        case _: jn.UnknownHostException         => true
        case _: jnc.UnresolvedAddressException  => true
        case _                                  => false

      val refused: Boolean = causes.exists:
        case _: jnc.ClosedChannelException => true
        case _                             => false

      if unresolved then Dns
      else if causes.exists(_.isInstanceOf[jnh.HttpTimeoutException]) then Timeout
      else if !error.isInstanceOf[jn.ConnectException] then Unknown
      else if message("refused") then Refused
      else if message("timed out") then Timeout
      else if refused then Refused
      else Unknown

private def send(request: jnh.HttpRequest)(using Tactic[Connect.Error], TlsAcceptance)
:   jnh.HttpResponse[ji.InputStream] =

  try javaClient.send(request, jnh.HttpResponse.BodyHandlers.ofInputStream()).nn
  catch case error: ji.IOException => abort(Connect.Error(connectReason(error)))

private def buildResponse(response: jnh.HttpResponse[ji.InputStream])(using Tactic[Connect.Error])
:   Http.Response =

  val status: Http.Status = response.statusCode() match
    case Http.Status(status) => status
    case _                   => abort(Connect.Error(Connect.Error.Reason.Unknown))

  val headers: List[Http.Header] = response.headers.nn.map().nn.to[List].bind:
    (key, values) => values.to[List].map: value => Http.Header(key, value)

  val body = Http.Body.Flowing:
    new Stream.Source[Data]:
      def apply()(using Tactic[Truncation.Error]): Stream[Data] over Credit =
        summon[ji.InputStream is Streamable by Data over Credit].stream(response.body().nn)

  status(headers, body)

package httpBackends:
  // The JVM transport, using `java.net.http`. Other platforms (e.g. Scala.js)
  // or implementations (e.g. an HTTP/2 client) supply their own `Http.Backend`
  // given instead.
  given javaNetHttp: TlsAcceptance => Http.Backend = new Http.Backend:
    def request
      ( url:     Text,
        method:  Http.Method,
        headers: List[Http.Header],
        body:    Stream.Source[Data] )
      ( using Tactic[Connect.Error] )
    :   Http.Response =

      buildResponse(send(buildJavaRequest(jn.URI.create(url).nn, method, headers, body)))

// A request is transmitted over a raw socket as its HTTP/1.1 wire form.
given requestTransmissible: Tactic[Truncation.Error] => Http.Request is Transmissible =
  Http.Request.serialize(_)

// Fetch from a Unix domain socket, speaking HTTP/1.1 directly over the socket
// (e.g. the Docker daemon's API). The request's `Host` is `localhost`.
given udsFetchable: Uds.Endpoint is Fetchable onto Uds =
  new Fetchable:
    type Self = Uds.Endpoint
    type Target = Uds

    def target(endpoint: Uds.Endpoint): Uds = endpoint.socket
    def text(endpoint: Uds.Endpoint): Text = endpoint.path
    def hostname(endpoint: Uds.Endpoint): Host = Localhost

given udsHttpClient: (Tactic[Truncation.Error], Tactic[Connect.Error])
=>  Http.Client onto Uds =
  new Http.Client:
    type Target = Uds

    def request(request: Http.Request, socket: Uds)(using Http.Event is Loggable)
    :   Http.Response =

      // Typed binding: `transmit` and `parse` are both overloaded (lazy-list and
      // endpoint forms), so the expected type picks the endpoint pair.
      mitigate:
        case error: Socket.Error => socketConnectError(error)

        case error: Http.Response.Error =>
          Connect.Error(Connect.Error.Reason.Unknown)(using error.diagnostics)

      . protect:
        val input: zephyrine.Stream[Data] over zephyrine.Credit = socket.transmit(request)
        Http.Response.parse(input)
