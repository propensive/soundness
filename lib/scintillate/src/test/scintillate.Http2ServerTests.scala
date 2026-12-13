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

import soundness.*

import logging.silentLogging
import strategies.throwUnsafely
import codepages.utf8Codepage
import webserverErrorPages.minimalErrorPage
import threads.virtualThreads
import probates.awaitProbate
import denominative.dysasymptotics.linearSize // the suite looks at short lists of responses
import errorDiagnostics.stackTracesDiagnostics

import Http2.{Frame, Setting, SettingId}

// HTTP/2 as the server speaks it on each front-end: on the reactor's lanes, in cleartext and
// through TLS, and on a connection's own thread. The cleartext client here writes its frames by
// hand, since the JDK's client offers HTTP/2 in cleartext only as an upgrade of HTTP/1.1; over
// TLS the JDK's client is the reference.
object Http2ServerTests extends Suite("httpd-http2", m"Scintillate HTTP/2 server tests"):
  private val megabyte: Int = 1048576

  def ascii(text: Text): Data = Array.unsafeFrozen(text.s.getBytes("US-ASCII").nn)

  def join(parts: List[Data]): Data =
    val out = java.io.ByteArrayOutputStream()
    parts.each: part => out.write(Array.unsafeJvm(part))
    Array.unsafeFrozen(out.toByteArray.nn)

  def text(size: Int): Text = "r".repeat(size).nn.tt

  def filled(size: Int): Data =
    val bytes = new scala.Array[Byte](size)
    java.util.Arrays.fill(bytes, 'r'.toByte)
    Array.unsafeFrozen(bytes)

  // What a client says first: its preface, and windows wide enough that no response waits on it.
  val opening: Data =
    join
      ( List
          ( ascii(t"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"),
            Frame.Settings(List(Setting(SettingId.InitialWindowSize.id, 16*megabyte)), false).serialize,
            Frame.WindowUpdate(0, 16*megabyte).serialize ) )

  def fields(method: Text, path: Text): List[Hpack.Entry] =
    List
      ( Hpack.Entry(t":method", method),
        Hpack.Entry(t":scheme", t"http"),
        Hpack.Entry(t":path", path),
        Hpack.Entry(t":authority", t"localhost") )

  def get(stream: Int, path: Text): Data =
    Frame.Headers(stream, Hpack.encode(fields(t"GET", path)), true, endHeaders = true).serialize

  // A POST whose body is sent in frames of the default size, with no content length.
  def post(stream: Int, path: Text, body: Data): Data =
    val out = java.io.ByteArrayOutputStream()
    val head = Frame.Headers(stream, Hpack.encode(fields(t"POST", path)), false, endHeaders = true)
    out.write(Array.unsafeJvm(head.serialize))
    val bytes = Array.unsafeJvm(body)
    var offset = 0

    while offset < bytes.length do
      val count = (bytes.length - offset).min(16384)
      val part: Data = Array.unsafeFrozen(java.util.Arrays.copyOfRange(bytes, offset, offset + count).nn)
      offset += count
      out.write(Array.unsafeJvm(Frame.Data(stream, part, offset == bytes.length).serialize))

    Array.unsafeFrozen(out.toByteArray.nn)

  // Read the server's frames until `streams` of them have ended, or the connection has. Each
  // stream is described as its number, its status and the length of its body, in the order of
  // the streams' numbers; a reset, a GOAWAY and the end of the connection are described too.
  def listen(socket: java.net.Socket, streams: Int): List[Text] =
    val in = java.io.DataInputStream(socket.getInputStream.nn)
    val decoder = Hpack()
    val statuses = java.util.TreeMap[java.lang.Integer, Text]()
    val lengths = java.util.TreeMap[java.lang.Integer, java.lang.Integer]()
    var extras: List[Text] = Nil
    var ended = 0
    var open = true

    def finish(stream: Int): Unit =
      ended += 1
      if !lengths.containsKey(java.lang.Integer.valueOf(stream)) then lengths.put(java.lang.Integer.valueOf(stream), java.lang.Integer.valueOf(0))

    while open && ended < streams do
      try
        val header = new scala.Array[Byte](9)
        in.readFully(header)
        val length = ((header(0) & 0xff) << 16) | ((header(1) & 0xff) << 8) | (header(2) & 0xff)
        val whole = java.util.Arrays.copyOf(header, 9 + length).nn
        in.readFully(whole, 9, length)

        Frame.decode(Array.unsafeFrozen(whole), 0)(0) match
          case Frame.Headers(stream, block, ends, _) =>
            decoder.decode(block).each: entry =>
              if entry.name == t":status" then statuses.put(java.lang.Integer.valueOf(stream), entry.value)

            if ends then finish(stream)

          case Frame.Data(stream, payload, ends) =>
            val key = java.lang.Integer.valueOf(stream)
            val before = if lengths.containsKey(key) then lengths.get(key).nn.intValue else 0
            lengths.put(key, java.lang.Integer.valueOf(before + payload.length))
            if ends then finish(stream)

          case Frame.RstStream(stream, code) =>
            extras = t"reset $stream $code" :: extras
            ended += 1

          case Frame.GoAway(_, code, _) =>
            extras = t"goaway $code" :: extras

          case _ =>
            ()

      catch
        case _: java.io.EOFException            => extras = t"closed" :: extras; open = false
        case _: java.net.SocketTimeoutException => extras = t"silent" :: extras; open = false
        case _: java.io.IOException             => extras = t"closed" :: extras; open = false

    var responses: List[Text] = Nil
    val keys = statuses.keySet.nn.iterator.nn

    while keys.hasNext do
      val stream = keys.next().nn
      val length = if lengths.containsKey(stream) then lengths.get(stream).nn.intValue else 0
      responses = t"${stream.intValue} ${statuses.get(stream).nn} $length" :: responses

    List.concat(responses.reverse, extras.reverse)

  // One connection's conversation: the opening, then `frames`, in writes of `step` bytes.
  def converse(socket: java.net.Socket, frames: List[Data], streams: Int, step: Int = megabyte)
  :   List[Text] =

    socket.setSoTimeout(15000)
    socket.setTcpNoDelay(true)
    val out = socket.getOutputStream.nn
    val bytes = Array.unsafeJvm(join(opening :: frames))
    var offset = 0

    while offset < bytes.length do
      val count = (bytes.length - offset).min(step)
      out.write(bytes, offset, count)
      out.flush()
      offset += count

    try listen(socket, streams) finally socket.close()

  def cleartext(port: Int): java.net.Socket = java.net.Socket("127.0.0.1", port)

  // A TLS connection on which HTTP/2 has been negotiated.
  def secure(port: Int): java.net.Socket =
    val socket = Tests.Caller().socket(port, t"localhost", Nil, Nil)
    val parameters = socket.getSSLParameters.nn
    parameters.setApplicationProtocols(scala.Array[String | Null]("h2"))
    socket.setSSLParameters(parameters)
    socket.startHandshake()
    socket

  // The number of exceptions which no thread caught while `action` ran, and shortly after.
  def uncaught(action: => Unit): Int =
    val count = java.util.concurrent.atomic.AtomicInteger(0)
    val before = Thread.getDefaultUncaughtExceptionHandler

    Thread.setDefaultUncaughtExceptionHandler: (thread, throwable) =>
      count.incrementAndGet()
      ()

    try
      action
      Thread.sleep(500)
      count.get()
    finally Thread.setDefaultUncaughtExceptionHandler(before)

  def client(version: java.net.http.HttpClient.Version): java.net.http.HttpClient =
    java.net.http.HttpClient.newBuilder.nn
    . sslContext(Tests.Caller().context).nn
    . version(version).nn
    . build.nn

  def fetch(client: java.net.http.HttpClient, port: Int, path: Text): (Text, Text) =
    val request = java.net.http.HttpRequest.newBuilder.nn
      . uri(java.net.URI.create(s"https://localhost:$port$path").nn).nn
      . build.nn

    val response = client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString.nn).nn
    (Universal.toString(response.version.nn).nn.tt, response.body.nn.tt)

  def upload(client: java.net.http.HttpClient, port: Int, size: Int): (Text, Text) =
    val body = java.net.http.HttpRequest.BodyPublishers.ofByteArray(Array.unsafeJvm(filled(size))).nn

    val request = java.net.http.HttpRequest.newBuilder.nn
      . uri(java.net.URI.create(s"https://localhost:$port/upload").nn).nn
      . POST(body).nn
      . build.nn

    val response = client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString.nn).nn
    (Universal.toString(response.version.nn).nn.tt, response.body.nn.tt)

  def run(): Unit =
    suite(m"Cleartext HTTP/2 on the reactor"):
      test(m"a request which opens with the HTTP/2 preface is served"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"from the reactor"))

        try converse(cleartext(reactor.port), List(get(1, t"/")), 1)
        finally reactor.stop()

      . assert(_ == List(t"1 200 16"))

      test(m"a request body which fits the inline limit is served on the lane"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(t"${request.body().memoize.length}")

        try converse(cleartext(reactor.port), List(post(1, t"/", filled(65536))), 1)
        finally reactor.stop()

      . assert(_ == List(t"1 200 5"))

      test(m"a request body above the inline limit is streamed to its handler"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(request.body().memoize.utf8)

        try converse(cleartext(reactor.port), List(post(1, t"/", filled(500000))), 1)
        finally reactor.stop()

      . assert(_ == List(t"1 200 500000"))

      test(m"a response of a megabyte arrives whole"):
        val large = text(megabyte)
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(large))

        try converse(cleartext(reactor.port), List(get(1, t"/")), 1)
        finally reactor.stop()

      . assert(_ == List(t"1 200 1048576"))

      test(m"a streamed response arrives whole"):
        val page = TextPage(List.tabulate(4000)(i => t"line-$i\n"))
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(page))

        try converse(cleartext(reactor.port), List(get(1, t"/")), 1)
        finally reactor.stop()

      . assert(_ == List(t"1 200 38890"))

      test(m"a hundred streams on one connection are each answered"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(request.target))

        val responses =
          try
            converse
              ( cleartext(reactor.port),
                List.tabulate(100) { index => get(2*index + 1, t"/stream") },
                100 )
          finally reactor.stop()

        (List.size(responses), responses.all(_.ends(t" 200 7")))

      . assert(_ == (100, true))

      test(m"a request is served whatever the sizes of the client's writes"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(request.target))

        try converse(cleartext(reactor.port), List(get(1, t"/benvolio"), get(3, t"/tybalt")), 2, 1)
        finally reactor.stop()

      . assert(_ == List(t"1 200 9", t"3 200 7"))

      test(m"HTTP/1.1 and HTTP/2 are served on one port"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"either"))

        try
          val socket = cleartext(reactor.port)
          socket.getOutputStream.nn.write(Array.unsafeJvm(ascii(t"GET / HTTP/1.1\r\nHost: x\r\n\r\n")))
          socket.shutdownOutput()
          val first = String(socket.getInputStream.nn.readAllBytes().nn, "US-ASCII").tt
          socket.close()
          (first.contains(t"200 OK"), converse(cleartext(reactor.port), List(get(1, t"/")), 1))
        finally reactor.stop()

      . assert(_ == (true, List(t"1 200 6")))

      test(m"a handler which fails is answered with the error page"):
        val reactor = Reactor(0, loops = 2):
          Http.Response(Http.Ok)(t"${java.lang.Integer.parseInt(request.target.s)}")

        try converse(cleartext(reactor.port), List(get(1, t"/"), get(3, t"12")), 2)
        finally reactor.stop()

      . assert(_ == List(t"1 500 62", t"3 200 2"))

      test(m"a malformed request is reset, and the connection carries on"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"sound"))

        val headless =
          Frame.Headers(1, Hpack.encode(List(Hpack.Entry(t":method", t"GET"))), true, true).serialize

        try converse(cleartext(reactor.port), List(headless, get(3, t"/")), 2)
        finally reactor.stop()

      . assert(_ == List(t"3 200 5", t"reset 1 1"))

      test(m"a client which leaves in the middle of a response is not an uncaught exception"):
        val large = text(4*megabyte)
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(large))

        try
          val failures = uncaught:
            List.tabulate(8)(_ + 1).each: index =>
              val socket = cleartext(reactor.port)
              socket.getOutputStream.nn.write(Array.unsafeJvm(join(List(opening, get(1, t"/")))))
              socket.getOutputStream.nn.flush()
              socket.getInputStream.nn.read()
              socket.setSoLinger(true, 0)
              socket.close()

          (failures, converse(cleartext(reactor.port), List(get(1, t"/")), 1))
        finally reactor.stop()

      . assert(_ == (0, List(t"1 200 4194304")))

      test(m"a connection is told to go away when the reactor stops"):
        val reactor = Reactor(0, loops = 2)(Http.Response(Http.Ok)(t"farewell"))
        val socket = cleartext(reactor.port)
        socket.setSoTimeout(15000)
        socket.getOutputStream.nn.write(Array.unsafeJvm(join(List(opening, get(1, t"/")))))
        socket.getOutputStream.nn.flush()
        val served = listen(socket, 1)
        reactor.stop()
        try (served, listen(socket, 1)) finally socket.close()

      . assert(_ == (List(t"1 200 8"), List(t"goaway 0", t"closed")))

    suite(m"TLS on the reactor"):
      import frontends.reactiveFrontend

      test(m"HTTP/2 is negotiated and served on a lane"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(t"${request.target} ${if Thread.currentThread.nn.isVirtual then t"virtual" else t"lane"}")

          try fetch(client(java.net.http.HttpClient.Version.HTTP_2), server.port, t"/portia")
          finally server.cancel()

      . assert(_ == (t"HTTP_2", t"/portia lane"))

      test(m"HTTP/1.1 is served to a client which does not offer HTTP/2"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(request.target)

          try fetch(client(java.net.http.HttpClient.Version.HTTP_1_1), server.port, t"/nerissa")
          finally server.cancel()

      . assert(_ == (t"HTTP_1_1", t"/nerissa"))

      test(m"several requests share one HTTP/2 connection"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(request.target)

          val shared = client(java.net.http.HttpClient.Version.HTTP_2)

          try List(t"/a", t"/b", t"/c").map { path => fetch(shared, server.port, path)(1) }
          finally server.cancel()

      . assert(_ == List(t"/a", t"/b", t"/c"))

      test(m"a large upload over HTTP/2 is streamed to its handler"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(t"${request.body().memoize.length}")

          try upload(client(java.net.http.HttpClient.Version.HTTP_2), server.port, 3*megabyte)
          finally server.cancel()

      . assert(_ == (t"HTTP_2", t"3145728"))

      test(m"a large upload over HTTP/1.1 is streamed to its handler"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(t"${request.body().memoize.length}")

          try upload(client(java.net.http.HttpClient.Version.HTTP_1_1), server.port, 3*megabyte)
          finally server.cancel()

      . assert(_ == (t"HTTP_1_1", t"3145728"))

      test(m"a large response over HTTP/2 arrives whole"):
        supervise:
          val large = text(3*megabyte)
          val server = SocketServer(0, tls = Tests.serverTls()).handle(Http.Response(Http.Ok)(large))

          try
            val result = fetch(client(java.net.http.HttpClient.Version.HTTP_2), server.port, t"/")
            (result(0), result(1).length)
          finally server.cancel()

      . assert(_ == (t"HTTP_2", 3145728))

      test(m"a handshake which arrives a byte at a time is completed"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle(Http.Response(Http.Ok)(t"slowly"))

          try
            // A relay between the client and the server which forwards the client's bytes singly.
            val relay = java.net.ServerSocket(0)

            val forwarding = Thread.ofVirtual.nn.start: () =>
              val near = relay.accept().nn
              val far = java.net.Socket("127.0.0.1", server.port)
              far.setTcpNoDelay(true)

              Thread.ofVirtual.nn.start: () =>
                try far.getInputStream.nn.transferTo(near.getOutputStream) catch case _: Exception => ()
                try near.close() catch case _: Exception => ()

              try
                var byte = near.getInputStream.nn.read()

                while byte >= 0 do
                  far.getOutputStream.nn.write(byte)
                  far.getOutputStream.nn.flush()
                  byte = near.getInputStream.nn.read()

              catch case _: Exception => ()

              try far.close() catch case _: Exception => ()

            try fetch(client(java.net.http.HttpClient.Version.HTTP_2), relay.getLocalPort, t"/")
            finally relay.close()
          finally server.cancel()

      . assert(_ == (t"HTTP_2", t"slowly"))

      test(m"a certificate is chosen by the name the client asks for"):
        supervise:
          val store = Tls.Identities(Tests.identity(21, List(t"localhost")))
          store(host"elsinore.example") = Tests.identity(22, List(t"elsinore.example"))

          val server =
            SocketServer(0, tls = Tls.keyed(store)).handle(Http.Response(Http.Ok)(t"served"))

          try
            List
              ( Tests.Caller().call(server.port, t"elsinore.example"),
                Tests.Caller().call(server.port, t"arden.example"),
                Tests.Caller().call(server.port, t"elsinore.example", List(t"TLSv1.2")) )
          finally server.cancel()

      . assert(_ == List(t"22", t"21", t"22"))

      test(m"a client which leaves in the middle of a response is not an uncaught exception"):
        supervise:
          val large = text(4*megabyte)
          val server = SocketServer(0, tls = Tests.serverTls()).handle(Http.Response(Http.Ok)(large))

          try
            val failures = uncaught:
              List.tabulate(8)(_ + 1).each: index =>
                val socket = secure(server.port)
                socket.getOutputStream.nn.write(Array.unsafeJvm(join(List(opening, get(1, t"/")))))
                socket.getOutputStream.nn.flush()
                socket.getInputStream.nn.read()
                socket.setSoLinger(true, 0)
                socket.close()

            (failures, converse(secure(server.port), List(get(1, t"/")), 1))
          finally server.cancel()

      . assert(_ == (0, List(t"1 200 4194304")))

    suite(m"HTTP/2 on a connection's own thread"):
      test(m"a cleartext request which opens with the HTTP/2 preface is served"):
        supervise:
          val server = SocketServer(0).handle(Http.Response(Http.Ok)(request.target))

          try converse(cleartext(server.port), List(get(1, t"/hermia"), get(3, t"/helena")), 2)
          finally server.cancel()

      . assert(_ == List(t"1 200 7", t"3 200 7"))

      test(m"a header block continued over several frames is decoded whole"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(request.target)

          val block = Hpack.encode(fields(t"GET", t"/lysander"))

          val frames =
            List
              ( Frame.Headers(1, block.segment(Prim till 4.z), true, endHeaders = false).serialize,
                Frame.Continuation(1, block.segment(4.z till block.length.z), true).serialize )

          try converse(secure(server.port), frames, 1) finally server.cancel()

      . assert(_ == List(t"1 200 9"))

      test(m"a handler which fails is answered with the error page"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(t"${java.lang.Integer.parseInt(request.target.s)}")

          try converse(secure(server.port), List(get(1, t"/"), get(3, t"12")), 2)
          finally server.cancel()

      . assert(_ == List(t"1 500 62", t"3 200 2"))

      test(m"a thousand requests on one connection are each answered"):
        supervise:
          val server = SocketServer(0, tls = Tests.serverTls()).handle:
            Http.Response(Http.Ok)(request.target)

          val responses =
            try
              converse
                ( secure(server.port),
                  List.tabulate(1000) { index => get(2*index + 1, t"/demetrius") },
                  1000 )
            finally server.cancel()

          (List.size(responses), responses.all(_.ends(t" 200 10")))

      . assert(_ == (1000, true))

      test(m"a client which leaves in the middle of a response is not an uncaught exception"):
        supervise:
          val large = text(4*megabyte)
          val server = SocketServer(0, tls = Tests.serverTls()).handle(Http.Response(Http.Ok)(large))

          try
            val failures = uncaught:
              List.tabulate(8)(_ + 1).each: index =>
                val socket = secure(server.port)
                socket.getOutputStream.nn.write(Array.unsafeJvm(join(List(opening, get(1, t"/")))))
                socket.getOutputStream.nn.flush()
                socket.getInputStream.nn.read()
                socket.setSoLinger(true, 0)
                socket.close()

            (failures, converse(secure(server.port), List(get(1, t"/")), 1))
          finally server.cancel()

      . assert(_ == (0, List(t"1 200 4194304")))
