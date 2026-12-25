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

import scala.math


import soundness.*


import errorDiagnostics.stackTracesDiagnostics
import logging.silentLogging
import strategies.throwUnsafely
import codepages.utf8Codepage

case class Address(house: Int, street: Text, city: Text, country: Text)
case class Person(name: Text, address: Address)

object Tests extends Suite("http", m"Telekinesis tests"):
  def run(): Unit =
    import httpBackends.javaNetHttp
    import internetAccess.online

    // The given is the one `soundness` exports, as a program has it (#2765): reached through a
    // forwarder which had lost its capture set, no session on a URL could be opened.
    suite(m"URL sessions under capture checking"):
      val request = Http.Request(Http.Get, 1.1, t"example.com".as[Host], t"/", Nil,
          Stream.Source[Data, {}](Http.emptyBody()))

      test(m"A status read within a URL's session compiles"):
        demilitarize:
          import socketBackends.javaBaseSockets
          import soundness.httpUrlSessional
          def page() = url"https://example.com".session: session ?=>
            session.fetch(request).status
        . map(_.message)
      . assert(_ == Nil)

      test(m"A response cannot leave a URL's session"):
        demilitarize:
          import soundness.httpUrlSessional
          def page() = url"https://example.com".session: session ?=>
            session.fetch(request)
      . assert(!_.nil)

    suite(m"Session short forms"):

      // A session which keeps what the last request it was asked to send said, and answers
      // `200`. The request itself is not kept: it may capture its body.
      case class Sent
        ( method: Http.Method, host: Text, target: Text, headers: List[Http.Header], body: Text )

      class Recording() extends Http.Session:
        var last: Optional[Sent] = Unset

        update def fetch(request: Http.Request^)(using Tactic[Connect.Error])
        :   Http.Response^{this, request, scala.caps.any} =

          last =
            Sent
              ( request.method,
                request.host.show,
                request.target,
                request.textHeaders,
                request.body().memoize.utf8 )

          Http.Response(Http.Ok)(t"")

      def sent(session: Recording): Sent = session.last.or(panic(m"no request was sent"))

      test(m"A session fetches a URL with a GET request to its target"):
        val session = Recording()
        session.fetch(url"https://example.com/dagger?hand=left")
        (sent(session).method, sent(session).host, sent(session).target)
      . assert(_ == (Http.Get, t"example.com", t"/dagger?hand=left"))

      test(m"A session fetches a URL with another method"):
        val session = Recording()
        session.fetch(url"https://example.com/dagger", Http.Head)
        sent(session).method
      . assert(_ == Http.Head)

      test(m"A session fetches a URL with headers"):
        val session = Recording()
        val accept = Http.Header(t"accept", t"text/plain")
        session.fetch(url"https://example.com/dagger", headers = List(accept))
        sent(session).headers
      . assert(_ == List(Http.Header(t"accept", t"text/plain")))

      test(m"A session submits a payload to a URL with a POST request"):
        val session = Recording()
        session.submit(url"https://example.com/dagger", t"Is this a dagger?")
        (sent(session).method, sent(session).target, sent(session).body)
      . assert(_ == (Http.Post, t"/dagger", t"Is this a dagger?"))

      test(m"A submission's content type is its payload's"):
        val session = Recording()
        session.submit(url"https://example.com/dagger", t"Is this a dagger?")
        sent(session).headers.map(_.key)
      . assert(_ == List(t"content-type"))

      test(m"A session submits a payload with another method"):
        val session = Recording()
        session.submit(url"https://example.com/dagger", t"Is this a dagger?", Http.Put)
        sent(session).method
      . assert(_ == Http.Put)

      test(m"A request is still fetched as it was"):
        val session = Recording()
        val request = Http.Request(Http.Get, 1.1, t"example.com".as[Host], t"/", Nil,
            Stream.Source[Data, {}](Http.emptyBody()))
        session.fetch(request)
        sent(session).target
      . assert(_ == t"/")

      test(m"A URL fetched within a URL's session compiles"):
        demilitarize:
          import socketBackends.javaBaseSockets
          import soundness.httpUrlSessional
          def page() = url"https://example.com".session: session ?=>
            session.fetch(url"https://example.com/dagger").status
        . map(_.message)
      . assert(_ == Nil)

      test(m"A payload submitted within a URL's session compiles"):
        demilitarize:
          import socketBackends.javaBaseSockets
          import soundness.httpUrlSessional
          def page() = url"https://example.com".session: session ?=>
            session.submit(url"https://example.com/dagger", t"Is this a dagger?").status
        . map(_.message)
      . assert(_ == Nil)

      test(m"A response to a fetched URL cannot leave the session"):
        demilitarize:
          import soundness.httpUrlSessional
          def page() = url"https://example.com".session: session ?=>
            session.fetch(url"https://example.com/dagger")
      . assert(!_.nil)

    suite(m"Response construction tests"):
      test(m"Create HTTP response with status and content type"):
        Http.Response(Http.Ok, contentType = media"application/json")(t"hello")

      . assert()

      test(m"Read the content length of a response by name"):
        val response = Http.Response(Http.Ok, contentLength = Memory(5))(t"hello")
        response.headers.contentLength.map(_.long)
      . assert(_ == List(5L))

      test(m"Create HTTP response with status only"):
        Http.Response(Http.Found)

      . assert()

      test(m"Create HTTP response with content type only"):
        Http.Response(contentType = media"image/jpeg")

      . assert()

    suite(m"Response construction tests"):
      test(m"Construct a Query"):
        inline given key: ("key" is Parametric to Text) = !!
        inline given param: ("param" is Parametric to Int) = !!
        Query.make(key = t"hello world", param = 24).show

      . assert(_ == t"key=hello+world&param=24")

      case class Person(name: Text, age: Int)
      case class Couple(first: Person, second: Person)

      test(m"Construct a Query by generic derivation"):
        Person(t"Juliet", 13).query.show

      . assert(_ == t"name=Juliet&age=13")

      test(m"Construct a Query by partial generic derivation"):
        // This import seems to be required
        import queryParameters.arbitraryQueryParameter
        Query.make(person = Person(t"Hamlet", 30)).show

      . assert(_ == t"person.name=Hamlet&person.age=30")

      test(m"Construct a Query by nested generic derivation"):
        Couple(Person(t"Romeo", 16), Person(t"Juliet", 13)).query.show

      . assert(_ == t"first.name=Romeo&first.age=16&second.name=Juliet&second.age=13")

      val query = Query(List(t"first.name"  -> t"Romeo",
                             t"first.age"   -> t"16",
                             t"second.name" -> t"Juliet",
                             t"second.age"  -> t"13"))

      // Disabled pending a fix for the `?1` capture-inference leak in legerdemain's Query
      // product decoder: under honest codec capabilities, `summon[T is Decodable in Query]`
      // for a product type (and the `Dynamic` `selectDynamic` dereference below it) leaks
      // `caps.any` into the result inference variable during the inline given's reduction.
      // The `dictcaps` compiler fix resolves the dictionary form but not this inference-
      // variable form; `query.second` is additionally semantically broken (issue #1500,
      // maps `second` to `Person` yet asserts equality with a `Query`). To revisit.
      // inline given second: ("second" is Parametric to Person) = !!
      // test(m"Dereference a query")(query.second)
      // . assert(_ == Query(List(t"name" -> t"Juliet", t"age"  -> t"13")))
      //
      // test(m"Decode a query"):
      //   summon[Couple is Decodable in Query].decoded(query)
      // . assert(_ == Couple(Person(t"Romeo", 16), Person(t"Juliet", 13)))


    suite(m"Response parsing"):
      def chunks(text: Text, size: Int): Chain[Data] =
        val data: Data = text.in[Data]
        def go(offset: Int): Chain[Data] =
          if offset >= data.length then Chain() else
            val end = math.min(offset + size, data.length)
            data.segment((offset).z till (end).z) #:: go(end)
        go(0)

      def bodyText(response: Http.Response^): Text =
        response.body.stream.memoize.utf8

      val blockSizes = List(1, 2, 3, 7, 13, 4096)

      // A response reads its body from the input it was parsed from, or the connection it
      // arrived on, so it is a capability and not a value which could outlive either (#2902).
      test(m"A parsed response cannot be kept as a pure value"):
        demilitarize:
          def kept(input: Chain[Data])(using Tactic[Http.Response.Error]): Http.Response =
            Http.Response.parse(input)
        . map(_.message)
      . assert(!_.nil)

      test(m"A parsed response is read as a capability"):
        demilitarize:
          def status(input: Chain[Data])(using Tactic[Http.Response.Error]): Http.Status =
            Http.Response.parse(input).status
        . map(_.message)
      . assert(_ == Nil)

      test(m"A backend's response cannot be kept as a pure value"):
        demilitarize:
          def kept(backend: Http.Backend, body: Stream.Source[Data])
            ( using Tactic[Connect.Error] )
          :   Http.Response =

            backend.request(t"http://example.com/", Http.Get, Nil, body)
        . map(_.message)
      . assert(!_.nil)

      test(m"A backend's response is read as a capability"):
        demilitarize:
          def status(backend: Http.Backend, body: Stream.Source[Data])
            ( using Tactic[Connect.Error] )
          :   Http.Status =

            backend.request(t"http://example.com/", Http.Get, Nil, body).status
        . map(_.message)
      . assert(_ == Nil)

      suite(m"Status line"):
        val fixture = t"HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nbody"
        for blockSize <- blockSizes do
          test(m"Parse 200 OK at block size $blockSize"):
            Http.Response.parse(chunks(fixture, blockSize)).status

          . assert(_ == Http.Ok)

          test(m"Parse HTTP/1.1 version at block size $blockSize"):
            Http.Response.parse(chunks(fixture, blockSize)).version

          . assert(_.coincides(1.1))

          test(m"Parse body at block size $blockSize"):
            bodyText(Http.Response.parse(chunks(fixture, blockSize)))

          . assert(_ == t"body")

        for status <- List(Http.Continue, Http.Ok, Http.NoContent, Http.MovedPermanently,
                           Http.NotModified, Http.BadRequest, Http.NotFound,
                           Http.InternalServerError, Http.ServiceUnavailable) do
          test(m"Parse status code ${status.code}"):
            val fixture = t"HTTP/1.1 ${status.code} ${status.description}\r\n\r\n"
            Http.Response.parse(chunks(fixture, 4096)).status

          . assert(_ == status)

        test(m"Parse HTTP/1.0 version"):
          val fixture = t"HTTP/1.0 200 OK\r\n\r\n"
          Http.Response.parse(chunks(fixture, 4096)).version

        . assert(_.coincides(1.0))

        test(m"Parse status with long reason phrase"):
          val fixture = t"HTTP/1.1 503 Service Temporarily Unavailable, please try again later\r\n\r\n"
          Http.Response.parse(chunks(fixture, 4096)).status

        . assert(_ == Http.ServiceUnavailable)

      suite(m"Headers"):
        for blockSize <- blockSizes do
          test(m"Zero headers at block size $blockSize"):
            val fixture = t"HTTP/1.1 200 OK\r\n\r\nbody"
            Http.Response.parse(chunks(fixture, blockSize)).textHeaders

          . assert(_ == Nil)

          test(m"Single header at block size $blockSize"):
            val fixture = t"HTTP/1.1 200 OK\r\nX-Act: Hal\r\n\r\nbody"
            Http.Response.parse(chunks(fixture, blockSize)).textHeaders

          . assert(_ == List(Http.Header(t"X-Act", t"Hal")))

          test(m"Multiple headers at block size $blockSize"):
            val fixture =
              t"HTTP/1.1 200 OK\r\nX-Act: a\r\nX-Cue: b\r\nX-Bow: c\r\n\r\nbody"
            Http.Response.parse(chunks(fixture, blockSize)).textHeaders

          . assert(_ == List(Http.Header(t"X-Act", t"a"),
                             Http.Header(t"X-Cue", t"b"),
                             Http.Header(t"X-Bow", t"c")))

          test(m"Header value with leading whitespace at block size $blockSize"):
            val fixture = t"HTTP/1.1 200 OK\r\nX-Act:    spacey\r\n\r\n"
            Http.Response.parse(chunks(fixture, blockSize)).textHeaders

          . assert(_ == List(Http.Header(t"X-Act", t"spacey")))

          test(m"Header value with leading tab at block size $blockSize"):
            val fixture = t"HTTP/1.1 200 OK\r\nX-Act:\tspacey\r\n\r\n"
            Http.Response.parse(chunks(fixture, blockSize)).textHeaders

          . assert(_ == List(Http.Header(t"X-Act", t"spacey")))

        test(m"Header with hyphenated mixed-case name"):
          val fixture = t"HTTP/1.1 200 OK\r\nContent-Type: text/html\r\n\r\n"
          Http.Response.parse(chunks(fixture, 4096)).textHeaders

        . assert(_ == List(Http.Header(t"Content-Type", t"text/html")))

        test(m"Long header value"):
          val long = t"a"*500
          val fixture = t"HTTP/1.1 200 OK\r\nX-Long: $long\r\n\r\n"
          Http.Response.parse(chunks(fixture, 4096)).textHeaders.head.let(_.value)

        . assert(_ == t"a"*500)

        test(m"Duplicate header keys preserved"):
          val fixture = t"HTTP/1.1 200 OK\r\nX-Same: a\r\nX-Same: b\r\n\r\n"
          Http.Response.parse(chunks(fixture, 4096)).textHeaders

        . assert(_ == List(Http.Header(t"X-Same", t"a"), Http.Header(t"X-Same", t"b")))

      suite(m"Body"):
        for blockSize <- blockSizes do
          test(m"Empty body at block size $blockSize"):
            val fixture = t"HTTP/1.1 204 No Content\r\nContent-Length: 0\r\n\r\n"
            bodyText(Http.Response.parse(chunks(fixture, blockSize)))

          . assert(_ == t"")

          test(m"Multi-byte body at block size $blockSize"):
            val fixture = t"HTTP/1.1 200 OK\r\n\r\nHello, world!"
            bodyText(Http.Response.parse(chunks(fixture, blockSize)))

          . assert(_ == t"Hello, world!")

          test(m"Body containing CRLF at block size $blockSize"):
            val fixture = t"HTTP/1.1 200 OK\r\n\r\nline1\r\nline2\r\n"
            bodyText(Http.Response.parse(chunks(fixture, blockSize)))

          . assert(_ == t"line1\r\nline2\r\n")

          test(m"Long body at block size $blockSize"):
            val payload = (0 until 1000).map(i => (i%10).show).reduce(_ + _)
            val fixture = t"HTTP/1.1 200 OK\r\n\r\n$payload"
            bodyText(Http.Response.parse(chunks(fixture, blockSize)))

          . assert(_.size == 1000)

      suite(m"Malformed input"):
        test(m"Wrong protocol prefix raises Expectation"):
          capture[Http.Response.Error]:
            Http.Response.parse(chunks(t"XTTP/1.1 200 OK\r\n\r\n", 4096))
            ()
          . reason

        . assert:
          case Http.Response.Error.Reason.Expectation('H', 'X') => true
          case _                                              => false

        test(m"Non-digit in status code raises Status"):
          capture[Http.Response.Error]:
            Http.Response.parse(chunks(t"HTTP/1.1 2X0 OK\r\n\r\n", 4096))
            ()
          . reason

        . assert:
          case Http.Response.Error.Reason.Status(_) => true
          case _                                  => false

        test(m"Status code first digit out of range raises Status"):
          capture[Http.Response.Error]:
            Http.Response.parse(chunks(t"HTTP/1.1 700 Weird\r\n\r\n", 4096))
            ()
          . reason

        . assert:
          case Http.Response.Error.Reason.Status(_) => true
          case _                                  => false

      suite(m"Keep-alive boundary"):
        // Simulates a kept-alive connection: the server sends a complete
        // bodiless response and then nothing until the next request. Parsing
        // the head must not read past its final CRLF — the pull for a further
        // chunk would deadlock on a real socket (issue #1301). The second
        // chunk here stands in for a later response that must stay unread.
        test(m"Bodiless response head does not read past the final CRLF"):
          class Live() extends Iterator[Data]:
            var pulls: Int = 0
            update def advance(): Boolean = { pulls += 1; true }

            def current: Data =
              if pulls == 1 then t"HTTP/1.1 204 No Content\r\nServer: test\r\n\r\n".in[Data]
              else t"HTTP/1.1 200 OK\r\n\r\n".in[Data]

          val live = Live()
          val head = Http.Response.parseHead(Cursor(live))
          (head.status, live.pulls)
        . assert(_ == (Http.NoContent, 1))

      aspirationally:
        test(m"Fetch a URL"):
          url"https://httpbin.org/post"
          . submit(Http.Post, contentEncoding = enc"UTF-8", accept = media"application/json")
          . apply(t"Hello world")
          . status

        . assert()

        test(m"Fetch another URL without header names"):
          url"https://httpbin.org/post".submit(Http.Post, enc"UTF-8", accept = media"application/json")
            ( t"Hello world" )
          . status

        . assert()

        test(m"Fetch another URL with just a method"):
          url"https://httpbin.org/put".submit(Http.Put)
            ( t"Hello world" )
          . status

        . assert()

        test(m"Fetch another URL with defaults"):
          url"https://httpbin.org/post".submit()(t"Hello world").status

        . assert()

    suite(m"Request parsing"):
      def chunks(text: Text, size: Int): Chain[Data] =
        val data: Data = text.in[Data]
        def go(offset: Int): Chain[Data] =
          if offset >= data.length then Chain() else
            val end = math.min(offset + size, data.length)
            data.segment((offset).z till (end).z) #:: go(end)
        go(0)

      def bodyText(request: Http.Request^): Text = request.body().memoize.utf8

      val blockSizes = List(1, 2, 3, 7, 13, 4096)
      val fixture = t"GET /path?q=1 HTTP/1.1\r\nHost: example.com\r\nX-Act: Hal\r\n\r\nbody"

      for blockSize <- blockSizes do
        test(m"Parse method at block size $blockSize"):
          Http.Request.parse(chunks(fixture, blockSize)).method

        . assert(_ == Http.Get)

        test(m"Parse target at block size $blockSize"):
          Http.Request.parse(chunks(fixture, blockSize)).target

        . assert(_ == t"/path?q=1")

        test(m"Parse version at block size $blockSize"):
          Http.Request.parse(chunks(fixture, blockSize)).version

        . assert(_.coincides(1.1))

        test(m"Parse host at block size $blockSize"):
          Http.Request.parse(chunks(fixture, blockSize)).host.show

        . assert(_ == t"example.com")

        test(m"Parse headers at block size $blockSize"):
          Http.Request.parse(chunks(fixture, blockSize)).textHeaders

        . assert(_ == List(Http.Header(t"Host", t"example.com"), Http.Header(t"X-Act", t"Hal")))

        test(m"Parse body at block size $blockSize"):
          bodyText(Http.Request.parse(chunks(fixture, blockSize)))

        . assert(_ == t"body")

      val methods: List[Http.Method] =
        List(Http.Get, Http.Head, Http.Post, Http.Put, Http.Delete, Http.Patch, Http.Options,
            Http.Trace, Http.Connect)

      for method <- methods do
        test(m"Parse method ${method.show}"):
          val fixture = t"${method.show} / HTTP/1.1\r\nHost: example.com\r\n\r\n"
          Http.Request.parse(chunks(fixture, 4096)).method

        . assert(_ == method)

      test(m"Read payload flag through erased Http.Method type"):
        val method: Http.Method = Http.Post
        method.payload

      . assert(_ == true)

      test(m"Read payload flag for a bodyless method through erased type"):
        val method: Http.Method = Http.Get
        method.payload

      . assert(_ == false)

      test(m"Payload flag is available at the type level"):
        valueOf[Http.Post.Payload]

      . assert(_ == true)

      test(m"Parse HTTP/1.0 version"):
        val fixture = t"GET / HTTP/1.0\r\nHost: example.com\r\n\r\n"
        Http.Request.parse(chunks(fixture, 4096)).version

      . assert(_.coincides(1.0))

      test(m"Host header with port has the port stripped"):
        val fixture = t"GET / HTTP/1.1\r\nHost: example.com:8080\r\n\r\n"
        Http.Request.parse(chunks(fixture, 4096)).host.show

      . assert(_ == t"example.com")

      test(m"Missing Host header raises Host reason"):
        capture[Http.Request.Error]:
          // bound so the fresh Request does not escape the capture block as its result
          val request = Http.Request.parse(chunks(t"GET / HTTP/1.1\r\n\r\n", 4096))
          ()
        . reason

      . assert:
        case Http.Request.Error.Reason.Host(_) => true
        case _                               => false

      for blockSize <- blockSizes do
        test(m"fixedBody reads exactly N bytes at block size $blockSize"):
          val cursor = Cursor(chunks(t"hello world", blockSize).to[Chain])
          // [pump-overlap] body stream consumes cursor in test
          scala.caps.unsafe.unsafeAssumeSeparate:
            Http.Request.fixedBody(cursor, 5).memoize.utf8

        . assert(_ == t"hello")

        test(m"fixedBody leaves the cursor after the body at block size $blockSize"):
          val cursor = Cursor(chunks(t"hello world", blockSize).to[Chain])
          // [pump-overlap] body stream consumes cursor, cursor read after
          scala.caps.unsafe.unsafeAssumeSeparate:
            Http.Request.fixedBody(cursor, 5).memoize
          // [pump-overlap] cursor read again after body consumed it
          scala.caps.unsafe.unsafeAssumeSeparate:
            cursor.remainder.strict.read[Data].utf8

        . assert(_ == t" world")

        test(m"chunkedBody decodes chunks at block size $blockSize"):
          val fixture = t"5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n"
          val cursor = Cursor(chunks(fixture, blockSize).to[Chain])
          // [pump-overlap] chunked body consumes cursor in test
          scala.caps.unsafe.unsafeAssumeSeparate:
            Http.Request.chunkedBody(cursor).memoize.utf8

        . assert(_ == t"hello world")

        test(m"chunkedBody leaves the cursor after the body at block size $blockSize"):
          val fixture = t"3\r\nabc\r\n0\r\n\r\nNEXT"
          val cursor = Cursor(chunks(fixture, blockSize).to[Chain])
          // [pump-overlap] chunked body consumes cursor, cursor read after
          scala.caps.unsafe.unsafeAssumeSeparate:
            Http.Request.chunkedBody(cursor).memoize
          // [pump-overlap] cursor read again after body consumed it
          scala.caps.unsafe.unsafeAssumeSeparate:
            cursor.remainder.strict.read[Data].utf8

        . assert(_ == t"NEXT")

    suite(m"Response serialization"):
      def chunks(text: Text, size: Int): Chain[Data] =
        val data: Data = text.in[Data]
        def go(offset: Int): Chain[Data] =
          if offset >= data.length then Chain() else
            val end = math.min(offset + size, data.length)
            data.segment((offset).z till (end).z) #:: go(end)
        go(0)

      def bodyText(response: Http.Response^): Text = response.body.stream.memoize.utf8

      def wire(response: Http.Response, includeBody: Boolean = true): Text =
        Http.Response.serialize(response, includeBody).memoize.utf8

      val blockSizes = List(1, 2, 3, 7, 13, 4096)

      test(m"Status line carries code and reason phrase"):
        wire(Http.Response(Http.NotFound)()).cut(t"\r\n").head

      . assert(_ == t"HTTP/1.1 404 Not Found")

      for blockSize <- blockSizes do
        test(m"Round-trip a fixed body at block size $blockSize"):
          val response = Http.Response(Http.Ok)(t"hello world")
          val parsed = Http.Response.parse(chunks(wire(response), blockSize))
          (parsed.status, bodyText(parsed))

        . assert(_ == (Http.Ok, t"hello world"))

      test(m"Fixed body sets a correct Content-Length"):
        wire(Http.Response(Http.Ok)(t"hello")).contains(t"content-length: 5")

      . assert(_ == true)

      test(m"Empty body sets Content-Length 0"):
        wire(Http.Response(Http.NoContent)()).contains(t"content-length: 0")

      . assert(_ == true)

      test(m"Streaming body is framed with chunked transfer-encoding"):
        val body = Http.Body.Flowing:
          new Stream.Source[Data]:
            def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
              Stream(Chain(t"Hello".in[Data], t"World".in[Data]))
        wire(Http.Response(Http.Ok)(body))

      . assert: text =>
          text.contains(t"transfer-encoding: chunked")
          && text.contains(t"5\r\nHello\r\n")
          && text.contains(t"5\r\nWorld\r\n")
          && text.ends(t"0\r\n\r\n")

      test(m"Streaming body skips zero-length blocks"):
        val body = Http.Body.Flowing:
          new Stream.Source[Data]:
            def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
              Stream(Chain(t"ab".in[Data], t"".in[Data], t"cd".in[Data]))
        wire(Http.Response(Http.Ok)(body))

      . assert(_.contains(t"2\r\nab\r\n2\r\ncd\r\n"))

      // A `Servable` for `Text` sets `content-type` itself, so naming it at the call site would
      // once have sent the field twice. A singleton field must not repeat; a list-based field or
      // `Set-Cookie` may, and must therefore survive the same merge.
      test(m"A singleton header named at the call site overrides the Servable's"):
        val response = Http.Response(Http.Ok, contentType = media"text/plain")(t"hello")
        response.textHeaders.count(_.key.lower == t"content-type")

      . assert(_ == 1)

      test(m"The overriding singleton keeps the call site's value"):
        val response = Http.Response(Http.Ok, contentType = media"text/plain")(t"hello")
        wire(response).contains(t"content-type: text/plain")

      . assert(_ == true)

      test(m"A Servable's header survives when the call site names no such field"):
        wire(Http.Response(Http.Ok)(t"hello")).contains(t"content-type: text/plain")

      . assert(_ == true)

      test(m"Set-Cookie is repeatable, so both values are kept"):
        val served = Http.Response(Http.Ok, setCookie = t"a=1")(t"hello") + Cookie.Value(t"b", t"2")
        served.textHeaders.count(_.key.lower == t"set-cookie")

      . assert(_ == 2)

      test(m"A repeatable field is not treated as a singleton"):
        (Http.Header.repeatable(t"set-cookie"), Http.Header.repeatable(t"vary"))

      . assert(_ == (true, true))

      test(m"Field names are matched case-insensitively"):
        (Http.Header.repeatable(t"Set-Cookie"), Http.Header.repeatable(t"Content-Type"))

      . assert(_ == (true, false))

      test(m"An unknown field is treated as a singleton"):
        Http.Header.repeatable(t"x-soundness-unknown")

      . assert(_ == false)

      test(m"HEAD response omits the body but keeps headers"):
        val response = Http.Response(Http.Ok)(t"hello")
        val text = wire(response, includeBody = false)
        text.ends(t"\r\n\r\n") && !text.contains(t"hello") && text.contains(t"content-length: 5")

      . assert(_ == true)

    // The native TCP backend, driven against a loopback JDK server: requests
    // travel over a real socket through telekinesis's own wire codec, with no
    // `java.net.http` involvement on the client side.
    suite(m"Native TCP backend"):
      import java.net.InetSocketAddress
      import com.sun.net.httpserver as csnh

      val server = csnh.HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0).nn

      server.createContext("/fixed", { exchange =>
        val data = "Hello, native!".getBytes("UTF-8").nn
        exchange.nn.getResponseHeaders.nn.set("Content-Type", "text/plain")
        exchange.nn.sendResponseHeaders(200, data.length)
        exchange.nn.getResponseBody.nn.write(data)
        exchange.nn.close() })

      server.createContext("/chunked", { exchange =>
        exchange.nn.sendResponseHeaders(200, 0)
        val out = exchange.nn.getResponseBody.nn
        out.write("Hello".getBytes("UTF-8").nn)
        out.flush()
        out.write("World".getBytes("UTF-8").nn)
        exchange.nn.close() })

      server.createContext("/echo", { exchange =>
        val body = exchange.nn.getRequestBody.nn.readAllBytes.nn
        exchange.nn.sendResponseHeaders(200, body.length)
        exchange.nn.getResponseBody.nn.write(body)
        exchange.nn.close() })

      // Answers with the client's ephemeral port: two requests over a reused
      // (kept-alive) connection see the same value.
      server.createContext("/port", { exchange =>
        val data = exchange.nn.getRemoteAddress.nn.getPort.tt.s.getBytes("UTF-8").nn
        exchange.nn.sendResponseHeaders(200, data.length)
        exchange.nn.getResponseBody.nn.write(data)
        exchange.nn.close() })

      server.start()
      val port: Int = server.getAddress.nn.getPort

      import socketBackends.javaBaseSockets

      // `check`s, not assertions: the server is a plain JDK object the capture checker does
      // not track, stopped when this block exits, so a runner must not defer these past it.
      val backend: Http.Backend = httpBackends.soundnessHttp

      def fetchNative(target: Text, method: Http.Method = Http.Get, body: Text = t"")
      :   Http.Response^ =

        backend.request
          ( t"http://127.0.0.1:$port$target",
            method,
            Nil,
            new Stream.Source[Data]:
              def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                if body == t"" then Http.emptyBody() else body.in[Data].stream )

      test(m"Fetch a fixed-length response over a raw TCP socket"):
        val response = fetchNative(t"/fixed")
        (response.status, response.body.stream.memoize.utf8)

      . check(_ == (Http.Ok, t"Hello, native!"))

      test(m"Fetch a chunked response over a raw TCP socket"):
        fetchNative(t"/chunked").body.stream.memoize.utf8

      . check(_ == t"HelloWorld")

      test(m"An error status is conveyed"):
        fetchNative(t"/missing").status

      . check(_ == Http.NotFound)

      test(m"A response to HEAD has no body"):
        fetchNative(t"/fixed", Http.Head).body.ordinal

      . check(_ == Http.Body.Empty.ordinal)

      test(m"A request body is transmitted"):
        fetchNative(t"/echo", Http.Post, t"ping-pong").body.stream.memoize.utf8

      . check(_ == t"ping-pong")

      test(m"Sequential requests reuse a kept-alive connection"):
        val first = fetchNative(t"/port").body.stream.memoize.utf8
        val second = fetchNative(t"/port").body.stream.memoize.utf8
        first == second

      . check(_ == true)

      test(m"A session pins one connection across its fetches"):
        val target = t"http://127.0.0.1:$port".as[HttpUrl]

        target.session: session ?=>
          val request = Http.Request(Http.Get, 1.1, t"127.0.0.1".as[Host], t"/port", Nil,
              new Stream.Source[Data]:
                def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                  Http.emptyBody())

          val first = session.fetch(request).body.stream.memoize.utf8
          val second = session.fetch(request).body.stream.memoize.utf8
          first == second

      . check(_ == true)

      // A session survives an unconsumed streaming response: the next fetch
      // drains the previous body's remainder to reach the response boundary.
      test(m"An unconsumed response does not derail the next fetch"):
        val target = t"http://127.0.0.1:$port".as[HttpUrl]

        target.session: session ?=>
          val request = Http.Request(Http.Get, 1.1, t"127.0.0.1".as[Host], t"/fixed", Nil,
              new Stream.Source[Data]:
                def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                  Http.emptyBody())

          session.fetch(request) // never consumed
          session.fetch(request).body.stream.memoize.utf8

      . check(_ == t"Hello, native!")

      server.stop(0)

    // The `https` path of the native backend: ALPN negotiation during the TLS
    // handshake selects the HTTP/2 or HTTP/1.1 driver over the same socket.
    suite(m"Native TLS backend"):
      import java.net.InetSocketAddress
      import com.sun.net.httpserver as csnh

      // A throwaway self-signed certificate for `localhost`, over a key generated here.
      import cloaks.heapCloak, providers.javaBaseProvider, chronometries.unixChronometry

      val serverTls: Tls =
        val key = PrivateKey.generate[Ecdsa[256]]()
        val period = Instant(1_700_000_000_000L) ~ Instant(4_000_000_000_000L)
        val subject = Distinguished(commonName = t"localhost")

        val certificate =
          Certificate.selfSigned(subject, key, period, BigInt(1), alternatives = List(t"localhost"))

        Tls.keyed(Tls.Identity.certified(key, List(certificate)))

      val serverContext = serverTls.context.or(javax.net.ssl.SSLContext.getDefault.nn)

      // A client that trusts any certificate, so the self-signed one is accepted.
      val trustManager = new javax.net.ssl.X509TrustManager:
        type Certs = scala.Array[java.security.cert.X509Certificate | Null] | Null
        def getAcceptedIssuers: Certs = scala.Array.empty[java.security.cert.X509Certificate | Null]
        def checkClientTrusted(chain: Certs, kind: String | Null): Unit = ()
        def checkServerTrusted(chain: Certs, kind: String | Null): Unit = ()

      val clientContext = javax.net.ssl.SSLContext.getInstance("TLS").nn
      clientContext.init(null, scala.Array(trustManager), java.security.SecureRandom())

      given Tls = Tls(clientContext, verify = false)

      import socketBackends.javaBaseSockets

      val backend: Http.Backend = httpBackends.soundnessHttp

      test(m"An ALPN-less server falls back to HTTP/1.1 over TLS"):
        val server = csnh.HttpsServer.create(InetSocketAddress("127.0.0.1", 0), 0).nn
        server.setHttpsConfigurator(csnh.HttpsConfigurator(serverContext))

        server.createContext("/tls", { exchange =>
          val data = "secure-native".getBytes("UTF-8").nn
          exchange.nn.sendResponseHeaders(200, data.length)
          exchange.nn.getResponseBody.nn.write(data)
          exchange.nn.close() })

        server.start()
        val port = server.getAddress.nn.getPort

        val response =
          backend.request(t"https://localhost:$port/tls", Http.Get, Nil,
            new Stream.Source[Data]:
              def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                Http.emptyBody())

        server.stop(0)
        (response.status, response.body.stream.memoize.utf8)

      . assert(_ == (Http.Ok, t"secure-native"))

      import Http2.Frame

      // A minimal frame-level HTTP/2 server for a single TLS connection, with
      // ALPN pinned to `h2`: exchange SETTINGS, then answer each request
      // HEADERS with a 200 and a DATA frame.
      def h2Server(): javax.net.ssl.SSLServerSocket =
        val serverSocket =
          Universal.cast[javax.net.ssl.SSLServerSocket]:
            serverContext.getServerSocketFactory.nn.createServerSocket(0).nn

        val params = serverSocket.getSSLParameters.nn
        params.setApplicationProtocols(scala.Array[String | Null]("h2"))
        serverSocket.setSSLParameters(params)
        serverSocket.setSoTimeout(10000)

        java.lang.Thread.ofVirtual().nn.start({ () =>
          try
            val socket = serverSocket.accept().nn
            val in = socket.getInputStream.nn
            val out = socket.getOutputStream.nn

            def write(frame: Frame): Unit =
              out.write(Array.unsafeJvm(frame.serialize))
              out.flush()

            write(Frame.Settings(Nil, ack = false))
            in.readNBytes(24) // the client connection preface

            unsafely:
              val source = summon[(java.io.InputStream is Streamable by Data over Credit)^].stream(in)
              val reader = Http2.FrameReader(source)
              val hpack = Hpack()
              var continue = true

              while continue do (reader.next(): @unchecked) match
                case Unset        => continue = false
                case frame: Frame => frame match
                  case Frame.Settings(_, false) =>
                    write(Frame.Settings(Nil, ack = true))

                  case Frame.Headers(id, _, _, _) =>
                    val head = hpack.encode(List(Hpack.Entry(t":status", t"200")))
                    write(Frame.Headers(id, head, false, true))
                    write(Frame.Data(id, t"h2-native".in[Data], true))

                  case _ => ()
          catch case error: Exception => () })

        serverSocket

      test(m"ALPN selects h2 and the request is served over HTTP/2"):
        val serverSocket = h2Server()
        val port = serverSocket.getLocalPort

        val response =
          backend.request(t"https://localhost:$port/", Http.Get, Nil,
            new Stream.Source[Data]:
              def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                Http.emptyBody())

        serverSocket.close()
        (response.status, response.body.stream.memoize.utf8)

      . assert(_ == (Http.Ok, t"h2-native"))

      test(m"A TLS session multiplexes several fetches on one h2 connection"):
        val serverSocket = h2Server()
        val port = serverSocket.getLocalPort
        val target = t"https://localhost:$port".as[HttpUrl]

        val texts = target.session: session ?=>
          val request = Http.Request(Http.Get, 1.1, t"localhost".as[Host], t"/", Nil,
              new Stream.Source[Data]:
                def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                  Http.emptyBody())

          // Bound one at a time: a `List(…)` of capturing responses has no `Mappable` instance.
          val first = session.fetch(request).body.stream.memoize.utf8
          val second = session.fetch(request).body.stream.memoize.utf8
          List(first, second)

        serverSocket.close()
        texts

      . assert(_ == List(t"h2-native", t"h2-native"))

    // Why a connection could not be made, under each backend. Nothing here leaves the machine:
    // `.invalid` is reserved never to resolve, and the refused port is one just closed.
    suite(m"Connection failures"):
      import socketBackends.javaBaseSockets
      import Connect.Error.Reason.*

      val java: Http.Backend = httpBackends.javaNetHttp
      val native: Http.Backend = httpBackends.soundnessHttp

      def closedPort(): Int =
        val socket = _root_.java.net.ServerSocket(0)
        try socket.getLocalPort finally socket.close()

      def reason(backend: Http.Backend, url: Text): Connect.Error.Reason =
        capture[Connect.Error]:
          backend.request
            ( url,
              Http.Get,
              Nil,
              new Stream.Source[Data]:
                def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                  Http.emptyBody() )
          . status

        . reason

      test(m"The JDK backend reports a name which does not resolve"):
        reason(java, t"http://no-such-host.invalid/")

      . assert(_ == Dns)

      test(m"The JDK backend reports an unresolved name over TLS"):
        reason(java, t"https://no-such-host.invalid/")

      . assert(_ == Dns)

      test(m"The JDK backend reports a refused connection"):
        reason(java, t"http://127.0.0.1:${closedPort()}/")

      . assert(_ == Refused)

      test(m"The JDK backend reports a refused connection over TLS"):
        reason(java, t"https://127.0.0.1:${closedPort()}/")

      . assert(_ == Refused)

      test(m"The socket backend reports a name which does not resolve"):
        reason(native, t"http://no-such-host.invalid/")

      . assert(_ == Dns)

      test(m"The socket backend reports an unresolved name over TLS"):
        reason(native, t"https://no-such-host.invalid/")

      . assert(_ == Dns)

      test(m"The socket backend reports a refused connection"):
        reason(native, t"http://127.0.0.1:${closedPort()}/")

      . assert(_ == Refused)

      test(m"The socket backend reports a refused connection over TLS"):
        reason(native, t"https://127.0.0.1:${closedPort()}/")

      . assert(_ == Refused)

      test(m"A fetch of an unresolved name raises a DNS error"):
        capture[Connect.Error](url"http://no-such-host.invalid/".fetch().status).reason

      . assert(_ == Dns)

    // The suites below depend on external services (httpbin.org, badssl.com)
    // whose availability and configuration fluctuate; they are aspirational
    // pending #676, which replaces them with assertions about telekinesis's
    // own contextual TLS acceptance criteria.
    aspirationally:
      suite(m"Redirect handling"):
        test(m"Follow a relative redirect chain by default"):
          url"https://httpbin.org/redirect/3".fetch().status

        . assert(_ == Http.Ok)

        test(m"Follow an absolute redirect chain by default"):
          url"https://httpbin.org/absolute-redirect/3".fetch().status

        . assert(_ == Http.Ok)

        test(m"Strict mode surfaces the 3xx as Http.Error"):
          import httpRedirections.doNotFollowRedirects
          capture[Http.Error](url"https://httpbin.org/redirect/1".fetch().receive[Text]).status

        . assert(_ == Http.Found)

        test(m"Http.Redirection caps the redirect chain"):
          given Http.Redirection = Http.Redirection(1)
          capture[Http.Error](url"https://httpbin.org/redirect/3".fetch().receive[Text]).status

        . assert(_ == Http.Found)

      suite(m"DNS Errors"):
        test(m"Nonexistent DNS"):
          capture[Connect.Error](url"http://www.asorbkxoreuatoehudncak.com/".fetch().status)

        . assert(_ == Connect.Error(Connect.Error.Reason.Dns))

      suite(m"badssl.com SSL certificate tests"):
        import Connect.Error.Reason.*, Connect.Error.Reason.Ssl.Reason.*

        suite(m"Certificate Validation"):
          test(m"Expired SSL certificate"):
            capture[Connect.Error](url"https://expired.badssl.com/".fetch().status)

          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"SSL certificate with wrong host"):
            capture[Connect.Error](url"https://wrong.host.badssl.com/".fetch().status)

          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"Self-signed certificate"):
            capture[Connect.Error](url"https://self-signed.badssl.com/".fetch().status)

          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"SSL certificate with untrusted root"):
            capture[Connect.Error](url"https://untrusted-root.badssl.com/".fetch().status)

          . assert(_ == Connect.Error(Ssl(Handshake)))

        suite(m"Interception Certificates"):
          test(m"superfish")(capture[Connect.Error](url"https://superfish.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"edellroot")(capture[Connect.Error](url"https://edellroot.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"dsdtestprovider")(capture[Connect.Error](url"https://dsdtestprovider.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"preact-cli")(capture[Connect.Error](url"https://preact-cli.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"webpack-dev-server")(capture[Connect.Error](url"https://webpack-dev-server.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

        suite(m"Broken cryptography"):
          test(m"rc4")(capture[Connect.Error](url"https://rc4.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"rc4-md5")(capture[Connect.Error](url"https://rc4-md5.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"dh480")(capture[Connect.Error](url"https://dh480.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"dh512")(capture[Connect.Error](url"https://dh512.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"dh1024")(capture[Connect.Error](url"https://dh1024.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"null")(capture[Connect.Error](url"https://null.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

        suite(m"Legacy cryptography"):
          test(m"tls-v1-0")(capture[Connect.Error](url"https://tls-v1-0.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"tls-v1-1")(capture[Connect.Error](url"https://tls-v1-1.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"cbc")(capture[Connect.Error](url"https://cbc.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"3des")(capture[Connect.Error](url"https://3des.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"dh2048")(capture[Connect.Error](url"https://dh2048.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

        suite(m"Domain Security Policies"):
          test(m"revoked")(capture[Connect.Error](url"https://revoked.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"pinning-test")(capture[Connect.Error](url"https://pinning-test.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

          test(m"no-sct")(capture[Connect.Error](url"https://no-sct.badssl.com/".fetch().status))
          . assert(_ == Connect.Error(Ssl(Handshake)))

    suite(m"TLS acceptance materialization"):
      test(m"strict acceptance verifies hostnames"):
        val (_, parameters) = TlsAcceptance().materialize()
        parameters.getEndpointIdentificationAlgorithm == "HTTPS"
      . assert(identity)

      test(m"relaxed acceptance disables endpoint identification"):
        import cryptoPermits.permitUntrustedCertificates
        val (_, parameters) = TlsAcceptance().permitHostnameMismatch.materialize()
        parameters.getEndpointIdentificationAlgorithm == null
      . assert(identity)

      test(m"an expired-tolerant acceptance materializes a custom context"):
        import cryptoPermits.permitUntrustedCertificates
        val (context, _) = TlsAcceptance().permitExpired.materialize()
        !Universal.eq(context, javax.net.ssl.SSLContext.getDefault)
      . assert(identity)

      test(m"protocol restriction is applied to parameters"):
        val acceptance = TlsAcceptance(versions = List(Trust.Version.Tls13))
        val (_, parameters) = acceptance.materialize()
        Array.unsafeFrozen(parameters.getProtocols.nn).to[List].map(_.nn.tt)
      . assert(_ == List(t"TLSv1.3"))

      test(m"an acceptance bridges to a Tls carrying its policy"):
        val acceptance = TlsAcceptance(versions = List(Trust.Version.Tls13))
        val tls = acceptance.tls(List(t"h2"))
        (tls.verify, tls.protocols, tls.versions, tls.context.present)
      . assert(_ == (true, List(t"h2"), List(t"TLSv1.3"), true))

      test(m"a relaxed acceptance bridges with verification off"):
        import cryptoPermits.permitUntrustedCertificates
        TlsAcceptance().permitHostnameMismatch.tls().verify
      . assert(_ == false)

    aspirationally:
      suite(m"Certificate validation with relaxed acceptance"):
        import cryptoPermits.permitUntrustedCertificates, cryptoPermits.permitUncheckedRevocation

        test(m"expired certificate accepted under permitExpired"):
          given TlsAcceptance = TlsAcceptance().permitExpired
          url"https://expired.badssl.com/".fetch().status
        . assert(_ == Http.Ok)

        test(m"self-signed certificate accepted under permitSelfSigned"):
          given TlsAcceptance = TlsAcceptance().permitSelfSigned
          url"https://self-signed.badssl.com/".fetch().status
        . assert(_ == Http.Ok)

        test(m"untrusted root accepted under permitSelfSigned"):
          given TlsAcceptance = TlsAcceptance().permitSelfSigned
          url"https://untrusted-root.badssl.com/".fetch().status
        . assert(_ == Http.Ok)

        test(m"wrong-host certificate accepted under permitHostnameMismatch"):
          given TlsAcceptance = TlsAcceptance().permitHostnameMismatch
          url"https://wrong.host.badssl.com/".fetch().status
        . assert(_ == Http.Ok)

        test(m"revoked certificate accepted under permitRevoked"):
          given TlsAcceptance = TlsAcceptance().permitRevoked
          url"https://revoked.badssl.com/".fetch().status
        . assert(_ == Http.Ok)

    // A missing `Inspectable` is never a compile error — `derived` always succeeds and
    // substitutes a marked `toString`, `Showable` or `Encodable` rendering — so coverage can
    // only be held in place by asserting on the renderings.
    suite(m"Native-rendering coverage"):
      test(m"telekinesis's types inspect natively"):
        Inspectable.fallbacks
         ( new Cookie[Text](t"session", Unset, Unset, true, true, Unset).inspect,
           Cookie.Value(t"session", t"abc", secure = true).inspect,
           Session(t"a3f1").inspect )
      . assert(_ == Nil)

      test(m"A cookie template inspects with its attributes"):
        new Cookie[Text](t"session", Unset, 3600L, true, false, Unset).inspect
      . assert(_ == t"""Cookie(t"session" ╱ expiry:3600L ╱ secure)""")

      test(m"A session inspects with its key quoted"):
        Session(t"a3f1").inspect
      . assert(_ == t"""Session(t"a3f1")""")
