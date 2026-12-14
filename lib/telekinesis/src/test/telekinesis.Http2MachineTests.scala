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

import soundness.*

import strategies.throwUnsafely
import dysasymptotics.linearSize // the suite looks at short lists of frames
import Http2.{ErrorCode, Frame, Setting, SettingId}

// The HTTP/2 server machine is driven here as an event loop drives it, with byte arrays for a
// peer. Each scenario runs where its suite is defined, and the tests look at what came of it:
// the machine is an exclusive capability, which a test's closure could hold only read-only.
object Http2MachineTests extends Suite("http2-machine", m"Telekinesis HTTP/2 machine tests"):
  def run(): Unit =
    def ascii(text: Text): Data = Array.unsafeFrozen(text.s.getBytes("US-ASCII").nn)
    val preface: Data = ascii(t"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n")
    val settings: Data = Frame.Settings(Nil, ack = false).serialize

    def get(path: Text, extra: Hpack.Entry*): List[Hpack.Entry] =
      List.concat
        ( List
            ( Hpack.Entry(t":method", t"GET"),
              Hpack.Entry(t":scheme", t"https"),
              Hpack.Entry(t":path", path),
              Hpack.Entry(t":authority", t"verona.example") ),
          extra )

    def post(path: Text, extra: Hpack.Entry*): List[Hpack.Entry] =
      List.concat
        ( List
            ( Hpack.Entry(t":method", t"POST"),
              Hpack.Entry(t":scheme", t"https"),
              Hpack.Entry(t":path", path),
              Hpack.Entry(t":authority", t"verona.example") ),
          extra )

    def headers(stream: Int, entries: List[Hpack.Entry], ends: Boolean): Data =
      Frame.Headers(stream, Hpack.encode(entries), ends, endHeaders = true).serialize

    def join(parts: Data*): Data =
      val out = java.io.ByteArrayOutputStream()
      parts.each: part => out.write(Array.unsafeJvm(part))
      Array.unsafeFrozen(out.toByteArray.nn)

    // What a frame is, in a line.
    def describe(frame: Frame): Text = frame match
      case Frame.Headers(stream, block, ends, _) =>
        val fields = Hpack().decode(block).map { entry => t"${entry.name}=${entry.value}" }
        t"HEADERS $stream ${fields.join(t",")}${if ends then t" end" else t""}"

      case Frame.Data(stream, payload, ends) =>
        t"DATA $stream ${payload.length}${if ends then t" end" else t""}"

      case Frame.RstStream(stream, code)     => t"RST $stream $code"
      case Frame.Settings(settings, ack)     => if ack then t"SETTINGS ack" else t"SETTINGS"
      case Frame.Ping(_, ack)                => if ack then t"PING ack" else t"PING"
      case Frame.GoAway(last, code, _)       => t"GOAWAY $last $code"
      case Frame.WindowUpdate(stream, count) => t"WINDOW $stream $count"
      case Frame.Continuation(stream, _, _)  => t"CONTINUATION $stream"
      case Frame.Ignored(kind, stream)       => t"IGNORED $kind $stream"

    // Everything the machine has to write, as its frames.
    def written(machine: Http2.Machine^): List[Text] =
      val queue = java.util.ArrayDeque[java.nio.ByteBuffer]()
      val out = java.io.ByteArrayOutputStream()
      machine.flush(queue)

      while !queue.isEmpty do
        val buffer = queue.poll().nn
        out.write(buffer.array, buffer.arrayOffset + buffer.position, buffer.remaining)

      val bytes: Data = Array.unsafeFrozen(out.toByteArray.nn)
      var offset = 0
      var frames: List[Text] = Nil

      while offset < bytes.length do
        val (frame, next) = Frame.decode(bytes, offset)
        frames = describe(frame) :: frames
        offset = next

      frames.reverse

    // Give the machine bytes, as one read; the result is how many it used.
    def give(machine: Http2.Machine^, bytes: Data): Int =
      machine.receive(Array.unsafeJvm(bytes), 0, bytes.length)

    // Answer every request which is ready with `body`; the result describes the requests.
    def answer(machine: Http2.Machine^, body: Data): List[Text] =
      var requests: List[Text] = Nil
      var slot = machine.next()

      while slot >= 0 do
        val stream = machine.id(slot)
        val fields = machine.headers(slot).map { header => t"${header.key}=${header.value}" }
        val sent = machine.body(slot)

        requests =
          t"$stream ${machine.method(slot).show} ${machine.target(slot)} ${fields.join(t",")} ${sent.length}"
          :: requests

        machine.head(stream, 200, List(Http.Header(t"Content-Type", t"text/plain")), false)
        machine.data(stream, body, true)
        slot = machine.next()

      requests.reverse

    val hello: Data = ascii(t"Hello")

    suite(m"The connection's opening"):
      val machine = Http2.Machine()
      val greeting = written(machine)
      val used = give(machine, join(preface, settings))
      val acknowledged = written(machine)

      test(m"the server's settings and connection window are sent at once"):
        greeting
      . assert(_ == List(t"SETTINGS", t"WINDOW 0 16711681"))

      test(m"the client's preface and settings are used whole"):
        used
      . assert(_ == preface.length + settings.length)

      test(m"the client's settings are acknowledged"):
        acknowledged
      . assert(_ == List(t"SETTINGS ack"))

      val stranger = Http2.Machine()
      give(stranger, ascii(t"GET / HTTP/1.1\r\n\r\n"))
      val estranged = stranger.dead

      test(m"a connection which does not begin with the preface is dead"):
        estranged
      . assert(_ == true)

    suite(m"Requests and responses"):
      val machine = Http2.Machine()
      written(machine)

      give
        ( machine,
          join(preface, settings, headers(1, get(t"/juliet", Hpack.Entry(t"accept", t"*/*")), true)) )

      val requests = answer(machine, hello)
      val response = written(machine)
      val idle = machine.idle

      test(m"a request without a body is ready when its headers have come"):
        requests
      . assert(_ == List(t"1 GET /juliet accept=*/* 0"))

      test(m"its response is a header block and a body, with the status from the static table"):
        response
      . assert(_ == List(t"SETTINGS ack", t"HEADERS 1 :status=200,content-type=text/plain", t"DATA 1 5 end"))

      test(m"the stream is closed once it is answered"):
        idle
      . assert(_ == true)

      val body = ascii(t"But soft, what light")

      give
        ( machine,
          join
            ( headers(3, post(t"/romeo", Hpack.Entry(t"content-length", t"20")), false),
              Frame.Data(3, ascii(t"But soft, "), false).serialize ) )

      val early = answer(machine, hello)
      give(machine, Frame.Data(3, ascii(t"what light"), true).serialize)
      val late = answer(machine, hello)

      test(m"a request with a body is not ready until the body has come"):
        early
      . assert(_ == Nil)

      test(m"it is ready, with its whole body, when the stream ends"):
        late
      . assert(_ == List(t"3 POST /romeo content-length=20 20"))

    suite(m"Frames which arrive in pieces"):
      val machine = Http2.Machine()
      written(machine)

      val input =
        join
          ( preface,
            settings,
            headers(1, get(t"/mercutio"), true),
            headers(3, post(t"/tybalt", Hpack.Entry(t"content-length", t"5")), false),
            Frame.Data(3, hello, true).serialize )

      // One byte at a time, as an accumulator has them: what is not used is given again.
      var held: Data = ascii(t"")
      var index = 0
      var served: List[Text] = Nil

      while index < input.length do
        held = join(held, Array.unsafeFrozen(scala.Array[Byte](input.readUnchecked(index))))
        val used = give(machine, held)

        held =
          Array.unsafeFrozen(java.util.Arrays.copyOfRange(Array.unsafeJvm(held), used, held.length).nn)

        served = List.concat(served, answer(machine, hello))
        index += 1

      val requests = served

      test(m"every request is served, however its frames are divided"):
        requests
      . assert(_ == List(t"1 GET /mercutio  0", t"3 POST /tybalt content-length=5 5"))

    suite(m"Header blocks in several frames"):
      val machine = Http2.Machine()
      written(machine)
      val block = Hpack.encode(get(t"/benvolio", Hpack.Entry(t"x-house", t"montague")))

      give
        ( machine,
          join
            ( preface,
              settings,
              Frame.Headers(1, block.segment(Prim till 10.z), true, endHeaders = false).serialize,
              Frame.Continuation(1, block.segment(10.z till 20.z), endHeaders = false).serialize,
              Frame.Continuation(1, block.segment(20.z till block.length.z), true).serialize ) )

      val requests = answer(machine, hello)

      test(m"a block continued over CONTINUATION frames is decoded whole"):
        requests
      . assert(_ == List(t"1 GET /benvolio x-house=montague 0"))

      val interrupted = Http2.Machine()
      written(interrupted)

      give
        ( interrupted,
          join
            ( preface,
              settings,
              Frame.Headers(1, block.segment(Prim till 10.z), true, endHeaders = false).serialize,
              Frame.Ping(ascii(t"12345678"), ack = false).serialize ) )

      val broken = (interrupted.dead, written(interrupted).last.or(t"nothing"))

      test(m"a block which another frame interrupts is a connection error"):
        broken
      . assert(_ == (true, t"GOAWAY 0 1"))

    suite(m"Flow control"):
      val machine = Http2.Machine()
      written(machine)
      give(machine, join(preface, settings, headers(1, get(t"/large"), true)))
      val large: Data = Array.unsafeFrozen(new scala.Array[Byte](100000))
      answer(machine, large)
      val first = written(machine)
      val waiting = machine.backlog(1)
      give(machine, Frame.WindowUpdate(1, 100000).serialize)
      val starved = written(machine)
      give(machine, Frame.WindowUpdate(0, 100000).serialize)
      val rest = (written(machine), machine.idle)

      test(m"a body is sent as far as the peer's window allows"):
        first
      . assert: frames =>
          frames == List
            ( t"SETTINGS ack",
              t"HEADERS 1 :status=200,content-type=text/plain",
              t"DATA 1 16384",
              t"DATA 1 16384",
              t"DATA 1 16384",
              t"DATA 1 16383" )

      test(m"what the window had no room for waits"):
        waiting
      . assert(_ == 34465)

      test(m"a stream's window is no use while the connection's is spent"):
        starved
      . assert(_ == Nil)

      test(m"the rest goes when the connection's window is replenished"):
        rest
      . assert(_ == (List(t"DATA 1 16384", t"DATA 1 16384", t"DATA 1 1697 end"), true))

      val narrow = Http2.Machine()
      written(narrow)

      give
        ( narrow,
          join
            ( preface,
              Frame.Settings(List(Setting(SettingId.InitialWindowSize.id, 10)), false).serialize,
              headers(1, get(t"/sonnet"), true) ) )

      answer(narrow, ascii(t"Two households, both alike"))
      val begun = written(narrow)

      give(narrow, Frame.Settings(List(Setting(SettingId.InitialWindowSize.id, 30)), false).serialize)
      val widened = written(narrow)

      test(m"a stream starts with the window which the peer's settings give it"):
        begun
      . assert(_ == List(t"SETTINGS ack", t"HEADERS 1 :status=200,content-type=text/plain", t"DATA 1 10"))

      test(m"a change to that setting is made to the streams which are open"):
        widened
      . assert(_ == List(t"DATA 1 16 end", t"SETTINGS ack"))

    suite(m"Requests which are refused"):
      def refused(entries: List[Hpack.Entry]): List[Text] =
        val machine = Http2.Machine()
        written(machine)
        give(machine, join(preface, settings, headers(1, entries, true)))
        List.concat(answer(machine, hello), written(machine))

      // The encoder writes every name in lower case, so this field is written by hand: a literal
      // which is not indexed, with a new name, `X-House: capulet`.
      val shouted: Data =
        join
          ( Hpack.encode(get(t"/")),
            Array.unsafeFrozen(scala.Array[Byte](0, 7)),
            ascii(t"X-House"),
            Array.unsafeFrozen(scala.Array[Byte](7)),
            ascii(t"capulet") )

      val capitals =
        val machine = Http2.Machine()
        written(machine)
        give(machine, join(preface, settings, Frame.Headers(1, shouted, true, true).serialize))
        List.concat(answer(machine, hello), written(machine))

      test(m"a header whose name is not in lower case is malformed"):
        capitals
      . assert(_ == List(t"SETTINGS ack", t"RST 1 1"))

      test(m"a request with no path is malformed"):
        refused(List(Hpack.Entry(t":method", t"GET"), Hpack.Entry(t":scheme", t"https"),
            Hpack.Entry(t":authority", t"verona.example")))
      . assert(_ == List(t"SETTINGS ack", t"RST 1 1"))

      test(m"a pseudo-header after a regular header is malformed"):
        refused(List(Hpack.Entry(t":method", t"GET"), Hpack.Entry(t":scheme", t"https"),
            Hpack.Entry(t"accept", t"*/*"), Hpack.Entry(t":path", t"/"),
            Hpack.Entry(t":authority", t"verona.example")))
      . assert(_ == List(t"SETTINGS ack", t"RST 1 1"))

      test(m"a header of an HTTP/1.1 connection is malformed"):
        refused(get(t"/", Hpack.Entry(t"connection", t"keep-alive")))
      . assert(_ == List(t"SETTINGS ack", t"RST 1 1"))

      val crowded = Http2.Machine(maxStreams = 2)
      written(crowded)

      give
        ( crowded,
          join
            ( preface,
              settings,
              headers(1, post(t"/a", Hpack.Entry(t"content-length", t"1")), false),
              headers(3, post(t"/b", Hpack.Entry(t"content-length", t"1")), false),
              headers(5, get(t"/c"), true) ) )

      val refusal = written(crowded)

      test(m"a stream beyond the advertised limit is refused"):
        refusal
      . assert(_ == List(t"SETTINGS ack", t"RST 5 7"))

    suite(m"Streams which the peer resets"):
      val machine = Http2.Machine()
      written(machine)

      give
        ( machine,
          join
            ( preface,
              settings,
              headers(1, get(t"/paris"), true),
              Frame.RstStream(1, ErrorCode.Cancel.code).serialize,
              headers(3, get(t"/nurse"), true) ) )

      val requests = answer(machine, hello)

      test(m"a request which was reset before it was served is not served"):
        requests
      . assert(_ == List(t"3 GET /nurse  0"))

    suite(m"Bodies taken as they arrive"):
      val machine = Http2.Machine(bodyLimit = 8)
      written(machine)
      give(machine, join(preface, settings, headers(1, post(t"/letter"), false)))
      val slot = machine.next()
      val streaming = machine.streaming(slot)
      give(machine, Frame.Data(1, ascii(t"Wherefore "), false).serialize)
      val first = (machine.fed(), machine.take(machine.slot(1)).length, machine.ended(machine.slot(1)))
      give(machine, Frame.Data(1, ascii(t"art thou"), true).serialize)
      val second = (machine.fed(), machine.take(machine.slot(1)).length, machine.ended(machine.slot(1)))
      val none = machine.fed()

      test(m"a request with no length is ready at once, to be streamed"):
        streaming
      . assert(_ == true)

      test(m"its body is fed as it arrives"):
        first
      . assert(_ == (1, 10, false))

      test(m"and it ends when the stream does"):
        (second, none)
      . assert(_ == ((1, 8, true), 0))

    suite(m"Connection errors"):
      def failure(frames: Data*): Text =
        val machine = Http2.Machine()
        written(machine)
        give(machine, join((preface :: settings :: frames)*))
        if machine.dead then written(machine).last.or(t"nothing") else t"alive"

      test(m"DATA on the connection's own stream is a protocol error"):
        failure(Frame.Data(0, hello, false).serialize)
      . assert(_ == t"GOAWAY 0 1")

      test(m"a request on an even stream is a protocol error"):
        failure(headers(2, get(t"/"), true))
      . assert(_ == t"GOAWAY 0 1")

      test(m"a stream numbered below one already opened is closed"):
        failure(headers(5, get(t"/"), true), headers(3, get(t"/"), true))
      . assert(_ == t"GOAWAY 5 5")

      test(m"a frame larger than was advertised is a frame-size error"):
        failure(Frame.Data(1, Array.unsafeFrozen(new scala.Array[Byte](20000)), false).serialize)
      . assert(_ == t"GOAWAY 0 6")

      test(m"a header block which cannot be decoded is a compression error"):
        failure(Frame.Headers(1, Array.unsafeFrozen(scala.Array[Byte](0x7f, 0x7f)), true, true).serialize)
      . assert(_ == t"GOAWAY 0 9")

      test(m"a window update of nothing is a protocol error"):
        failure(Frame.WindowUpdate(0, 0).serialize)
      . assert(_ == t"GOAWAY 0 1")

      test(m"a ping is answered"):
        val machine = Http2.Machine()
        written(machine)
        give(machine, join(preface, settings, Frame.Ping(ascii(t"12345678"), ack = false).serialize))
        written(machine)
      . assert(_ == List(t"SETTINGS ack", t"PING ack"))

    suite(m"Many streams on one connection"):
      val machine = Http2.Machine()
      written(machine)
      give(machine, join(preface, settings))
      var served = 0
      var stream = 1

      while stream < 20000 do
        give
          ( machine,
            join(headers(stream, get(t"/chorus"), true), headers(stream + 2, get(t"/chorus"), true)) )

        served = served + List.size(answer(machine, hello))
        written(machine)
        stream += 4

      val total = (served, machine.idle)

      test(m"ten thousand requests are served, and none is left open"):
        total
      . assert(_ == (10000, true))

      val departing = Http2.Machine()
      written(departing)
      give(departing, join(preface, settings, headers(1, get(t"/exit"), true)))
      departing.goAway()
      val before = departing.finished
      answer(departing, hello)
      val departure = (before, departing.finished, written(departing))

      test(m"a connection which is going away is finished when its last stream closes"):
        departure
      . assert: result =>
          result == (false, true, List(t"SETTINGS ack", t"GOAWAY 1 0",
              t"HEADERS 1 :status=200,content-type=text/plain", t"DATA 1 5 end"))

    suite(m"HPACK encoding"):
      def hex(data: Data): Text =
        data.to[List].map(b => String.format("%02x", java.lang.Integer.valueOf(b & 0xff)).nn).stdlib.mkString.tt

      test(m"a field which the static table has whole is one byte"):
        hex(Hpack.encode(List(Hpack.Entry(t":status", t"200"), Hpack.Entry(t":method", t"POST"))))
      . assert(_ == t"8883")

      test(m"a name which the static table has is sent by its index"):
        hex(Hpack.encode(List(Hpack.Entry(t"content-type", t"a/b"))))
      . assert(_ == t"0f1003612f62")

      test(m"any other name is sent in lower case"):
        hex(Hpack.encode(List(Hpack.Entry(t"X-A", t"b"))))
      . assert(_ == t"0003782d610162")
