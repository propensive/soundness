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

import java.net as jn
import java.nio as jnio
import java.nio.channels as jnc
import java.util.concurrent as juc
import javax.net.ssl as jns

import anticipation.*
import coaxial.Tls
import contingency.*
import gossamer.*
import prepositional.*
import proscenium.*
import rudiments.*
import telekinesis.*
import turbulence.*
import vacuous.*
import zephyrine.*

// The event-loop front-end: a fixed fleet of selector lanes, each a long-lived platform
// thread owning a `Selector` and every connection registered with it. Where the
// thread-per-connection front-end spawns a daemon per accepted socket — paying a
// continuation mount and unmount per request, and forcing every capability across the
// thread boundary through `AnyRef` rims — a lane services a *batch* of ready connections
// per `select()` wake-up on one hot thread, with no per-request thread transition at all.
//
// A request is accumulated until its head (and any fixed body within the inline limit)
// is complete, then parsed with the ordinary `Http.Request.parseHead` over an in-memory
// cursor that provably cannot block, and its handler runs *inline on the lane*: the
// reactive front-end's contract is a non-blocking handler. A response of known extent
// coalesces into a single channel write. Requests the fast path cannot serve inline —
// chunked or oversized bodies, `Expect: 100-continue`, protocol upgrades — leave the
// reactor for the thread-per-connection path (the fallback hand-off).
//
// A connection which opens with the HTTP/2 preface, or negotiates `h2` in its TLS
// handshake, is given to a `telekinesis.Http2.Machine`, which has no I/O of its own: the
// lane gives it what was read, runs the handler of each request it has ready inline, and
// writes the frames it has made of their responses, all those of one read together. A
// stream whose body the lane cannot wait for is served on a virtual thread, which has the
// connection only through the lane's mailbox.
//
// A TLS listener's connections stay on their lanes too: each has an `SSLEngine`, which the
// lane alone uses, unwrapping what it reads into the same accumulator and wrapping what is
// queued into as few records as hold it. An HTTP/1.1 request over TLS which must escalate
// cannot take its channel away from the engine, so its handler's thread reads and writes
// through the lane instead.
//
// Separation design, after `zephyrine.Conduit` (which passes the checker with no
// `unsafeAssume*`): `Connection` is the one tracked capability — exclusive, stateful,
// every mutator an `update def` — minted by its lane, attached to its `SelectionKey`,
// and only ever touched by that lane's thread. The lanes, mailboxes and the reactor
// itself stay deliberately plain: their only mutable state is untracked JDK objects
// (selectors, channels, queues, an `AtomicBoolean`), and classifying them would force
// capture sets through arrays and thread lambdas for no proof value. The single audited
// cast is the attachment recovery at the top of each readiness event
// (`SelectionKey.attachment` is `AnyRef` by JDK signature): the exclusivity it
// re-asserts is structural — no reference to the connection ever leaves its lane.
//
// The lane threads are *platform* threads, created directly rather than through the
// ambient `Threading` given: `Selector.select()` is not a Loom-rewired blocking point,
// so a virtual thread would pin its carrier for the duration of every select.
object Reactor:
  // A fixed body up to this size is accumulated and served inline; anything larger
  // takes the fallback path. Matches `SocketServer`'s `drainLimit`.
  private val inlineBodyLimit: Int = 65536

  // The head must complete within the request-line and header caps that
  // `Http.Request.parseHead` enforces once parsing begins; until the terminator has
  // been seen, this bound stops a trickling client growing the accumulator unbounded.
  private val headLimit: Int = 8192 + 65536

  private val closeHeader: Http.Header = Http.Header(t"connection", t"close")

  // What is wrapped into a TLS record which carries none of the connection's own bytes.
  private val empty: jnio.ByteBuffer = jnio.ByteBuffer.allocate(0).nn

  // What a connection speaks.
  private inline val Undetermined = 0
  private inline val Version1 = 1
  private inline val Version2 = 2
  private inline val Escalated = 3

  private val preface: Data =
    Array.unsafeFrozen("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n".getBytes("US-ASCII").nn)

  // The write-queue watermarks: above `highWater` queued response bytes, a connection's
  // read interest is dropped — `Pace.Halted` in zephyrine's demand vocabulary: stop
  // producing (reading requests) until demand reappears — and re-armed once the queue
  // drains to `lowWater` (`Pace.Free`). The hysteresis stops interest flapping.
  private val highWater: Long = 262144L
  private val lowWater: Long = 65536L

  // One registration queue per lane: a channel accepted by the boss loop is posted here
  // and registered by the owning lane on its next wake-up (`SocketChannel.register`
  // blocks against an in-progress `select()` on another thread). Deliberately a plain
  // class over an untracked JDK queue, not a `SharedCapability`: its safety argument is
  // the queue's JMM publication (as `Conduit`'s hand-off), and it imposes no capture
  // obligation, so `Lane` can live in a plain array.
  private final class Mailbox:
    private val queue: juc.ConcurrentLinkedQueue[AnyRef] = juc.ConcurrentLinkedQueue()

    def post(item: AnyRef): Unit = queue.add(item)
    def drain(): AnyRef | Null = queue.poll()

  // What a `Task` asks for.
  private object Task:
    inline val Head = 1      // begin the response to an HTTP/2 stream
    inline val Chunk = 2     // more of its body
    inline val Trailers = 3  // end it with trailers
    inline val Reset = 4     // abandon it
    inline val Consumed = 5  // its handler has read so much of the request's body
    inline val Bytes = 6     // bytes of an escalated HTTP/1.1 connection's responses
    inline val Finish = 7    // the end of them
    inline val Resume = 8    // its handler has caught up with what the lane has read

  // Something for a lane to do to one of its connections, on behalf of a thread which is
  // serving a request for it: a lane's connections are touched by the lane alone, so whatever
  // another thread has for one is posted to the lane's mailbox. The connection is named by its
  // key. A task which carries bytes carries a permit too, which the lane gives back when the
  // connection has room for more: that is what holds a handler to the pace of its client.
  private final class Task
    ( val key:     jnc.SelectionKey,
      val kind:    Int,
      val stream:  Int = 0,
      val status:  Int = 0,
      val headers: List[Http.Header] = Nil,
      val data:    Data = noData,
      val ends:    Boolean = false,
      val permits: juc.Semaphore | Null = null ):

    def release(): Unit = if permits != null then permits.release()

  private val noData: Data = Array.unsafeFrozen(new scala.Array[Byte](0))

  // How many tasks with bytes a handler may have outstanding, and how many bytes may wait to
  // be read by the handler of an escalated connection before the lane stops reading for it.
  private inline val permitCount = 8
  private inline val inletHigh = 1048576L
  private inline val inletLow = 65536L

  // How long a connection may be idle, in the ticks of its lane, which are seconds.
  private inline val idleTicks = 30

  // What an escalated TLS connection's handler reads: the plaintext which the lane has
  // unwrapped for it. The handler's thread has the channel's bytes only through the lane,
  // which alone may use the connection's TLS engine.
  private final class Inlet(lane: Lane, key: jnc.SelectionKey) extends java.io.InputStream:
    private val chunks: juc.LinkedBlockingQueue[Data] = juc.LinkedBlockingQueue()
    private val buffered: juc.atomic.AtomicLong = juc.atomic.AtomicLong(0L)

    // The reader's place: touched by its thread alone.
    private val current: juc.atomic.AtomicReference[Data] =
      juc.atomic.AtomicReference(noData)

    private val position: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
    private val done: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

    // Called by the lane: the result is whether it should stop reading until `Resume`.
    def put(bytes: Data): Boolean =
      chunks.add(bytes)
      buffered.addAndGet(bytes.length.toLong) > inletHigh

    def end(): Unit = chunks.add(noData)

    override def read(): Int =
      val one = new scala.Array[Byte](1)
      if read(one, 0, 1) < 0 then -1 else one(0) & 0xff

    override def read(target: scala.Array[Byte] | Null, offset: Int, length: Int): Int =
      var chunk = current.get().nn

      while position.get() == chunk.length && !done.get() do
        // As long as a socket's read would wait on the thread-per-connection path; a client
        // which says nothing for so long is taken to have gone. An empty chunk is the end.
        val next = chunks.poll(30, juc.TimeUnit.SECONDS)

        if next == null || next.length == 0 then done.set(true) else
          chunk = next
          current.set(next)
          position.set(0)

      if position.get() == chunk.length then -1 else
        val count = (chunk.length - position.get()).min(length)
        java.lang.System.arraycopy(Array.unsafeJvm(chunk), position.get(), target, offset, count)
        position.addAndGet(count)
        val left = buffered.addAndGet(-count.toLong)
        if left <= inletLow && left + count > inletLow then lane.post(Task(key, Task.Resume))
        count

  // What an escalated TLS connection's handler writes: plaintext, which the lane wraps.
  private final class Outlet(lane: Lane, key: jnc.SelectionKey) extends java.io.OutputStream:
    private val permits: juc.Semaphore = juc.Semaphore(permitCount)

    override def write(byte: Int): Unit = write(scala.Array(byte.toByte), 0, 1)

    override def write(source: scala.Array[Byte] | Null, offset: Int, length: Int): Unit =
      // What is written to a connection which has closed goes nowhere.
      if key.isValid then
        permits.acquire()
        val bytes = java.util.Arrays.copyOfRange(source, offset, offset + length).nn
        lane.post(Task(key, Task.Bytes, data = Array.unsafeFrozen(bytes), permits = permits))

    override def close(): Unit = lane.post(Task(key, Task.Finish))

  // Which of a response's headers are to be sent after its body, as trailers: those which its
  // `Trailer` header names (RFC 9110 §6.6.2), as gRPC's status is.
  private def trailing(headers: List[Http.Header]): Boolean = headers match
    case header :: rest => header.key.s.equalsIgnoreCase("trailer") || trailing(rest)
    case _              => false

  private def trailers(headers: List[Http.Header]): List[Http.Header] =
    val names: List[Text] =
      headers.filter(_.key.s.equalsIgnoreCase("trailer")).flatMap: header =>
        header.value.cut(t",").map(_.trim.lower)

    headers.filter: header => names.has(header.key.lower)

  private def leading(headers: List[Http.Header]): List[Http.Header] =
    val named = trailers(headers)
    headers.filter: header => !named.has(header)

  // Per-connection state, confined to its owning lane: the one class here whose
  // confinement the checker is asked to prove. Exclusive and stateful, like the
  // zephyrine kernel's stage types; the lane is the only thread that ever calls these
  // members, so the exclusivity is genuinely single-owner.
  //
  // Over TLS, `engine` stands between the channel and everything else here: what is read is
  // unwrapped into the accumulator, and what is queued is wrapped on its way to the channel, a
  // whole read's responses to as few records as will hold them. The lane lends the buffers
  // for both, so a connection keeps ciphertext of its own only when a record straddles two
  // reads (`netCarry`), or the socket will not take all there is to write (`outCarry`).
  private final class Connection
    ( val channel: jnc.SocketChannel,
      val key:     jnc.SelectionKey,
      lane:        Lane,
      engine:      jns.SSLEngine | Null )
  extends scala.caps.ExclusiveCapability, scala.caps.Stateful:

    private var handshaking: Boolean = engine != null

    // The lane's tick when this connection last had something to read: see `age`.
    private var seen: Int = lane.tick
    private var notified: Boolean = false
    private var netCarry: jnio.ByteBuffer | Null = null
    private var outCarry: jnio.ByteBuffer | Null = null

    // The in-flight request bytes: everything read but not yet consumed. `end` bounds
    // the valid bytes; `scanned` is the end-of-head scan's progress (so arriving bytes
    // are scanned once); `headEnd` is the offset just past CRLFCRLF once seen;
    // `pendingHead` and `needed` hold the parsed head and the request's total extent
    // while a fixed body is still arriving. Plain data throughout — the parsed `Head`
    // is an untracked case class — so no capability is ever stored in a field.
    private var accumulator: scala.Array[Byte] = new scala.Array[Byte](1024)
    private var end: Int = 0
    private var scanned: Int = 0
    private var headEnd: Int = -1
    private var pendingHead: Http.Request.Head | Null = null
    private var needed: Int = -1
    private var contentLength: Int = 0
    private var keep: Boolean = true
    private var closing: Boolean = false

    // Which protocol the connection speaks, once its first bytes have shown: a client which
    // begins with the HTTP/2 preface (RFC 9113 §3.4) knows already that the server speaks it,
    // and every other is taken to speak HTTP/1.1.
    private var protocol: Int = Undetermined

    // The HTTP/2 side of the connection, if that is what it speaks. Cast-erased, as the cursor
    // is, and re-asserted exclusive where it is used: by this connection, on its lane.
    private var machine0: AnyRef | Null = null

    private def machine: Http2.Machine^ = Universal.cast[Http2.Machine^](machine0)

    // The bodies of the HTTP/2 requests which are being served on threads of their own, by
    // stream: the lane adds to each what arrives for it. Only the lane reaches the registry, as
    // it reaches the rest of the connection, so it needs no lock. A `var`, as a field which
    // holds a fresh capability must be: a `val` would hide it from the connection's methods.
    private var feeds: Registry[Int, Http2.Stream.Body]^ = Registry()

    // The tasks whose permits are kept until there is room for more of what they brought.
    private var waiting: Queue[Task]^ = Queue()

    // An HTTP/1.1 connection over TLS which has been escalated: where what is read for its
    // handler goes, and whether the handler has fallen so far behind that reading has stopped.
    private var inlet: Inlet | Null = null
    private var paused: Boolean = false

    // The handler has caught up since: the key's interest in reading is to be restored.
    private var resumed: Boolean = false

    // Serialized responses awaiting the channel: normally drained immediately after
    // serving; a partial write leaves the remainder here with `OP_WRITE` armed.
    // `queued` accounts the outstanding bytes (the write side's natural `Credit`
    // measure); `halted` records that read interest has been withdrawn until the
    // queue drains — the explicit backpressure a slow reader earns.
    private var outbound: Queue[jnio.ByteBuffer]^ = Queue()

    // One static cursor per connection, re-pointed at the accumulator for every head (see
    // `Cursor.repoint`): no cursor and no copy of the head per request. Cast-erased, as the
    // key attachment is; re-asserted exclusive at its one use.
    // [registry-lifetime] cast-erased AnyRef cursor handle field
    @scala.caps.unsafe.untrackedCaptures
    private val cursor0: AnyRef =
      Universal.cast[AnyRef](Cursor[Data](Universal.cast[Data](new scala.Array[Byte](0))))

    private var queued: Long = 0L
    private var halted: Boolean = false

    // Set while `process` serves the requests of one read: their responses are queued, and go
    // to the channel together when it has served them all.
    private var deferring: Boolean = false

    // The peer has sent its last byte; and we have sent ours, and told it so.
    private var ended: Boolean = false
    private var finished: Boolean = false

    private update def ensure(capacity: Int): Unit =
      if accumulator.length < capacity then
        var size = accumulator.length*2
        while size < capacity do size *= 2
        val grown = new scala.Array[Byte](size)
        java.lang.System.arraycopy(accumulator, 0, grown, 0, end)
        accumulator = grown

    update def readable(buffer: jnio.ByteBuffer, reactor: Reactor^): Unit =
      buffer.clear()
      seen = lane.tick

      val count = try channel.read(buffer) catch case _: java.io.IOException => -1

      if count < 0 then
        // Half-close: everything complete was served as it arrived, so any remainder
        // is an unfinishable fragment. Let queued responses drain, then close.
        closing = true
        ended = true
        if inlet != null then inlet.nn.end()
        if outbound.size == 0 && protocol != Escalated then close()
      else if count > 0 && !closing then
        buffer.flip()

        if engine != null then decrypt(buffer, reactor) else
          ensure(end + count)
          buffer.get(accumulator, end, count)
          end += count
          process(reactor)

    // Unwrap every whole TLS record that has been read into the accumulator, and then serve
    // what that completes: the requests of all of them are answered in one write. A record
    // which is not all here waits in `netCarry` for the rest of it.
    private update def decrypt(buffer: jnio.ByteBuffer, reactor: Reactor^): Unit =
      val engine = this.engine.nn
      val plain = lane.plain
      val carried = netCarry
      var shut = false

      val source: jnio.ByteBuffer =
        if carried == null then buffer else
          val joined = jnio.ByteBuffer.allocate(carried.remaining + buffer.remaining).nn
          joined.put(carried)
          joined.put(buffer)
          joined.flip()
          netCarry = null
          joined

      try
        var continue = true

        while continue do
          plain.clear()
          val result = engine.unwrap(source, plain).nn
          val produced = plain.position

          if produced > 0 then
            ensure(end + produced)
            plain.flip()
            plain.get(accumulator, end, produced)
            end += produced

          result.getStatus match
            case jns.SSLEngineResult.Status.OK =>
              val status = advance(result.getHandshakeStatus.nn)

              // The engine has no more to do with what is here if it took none of it and
              // gave nothing, and is not about to.
              continue =
                source.hasRemaining && key.isValid &&
                  (result.bytesConsumed > 0 || produced > 0 ||
                    status != jns.SSLEngineResult.HandshakeStatus.NEED_UNWRAP)

            case jns.SSLEngineResult.Status.BUFFER_UNDERFLOW =>
              continue = false

            case jns.SSLEngineResult.Status.CLOSED =>
              shut = true
              continue = false

            // The lane's buffer has room for the largest record there is.
            case _ =>
              shut = true
              continue = false

        if source.hasRemaining && !shut then
          val rest = jnio.ByteBuffer.allocate(source.remaining).nn
          rest.put(source)
          rest.flip()
          netCarry = rest

      catch case _: jns.SSLException =>
        outbound.clear()
        queued = 0L
        close()

      if key.isValid then
        if end > 0 && !handshaking && !closing then process(reactor)

        if shut then
          closing = true
          ended = true

        if key.isValid then write()

    // Do what the handshake asks for next, as far as that can be done without more from the
    // peer; the result is what it asks for after that. This is also what sends a session's
    // tickets after the handshake, and answers a request to change keys.
    private update def advance(status0: jns.SSLEngineResult.HandshakeStatus)
    :   jns.SSLEngineResult.HandshakeStatus =

      val engine = this.engine.nn
      var status = status0
      var continue = true

      while continue do status match
        // The engine's own work — a signature, a key agreement — is done here on the lane:
        // it is a few hundred microseconds for a connection, once.
        case jns.SSLEngineResult.HandshakeStatus.NEED_TASK =>
          var task = engine.getDelegatedTask

          while task != null do
            task.run()
            task = engine.getDelegatedTask

          status = engine.getHandshakeStatus.nn

        case jns.SSLEngineResult.HandshakeStatus.NEED_WRAP =>
          status = seal()

        case jns.SSLEngineResult.HandshakeStatus.FINISHED =>
          establish()
          status = engine.getHandshakeStatus.nn

        case _ =>
          if handshaking && status == jns.SSLEngineResult.HandshakeStatus.NOT_HANDSHAKING
          then establish()

          continue = false

      status

    // The handshake is over, and has chosen the protocol if the client offered a choice.
    private update def establish(): Unit =
      handshaking = false

      if engine.nn.getApplicationProtocol == "h2" then
        machine0 = Universal.cast[AnyRef](Http2.Machine(bodyLimit = inlineBodyLimit))
        protocol = Version2

    // Wrap a record which carries none of the connection's own bytes — a handshake message,
    // or the notice that the connection is closing — and send it.
    private update def seal(): jns.SSLEngineResult.HandshakeStatus =
      val out = lane.netOut
      out.clear()
      val result = engine.nn.wrap(empty, out).nn
      out.flip()
      emit(out)

      if result.getStatus == jns.SSLEngineResult.Status.CLOSED || !key.isValid
      then jns.SSLEngineResult.HandshakeStatus.NOT_HANDSHAKING
      else result.getHandshakeStatus.nn

    // Send ciphertext: to the channel, unless some is waiting already; and what the channel
    // will not take waits in `outCarry`.
    private update def emit(source: jnio.ByteBuffer): Unit =
      val carried = outCarry

      if carried != null && carried.hasRemaining then
        val joined = jnio.ByteBuffer.allocate(carried.remaining + source.remaining).nn
        joined.put(carried)
        joined.put(source)
        joined.flip()
        outCarry = joined
      else
        try channel.write(source) catch case _: java.io.IOException =>
          outbound.clear()
          queued = 0L
          close()

        if source.hasRemaining && key.isValid then
          val rest = jnio.ByteBuffer.allocate(source.remaining).nn
          rest.put(source)
          rest.flip()
          outCarry = rest
        else
          outCarry = null

    // Whether there is ciphertext which the channel has yet to take, after offering it.
    private update def stuck(): Boolean =
      val carried = outCarry

      if carried == null then false else
        try channel.write(carried) catch case _: java.io.IOException =>
          outbound.clear()
          queued = 0L
          close()

        if carried.hasRemaining && key.isValid then true else
          outCarry = null
          false

    // Wrap what is queued, as many buffers to a record as it will hold and as many records to
    // a write as the lane's buffer will, and send it; the result is whether the channel would
    // take no more.
    private update def encrypt(): Boolean =
      val engine = this.engine.nn
      var blocked = stuck()

      while !blocked && outbound.size > 0 && key.isValid do
        val out = lane.netOut
        var count = 0
        val held = outbound.size
        out.clear()

        while count < gather.length && count < held do
          gather(count) = outbound(count)
          count += 1

        try
          var continue = true

          while continue do
            val result = engine.wrap(gather, 0, count, out).nn
            queued -= result.bytesConsumed

            continue =
              result.getStatus == jns.SSLEngineResult.Status.OK && result.bytesConsumed > 0 &&
                gather(count - 1).nn.hasRemaining && out.remaining >= Lane.record

            if result.getStatus == jns.SSLEngineResult.Status.CLOSED then
              outbound.clear()
              queued = 0L
        catch case _: jns.SSLException =>
          outbound.clear()
          queued = 0L
          close()

        // Discard the buffers wrapped in full.
        var index = 0
        var whole = true

        while index < count do
          if whole && outbound.size > 0 && !gather(index).nn.hasRemaining then outbound.take()
          else whole = false

          gather(index) = null
          index += 1

        out.flip()
        if key.isValid then emit(out)
        blocked = outCarry != null

      blocked

    // Serve every complete request in the accumulator; pipelined requests are served
    // back-to-back, their responses queueing in order and leaving in as few writes as will
    // hold them: a write for each response is a system call for each, which costs several
    // times what serving the request does.
    private update def process(reactor: Reactor^): Unit =
      if protocol == Undetermined then sniff()

      protocol match
        case Version1  => pipeline(reactor)
        case Version2  => multiplex(reactor)
        case Escalated => relay()
        case _         => ()

    // Pass what has been read to the handler of an escalated connection.
    private update def relay(): Unit =
      if end > 0 then
        val bytes: Data = Array.unsafeFrozen(java.util.Arrays.copyOf(accumulator, end).nn)
        if inlet.nn.put(bytes) then paused = true
        end = 0

    // Tell the protocol from the first bytes: the preface, as far as they go, or anything else.
    private update def sniff(): Unit =
      var index = 0
      val count = if end < preface.length then end else preface.length
      while index < count && accumulator(index) == preface.readUnchecked(index) do index += 1

      if index < count then protocol = Version1 else if count == preface.length then
        machine0 = Universal.cast[AnyRef](Http2.Machine(bodyLimit = inlineBodyLimit))
        protocol = Version2

    // Give the HTTP/2 machine what has been read, serve the requests which that completes,
    // inline and in order, and write the frames of all their responses together.
    private update def multiplex(reactor: Reactor^): Unit =
      val machine = this.machine
      val used = machine.receive(accumulator, 0, end)

      if used > 0 then
        val remainder = end - used

        if remainder > 0
        then java.lang.System.arraycopy(accumulator, used, accumulator, 0, remainder)

        end = remainder

      deferring = true
      var slot = machine.next()

      while slot >= 0 do
        if machine.streaming(slot) then offload(slot, reactor) else answer(slot, reactor)
        slot = machine.next()

      var stream = machine.fed()

      while stream != 0 do
        feed(stream)
        stream = machine.fed()

      deferring = false
      settle()

    // Add what has arrived to the body of a request which is being served on its own thread,
    // and end it if that was the last of it, or if the stream has closed.
    private update def feed(stream: Int): Unit =
      val machine = this.machine
      val body = feeds.probe(stream, null)
      val slot = machine.slot(stream)

      if body != null then
        if slot < 0 then
          body.stop()
          feeds.discard(stream)
        else
          val data = machine.take(slot)
          if data.length > 0 then body.put(data)

          if machine.ended(slot) then
            body.stop()
            feeds.discard(stream)

    // Start a thread to serve a request whose body is to be read as it arrives.
    private update def offload(slot: Int, reactor: Reactor^): Unit =
      val machine = this.machine
      val stream = machine.id(slot)
      val lane0 = lane
      val key0 = key

      val body: Http2.Stream.Body =
        Http2.Stream.Body: count => lane0.post(Task(key0, Task.Consumed, stream, count))

      feeds.put(stream, body)

      reactor.offload
        ( lane,
          key,
          stream,
          machine.method(slot),
          machine.host(slot),
          machine.target(slot),
          machine.headers(slot),
          body,
          engine != null )

    // Write the frames which the machine has made, and close the connection if it is over.
    private update def settle(): Unit =
      if protocol == Version2 then
        val machine = this.machine
        queued += machine.flush(outbound)
        if machine.finished then closing = true

      if key.isValid && (closing || resumed || outbound.size > 0) then
        resumed = false
        write()

      relieve()

    // Do what a thread serving one of this connection's requests has asked for; `settle`
    // follows, once for however many tasks the lane had for the connection.
    update def perform(task: Task): Unit =
      task.kind match
        case Task.Head =>
          machine.head(task.stream, task.status, task.headers, task.ends)

        case Task.Chunk =>
          machine.data(task.stream, task.data, task.ends)
          waiting.add(task)

        case Task.Trailers =>
          machine.trailers(task.stream, task.headers)

        case Task.Reset =>
          machine.reset(task.stream, telekinesis.Http2.ErrorCode.InternalError)

        case Task.Consumed =>
          machine.consume(task.stream, task.status)

        case Task.Bytes =>
          queue(task.data)
          waiting.add(task)

        case Task.Finish =>
          closing = true

        case Task.Resume =>
          paused = false
          resumed = true

        case _ =>
          ()

    // Give back the permits of the tasks whose bytes are no longer held up here.
    private update def relieve(): Unit =
      // Each task is taken in turn, and one which must still wait goes to the back again: by
      // the end they are in the order they were in.
      var count = waiting.size

      while count > 0 do
        val task = waiting.take()
        count -= 1

        val clear =
          !key.isValid || queued <= highWater &&
            (task.kind != Task.Chunk || machine.backlog(task.stream) <= highWater)

        if clear then task.release() else waiting.add(task)

    // Serve one complete HTTP/2 request inline, as `serve` does one of HTTP/1.1: the response
    // becomes frames in the machine, which `multiplex` writes.
    private update def answer(slot: Int, reactor: Reactor^): Unit =
      val machine = this.machine
      val stream = machine.id(slot)
      val method = machine.method(slot)
      val body: Data = machine.body(slot)

      val bodyRef: AnyRef =
        if body.length == 0 then Universal.cast[AnyRef](Http.emptyBody())
        else Universal.cast[AnyRef](body.stream)

      val respond: Http.Connection.Respond^{this} = new Http.Connection.Respond:
        def apply(response: Http.Response^)(using Tactic[Truncation.Error]): Unit =
          val machine = Connection.this.machine
          val status = response.status.code

          // As for HTTP/1.1, a `Flowing` body is forced to completion on the lane: the
          // reactive front-end's non-blocking handler contract.
          val body: Data = response.body match
            case Http.Body.Fixed(data)     => if method == Http.Head then noData else data
            case Http.Body.Empty           => noData
            case Http.Body.Flowing(source) => source().memoize

          if trailing(response.textHeaders) then
            machine.head(stream, status, leading(response.textHeaders), false)
            if body.length > 0 then machine.data(stream, body, false)
            machine.trailers(stream, trailers(response.textHeaders))
          else if body.length == 0 then
            machine.head(stream, status, response.textHeaders, true)
          else
            machine.head(stream, status, response.textHeaders, false)
            machine.data(stream, body, true)

      val request =
        Http.Request
          ( method,
            2.0,
            machine.host(slot),
            machine.target(slot),
            machine.headers(slot),
            new Stream.Source[Data]:
              def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                Universal.cast[Stream[Data] over Credit](bodyRef) )

      val connection = new Http.Connection(request, engine != null, reactor.port, respond)

      // [by-name-receiver] response by-name captures connection it is delivered on
      scala.caps.unsafe.unsafeAssumeSeparate:
        given (Tactic[Truncation.Error]^) = Tactic.Throw()

        connection.respond:
          try reactor.invoke(connection)
          catch case Survivable(throwable) => reactor.errors.handle(throwable, connection)

    // Serve every complete HTTP/1.1 request in the accumulator.
    private update def pipeline(reactor: Reactor^): Unit =
      var continue = !closing
      deferring = true

      while continue do
        continue = false

        if headEnd < 0 then
          scanHead()

          if headEnd < 0 && end > headLimit then refuse(Http.RequestHeaderFieldsTooLarge)

        if headEnd >= 0 && pendingHead == null && !closing then parseHead(reactor)

        val head = if protocol == Version1 then pendingHead else null

        if head != null && !closing && end >= needed then
          serve(head, reactor)

          // Shift any pipelined remainder to the front and reset per-request state.
          val remainder = end - needed

          if remainder > 0
          then java.lang.System.arraycopy(accumulator, needed, accumulator, 0, remainder)

          end = remainder
          scanned = 0
          headEnd = -1
          pendingHead = null
          needed = -1

          if keep then continue = remainder > 0 else closing = true

      deferring = false

      // Also where a connection which is `closing` is closed, once its last response has gone.
      if key.isValid && (closing || outbound.size > 0) then write()

    // Scan newly-arrived bytes for the CRLFCRLF head terminator, resuming where the
    // previous scan stopped (backing up three bytes in case the terminator straddles
    // two reads).
    private update def scanHead(): Unit =
      var index = if scanned > 3 then scanned - 3 else 0

      while headEnd < 0 && index + 3 < end do
        if accumulator(index) == 13 && accumulator(index + 1) == 10 &&
          accumulator(index + 2) == 13 && accumulator(index + 3) == 10
        then headEnd = index + 4
        else index += 1

      scanned = end

    // Parse the completed head with the ordinary parser over a preset in-memory cursor,
    // which provably cannot block: a preset cursor is `static` — its `refill` never
    // pulls. Requests the fast path cannot serve inline leave for the fallback.
    private update def parseHead(reactor: Reactor^): Unit =
      recover:
        case error: Http.Request.Error =>
          refuse(SocketServer.errorStatus(error.reason))

      . protect:
        // The head is parsed in place: the cursor borrows the accumulator's first
        // `headEnd` bytes, which nothing writes until the parse has returned.
        val cursor = Universal.cast[Cursor[Data, {}]^](cursor0)
        cursor.repoint(Universal.cast[AnyRef](accumulator), headEnd)
        val head = Http.Request.parseHead(cursor)
        val facts = SocketServer.factsOf(head)

        if facts.chunked || SocketServer.expectsContinue(head, facts) ||
          SocketServer.isUpgrade(facts) ||
          facts.contentLength.or(0) > inlineBodyLimit
        then { if engine != null then entrust(reactor) else handoff(reactor) }
        else
          keep = SocketServer.keepAlive(head, facts)
          contentLength = facts.contentLength.or(0)
          needed = headEnd + contentLength
          pendingHead = head

    // Over TLS a connection cannot leave the reactor, which has its engine: its handler runs
    // on a thread of its own all the same, with the lane to read and write for it. The
    // thread-per-connection path takes the connection over from the request it has reached,
    // whose bytes it is given again, and the lane parses no more of them.
    private update def entrust(reactor: Reactor^): Unit =
      if outbound.size > 0 then write()
      val pipe = Inlet(lane, key)
      inlet = pipe
      protocol = Escalated
      reactor.escalate(pipe, Outlet(lane, key))
      relay()

    // Leave the reactor: cancel the key (flushing the cancellation with a
    // `selectNow()` on this lane's own selector, without which the channel may not
    // return to blocking mode), and hand the channel plus every accumulated byte to
    // the thread-per-connection path. No further events reach this connection — its
    // key is dead — so its state is abandoned wholesale.
    private update def handoff(reactor: Reactor^): Unit =
      // The responses to the pipelined requests before this one go first.
      if outbound.size > 0 then write()
      closing = true
      key.cancel()

      try
        key.selector.nn.selectNow()
        channel.configureBlocking(true)
        reactor.escalate(channel, java.util.Arrays.copyOfRange(accumulator, 0, end).nn)
      catch case _: java.io.IOException =>
        try channel.close() catch case _: java.io.IOException => ()

    // Serve one complete request inline: mint the body stream over the accumulated
    // bytes (zero-copy for the empty case; one bounded copy for a fixed body), run the
    // handler, and queue the serialized response.
    private update def serve(head: Http.Request.Head, reactor: Reactor^): Unit =
      val bodyRef: AnyRef =
        if contentLength == 0 then Universal.cast[AnyRef](Http.emptyBody())
        else
          val bodyData: Data =
            Universal.cast[Data](java.util.Arrays.copyOfRange(accumulator, headEnd, needed).nn)

          Universal.cast[AnyRef](bodyData.stream)

      val keep0 = keep

      val respond: Http.Connection.Respond^{this} = new Http.Connection.Respond:
        def apply(response: Http.Response^)(using Tactic[Truncation.Error]): Unit =
          val response2 = if keep0 then response else response + closeHeader
          val includeBody = head.method != Http.Head
          val upgrade = response2.status == Http.SwitchingProtocols

          response2.body match
            // The common case: the head and the handler's own frozen bytes go to the
            // channel as two buffers in one gathering write, with neither copied.
            case Http.Body.Fixed(data) if includeBody && !upgrade =>
              enqueue(Http.Response.serializeHead(response2, head.version), data)

            case Http.Body.Fixed(_) | Http.Body.Empty if !upgrade =>
              enqueue(Http.Response.serializeHead(response2, head.version))

            // `memoize` forces the whole serialized response, including a `Flowing`
            // body, to completion on the lane: the reactive front-end's non-blocking
            // handler contract. The result is one buffer, hence one channel write.
            case _ =>
              enqueue(Http.Response.serialize(response2, includeBody, head.version).memoize)

      val request =
        Http.Request
          ( head.method,
            head.version,
            head.host,
            head.target,
            head.headers,
            new Stream.Source[Data]:
              def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                Universal.cast[Stream[Data] over Credit](bodyRef) )

      val connection = new Http.Connection(request, engine != null, reactor.port, respond)

      // The handler's `Response^{connection}` is delivered over the same single-owner
      // connection it captures — self-aliasing by design, which the checker reads as a
      // clash. The one rim in this file, inherited from the `Respond` API shape; a
      // `consume`-typed `respond` (the planned follow-up) retires it.
      // [by-name-receiver] response by-name captures connection it is delivered on
      scala.caps.unsafe.unsafeAssumeSeparate:
        // A truncated write to the channel is thrown on the lane, whose loop handles it.
        given (Tactic[Truncation.Error]^) = Tactic.Throw()

        connection.respond:
          try reactor.invoke(connection)
          catch case Survivable(throwable) => reactor.errors.handle(throwable, connection)

    // Queue an error response and close once it drains.
    private update def refuse(status: Http.Status): Unit =
      val response = Http.Response(status)() + closeHeader
      // The server's own response has no body to cut short.
      given (Tactic[Truncation.Error]^) = Tactic.Throw()
      enqueue(Http.Response.serialize(response).memoize)
      closing = true

    private update def queue(bytes: Data): Unit =
      outbound.add(jnio.ByteBuffer.wrap(Universal.cast[scala.Array[Byte]](bytes)).nn)
      queued += Universal.cast[scala.Array[Byte]](bytes).length

    // A response is written at once unless more may follow it from the same read, and then
    // only when a gathering write is full.
    private update def enqueue(bytes: Data): Unit =
      queue(bytes)
      if !deferring || outbound.size >= gather.length then write()

    private update def enqueue(head: Data, body: Data): Unit =
      queue(head)
      queue(body)
      if !deferring || outbound.size >= gather.length then write()

    // Close the connection if its peer has sent nothing for too long, and nothing is being
    // done for it: an idle keep-alive connection, or one whose handshake or first request
    // never came. The thread-per-connection path does the same with a socket's read timeout.
    update def age(): Unit =
      val busy =
        outbound.size > 0 || protocol == Escalated || protocol == Version2 && !machine.idle

      if lane.tick - seen > idleTicks && !busy then depart()

    // Close the connection, of the server's own accord. An HTTP/2 peer is told that it is
    // closing, and which of its requests were served (RFC 9113 §6.8).
    update def depart(): Unit =
      if protocol == Version2 && key.isValid then
        machine.goAway()
        closing = true
        settle()
      else
        close()

    update def writable(): Unit =
      write()
      relieve()

    // The lane has done the tasks it had for this connection.
    update def tasked(): Unit = settle()

    // The buffers of one gathering write: a head and its body, or as many as thirty-two
    // pipelined responses, in one syscall. Cleared after each write so that an idle
    // keep-alive connection does not pin its last response's body.
    private val gather: scala.Array[jnio.ByteBuffer | Null]^ =
      new scala.Array[jnio.ByteBuffer | Null](64)

    private update def write(): Unit =
      var blocked = false

      if engine != null then blocked = encrypt() else
        try
          while !blocked && outbound.size > 0 do
            var count = 0
            val held = outbound.size

            while count < gather.length && count < held do
              gather(count) = outbound(count)
              count += 1

            queued -= channel.write(gather, 0, count)

            // Discard the buffers written in full; the first left partial blocks the rest.
            var index = 0

            while index < count do
              if !blocked && gather(index).nn.hasRemaining then blocked = true
              if !blocked then outbound.take()
              gather(index) = null
              index += 1
        catch case _: java.io.IOException =>
          outbound.clear()
          queued = 0L
          close()

      if key.isValid && !blocked && closing then
        finish()
        blocked = outCarry != null

      if key.isValid then
        if halted then { if queued <= lowWater then halted = false }
        else if queued > highWater then halted = true

        val interest =
          (if blocked then jnc.SelectionKey.OP_WRITE else 0) |
            (if halted || paused then 0 else jnc.SelectionKey.OP_READ)

        key.interestOps(interest)

    // The last response has gone. If the peer has finished too, the connection is closed;
    // otherwise only our side of it is, and whatever the peer still sends is read and dropped
    // until it finishes: closing a socket with bytes unread resets the connection, which can
    // destroy the response the peer has yet to read.
    private update def finish(): Unit =
      // Over TLS the peer is first told that the connection is closing, in a record of its own.
      if engine != null && !notified then
        notified = true
        engine.closeOutbound()
        try seal() catch case _: jns.SSLException => close()

      if key.isValid && outCarry == null then
        if ended then close() else if !finished then
          finished = true
          try channel.shutdownOutput() catch case _: java.io.IOException => close()

    update def close(): Unit =
      key.cancel()
      try channel.close() catch case _: java.io.IOException => ()

      // Those serving this connection's requests on other threads have nothing more to read,
      // and nothing to wait for.
      if inlet != null then inlet.nn.end()
      feeds.values.each(_.stop())
      feeds.clear()
      relieve()

  // One selector lane: a `Selector`, its registration mailbox, and a reusable read
  // buffer. The buffer is lane-confined, so one per lane suffices.
  private object Lane:
    // More than the largest TLS record there is, with all that may surround its payload.
    inline val record = 17408

  private final class Lane(val selector: jnc.Selector, secure: Boolean):
    val mailbox: Mailbox = Mailbox()
    val buffer: jnio.ByteBuffer = jnio.ByteBuffer.allocateDirect(65536).nn

    // For a TLS listener: where a record is unwrapped to, and where records are wrapped for
    // one write. Lane-confined, like the read buffer, and empty between uses.
    val plain: jnio.ByteBuffer = jnio.ByteBuffer.allocate(if secure then 2*Lane.record else 0).nn

    val netOut: jnio.ByteBuffer =
      jnio.ByteBuffer.allocateDirect(if secure then 8*Lane.record else 0).nn

    // A clock for the lane's connections: it advances once a second, more or less, when the
    // lane looks for those which have been idle too long.
    private val ticks: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
    private val swept: juc.atomic.AtomicLong = juc.atomic.AtomicLong(java.lang.System.nanoTime)

    def tick: Int = ticks.get()

    private def sweep(): Unit =
      val keys = selector.keys.nn.iterator.nn

      while keys.hasNext do
        val key = keys.next().nn
        if key.isValid then connection(key).age()

    // The reactor is stopping: close every connection, and the selector.
    def shutdown(): Unit =
      val keys = selector.keys.nn.iterator.nn

      while keys.hasNext do
        val key = keys.next().nn

        if key.isValid then
          connection(key).depart()
          if key.isValid then connection(key).close()

      try selector.close() catch case _: java.io.IOException => ()

    // Whether the selector has been woken since it last slept: the tasks of many handlers
    // wake it once.
    private val woken: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

    // Hand a freshly-accepted channel, or a task for one of this lane's connections, to this
    // lane and wake its selector.
    def post(item: AnyRef): Unit =
      mailbox.post(item)
      if woken.compareAndSet(false, true) then selector.wakeup()

    def adopt(channel: jnc.SocketChannel): Unit = post(channel)

    // The audited attachment recovery: `attachment` is `AnyRef` by JDK signature; the
    // connection was attached by this lane and is only ever recovered here, on its thread.
    private def connection(key: jnc.SelectionKey): Connection^ =
      Universal.cast[Connection^](key.attachment)

    def register(reactor: Reactor^): Unit =
      var item = mailbox.drain()

      // The connection whose tasks are being done: its frames are written when they all are.
      var busy: jnc.SelectionKey | Null = null

      while item != null do
        val task: Task | Null = item match
          case task: Task => task
          case _          => null

        if task != null then
          val last = busy

          if last != null && !Universal.eq(last, task.key) && last.isValid
          then connection(last).tasked()

          busy = task.key
          if !task.key.isValid then task.release() else connection(task.key).perform(task)
        else
          val channel = Universal.cast[jnc.SocketChannel](item)

          try
            channel.configureBlocking(false)
            channel.socket.nn.setTcpNoDelay(true)
            val key = channel.register(selector, jnc.SelectionKey.OP_READ).nn
            key.attach(new Connection(channel, key, this, reactor.secure()))
          catch case _: java.io.IOException =>
            try channel.close() catch case _: Exception => ()

        item = mailbox.drain()

      val last = busy
      if last != null && last.isValid then connection(last).tasked()

    def iterate(reactor: Reactor^): Unit =
      selector.select(1000L)
      woken.set(false)
      register(reactor)

      val ready = selector.selectedKeys.nn
      val iterator = ready.iterator.nn

      while iterator.hasNext do
        val key = iterator.next().nn
        iterator.remove()

        if key.isValid then
          val connection = this.connection(key)

          if key.isReadable then connection.readable(buffer, reactor)
          if key.isValid && key.isWritable then connection.writable()

      val now = java.lang.System.nanoTime

      if now - swept.get() >= 1000000000L then
        swept.set(now)
        ticks.incrementAndGet()
        sweep()

// The reactor itself: `loops` selector lanes plus a boss accept thread, started eagerly
// at construction; `stop()` closes the listener, wakes every lane, and joins the
// threads. Serves cleartext HTTP/1.1 with the handler run inline on the lane.
final class Reactor
  ( requested: Int, local: Boolean = true, loops: Int = 0, tls: Optional[Tls] = Unset )
  ( handler: (connection: Http.Connection) ?=> Http.Response^{connection} )
  ( using errorPage: Httpd.ErrorPage, loggable: (Httpd.Event is Loggable)^ ):

  import Reactor.*

  private[Reactor] def invoke(connection: Http.Connection): Http.Response^{connection} =
    handler(using connection)

  private[Reactor] def errors: Httpd.ErrorPage = errorPage

  // A TLS engine for a connection which has just been accepted, if this is a TLS listener:
  // configured as `SocketServer`'s listener is, to offer `h2` and then `http/1.1` by ALPN.
  private[Reactor] def secure(): jns.SSLEngine | Null =
    tls.lay(null: jns.SSLEngine | Null): tls =>
      val engine = tls.context.or(jns.SSLContext.getDefault.nn).createSSLEngine().nn
      val parameters = engine.getSSLParameters.nn
      engine.setUseClientMode(false)
      parameters.setApplicationProtocols(scala.Array[String | Null]("h2", "http/1.1"))
      tls.constrain(parameters)
      engine.setSSLParameters(parameters)
      engine.beginHandshake()
      engine

  private val listener: jnc.ServerSocketChannel =
    val channel = jnc.ServerSocketChannel.open().nn
    channel.configureBlocking(true)
    val address = jn.InetAddress.getByName(if local then "localhost" else "0.0.0.0").nn
    // The listen backlog, as `SocketServer`'s: the kernel caps it (128 on a default macOS).
    channel.bind(jn.InetSocketAddress(address, requested), 1024)
    channel

  // The port the reactor is bound to: `requested`, or the one the system chose if that was 0.
  val port: Int = listener.socket.nn.getLocalPort

  // The thread-per-connection twin, for connections the fast path cannot serve inline;
  // constructing it opens no socket — `serveConnection` is its in-process seam.
  private val fallback: SocketServer = SocketServer(port, local, tls)

  // Escalate a connection to the blocking path: by the time this is called, its key is
  // cancelled and the channel is back in blocking mode. The already-accumulated bytes
  // are replayed ahead of the channel, so the blocking loop re-parses the request head
  // it takes over — full replay semantics, exactly as if it had owned the socket from
  // accept. A virtual thread, as the thread-per-connection front-end would use; created
  // directly since the reactor holds no `Monitor`.
  private[Reactor] def escalate(channel: jnc.SocketChannel, buffered: scala.Array[Byte])
  :   Unit =

    Thread.ofVirtual.nn.start: () =>
      try
        channel.socket.nn.setSoTimeout(30000)

        val in: java.io.InputStream =
          java.io.SequenceInputStream
            ( java.io.ByteArrayInputStream(buffered), jnc.Channels.newInputStream(channel).nn )

        val out: java.io.OutputStream = jnc.Channels.newOutputStream(channel).nn
        fallback.serveConnection(handler)(in, out)
      catch case _: java.io.IOException => ()
      finally try channel.close() catch case _: java.io.IOException => ()

  // Escalate a TLS connection, which stays with its lane: the blocking path reads and writes
  // through the lane, which alone may use the connection's engine.
  private[Reactor] def escalate(in: java.io.InputStream, out: java.io.OutputStream): Unit =
    Thread.ofVirtual.nn.start: () =>
      try fallback.serveConnection(handler)(in, out)
      catch case _: java.io.IOException => ()
      finally try out.close() catch case _: java.io.IOException => ()

  // Serve one HTTP/2 request on a virtual thread of its own: one whose body is to be read as
  // it arrives, which a lane cannot wait for. The lane feeds `body`, and does what is posted
  // to it with the response: the thread has no other way to the connection.
  private[Reactor] def offload
    ( lane:    Lane,
      key:     jnc.SelectionKey,
      stream:  Int,
      method:  Http.Method,
      host:    urticose.Host,
      target:  Text,
      headers: List[Http.Header],
      body:    Http2.Stream.Body,
      secure:  Boolean )
  :   Unit =

    Thread.ofVirtual.nn.start: () =>
      val permits = juc.Semaphore(permitCount)

      def chunk(data: Data, ends: Boolean): Unit =
        // What is sent to a connection which has closed goes nowhere.
        if key.isValid then
          permits.acquire()
          lane.post(Task(key, Task.Chunk, stream, data = data, ends = ends, permits = permits))

      try
        val request =
          Http.Request
            ( method,
              2.0,
              host,
              target,
              headers,
              new Stream.Source[Data]:
                def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                  zephyrine.Stream(body.stream.records) )

        val respond: Http.Connection.Respond^ = new Http.Connection.Respond:
          def apply(response: Http.Response^)(using Tactic[Truncation.Error]): Unit =
            val status = response.status.code
            val all = response.textHeaders
            val trailed = trailing(all)
            val head = if trailed then leading(all) else all

            def end(): Unit =
              if trailed then lane.post(Task(key, Task.Trailers, stream, headers = trailers(all)))
              else chunk(noData, true)

            response.body match
              case Http.Body.Fixed(data) if method != Http.Head && data.length > 0 =>
                lane.post(Task(key, Task.Head, stream, status, head))
                chunk(data, !trailed)
                if trailed then end()

              case Http.Body.Fixed(_) | Http.Body.Empty =>
                lane.post(Task(key, Task.Head, stream, status, head, ends = !trailed))
                if trailed then end()

              case Http.Body.Flowing(source) =>
                lane.post(Task(key, Task.Head, stream, status, head))

                if method != Http.Head then
                  source().drain: region => range => chunk(region.materialize(range), false)

                end()

        val connection = new Http.Connection(request, secure, port, respond)

        // [by-name-receiver] response by-name captures connection it is delivered on
        scala.caps.unsafe.unsafeAssumeSeparate:
          given (Tactic[Truncation.Error]^) = Tactic.Throw()

          connection.respond:
            try invoke(connection)
            catch case Survivable(throwable) => errors.handle(throwable, connection)

      catch case _: Exception => lane.post(Task(key, Task.Reset, stream))

  private val count: Int =
    if loops > 0 then loops else Runtime.getRuntime.nn.availableProcessors

  // An untracked JDK atomic rather than a `var` needing a `Stateful` classification:
  // the flag is read by every lane thread and written once by `stop()`.
  private val running: Atomic[Boolean] = Atomic(true)

  private val fleet: Array[Lane]^{} =
    Array.tabulate(count): index => Lane(jnc.Selector.open().nn, tls.present)

  private val threads: Array[Thread]^{} =
    Array.tabulate(count): index =>
      val lane = fleet.readUnchecked(index)

      // Daemon: the reactor must never pin a JVM whose main thread has ended (the
      // zio-http Netty wedge, avoided); `stop()` still joins for orderly shutdown.
      Thread.ofPlatform.nn.daemon(true).nn.name(s"scintillate-lane-$index").nn.start: () =>
        while running() do lane.iterate(this)
        lane.shutdown()

      . nn

  // The boss thread: a blocking accept loop distributing connections round-robin. A
  // platform thread too: it spends its life in `accept()`.
  private val boss: Thread =
    Thread.ofPlatform.nn.daemon(true).nn.name("scintillate-accept").nn.start: () =>
      var next = 0

      while running() do
        try
          val channel = listener.accept().nn
          fleet.readUnchecked(next).adopt(channel)
          next = (next + 1)%count
        catch case _: java.io.IOException => ()

    . nn

  def stop(): Unit =
    running() = false
    try listener.close() catch case _: java.io.IOException => ()

    var index = 0

    while index < count do
      fleet.readUnchecked(index).selector.wakeup()
      index += 1

    boss.join()
    index = 0

    while index < count do
      threads.readUnchecked(index).join()
      index += 1
