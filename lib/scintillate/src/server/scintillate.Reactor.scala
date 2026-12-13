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

import anticipation.*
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
// reactor for the thread-per-connection path (the fallback hand-off; TLS listeners
// bypass the reactor wholesale, taking ALPN-negotiated h2 with them).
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

  // Per-connection state, confined to its owning lane: the one class here whose
  // confinement the checker is asked to prove. Exclusive and stateful, like the
  // zephyrine kernel's stage types; the lane is the only thread that ever calls these
  // members, so the exclusivity is genuinely single-owner.
  private final class Connection(val channel: jnc.SocketChannel, val key: jnc.SelectionKey)
  extends scala.caps.ExclusiveCapability, scala.caps.Stateful:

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

    // Serialized responses awaiting the channel: normally drained immediately after
    // serving; a partial write leaves the remainder here with `OP_WRITE` armed.
    // `queued` accounts the outstanding bytes (the write side's natural `Credit`
    // measure); `halted` records that read interest has been withdrawn until the
    // queue drains — the explicit backpressure a slow reader earns.
    private val outbound: java.util.ArrayDeque[jnio.ByteBuffer] = java.util.ArrayDeque()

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

      val count = try channel.read(buffer) catch case _: java.io.IOException => -1

      if count < 0 then
        // Half-close: everything complete was served as it arrived, so any remainder
        // is an unfinishable fragment. Let queued responses drain, then close.
        closing = true
        ended = true
        if outbound.isEmpty then close()
      else if count > 0 && !closing then
        buffer.flip()
        ensure(end + count)
        buffer.get(accumulator, end, count)
        end += count
        process(reactor)

    // Serve every complete request in the accumulator; pipelined requests are served
    // back-to-back, their responses queueing in order and leaving in as few writes as will
    // hold them: a write for each response is a system call for each, which costs several
    // times what serving the request does.
    private update def process(reactor: Reactor^): Unit =
      var continue = !closing
      deferring = true

      while continue do
        continue = false

        if headEnd < 0 then
          scanHead()

          if headEnd < 0 && end > headLimit then refuse(Http.RequestHeaderFieldsTooLarge)

        if headEnd >= 0 && pendingHead == null && !closing then parseHead(reactor)

        val head = pendingHead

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
      if key.isValid && (closing || !outbound.isEmpty) then write()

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
        then handoff(reactor)
        else
          keep = SocketServer.keepAlive(head, facts)
          contentLength = facts.contentLength.or(0)
          needed = headEnd + contentLength
          pendingHead = head

    // Leave the reactor: cancel the key (flushing the cancellation with a
    // `selectNow()` on this lane's own selector, without which the channel may not
    // return to blocking mode), and hand the channel plus every accumulated byte to
    // the thread-per-connection path. No further events reach this connection — its
    // key is dead — so its state is abandoned wholesale.
    private update def handoff(reactor: Reactor^): Unit =
      // The responses to the pipelined requests before this one go first.
      if !outbound.isEmpty then write()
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
            new Spring[Data]:
              def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                Universal.cast[Stream[Data] over Credit](bodyRef) )

      val connection = new Http.Connection(request, false, reactor.port, respond)

      // The handler's `Response^{connection}` is delivered over the same single-owner
      // connection it captures — self-aliasing by design, which the checker reads as a
      // clash. The one rim in this file, inherited from the `Respond` API shape; a
      // `consume`-typed `respond` (the planned follow-up) retires it.
      // [by-name-receiver] response by-name captures connection it is delivered on
      scala.caps.unsafe.unsafeAssumeSeparate:
        // A truncated write to the channel is thrown on the lane, whose loop handles it.
        given (Tactic[Truncation.Error]^) = ThrowTactic()

        connection.respond:
          try reactor.invoke(connection)
          catch case Survivable(throwable) => reactor.errors.handle(throwable, connection)

    // Queue an error response and close once it drains.
    private update def refuse(status: Http.Status): Unit =
      val response = Http.Response(status)() + closeHeader
      // The server's own response has no body to cut short.
      given (Tactic[Truncation.Error]^) = ThrowTactic()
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

    update def writable(): Unit = write()

    // The buffers of one gathering write: a head and its body, or as many as thirty-two
    // pipelined responses, in one syscall. Cleared after each write so that an idle
    // keep-alive connection does not pin its last response's body.
    private val gather: scala.Array[jnio.ByteBuffer | Null]^ =
      new scala.Array[jnio.ByteBuffer | Null](64)

    private update def write(): Unit =
      var blocked = false

      try
        while !blocked && !outbound.isEmpty do
          var count = 0
          val pending = outbound.iterator.nn

          while count < gather.length && pending.hasNext do
            gather(count) = pending.next()
            count += 1

          queued -= channel.write(gather, 0, count)

          // Discard the buffers written in full; the first left partial blocks the rest.
          var index = 0

          while index < count do
            if !blocked && gather(index).nn.hasRemaining then blocked = true
            if !blocked then outbound.poll()
            gather(index) = null
            index += 1
      catch case _: java.io.IOException =>
        outbound.clear()
        queued = 0L
        close()

      if key.isValid then
        if halted then { if queued <= lowWater then halted = false }
        else if queued > highWater then halted = true

        val interest =
          (if blocked then jnc.SelectionKey.OP_WRITE else 0) |
            (if halted then 0 else jnc.SelectionKey.OP_READ)

        key.interestOps(interest)
        if !blocked && closing then finish()

    // The last response has gone. If the peer has finished too, the connection is closed;
    // otherwise only our side of it is, and whatever the peer still sends is read and dropped
    // until it finishes: closing a socket with bytes unread resets the connection, which can
    // destroy the response the peer has yet to read.
    private update def finish(): Unit =
      if ended then close() else if !finished then
        finished = true
        try channel.shutdownOutput() catch case _: java.io.IOException => close()

    update def close(): Unit =
      key.cancel()
      try channel.close() catch case _: java.io.IOException => ()

  // One selector lane: a `Selector`, its registration mailbox, and a reusable read
  // buffer. The buffer is lane-confined, so one per lane suffices.
  private final class Lane(val selector: jnc.Selector):
    val mailbox: Mailbox = Mailbox()
    val buffer: jnio.ByteBuffer = jnio.ByteBuffer.allocateDirect(65536).nn

    // Hand a freshly-accepted channel to this lane and wake its selector.
    def adopt(channel: jnc.SocketChannel): Unit =
      mailbox.post(channel)
      selector.wakeup()

    def register(): Unit =
      var item = mailbox.drain()

      while item != null do
        val channel = Universal.cast[jnc.SocketChannel](item)

        try
          channel.configureBlocking(false)
          channel.socket.nn.setTcpNoDelay(true)
          val key = channel.register(selector, jnc.SelectionKey.OP_READ).nn
          key.attach(Connection(channel, key))
        catch case _: java.io.IOException => try channel.close() catch case _: Exception => ()

        item = mailbox.drain()

    def iterate(reactor: Reactor^): Unit =
      selector.select()
      register()

      val ready = selector.selectedKeys.nn
      val iterator = ready.iterator.nn

      while iterator.hasNext do
        val key = iterator.next().nn
        iterator.remove()

        if key.isValid then
          // The audited attachment recovery: `attachment` is `AnyRef` by JDK signature;
          // the connection was attached by this lane and is only ever recovered here.
          val connection = Universal.cast[Connection^](key.attachment)

          if key.isReadable then connection.readable(buffer, reactor)
          if key.isValid && key.isWritable then connection.writable()

// The reactor itself: `loops` selector lanes plus a boss accept thread, started eagerly
// at construction; `stop()` closes the listener, wakes every lane, and joins the
// threads. Serves cleartext HTTP/1.1 with the handler run inline on the lane.
final class Reactor
  ( requested: Int, local: Boolean = true, loops: Int = 0 )
  ( handler: (connection: Http.Connection) ?=> Http.Response^{connection} )
  ( using errorPage: WebserverErrorPage, loggable: (Httpd.Event is Loggable)^ ):

  import Reactor.*

  private[Reactor] def invoke(connection: Http.Connection): Http.Response^{connection} =
    handler(using connection)

  private[Reactor] def errors: WebserverErrorPage = errorPage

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
  private val fallback: SocketServer = SocketServer(port, local)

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

  private val count: Int =
    if loops > 0 then loops else Runtime.getRuntime.nn.availableProcessors

  // An untracked JDK atomic rather than a `var` needing a `Stateful` classification:
  // the flag is read by every lane thread and written once by `stop()`.
  private val running: Atomic[Boolean] = Atomic(true)

  private val fleet: Array[Lane]^{} =
    Array.tabulate(count): index => Lane(jnc.Selector.open().nn)

  private val threads: Array[Thread]^{} =
    Array.tabulate(count): index =>
      val lane = fleet.readUnchecked(index)

      // Daemon: the reactor must never pin a JVM whose main thread has ended (the
      // zio-http Netty wedge, avoided); `stop()` still joins for orderly shutdown.
      Thread.ofPlatform.nn.daemon(true).nn.name(s"scintillate-lane-$index").nn.start: () =>
        while running() do lane.iterate(this)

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
