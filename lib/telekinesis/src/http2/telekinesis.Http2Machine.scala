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

import java.nio as jnio

import scala.caps

import anticipation.*
import gossamer.*
import rudiments.*
import urticose.*
import vacuous.*

import Http2.{ErrorCode, Flags}

// The server's side of one HTTP/2 connection (RFC 9113), with no I/O of its own: its owner
// gives it the bytes it has read (`receive`), takes from it the requests which those complete
// (`next`), answers them (`head`, `data`, `trailers`), and takes the bytes there are to write
// (`flush`). Nothing here blocks, locks or starts a thread, so a selector loop can serve every
// stream of a connection on the thread which read it, and write what one read's requests
// produced in one go. What a peer does wrong is answered here — with `RST_STREAM`, or with
// `GOAWAY` and `dead` — rather than raised.
//
// A stream is a *slot*: an index into the arrays which hold the streams' state, taken when its
// request arrives and given back when it has been answered, so a request costs no object for
// its stream. A slot is good only until the stream closes, which the peer may do at any time:
// between calls to `receive`, a stream is named by its id, and `slot` finds it again or not.
object Http2Machine:
  def apply(window: Int = 1 << 20, maxStreams: Int = 128, bodyLimit: Int = 65536)
  :   Http2Machine^ =

    new Http2Machine(window, maxStreams, bodyLimit)

  private val preface: Data =
    Array.unsafeFrozen("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n".getBytes("US-ASCII").nn)

  // The largest frame the machine accepts: it never advertises more than the default.
  private inline val frameLimit = 16384

  // The most header-block bytes a request may arrive with, over however many frames.
  private inline val blockLimit = 65536

  // A body this small is copied in among the frames; a larger one is written from where it is.
  private inline val copyLimit = 1024

  // What the peer may send over a connection before any of it is consumed.
  private inline val connectionWindow = 1 << 24

  // A slot's state.
  private inline val RemoteClosed = 1  // the request is complete
  private inline val LocalClosed = 2   // the response is complete
  private inline val Streaming = 4     // the request's body is taken as it arrives
  private inline val Ends = 8          // the last of the parked data ends the stream
  private inline val Stalled = 16      // in the queue of streams with parked data
  private inline val Fed = 32          // in the queue of streams with body to take

  private val statuses: Array[Text]^{} =
    val texts = new scala.Array[Text](600)
    var code = 0

    while code < 600 do
      texts(code) = java.lang.Integer.toString(code).nn.tt
      code += 1

    Array.unsafeFrozen(texts)

  // Stream ids are queued boxed: the JDK has no queue of `Int`s, and one of our own would be
  // a second exclusive object inside the machine, which the separation checker cannot follow.
  private type Queue = java.util.ArrayDeque[java.lang.Integer]

  private def enqueue(queue: Queue, id: Int): Unit = queue.add(java.lang.Integer.valueOf(id))

  // The oldest id in the queue, or zero if it is empty.
  private def dequeue(queue: Queue): Int =
    val id = queue.poll()
    if id == null then 0 else id.intValue

  // Part of a response which its stream's window had no room for: body, or a header block of
  // trailers, which goes after the body which was parked before it.
  private final class Parked(val bytes: Data, val trailers: Boolean)

final class Http2Machine private (window: Int, maxStreams: Int, bodyLimit: Int)
extends caps.ExclusiveCapability, caps.Stateful:
  import Http2Machine.*
  import Hpack.Field

  private val decoder: Hpack^ = new Hpack(4096)

  // ── The connection ───────────────────────────────────────────────────────────────────────

  private var prefaced: Int = 0
  private var dead0: Boolean = false
  private var leaving: Boolean = false
  private var lastStream: Int = 0
  private var served: Int = 0
  private var strikes: Int = 0

  // A header block which is still arriving, over `CONTINUATION` frames.
  private var continuing: Int = 0
  private var fragmentEnds: Boolean = false
  private var fragment: scala.Array[Byte]^ = new scala.Array[Byte](0)
  private var fragmentLength: Int = 0

  // What the peer allows: the window each new stream starts with, the largest frame, and what
  // is left of the connection's window.
  private var peerWindow: Int = 65535
  private var peerFrame: Int = 16384
  private var sendWindow: Long = 65535L

  // What the peer may still send, and how much of what it has sent is yet to be given back.
  private var receiveWindow: Int = connectionWindow
  private var unreplenished: Int = 0

  // ── The streams ──────────────────────────────────────────────────────────────────────────

  private var capacity: Int = 8
  private var active: Int = 0
  private var ids: scala.Array[Int]^ = new scala.Array[Int](8)
  private var states: scala.Array[Int]^ = new scala.Array[Int](8)
  private var sendWindows: scala.Array[Int]^ = new scala.Array[Int](8)
  private var receiveWindows: scala.Array[Int]^ = new scala.Array[Int](8)
  private var consumed: scala.Array[Int]^ = new scala.Array[Int](8)
  private var methods: scala.Array[Http.Method | Null]^ = new scala.Array[Http.Method | Null](8)
  private var hosts: scala.Array[Host | Null]^ = new scala.Array[Host | Null](8)
  private var targets: scala.Array[Text | Null]^ = new scala.Array[Text | Null](8)

  private var headerLists: scala.Array[List[Http.Header] | Null]^ =
    new scala.Array[List[Http.Header] | Null](8)

  // A request's body as it arrives: `expected` is its `content-length`, or -1.
  private var bodies: scala.Array[scala.Array[Byte] | Null]^ =
    new scala.Array[scala.Array[Byte] | Null](8)

  private var bodyLengths: scala.Array[Int]^ = new scala.Array[Int](8)
  private var expected: scala.Array[Int]^ = new scala.Array[Int](8)

  // A response's body which the windows had no room for, and how much of its first part has
  // gone.
  private var parked: scala.Array[java.util.ArrayDeque[Parked] | Null]^ =
    new scala.Array[java.util.ArrayDeque[Parked] | Null](8)

  private var parkedOffsets: scala.Array[Int]^ = new scala.Array[Int](8)

  // The slots which are free, and a hash table from a stream's id to its slot, plus one: open
  // addressing with linear probing, at most half full.
  private var free: scala.Array[Int]^ = scala.Array.tabulate(8)(7 - _)
  private var index: scala.Array[Int]^ = new scala.Array[Int](16)

  // Queues of stream ids: of the requests which are ready to be answered, of those which have
  // body to take, and of those whose responses are waiting for the connection's window.
  private val ready: Queue = new java.util.ArrayDeque[java.lang.Integer]()
  private val feeds: Queue = new java.util.ArrayDeque[java.lang.Integer]()
  private val stalled: Queue = new java.util.ArrayDeque[java.lang.Integer]()

  // ── What there is to write ───────────────────────────────────────────────────────────────

  // Frames are written into `out`. A body too large to copy stays where it is: a *cut* records
  // where in `out` it belongs.
  private var out: scala.Array[Byte]^ = new scala.Array[Byte](512)
  private var outLength: Int = 0
  private var cuts: Int = 0
  private var cutPositions: scala.Array[Int]^ = new scala.Array[Int](4)
  private var cutOffsets: scala.Array[Int]^ = new scala.Array[Int](4)
  private var cutLengths: scala.Array[Int]^ = new scala.Array[Int](4)
  private var cutBodies: scala.Array[Data | Null]^ = new scala.Array[Data | Null](4)
  private var cutTotal: Long = 0L

  greet()

  // The connection can go no further: its owner should write what `flush` has, and close it.
  def dead: Boolean = dead0

  // The connection is being wound up, and its last stream has closed.
  def finished: Boolean = dead0 || leaving && active == 0

  def idle: Boolean = active == 0

  // ── Output ───────────────────────────────────────────────────────────────────────────────

  private update def ensure(extra: Int): Unit =
    if outLength + extra > out.length then
      var size = out.length*2
      while outLength + extra > size do size *= 2
      val grown = new scala.Array[Byte](size)
      java.lang.System.arraycopy(out, 0, grown, 0, outLength)
      out = grown

  private update def int(value: Int): Unit =
    out(outLength) = (value >>> 24).toByte
    out(outLength + 1) = (value >>> 16).toByte
    out(outLength + 2) = (value >>> 8).toByte
    out(outLength + 3) = value.toByte
    outLength += 4

  // A frame's nine-byte header; room for `length` more bytes is made too.
  private update def frame(length: Int, kind: Int, flags: Int, stream: Int): Unit =
    ensure(9 + length)
    out(outLength) = (length >>> 16).toByte
    out(outLength + 1) = (length >>> 8).toByte
    out(outLength + 2) = length.toByte
    out(outLength + 3) = kind.toByte
    out(outLength + 4) = flags.toByte
    outLength += 5
    int(stream)

  private update def setting(id: Int, value: Int): Unit =
    out(outLength) = (id >>> 8).toByte
    out(outLength + 1) = id.toByte
    outLength += 2
    int(value)

  // The server's preface: its settings, and the rest of the connection's window.
  private update def greet(): Unit =
    frame(18, 0x4, 0, 0)
    setting(0x3, maxStreams)
    setting(0x4, window)
    setting(0x6, blockLimit)
    frame(4, 0x8, 0, 0)
    int(connectionWindow - 65535)

  private update def rst(stream: Int, code: ErrorCode): Unit =
    frame(4, 0x3, 0, stream)
    int(code.code.toInt)

  private update def windowUpdate(stream: Int, increment: Int): Unit =
    frame(4, 0x8, 0, stream)
    int(increment)

  // A connection error (RFC 9113 §5.4.1): say why, and stop.
  private update def fail(code: ErrorCode): Unit =
    if !dead0 then
      frame(8, 0x7, 0, 0)
      int(lastStream)
      int(code.code.toInt)
      dead0 = true

  // Tell the peer that no stream after the last it opened will be served; those which are
  // open are finished, and then the connection is `finished`.
  update def goAway(): Unit =
    if !leaving && !dead0 then
      frame(8, 0x7, 0, 0)
      int(lastStream)
      int(0)
      leaving = true

  private update def cut(body: Data, offset: Int, length: Int): Unit =
    if cuts == cutPositions.length then
      val size = cuts*2
      val positions = new scala.Array[Int](size)
      val offsets = new scala.Array[Int](size)
      val lengths = new scala.Array[Int](size)
      val bodies = new scala.Array[Data | Null](size)
      java.lang.System.arraycopy(cutPositions, 0, positions, 0, cuts)
      java.lang.System.arraycopy(cutOffsets, 0, offsets, 0, cuts)
      java.lang.System.arraycopy(cutLengths, 0, lengths, 0, cuts)
      java.lang.System.arraycopy(cutBodies, 0, bodies, 0, cuts)
      cutPositions = positions
      cutOffsets = offsets
      cutLengths = lengths
      cutBodies = bodies

    cutPositions(cuts) = outLength
    cutOffsets(cuts) = offset
    cutLengths(cuts) = length
    cutBodies(cuts) = body
    cutTotal += length
    cuts += 1

  // Whether there is anything to write.
  def pending: Boolean = outLength > 0

  // Move everything there is to write onto the end of `queue`, in order, as buffers which
  // nothing here will touch again; the result is the count of their bytes.
  update def flush(queue: java.util.ArrayDeque[jnio.ByteBuffer]): Long =
    if outLength == 0 then 0L else
      val frames = java.util.Arrays.copyOf(out, outLength).nn
      var position = 0
      var cut = 0

      while cut < cuts do
        val next = cutPositions(cut)
        if next > position then queue.add(jnio.ByteBuffer.wrap(frames, position, next - position))

        queue.add:
          jnio.ByteBuffer.wrap(Array.unsafeJvm(cutBodies(cut).nn), cutOffsets(cut), cutLengths(cut))

        cutBodies(cut) = null
        position = next
        cut += 1

      if outLength > position
      then queue.add(jnio.ByteBuffer.wrap(frames, position, outLength - position))

      val total = outLength + cutTotal
      if out.length > 65536 then out = new scala.Array[Byte](512)
      outLength = 0
      cuts = 0
      cutTotal = 0L
      total

  // ── The table of streams ─────────────────────────────────────────────────────────────────

  // The slot of the stream `id`, or -1 if it is not open.
  def slot(id: Int): Int =
    val mask = index.length - 1
    var position = (id >>> 1) & mask
    var found = -1
    var continue = true

    while continue do
      val entry = index(position)

      if entry == 0 then continue = false else if ids(entry - 1) == id then
        found = entry - 1
        continue = false
      else position = (position + 1) & mask

    found

  private update def enlarge(): Unit =
    val size = capacity*2
    val ids2 = new scala.Array[Int](size)
    val states2 = new scala.Array[Int](size)
    val sendWindows2 = new scala.Array[Int](size)
    val receiveWindows2 = new scala.Array[Int](size)
    val consumed2 = new scala.Array[Int](size)
    val methods2 = new scala.Array[Http.Method | Null](size)
    val hosts2 = new scala.Array[Host | Null](size)
    val targets2 = new scala.Array[Text | Null](size)
    val headerLists2 = new scala.Array[List[Http.Header] | Null](size)
    val bodies2 = new scala.Array[scala.Array[Byte] | Null](size)
    val bodyLengths2 = new scala.Array[Int](size)
    val expected2 = new scala.Array[Int](size)
    val parked2 = new scala.Array[java.util.ArrayDeque[Parked] | Null](size)
    val parkedOffsets2 = new scala.Array[Int](size)
    val free2 = new scala.Array[Int](size)
    val index2 = new scala.Array[Int](size*2)
    java.lang.System.arraycopy(ids, 0, ids2, 0, capacity)
    java.lang.System.arraycopy(states, 0, states2, 0, capacity)
    java.lang.System.arraycopy(sendWindows, 0, sendWindows2, 0, capacity)
    java.lang.System.arraycopy(receiveWindows, 0, receiveWindows2, 0, capacity)
    java.lang.System.arraycopy(consumed, 0, consumed2, 0, capacity)
    java.lang.System.arraycopy(methods, 0, methods2, 0, capacity)
    java.lang.System.arraycopy(hosts, 0, hosts2, 0, capacity)
    java.lang.System.arraycopy(targets, 0, targets2, 0, capacity)
    java.lang.System.arraycopy(headerLists, 0, headerLists2, 0, capacity)
    java.lang.System.arraycopy(bodies, 0, bodies2, 0, capacity)
    java.lang.System.arraycopy(bodyLengths, 0, bodyLengths2, 0, capacity)
    java.lang.System.arraycopy(expected, 0, expected2, 0, capacity)
    java.lang.System.arraycopy(parked, 0, parked2, 0, capacity)
    java.lang.System.arraycopy(parkedOffsets, 0, parkedOffsets2, 0, capacity)

    // Every old slot is in use; the new ones are free.
    var slot = 0

    while slot < capacity do
      free2(slot) = size - 1 - slot
      var position = (ids2(slot) >>> 1) & (size*2 - 1)
      while index2(position) != 0 do position = (position + 1) & (size*2 - 1)
      index2(position) = slot + 1
      slot += 1

    ids = ids2
    states = states2
    sendWindows = sendWindows2
    receiveWindows = receiveWindows2
    consumed = consumed2
    methods = methods2
    hosts = hosts2
    targets = targets2
    headerLists = headerLists2
    bodies = bodies2
    bodyLengths = bodyLengths2
    expected = expected2
    parked = parked2
    parkedOffsets = parkedOffsets2
    free = free2
    index = index2
    capacity = size

  // Take a slot for the stream `id`.
  private update def open(id: Int): Int =
    if active == capacity then enlarge()
    val slot = free(capacity - active - 1)
    val mask = index.length - 1
    var position = (id >>> 1) & mask
    while index(position) != 0 do position = (position + 1) & mask
    index(position) = slot + 1
    active += 1
    ids(slot) = id
    states(slot) = 0
    sendWindows(slot) = peerWindow
    receiveWindows(slot) = window
    consumed(slot) = 0
    bodyLengths(slot) = 0
    expected(slot) = -1
    parkedOffsets(slot) = 0
    slot

  // Give a slot back. The entries which follow it in its run of the hash table are moved up,
  // so that none is cut off from where its probing begins.
  private update def release(slot: Int): Unit =
    val mask = index.length - 1
    var position = (ids(slot) >>> 1) & mask
    while index(position) != slot + 1 do position = (position + 1) & mask
    var next = (position + 1) & mask

    while index(next) != 0 do
      val home = (ids(index(next) - 1) >>> 1) & mask

      if ((next - home) & mask) >= ((next - position) & mask) then
        index(position) = index(next)
        position = next

      next = (next + 1) & mask

    index(position) = 0
    ids(slot) = 0
    states(slot) = LocalClosed | RemoteClosed
    methods(slot) = null
    hosts(slot) = null
    targets(slot) = null
    headerLists(slot) = null
    bodies(slot) = null
    parked(slot) = null
    active -= 1
    free(capacity - active - 1) = slot

  // A stream error (RFC 9113 §5.4.2): the stream is over, and the connection carries on.
  private update def abandon(slot: Int, code: ErrorCode): Unit =
    val id = ids(slot)
    val streaming = (states(slot) & Streaming) != 0
    rst(id, code)
    release(slot)
    if streaming then enqueue(feeds, id)

  // ── Input ────────────────────────────────────────────────────────────────────────────────

  // Take the `length` bytes of `source` from `offset`, which follow those taken before. The
  // result is how many of them were used: the rest are the start of a frame which is not all
  // there, and are to be given again, with what follows them.
  update def receive(source: scala.Array[Byte], offset: Int, length: Int): Int =
    val end = offset + length
    var position = offset

    while prefaced < preface.length && position < end && !dead0 do
      if source(position) != preface.readUnchecked(prefaced) then dead0 = true else
        prefaced += 1
        position += 1

    var continue = prefaced == preface.length && !dead0

    while continue && end - position >= 9 do
      val size =
        ((source(position) & 0xff) << 16) | ((source(position + 1) & 0xff) << 8) |
          (source(position + 2) & 0xff)

      if size > frameLimit then
        fail(ErrorCode.FrameSizeError)
        continue = false
      else if end - position < 9 + size then continue = false else
        val kind = source(position + 3) & 0xff
        val flags = source(position + 4) & 0xff

        val stream =
          ((source(position + 5) & 0x7f) << 24) | ((source(position + 6) & 0xff) << 16) |
            ((source(position + 7) & 0xff) << 8) | (source(position + 8) & 0xff)

        accept(source, position + 9, size, kind, flags, stream)
        position += 9 + size
        continue = !dead0

    // A peer which sends little but what must be answered or undone is an attack.
    if strikes > 1000 + served*4 then fail(ErrorCode.EnhanceYourCalm)

    position - offset

  private def int(source: scala.Array[Byte], offset: Int): Int =
    ((source(offset) & 0xff) << 24) | ((source(offset + 1) & 0xff) << 16) |
      ((source(offset + 2) & 0xff) << 8) | (source(offset + 3) & 0xff)

  private update def accept
    ( source: scala.Array[Byte], start: Int, size: Int, kind: Int, flags: Int, stream: Int )
  :   Unit =

    if continuing != 0 && (kind != 0x9 || stream != continuing) then fail(ErrorCode.ProtocolError)
    else kind match
      case 0x0 => data(source, start, size, flags, stream)
      case 0x1 => headers(source, start, size, flags, stream)

      case 0x2 =>
        if stream == 0 then fail(ErrorCode.ProtocolError)
        else if size != 5 then
          val slot = this.slot(stream)
          if slot >= 0 then abandon(slot, ErrorCode.FrameSizeError)
          else rst(stream, ErrorCode.FrameSizeError)

      case 0x3 =>
        if size != 4 then fail(ErrorCode.FrameSizeError)
        else if stream == 0 || stream > lastStream then fail(ErrorCode.ProtocolError) else
          val slot = this.slot(stream)
          strikes += 1

          if slot >= 0 then
            val streaming = (states(slot) & Streaming) != 0
            release(slot)
            if streaming then enqueue(feeds, stream)

      case 0x4 => settings(source, start, size, flags, stream)

      case 0x5 =>
        fail(ErrorCode.ProtocolError)

      case 0x6 =>
        if size != 8 then fail(ErrorCode.FrameSizeError)
        else if stream != 0 then fail(ErrorCode.ProtocolError)
        else if (flags & Flags.Ack) == 0 then
          strikes += 1
          frame(8, 0x6, Flags.Ack, 0)
          java.lang.System.arraycopy(source, start, out, outLength, 8)
          outLength += 8

      case 0x7 =>
        if stream != 0 then fail(ErrorCode.ProtocolError)
        else if size < 8 then fail(ErrorCode.FrameSizeError)
        else leaving = true

      case 0x8 => credit(source, start, size, stream)

      case 0x9 =>
        if continuing == 0 then fail(ErrorCode.ProtocolError) else
          gather(source, start, size)

          if (flags & Flags.EndHeaders) != 0 && !dead0 then
            val stream0 = continuing
            continuing = 0
            unpack(stream0, fragmentEnds, decoder.decode(fragment, 0, fragmentLength))
            fragmentLength = 0

      // A frame of a kind which is not known is ignored (RFC 9113 §4.1).
      case _ =>
        ()

  // Keep part of a header block until the rest of it has come.
  private update def gather(source: scala.Array[Byte], start: Int, size: Int): Unit =
    if fragmentLength + size > blockLimit then fail(ErrorCode.EnhanceYourCalm) else
      if fragment.length < fragmentLength + size then
        val grown = new scala.Array[Byte]((fragmentLength + size).max(fragment.length*2))
        java.lang.System.arraycopy(fragment, 0, grown, 0, fragmentLength)
        fragment = grown

      java.lang.System.arraycopy(source, start, fragment, fragmentLength, size)
      fragmentLength += size

  private update def settings
    ( source: scala.Array[Byte], start: Int, size: Int, flags: Int, stream: Int )
  :   Unit =

    if stream != 0 then fail(ErrorCode.ProtocolError)
    else if (flags & Flags.Ack) != 0 then { if size != 0 then fail(ErrorCode.FrameSizeError) }
    else if size%6 != 0 then fail(ErrorCode.FrameSizeError) else
      var position = start
      strikes += 1

      while position < start + size && !dead0 do
        val id = ((source(position) & 0xff) << 8) | (source(position + 1) & 0xff)
        val value = int(source, position + 2)

        id match
          case 0x2 =>
            if value != 0 && value != 1 then fail(ErrorCode.ProtocolError)

          case 0x4 =>
            if value < 0 then fail(ErrorCode.FlowControlError) else rewindow(value)

          case 0x5 =>
            if value < 16384 || value > 16777215 then fail(ErrorCode.ProtocolError)
            else peerFrame = value

          case _ =>
            ()

        position += 6

      if !dead0 then frame(0, 0x4, Flags.Ack, 0)

  // The peer has changed the window which its streams start with: the difference is made to
  // those which are open (RFC 9113 §6.9.2), and may let those which have stalled go on.
  private update def rewindow(value: Int): Unit =
    val change = value - peerWindow
    var slot = 0
    peerWindow = value

    while slot < capacity do
      if ids(slot) != 0 then sendWindows(slot) += change
      slot += 1

    if change > 0 then resume()

  private update def credit(source: scala.Array[Byte], start: Int, size: Int, stream: Int): Unit =
    if size != 4 then fail(ErrorCode.FrameSizeError) else
      val increment = int(source, start) & 0x7fffffff

      if stream == 0 then
        if increment == 0 then fail(ErrorCode.ProtocolError)
        else if sendWindow + increment > Int.MaxValue then fail(ErrorCode.FlowControlError) else
          sendWindow += increment
          resume()
      else if stream > lastStream then fail(ErrorCode.ProtocolError) else
        val slot = this.slot(stream)

        if slot >= 0 then
          if increment == 0 then abandon(slot, ErrorCode.ProtocolError)
          else if sendWindows(slot).toLong + increment > Int.MaxValue
          then abandon(slot, ErrorCode.FlowControlError)
          else
            sendWindows(slot) += increment
            drain(slot)

  private update def data
    ( source: scala.Array[Byte], start: Int, size: Int, flags: Int, stream: Int )
  :   Unit =

    val padding = if (flags & Flags.Padded) != 0 && size > 0 then (source(start) & 0xff) + 1 else 0

    if stream == 0 || (flags & Flags.Padded) != 0 && padding > size then fail(ErrorCode.ProtocolError)
    else if size > receiveWindow then fail(ErrorCode.FlowControlError) else
      // The connection's window is given back as soon as it is used: what holds a peer back is
      // the window of the stream whose body is not being taken.
      receiveWindow -= size
      unreplenished += size

      if unreplenished >= connectionWindow/2 then
        windowUpdate(0, unreplenished)
        receiveWindow += unreplenished
        unreplenished = 0

      val slot = this.slot(stream)
      val count = size - padding
      val ends = (flags & Flags.EndStream) != 0

      if slot < 0 then
        if stream > lastStream then fail(ErrorCode.ProtocolError)
        else rst(stream, ErrorCode.StreamClosed)
      else if (states(slot) & RemoteClosed) != 0 then abandon(slot, ErrorCode.StreamClosed)
      else if size > receiveWindows(slot) then abandon(slot, ErrorCode.FlowControlError)
      else
        receiveWindows(slot) -= size
        if count == 0 && !ends then strikes += 1

        if (states(slot) & Streaming) != 0 then
          // Padding is no part of what will be consumed, so its share of the window goes back.
          if padding > 0 then replenish(slot, padding)
          append(slot, source, start + (if padding > 0 then 1 else 0), count)
          if ends then states(slot) |= RemoteClosed

          if (states(slot) & Fed) == 0 then
            states(slot) |= Fed
            enqueue(feeds, stream)
        else if bodyLengths(slot) + count > expected(slot)
        then abandon(slot, ErrorCode.ProtocolError)
        else
          java.lang.System.arraycopy
            ( source, start + (if padding > 0 then 1 else 0), bodies(slot).nn, bodyLengths(slot), count )

          bodyLengths(slot) += count
          if ends then complete(slot)

  // Make room for `count` more bytes of the body of a request which is taken as it arrives.
  private update def extend(slot: Int, count: Int): Unit =
    val length = bodyLengths(slot)
    val current = bodies(slot)

    if current == null then bodies(slot) = new scala.Array[Byte](count.max(1024))
    else if current.length < length + count then
      bodies(slot) = java.util.Arrays.copyOf(current, (length + count).max(length*2))

  private update def append(slot: Int, source: scala.Array[Byte], start: Int, count: Int): Unit =
    if count > 0 then
      extend(slot, count)
      java.lang.System.arraycopy(source, start, bodies(slot).nn, bodyLengths(slot), count)
      bodyLengths(slot) += count

  // The whole of a request has come, whose body was to be held until it had.
  private update def complete(slot: Int): Unit =
    if expected(slot) >= 0 && bodyLengths(slot) != expected(slot)
    then abandon(slot, ErrorCode.ProtocolError)
    else
      states(slot) |= RemoteClosed
      enqueue(ready, ids(slot))

  private update def headers
    ( source: scala.Array[Byte], start: Int, size: Int, flags: Int, stream: Int )
  :   Unit =

    val padded = (flags & Flags.Padded) != 0
    val padding = if padded && size > 0 then (source(start) & 0xff) + 1 else 0
    val priority = if (flags & Flags.Priority) != 0 then 5 else 0

    if stream == 0 || (stream & 1) == 0 || padded && size == 0 || padding + priority > size
    then fail(ErrorCode.ProtocolError)
    else
      val from = start + (if padded then 1 else 0) + priority
      val count = size - padding - priority
      val ends = (flags & Flags.EndStream) != 0

      if (flags & Flags.EndHeaders) != 0 then unpack(stream, ends, decoder.decode(source, from, count))
      else
        continuing = stream
        fragmentEnds = ends
        fragmentLength = 0
        gather(source, from, count)

  // A whole header block. It is decoded whatever becomes of its stream: the fields it adds to
  // the table are referred to by the blocks which follow it.
  private update def unpack(stream: Int, ends: Boolean, entries: Optional[List[Hpack.Entry]])
  :   Unit =

    if entries.absent then fail(ErrorCode.CompressionError) else
      val slot = this.slot(stream)

      if slot >= 0 then
        // Trailers: they end the request, and are otherwise ignored.
        if (states(slot) & RemoteClosed) != 0 then abandon(slot, ErrorCode.StreamClosed)
        else if !ends then abandon(slot, ErrorCode.ProtocolError)
        else if (states(slot) & Streaming) == 0 then complete(slot) else
          states(slot) |= RemoteClosed

          if (states(slot) & Fed) == 0 then
            states(slot) |= Fed
            enqueue(feeds, stream)
      else if stream <= lastStream then fail(ErrorCode.StreamClosed) else
        lastStream = stream

        if leaving || active >= maxStreams then rst(stream, ErrorCode.RefusedStream)
        else request(stream, ends, entries.or(Nil))

  // Open a stream for the request which a header block describes, unless it is malformed
  // (RFC 9113 §8.1.1).
  private update def request(stream: Int, ends: Boolean, entries: List[Hpack.Entry]): Unit =
    val builder = scala.collection.immutable.List.newBuilder[Http.Header]
    var method: Optional[Http.Method] = Unset
    var target: Optional[Text] = Unset
    var host: Optional[Host] = Unset
    var authority: Boolean = false
    var scheme: Boolean = false
    var regular: Boolean = false
    var malformed: Boolean = false
    var length: Long = -1L
    var rest: List[Hpack.Entry] = entries
    var continue: Boolean = true

    while continue do rest.absolve match
      case Nil =>
        continue = false

      case entry :: tail =>
        rest = tail

        entry.kind match
          case Field.Regular =>
            regular = true
            builder += entry.header

          case Field.Method =>
            if regular || method.present then malformed = true else
              method = entry.method
              if method.absent then malformed = true

          case Field.Path =>
            if regular || target.present then malformed = true else target = entry.value

          case Field.Authority =>
            if regular || authority then malformed = true else
              authority = true
              host = entry.host
              if host.absent then malformed = true

          case Field.Scheme =>
            if regular || scheme then malformed = true else scheme = true

          case Field.ContentLength =>
            regular = true
            builder += entry.header
            val value = contentLength(entry.value.s)
            if value < 0 || length >= 0 && length != value then malformed = true else length = value

          case Field.HostHeader =>
            regular = true
            builder += entry.header
            if !authority then host = entry.host

          case _ =>
            malformed = true

    if malformed || method.absent || target.absent || host.absent || !scheme ||
      ends && length > 0
    then rst(stream, ErrorCode.ProtocolError)
    else
      val slot = open(stream)
      methods(slot) = Universal.cast[Http.Method](method)
      targets(slot) = Universal.cast[Text](target)
      hosts(slot) = Universal.cast[Host](host)
      headerLists(slot) = builder.result().to(List)
      served += 1

      if ends then
        states(slot) = RemoteClosed
        expected(slot) = 0
        enqueue(ready, stream)
      else if length >= 0 && length <= bodyLimit then
        expected(slot) = length.toInt
        bodies(slot) = new scala.Array[Byte](length.toInt)
      else
        states(slot) = Streaming
        enqueue(ready, stream)

  // A `content-length`'s value, or -1 if it is not a number.
  private def contentLength(value: String): Long =
    var result = 0L
    var position = 0
    if value.isEmpty || value.length > 18 then result = -1L

    while result >= 0 && position < value.length do
      val digit = value.charAt(position) - '0'
      result = if digit < 0 || digit > 9 then -1L else result*10 + digit
      position += 1

    result

  // ── Requests ─────────────────────────────────────────────────────────────────────────────

  // The slot of a request which is ready to be answered, or -1 if there is none: one whose
  // body has come in full, or one which is `streaming`, whose body will be `fed`.
  update def next(): Int =
    var slot = -1
    while slot < 0 && ready.size > 0 do slot = this.slot(dequeue(ready))
    slot

  def id(slot: Int): Int = ids(slot)
  def method(slot: Int): Http.Method = methods(slot).nn
  def host(slot: Int): Host = hosts(slot).nn
  def target(slot: Int): Text = targets(slot).nn
  def headers(slot: Int): List[Http.Header] = headerLists(slot).nn

  // Whether the request's body is to be taken as it arrives, with `fed` and `take`.
  def streaming(slot: Int): Boolean = (states(slot) & Streaming) != 0

  // Whether the request has come in full.
  def ended(slot: Int): Boolean = (states(slot) & RemoteClosed) != 0

  // The body of a request which is not streaming; it can be taken once.
  update def body(slot: Int): Data =
    val bytes = bodies(slot)
    bodies(slot) = null
    if bytes == null then Array.unsafeFrozen(new scala.Array[Byte](0)) else Array.unsafeFrozen(bytes)

  // The id of a streaming request which has body to `take`, or has `ended`, or has been reset,
  // in which case it has no `slot`; or zero if there is none.
  update def fed(): Int =
    if feeds.size == 0 then 0 else
      val id = dequeue(feeds)
      val slot = this.slot(id)
      if slot >= 0 then states(slot) &= ~Fed
      id

  // The part of a streaming request's body which has come since it was last taken.
  update def take(slot: Int): Data =
    val bytes = bodies(slot)
    val length = bodyLengths(slot)
    bodyLengths(slot) = 0

    if bytes == null || length == 0 then Array.unsafeFrozen(new scala.Array[Byte](0)) else
      Array.unsafeFrozen(java.util.Arrays.copyOf(bytes, length).nn)

  // The handler of the streaming request `stream` has consumed `count` bytes of its body: the
  // peer may send as many more.
  update def consume(stream: Int, count: Int): Unit =
    val slot = this.slot(stream)
    if slot >= 0 then replenish(slot, count)

  private update def replenish(slot: Int, count: Int): Unit =
    consumed(slot) += count

    if consumed(slot) >= window/2 && (states(slot) & RemoteClosed) == 0 then
      windowUpdate(ids(slot), consumed(slot))
      receiveWindows(slot) += consumed(slot)
      consumed(slot) = 0

  // ── Responses ────────────────────────────────────────────────────────────────────────────

  // Write a header block for `stream`, in frames no larger than the peer takes.
  private update def block(stream: Int, status: Int, headers: List[Http.Header], ends: Boolean)
  :   Unit =

    var bound = 16
    var rest: List[Http.Header] = headers
    var continue: Boolean = true

    while continue do rest.absolve match
      case Nil            => continue = false
      case header :: tail => bound += Hpack.bound(header.key, header.value); rest = tail

    ensure(9 + bound)
    val start = outLength + 9
    var position = start

    if status > 0 then status match
      case 200 => out(position) = 0x88.toByte; position += 1
      case 204 => out(position) = 0x89.toByte; position += 1
      case 206 => out(position) = 0x8a.toByte; position += 1
      case 304 => out(position) = 0x8b.toByte; position += 1
      case 400 => out(position) = 0x8c.toByte; position += 1
      case 404 => out(position) = 0x8d.toByte; position += 1
      case 500 => out(position) = 0x8e.toByte; position += 1

      case _ =>
        position = Hpack.encode(out, position, t":status", statuses.readUnchecked(status))

    rest = headers
    continue = true

    while continue do rest.absolve match
      case Nil =>
        continue = false

      case header :: tail =>
        if !Hpack.hopByHop(header.key)
        then position = Hpack.encode(out, position, header.key, header.value)

        rest = tail

    val size = position - start
    val flags = if ends then Flags.EndStream else 0

    if size <= peerFrame then
      frame(size, 0x1, flags | Flags.EndHeaders, stream)
      outLength = position
    else
      // Too long for one frame: the block is taken out, and put back in as many as it needs.
      val whole = java.util.Arrays.copyOfRange(out, start, position).nn
      var offset = 0

      while offset < size do
        val part = (size - offset).min(peerFrame)
        val last = if offset + part == size then Flags.EndHeaders else 0
        if offset == 0 then frame(part, 0x1, flags | last, stream) else frame(part, 0x9, last, stream)
        java.lang.System.arraycopy(whole, offset, out, outLength, part)
        outLength += part
        offset += part

  // The response is complete. If the request is not, the peer is told to stop sending it
  // (RFC 9113 §8.1).
  private update def close(slot: Int): Unit =
    val id = ids(slot)
    val unfinished = (states(slot) & RemoteClosed) == 0
    val streaming = (states(slot) & Streaming) != 0
    if unfinished then rst(id, ErrorCode.NoError)
    release(slot)
    if unfinished && streaming then enqueue(feeds, id)

  // Begin the response to `stream` with its status and headers; `ends` if that is all of it.
  // Headers which belong to an HTTP/1.1 connection are left out. Nothing happens if the stream
  // has closed, as it will have if the peer reset it; and likewise for what follows.
  update def head(stream: Int, status: Int, headers: List[Http.Header], ends: Boolean): Unit =
    val slot = this.slot(stream)

    if slot >= 0 && (states(slot) & LocalClosed) == 0 then
      block(stream, status, headers, ends)
      if ends then close(slot)

  // Write as much of `data`, from `offset`, as the windows allow; the result is how much.
  // `ends` marks the frame which takes the last of it.
  private update def write(slot: Int, data: Data, offset: Int, ends: Boolean): Int =
    val stream = ids(slot)
    val total = data.length - offset
    var sent = 0
    var continue = true

    while continue do
      val room = sendWindow.min(sendWindows(slot).toLong).toInt.max(0)
      val size = (total - sent).min(room).min(peerFrame)

      if size == 0 && total - sent > 0 then continue = false else
        val last = sent + size == total
        frame(size, 0x0, if last && ends then Flags.EndStream else 0, stream)

        if size <= copyLimit then
          java.lang.System.arraycopy(Array.unsafeJvm(data), offset + sent, out, outLength, size)
          outLength += size
        else cut(data, offset + sent, size)

        sendWindow -= size
        sendWindows(slot) -= size
        sent += size
        continue = !last

    sent

  // Send `data` as body of the response to `stream`, and end the response if `ends`. What the
  // peer's windows have no room for is kept, and goes when they have: `backlog` is how much.
  update def data(stream: Int, data: Data, ends: Boolean): Unit =
    val slot = this.slot(stream)

    if slot >= 0 && (states(slot) & (LocalClosed | Ends)) == 0 then
      val queue = parked(slot)

      if queue != null && !queue.isEmpty then
        queue.add(Parked(data, false))
        if ends then states(slot) |= Ends
      else
        val sent = write(slot, data, 0, ends)

        if sent == data.length then { if ends then close(slot) } else
          park(slot, Parked(data, false))
          parkedOffsets(slot) = sent
          if ends then states(slot) |= Ends

  // End the response to `stream` with trailers.
  update def trailers(stream: Int, headers: List[Http.Header]): Unit =
    val slot = this.slot(stream)

    if slot >= 0 && (states(slot) & (LocalClosed | Ends)) == 0 then
      val queue = parked(slot)

      if queue == null || queue.isEmpty then
        block(stream, 0, headers, true)
        close(slot)
      else
        // The block is encoded now, into `out`, and taken back out to wait its turn.
        val start = outLength
        block(stream, 0, headers, true)
        queue.add(Parked(Array.unsafeFrozen(java.util.Arrays.copyOfRange(out, start, outLength).nn), true))
        outLength = start
        states(slot) |= Ends

  private update def park(slot: Int, item: Parked): Unit =
    val queue = parked(slot)

    if queue != null then queue.add(item) else
      val fresh = new java.util.ArrayDeque[Parked](4)
      fresh.add(item)
      parked(slot) = fresh

    if (states(slot) & Stalled) == 0 then
      states(slot) |= Stalled
      enqueue(stalled, ids(slot))

  // Write what is parked for a stream, as far as the windows allow.
  private update def drain(slot: Int): Unit =
    val queue = parked(slot)

    if queue != null then
      var continue = !queue.isEmpty

      while continue do
        val item = queue.peek().nn

        if item.trailers then
          ensure(item.bytes.length)
          java.lang.System.arraycopy(Array.unsafeJvm(item.bytes), 0, out, outLength, item.bytes.length)
          outLength += item.bytes.length
          queue.poll()
          continue = false
        else
          val offset = parkedOffsets(slot)
          val ends = (states(slot) & Ends) != 0 && queue.size == 1
          val sent = write(slot, item.bytes, offset, ends)

          if offset + sent == item.bytes.length then
            queue.poll()
            parkedOffsets(slot) = 0
            continue = !queue.isEmpty
          else
            parkedOffsets(slot) = offset + sent
            continue = false

      if queue.isEmpty && (states(slot) & Ends) != 0 then close(slot)

  // The connection's window has grown: every stream which was waiting for it has its turn.
  private update def resume(): Unit =
    var count = stalled.size

    while count > 0 do
      val stream = dequeue(stalled)
      val slot = this.slot(stream)

      if slot >= 0 then
        states(slot) &= ~Stalled
        drain(slot)

        // Closed, if that was the last of it; and if not, it waits again.
        if this.slot(stream) == slot && parked(slot) != null && !parked(slot).nn.isEmpty then
          states(slot) |= Stalled
          enqueue(stalled, stream)

      count -= 1

  // How many bytes of the response to `stream` are waiting for the peer's windows.
  def backlog(stream: Int): Int =
    val slot = this.slot(stream)
    val queue = if slot < 0 then null else parked(slot)

    if queue == null then 0 else
      var total = -parkedOffsets(slot)
      val items = queue.iterator.nn
      while items.hasNext do total += items.next().nn.bytes.length
      total

  // Abandon `stream`, telling the peer why.
  update def reset(stream: Int, code: ErrorCode): Unit =
    val slot = this.slot(stream)

    if slot >= 0 then
      rst(stream, code)
      release(slot)
