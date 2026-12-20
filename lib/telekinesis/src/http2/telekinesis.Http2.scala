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

import anticipation.{Data as Bytes}
import coaxial.*
import contingency.*
import fulminate.*
import gossamer.*
import parasite.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import telekinesis.*
import urticose.*
import vacuous.*

import Http2.Error.Reason
import anticipation.*
import denominative.*
import hieroglyph.*, codepages.asciiCodepage
import proscenium.*
import turbulence.*
import zephyrine.*
import Http2.*

// The HTTP/2 wire vocabulary (RFC 7540): frames, frame types, flag bits, error
// codes and settings. Grouped under `Http2` so its deliberately generic names —
// `Frame`, `Flags`, `Setting`, `ErrorCode` — don't crowd the top-level namespace,
// mirroring how `telekinesis` groups its types under `Http`.
object Http2:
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
  object Machine:
    def apply(window: Int = 1 << 20, maxStreams: Int = 128, bodyLimit: Int = 65536)
    :   Http2.Machine^ =

      new Http2.Machine(window, maxStreams, bodyLimit)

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

  final class Machine private (window: Int, maxStreams: Int, bodyLimit: Int)
  extends caps.ExclusiveCapability, caps.Stateful:
    import Http2.Machine.*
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
            jnio.ByteBuffer.wrap
              ( Array.unsafeJvm(cutBodies(cut).nn), cutOffsets(cut), cutLengths(cut) )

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
        else
          position = (position + 1) & mask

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
        else if end - position < 9 + size then
          continue = false
        else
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
        else if stream > lastStream then
          fail(ErrorCode.ProtocolError)
        else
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

      val padding =
        if (flags & Flags.Padded) != 0 && size > 0 then (source(start) & 0xff) + 1 else 0

      if stream == 0 || (flags & Flags.Padded) != 0 && padding > size
      then fail(ErrorCode.ProtocolError)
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
        else if (states(slot) & RemoteClosed) != 0 then
          abandon(slot, ErrorCode.StreamClosed)
        else if size > receiveWindows(slot) then
          abandon(slot, ErrorCode.FlowControlError)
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
          else if bodyLengths(slot) + count > expected(slot) then
            abandon(slot, ErrorCode.ProtocolError)
          else
            java.lang.System.arraycopy
              ( source,
                start + (if padding > 0 then 1 else 0),
                bodies(slot).nn,
                bodyLengths(slot),
                count )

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

        if (flags & Flags.EndHeaders) != 0
        then unpack(stream, ends, decoder.decode(source, from, count))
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
        else if stream <= lastStream then
          fail(ErrorCode.StreamClosed)
        else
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

              if value < 0 || length >= 0 && length != value then malformed = true
              else length = value

            case Field.HostHeader =>
              regular = true
              builder += entry.header
              if !authority then host = entry.host

            case _ =>
              malformed = true

      if malformed || method.absent || target.absent || host.absent || !scheme || ends && length > 0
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

      if bytes == null then Array.unsafeFrozen(new scala.Array[Byte](0))
      else Array.unsafeFrozen(bytes)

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

          if offset == 0 then frame(part, 0x1, flags | last, stream)
          else frame(part, 0x9, last, stream)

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
          else
            cut(data, offset + sent, size)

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
          val copy = java.util.Arrays.copyOfRange(out, start, outLength).nn
          queue.add(Parked(Array.unsafeFrozen(copy), true))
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

            java.lang.System.arraycopy
              ( Array.unsafeJvm(item.bytes), 0, out, outLength, item.bytes.length )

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

  // Pulls whole HTTP/2 frames from a connection's pull endpoint, whose bytes arrive
  // in arbitrary chunks (a socket). Buffers leftover bytes between reads and blocks
  // (by refilling the endpoint) until a full frame — its 9-byte header plus declared
  // payload — is available. Returns `Unset` at end of stream. The reader consumes the
  // endpoint: it is the connection's single reader.
  object FrameReader:
    // Only a method may declare `consume`: the factory takes ownership of the
    // endpoint and moves it into the reader as a neutral carrier.
    def apply(consume input: (zephyrine.Stream[Bytes] over Credit)^)(using Buffering)
    :   FrameReader^ =

      new FrameReader(Universal.cast[AnyRef](input))

  // An exclusive, stateful capability, like a parser: it owns the connection's read
  // endpoint and its own reassembly buffer.
  class FrameReader private (input0: AnyRef)(using buffering: Buffering)
  extends caps.ExclusiveCapability, caps.Stateful:
    private inline def input: (zephyrine.Stream[Bytes] over Credit)^ =
      Universal.cast[(zephyrine.Stream[Bytes] over Credit)^](input0)

    private val demand: Credit = Credit(buffering.capacity(Substrate.Bytes))

    // The reassembly buffer: reached only through this (exclusive) reader, and every `slice`
    // copies out of it.
    private var buffer: scala.Array[Byte]^ = new scala.Array(0)
    private var pos: Int = 0

    // Ensure at least `n` unread bytes are buffered; false if the stream ends first.
    private update def ensure(n: Int): Boolean =
      var ended = false

      while buffer.length - pos < n && !ended do input.refill(demand) match
        case count: Int =>
          if count > 0 then
            absorb(count)
            input.skip(count)
            pos = 0

        case _ =>
          ended = true

      buffer.length - pos >= n

    // Out of line: the fresh array is minted and assigned to the field within one method body,
    // which the checker cannot allow inside `ensure`'s loop.
    private update def absorb(count: Int): Unit =
      val remaining = buffer.length - pos
      val grown = new scala.Array[Byte](remaining + count)
      System.arraycopy(buffer, pos, grown, 0, remaining)

      input.lend: region =>
        range =>
          Slate.over[Bytes, Int](grown, remaining, remaining + count): slate =>
            space => region.transfer(range.capped(count))(slate)(space)

      buffer = grown

    private update def slice(n: Int): Bytes =
      val out = Array.allocate[Byte](n)
      System.arraycopy(buffer, pos, out.raw, 0, n)
      pos += n
      Array.freeze(out)

    // Consume and validate the given connection preface (RFC 7540 §3.5) ahead of
    // the first frame — the server role's first read on a new connection. A
    // mismatch (or a stream ending mid-preface) is a protocol error.
    update def expectPreface(preface: Bytes)(using Tactic[Http2.Error]): Unit =
      if !ensure(preface.length) then abort(Http2.Error(Reason.Protocol(t"bad connection preface")))

      val read: Bytes = slice(preface.length)
      var index: Int = 0

      while index < preface.length do
        if read.readUnchecked(index) != preface.readUnchecked(index)
        then abort(Http2.Error(Reason.Protocol(t"bad connection preface")))

        index += 1

    // Read the next frame, and if it begins a header block which it does not end, the
    // `CONTINUATION` frames which do (RFC 9113 §6.10): the result is then one `HEADERS` frame
    // with the whole block. Nothing may come between them, on any stream.
    update def message()(using Tactic[Http2.Error]): Optional[Frame] =
      next().let:
        case Frame.Headers(stream, block, endStream, false) => gather(stream, block, endStream)
        case frame                                          => frame

    private update def gather(stream: Int, first: Bytes, endStream: Boolean)
      ( using Tactic[Http2.Error] )
    :   Frame =

      var block: Bytes = first
      var continue = true

      while continue do next() match
        case Frame.Continuation(`stream`, fragment, endHeaders) =>
          // No more than a header list may be, by far: a block without end is an attack.
          if block.length + fragment.length > 1048576 then abort(Http2.Error(Reason.FrameTooLarge))
          block = block + fragment
          continue = !endHeaders

        case _ =>
          abort(Http2.Error(Reason.Protocol(t"a header block was interrupted")))

      Frame.Headers(stream, block, endStream, true)

    // Read the next frame, or `Unset` at clean end of stream. The tactic is a plain
    // using-parameter: a context-function result may not hide `this`.
    update def next()(using Tactic[Http2.Error]): Optional[Frame] =
      if !ensure(9) then Unset else
        val header = slice(9)
        val length = Frame.uint24(header, 0)
        if !ensure(length) then abort(Http2.Error(Reason.Truncated))
        val whole: Bytes = header + slice(length)
        Frame.decode(whole, 0)(0)

  object FrameType:
    def fromId(id: Int): Optional[FrameType] = id match
      case 0x0 => FrameType.Data
      case 0x1 => FrameType.Headers
      case 0x3 => FrameType.RstStream
      case 0x4 => FrameType.Settings
      case 0x6 => FrameType.Ping
      case 0x7 => FrameType.GoAway
      case 0x8 => FrameType.WindowUpdate
      case 0x9 => FrameType.Continuation
      case _   => Unset

  // The frame types this client handles (RFC 7540 §6). PushPromise (5) is not
  // supported (the client disables server push) and Priority (2) is parsed only to
  // be ignored, so neither has a dedicated decode path.
  enum FrameType:
    case Data, Headers, RstStream, Settings, Ping, GoAway, WindowUpdate, Continuation

    def id: Int = this match
      case Data         => 0x0
      case Headers      => 0x1
      case RstStream    => 0x3
      case Settings     => 0x4
      case Ping         => 0x6
      case GoAway       => 0x7
      case WindowUpdate => 0x8
      case Continuation => 0x9

  // The frame flag bits used by the supported frame types (RFC 7540 §6). Tested with
  // `Flags.set(flags, Flags.EndStream)`.
  object Flags:
    val EndStream: Int = 0x1   // DATA, HEADERS
    val Ack: Int = 0x1         // SETTINGS, PING (same bit, different frames)
    val EndHeaders: Int = 0x4  // HEADERS, CONTINUATION
    val Padded: Int = 0x8      // DATA, HEADERS
    val Priority: Int = 0x20   // HEADERS

    def set(flags: Int, flag: Int): Boolean = (flags & flag) != 0

  // HTTP/2 error codes (RFC 7540 §7), carried by RST_STREAM and GOAWAY.
  enum ErrorCode(val code: Long):
    case NoError              extends ErrorCode(0x0)
    case ProtocolError        extends ErrorCode(0x1)
    case InternalError        extends ErrorCode(0x2)
    case FlowControlError     extends ErrorCode(0x3)
    case SettingsTimeout      extends ErrorCode(0x4)
    case StreamClosed         extends ErrorCode(0x5)
    case FrameSizeError       extends ErrorCode(0x6)
    case RefusedStream        extends ErrorCode(0x7)
    case Cancel               extends ErrorCode(0x8)
    case CompressionError     extends ErrorCode(0x9)
    case ConnectError         extends ErrorCode(0xa)
    case EnhanceYourCalm      extends ErrorCode(0xb)
    case InadequateSecurity   extends ErrorCode(0xc)
    case Http11Required       extends ErrorCode(0xd)

  // An HTTP/2 SETTINGS parameter identifier (RFC 7540 §6.5.2). Unknown identifiers
  // must be ignored, so `Setting` keeps the raw id rather than rejecting it.
  enum SettingId(val id: Int):
    case HeaderTableSize      extends SettingId(0x1)
    case EnablePush           extends SettingId(0x2)
    case MaxConcurrentStreams extends SettingId(0x3)
    case InitialWindowSize    extends SettingId(0x4)
    case MaxFrameSize         extends SettingId(0x5)
    case MaxHeaderListSize    extends SettingId(0x6)

  // A 16-bit setting identifier paired with its 32-bit value.
  case class Setting(id: Int, value: Long) derives Discernible

  object Frame:
    private[telekinesis] def uint24(data: Bytes, offset: Int): Int =
      ((data.readUnchecked(offset) & 0xff) << 16) |
        ((data.readUnchecked(offset + 1) & 0xff) << 8) |
        (data.readUnchecked(offset + 2) & 0xff)

    private[telekinesis] def uint32(data: Bytes, offset: Int): Long =
      ((data.readUnchecked(offset).toLong & 0xff) << 24) |
        ((data.readUnchecked(offset + 1).toLong & 0xff) << 16) |
        ((data.readUnchecked(offset + 2).toLong & 0xff) << 8) |
        (data.readUnchecked(offset + 3).toLong & 0xff)

    private def writeUint24(buf: ByteBuf^, value: Int): Unit =
      buf.add(((value >>> 16) & 0xff).toByte)
      buf.add(((value >>> 8) & 0xff).toByte)
      buf.add((value & 0xff).toByte)

    private def writeUint32(buf: ByteBuf^, value: Long): Unit =
      buf.add(((value >>> 24) & 0xff).toByte)
      buf.add(((value >>> 16) & 0xff).toByte)
      buf.add(((value >>> 8) & 0xff).toByte)
      buf.add((value & 0xff).toByte)

    // Decodes a single frame from `data` starting at `offset`; returns the frame and
    // the offset just past it. `data` must already contain the whole frame.
    def decode(data: Bytes, offset: Int): (Frame, Int) raises Http2.Error =
      if offset + 9 > data.length then abort(Http2.Error(Reason.Truncated))
      val length = uint24(data, offset)
      val typeId = data.readUnchecked(offset + 3) & 0xff
      val flags = data.readUnchecked(offset + 4) & 0xff
      val streamId = (uint32(data, offset + 5) & 0x7fffffffL).toInt
      val start = offset + 9
      val end = start + length

      if end > data.length then abort(Http2.Error(Reason.Truncated))
      val body: anticipation.Data = data.segment((start).z till (end).z)

      // An unrecognised frame type — PRIORITY or PUSH_PROMISE (which this stack
      // does not model), or an extension frame — must be ignored, not treated as
      // a connection error (RFC 7540 §4.1, §5.5): clients routinely send
      // PRIORITY, so aborting here would kill real connections.
      val frame = (FrameType.fromId(typeId): @unchecked) match
        case Unset => Frame.Ignored(typeId, streamId)

        case FrameType.Data =>
          Frame.Data(streamId, stripPadding(body, flags), Flags.set(flags, Flags.EndStream))

        case FrameType.Headers =>
          val unpadded = stripPadding(body, flags)
          // A PRIORITY prefix (5 bytes: 4-byte dependency + 1-byte weight) precedes
          // the header block when the PRIORITY flag is set; skip it.
          val block: anticipation.Data =
            if Flags.set(flags, Flags.Priority)
            then unpadded.segment((5).z till (unpadded.length).z)
            else unpadded

          Frame.Headers
            ( streamId,
              block,
              Flags.set(flags, Flags.EndStream),
              Flags.set(flags, Flags.EndHeaders) )

        case FrameType.Continuation =>
          Frame.Continuation(streamId, body, Flags.set(flags, Flags.EndHeaders))

        case FrameType.RstStream =>
          Frame.RstStream(streamId, uint32(body, 0))

        case FrameType.Settings =>
          Frame.Settings(decodeSettings(body), Flags.set(flags, Flags.Ack))

        case FrameType.Ping =>
          Frame.Ping(body, Flags.set(flags, Flags.Ack))

        case FrameType.GoAway =>
          val lastStreamId = (uint32(body, 0) & 0x7fffffffL).toInt

          Frame.GoAway
            ( lastStreamId,
              uint32(body, 4),
              body.segment((8).z till (body.length).z) )

        case FrameType.WindowUpdate =>
          Frame.WindowUpdate(streamId, (uint32(body, 0) & 0x7fffffffL).toInt)

      (frame, end)

    // DATA/HEADERS may carry a 1-byte pad length followed by that many trailing pad
    // bytes (RFC 7540 §6.1/§6.2); strip both when the PADDED flag is set.
    private def stripPadding(payload: Bytes, flags: Int): Bytes raises Http2.Error =
      if !Flags.set(flags, Flags.Padded) then payload else
        if payload.length < 1 then abort(Http2.Error(Reason.Truncated))
        val padLength = payload.readUnchecked(0) & 0xff
        if 1 + padLength > payload.length then abort(Http2.Error(Reason.Protocol(t"bad padding")))
        payload.segment((1).z till (payload.length - padLength).z)

    private def decodeSettings(payload: Bytes): List[Setting] raises Http2.Error =
      if payload.length%6 != 0 then abort(Http2.Error(Reason.Protocol(t"bad SETTINGS length")))
      val builder = scala.collection.immutable.List.newBuilder[Setting]
      var i = 0

      while i < payload.length do
        val id = ((payload.readUnchecked(i) & 0xff) << 8) | (payload.readUnchecked(i + 1) & 0xff)
        builder += Setting(id, uint32(payload, i + 2))
        i += 6

      builder.result().to(List)

    private def frameType(frame: Frame): FrameType = frame match
      case _: Frame.Headers      => FrameType.Headers
      case _: Frame.Continuation => FrameType.Continuation
      case _: Frame.Data         => FrameType.Data
      case _: Frame.RstStream    => FrameType.RstStream
      case _: Frame.Settings     => FrameType.Settings
      case _: Frame.Ping         => FrameType.Ping
      case _: Frame.GoAway       => FrameType.GoAway
      case _: Frame.WindowUpdate => FrameType.WindowUpdate
      case _: Frame.Ignored      => panic(m"an ignored frame cannot be serialized")

    private def frameFlags(frame: Frame): Int = frame match
      case Frame.Headers(_, _, endStream, endHeaders) =>
        (if endStream then Flags.EndStream else 0) | (if endHeaders then Flags.EndHeaders else 0)

      case Frame.Continuation(_, _, endHeaders) => if endHeaders then Flags.EndHeaders else 0
      case Frame.Data(_, _, endStream)          => if endStream then Flags.EndStream else 0
      case Frame.Settings(_, ack)               => if ack then Flags.Ack else 0
      case Frame.Ping(_, ack)                   => if ack then Flags.Ack else 0
      case _                                    => 0

    private def frameBuilder(lambda: ByteBuf^ => Unit): Bytes =
      val buf: ByteBuf^ = ByteBuf()
      lambda(buf)
      buf.data

    private def write(buf: ByteBuf^, frame: Frame): Unit =
      val body = payload(frame)
      writeUint24(buf, body.length)
      buf.add(frameType(frame).id.toByte)
      buf.add(frameFlags(frame).toByte)
      writeUint32(buf, frame.stream.toLong & 0x7fffffffL)
      buf.addAll(body)

    private[telekinesis] def serializeFrame(frame: Frame): Bytes =
      val buf: ByteBuf^ = ByteBuf(9 + payload(frame).length)
      write(buf, frame)
      buf.data

    // Serialise several frames, one after another, as the bytes of one write: a frame to a
    // write is a system call for each, and over TLS a record for each too.
    def serialize(frames: List[Frame]): Bytes =
      val buf: ByteBuf^ = ByteBuf(256)
      var rest: List[Frame] = frames
      var continue: Boolean = true

      // A while-loop rather than `each`: a closure may not capture the exclusive buffer.
      while continue do rest.absolve match
        case Nil           => continue = false
        case frame :: tail => write(buf, frame); rest = tail

      buf.data

    private def payload(frame: Frame): Bytes = frame match
      case Frame.Headers(_, block, _, _)   => block
      case Frame.Continuation(_, block, _) => block
      case Frame.Data(_, payload, _)       => payload
      case Frame.Ping(opaque, _)           => opaque
      case Frame.RstStream(_, errorCode)   => frameBuilder(writeUint32(_, errorCode))
      case Frame.Ignored(_, _)             => panic(m"an ignored frame cannot be serialized")

      case Frame.WindowUpdate(_, increment) =>
        frameBuilder(writeUint32(_, increment.toLong & 0x7fffffffL))

      case Frame.Settings(settings, _) =>
        frameBuilder: buf =>
          // A while-loop rather than `each` (or a local recursion): neither a closure nor
          // a local def may capture the exclusive buffer. The cons extractor walks the
          // list in O(1) per step, where `tail` through `Segmentable` would be O(n).
          var rest: List[Setting] = settings
          var continue: Boolean = true

          while continue do rest.absolve match
            case Nil =>
              continue = false

            case setting :: tail =>
              buf.add(((setting.id >>> 8) & 0xff).toByte)
              buf.add((setting.id & 0xff).toByte)
              writeUint32(buf, setting.value)
              rest = tail

      case Frame.GoAway(lastStreamId, errorCode, debug) =>
        frameBuilder: buf =>
          writeUint32(buf, lastStreamId.toLong & 0x7fffffffL)
          writeUint32(buf, errorCode)
          buf.addAll(debug)

  // An HTTP/2 frame (RFC 7540 §6): a 9-byte header — 24-bit length, 8-bit type, 8-bit
  // flags, 1 reserved bit + 31-bit stream id — followed by a type-specific payload.
  // Models the frame types a cleartext-h2c client needs; PUSH_PROMISE is unsupported
  // and PRIORITY is not represented (its bits are skipped where they appear on
  // HEADERS). The byte type is aliased `Bytes` so the `Data` case does not shadow
  // `anticipation.Data`.
  enum Frame derives Discernible:
    // `endStream` closes the sending half; `headerBlock` is the (already
    // padding-stripped, priority-stripped) HPACK fragment.
    case Headers
      ( streamId:    Int,
        headerBlock: Bytes,
        endStream:   Boolean,
        endHeaders:  Boolean )

    // A continuation of a header block too large for one HEADERS frame.
    case Continuation(streamId: Int, headerBlock: Bytes, endHeaders: Boolean)

    case Data(streamId: Int, payload: Bytes, endStream: Boolean)
    case RstStream(streamId: Int, errorCode: Long)
    case Settings(settings: List[Setting], ack: Boolean)
    case Ping(opaque: Bytes, ack: Boolean)
    case GoAway(lastStreamId: Int, errorCode: Long, debug: Bytes)
    case WindowUpdate(streamId: Int, increment: Int)

    // An inbound frame of a type this stack does not model — PRIORITY,
    // PUSH_PROMISE or an extension — decoded only to be discarded (RFC 7540
    // §4.1, §5.5). Never serialised.
    case Ignored(typeId: Int, streamId: Int)

    // The stream this frame belongs to; connection-level frames (SETTINGS, PING,
    // GOAWAY) use stream 0.
    def stream: Int = this match
      case Headers(id, _, _, _)   => id
      case Continuation(id, _, _) => id
      case Data(id, _, _)         => id
      case RstStream(id, _)       => id
      case Settings(_, _)         => 0
      case Ping(_, _)             => 0
      case GoAway(_, _, _)        => 0
      case WindowUpdate(id, _)    => id
      case Ignored(_, id)         => id

    // Serialise the frame, including its 9-byte header.
    // Delegates to the companion: builder mutation inside an enum-class method
    // would force a `uses` clause onto the class itself.
    def serialize: Bytes = Frame.serializeFrame(this)

  // A cleartext-h2c endpoint: a connectable address plus the `:authority` to send.
  // Used as the `Target` of the HTTP/2 `Http.Client` given, distinct from the
  // `Uds` target telekinesis binds to its HTTP/1.1 client.
  case class Endpoint[endpoint: {Connectable as connectable, Showable}]
    ( endpoint: endpoint, authority: Text ):
    // Establish a multiplexed connection whose underlying `Duplex` is closed when the
    // enclosing `supervise` scope ends, rather than being leaked. The connection (and
    // its reader/writer daemons) runs on a daemon that holds the `duplex` loan open —
    // parked until the scope is torn down — so the response bodies it streams lazily
    // stay readable for the scope's lifetime instead of being closed per request.
    // Returns once the HTTP/2 handshake has completed.
    // Named using-parameters, de-sugared from `raises`: the result retains the
    // connection's capabilities, so it must name its evidence rather than hide it.
    def connect()
      ( using monitor:     Monitor,
              probate:     Probate,
              asyncError:  Tactic[Async.Error],
              socketError: Tactic[Socket.Error] )
    :   Http2.Connection^{monitor, caps.any} =

      // A neutral carrier: the connection (a capability) crosses the daemon and the
      // promise as an `AnyRef`.
      val ready: Promise[AnyRef] = Promise()

      // The socket's failure to open, when that is why the connection never became ready: it
      // crosses the daemon as an `AnyRef` too, for the caller to raise through its own tactic.
      val failure: Promise[AnyRef] = Promise()

      daemon:
        try
          recover:
            case error: Socket.Error => failure.offer(Universal.cast[AnyRef](error))

          . protect:
            endpoint.duplex: duplex =>
              val connection = Http2.Connection(duplex)
              connection.start()
              ready.offer(Universal.cast[AnyRef](connection))
              Promise[Unit]().await()

        finally if !ready.ready then ready.cancel()

      def unready(): Nothing =
        if failure.ready then abort(Universal.cast[Socket.Error](failure.await()))
        else abort(Async.Error(Async.Error.Reason.Cancelled))

      // The connection is a capability of its own, which cannot be the one result of a `lay`.
      safely(ready.await()).absolve match
        case Unset              => unready()
        case connection: AnyRef => Universal.cast[Http2.Connection^{monitor, caps.any}](connection)

  // A scoped session on an `Http2.Endpoint`: the multiplexed connection is opened
  // and its handshake completed, then the live `Http2.Connection` is lent to the
  // lambda; when the lambda ends, the connection (with its reader/writer daemons)
  // is torn down and the transport closed — no parked daemon holds the loan open,
  // because the loan and the scope coincide. `result` is quantified outside the
  // lambda, so a value borrowing the connection — a lazily-streaming response
  // body, an open `Http2.Stream` — cannot escape the scope; memoized values may.
  // Concurrent `fetch`es within the scope multiplex on the one connection.
  // A named instance class rather than an anonymous given: an anonymous
  // subclass would freshen the capability types in its inferred `Result`
  // member, which then fails to match the declared refinement.
  class EndpointSessional[endpoint: {Connectable, Showable}]
    ( using monitor:     Monitor,
            probate:     Probate,
            asyncError:  Tactic[Async.Error],
            socketError: Tactic[Socket.Error],
            loggable:    (Socket.Event is Loggable)^ )
  extends Sessional:
    type Self = Endpoint[endpoint]
    type Result = Http2.Connection^{caps.any}

    def session[result](target: Endpoint[endpoint])(lambda: (session: Result) ?=> result)
    :   result =

      target.endpoint.duplex: duplex =>
        val connection = Http2.Connection(duplex)
        connection.start()
        try lambda(using connection) finally connection.close()

  given sessional: [endpoint: {Connectable, Showable}]
  =>  ( monitor:     Monitor,
        probate:     Probate,
        asyncError:  Tactic[Async.Error],
        socketError: Tactic[Socket.Error],
        loggable:    (Socket.Event is Loggable)^ )
  =>  ( EndpointSessional[endpoint]^{monitor, asyncError, socketError, loggable, caps.any} ) =
    EndpointSessional[endpoint]()

  // An `Http.Client` that speaks HTTP/2 (prior-knowledge h2c) to an `Http2.Endpoint`.
  // It captures the ambient `Monitor`/`Probate` from this given's context — the
  // connection's daemons (and the scope-tied teardown) need them — so it can only be
  // summoned inside a `supervise` scope. A fresh connection is opened per request for
  // now; pooling is a later refinement.
  object Client:
    given http2: [endpoint]
    =>  ( monitor:     Monitor,
          probate:     Probate,
          http2Error:  Tactic[Http2.Error],
          asyncError:  Tactic[Async.Error],
          socketError: Tactic[Socket.Error],
          truncation:  Tactic[Truncation.Error] )
    =>  ( (Http.Client onto Endpoint[endpoint])
          ^{monitor, http2Error, asyncError, socketError, truncation, caps.any} ) =

      new Http.Client:
        type Target = Endpoint[endpoint]

        def request(request: Http.Request, target: Endpoint[endpoint])
          ( using (Http.Event is Loggable)^ )
        :   Http.Response =

          target.connect().fetch(request, t"http", target.authority)(1)

  // Http2Error → Http2.Error
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case Truncated         => m"the HTTP/2 data ended unexpectedly"
        case BadPreface        => m"the connection preface was not valid"
        case BadHuffman        => m"the Huffman-coded string was not valid"
        case BadInteger        => m"an HPACK integer was malformed or too large"
        case BadIndex(index)   => m"the HPACK table index $index was out of range"
        case BadFrameType(id)  => m"the frame type $id was not recognized"
        case FrameTooLarge     => m"a frame exceeded the maximum permitted size"
        case FlowControl       => m"a flow-control window was exceeded"
        case Protocol(message) => m"a protocol error occurred: $message"
        case GoAway(code)      => m"the peer closed the connection with error code $code"

    enum Reason:
      case Truncated
      case BadPreface
      case BadHuffman
      case BadInteger
      case BadIndex(index: Int)
      case BadFrameType(id: Int)
      case FrameTooLarge
      case FlowControl
      case Protocol(message: Text)
      case GoAway(code: Long)

  case class Error(reason: Http2.Error.Reason)(using Diagnostics)
  extends fulminate.Error(m"the HTTP/2 operation failed because $reason")

  // Http2Event → Http2.Event
  object Event:
    given communicable: Http2.Event is Communicable =
      case RequestSent(authority) => m"sending an HTTP/2 request to $authority"
      case GoAway(lastStream)     => m"received GOAWAY; the last processed stream was $lastStream"

  enum Event:
    case RequestSent(authority: Text) extends Http2.Event, Log.Network, Log.Protocol
    case GoAway(lastStream: Int) extends Http2.Event, Log.Network, Log.Protocol

  // Http2Connection -> Http2.Connection
  object Connection:
    // The client connection preface (RFC 7540 §3.5): a fixed octet sequence that
    // precedes the first SETTINGS frame in prior-knowledge h2c.
    private[telekinesis] val connectionPreface: Bytes =
      t"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n".in[Bytes]

    // The HTTP/2 default flow-control window (RFC 7540 §6.9.2): the initial
    // send budget for the connection, and for a stream until SETTINGS say
    // otherwise.
    private[telekinesis] val defaultWindow: Int = 65535

    // The HTTP/2 default maximum frame size (RFC 7540 §6.5.2): the largest
    // DATA payload we may send until the peer's SETTINGS raise it.
    private[telekinesis] val defaultMaxFrame: Int = 16384

    // Our advertised receive budget, per stream and (via an initial
    // connection-level WINDOW_UPDATE) per connection: the peer may have at most
    // this many unconsumed bytes in flight, which is what bounds the inbound
    // body relays — they are unbounded structures bounded by protocol credit.
    // Replenishment is consumption-driven and batched: a WINDOW_UPDATE goes out
    // once half the budget is pending, so a stalled consumer stalls the peer's
    // sender rather than accumulating its output.
    private[telekinesis] val receiveWindow: Int = 1024*1024

    // Our advertised SETTINGS: disable server push; our receive-side stream
    // window.
    private[telekinesis] def initialSettings(window: Int): List[Setting] =
      List
        ( Setting(SettingId.EnablePush.id, 0),
          Setting(SettingId.InitialWindowSize.id, window) )

    // Dispatch one decoded frame. Lives on the companion — taking the connection as a
    // plain parameter — so the reader daemon's body stays free of `this` captures.
    // The tactic is a plain using-parameter: a context-function result may not hide it.
    private def dispatch(conn: Http2.Connection, frame: Frame, decoder: Hpack^)
      ( using Tactic[Http2.Error] )
    :   Boolean =

      frame match
        case Frame.Settings(settings, ack) =>
          if !ack then
            // Adopt the peer's advertised initial per-stream send window and
            // maximum frame size, which bound our request-body DATA frames.
            settings.seek(_.id == SettingId.InitialWindowSize.id).let: setting =>
              conn.peerInitialWindow() = setting.value.toInt

            settings.seek(_.id == SettingId.MaxFrameSize.id).let: setting =>
              conn.peerMaxFrame() = setting.value.toInt

            conn.send(Frame.Settings(Nil, ack = true))
            conn.started.offer(())

          true

        case Frame.Ping(opaque, ack) =>
          if !ack then conn.send(Frame.Ping(opaque, ack = true))
          true

        case Frame.GoAway(lastStreamId, _, _) =>
          Log.warn(Http2.Event.GoAway(lastStreamId))
          false

        case Frame.Headers(id, block, endStream, _) =>
          conn.streams(_.at(id)).let: stream =>
            stream.acceptHeaders(decoder.decode(block))

            if endStream then
              stream.end()
              conn.streams(_.remove(id))

          true

        case Frame.Data(id, payload, endStream) =>
          conn.streams(_.at(id)).let: stream =>
            // No replenishment here: the peer's window refills only as the
            // application drains the body (see `Stream.Body`), so an unread
            // body backpressures the peer at the advertised window.
            stream.acceptData(payload)

            if endStream then
              stream.end()
              conn.streams(_.remove(id))

          true

        case Frame.RstStream(id, _) =>
          conn.streams(_.at(id)).let: stream =>
            stream.end()
            conn.streams(_.remove(id))

          conn.streamWindows(_.remove(id))
          true

        // An inbound WINDOW_UPDATE grants send credit: on stream 0 it tops up
        // the connection window, otherwise the named stream's window (RFC 7540
        // §6.9) — releasing a request-body upload parked at exhaustion.
        case Frame.WindowUpdate(id, increment) =>
          if id == 0 then conn.connWindow.release(increment)
          else conn.streamWindows(_.at(id)).let(_.release(increment))

          true

        case Frame.Continuation(_, _, _) | Frame.Ignored(_, _) =>
          true

  // One outbound request stream's receive side: a promise for its response header
  // block (resolved on the first HEADERS frame), a spool feeding the response body
  // (fed by DATA frames), and a promise for trailers (resolved on a second, end-stream
  // HEADERS frame — gRPC's status). The reader daemon populates these; the caller
  // awaits `headers` and consumes `body.stream`.
  // A multiplexed HTTP/2 connection over a persistent `Duplex` (cleartext h2c, with
  // prior knowledge — no upgrade, no TLS). A single writer daemon drains an outbound
  // `Spool[Frame]` to the socket, serialising all writes (so no lock is needed); a
  // reader daemon parses inbound frames and dispatches them by stream id. Must be
  // created within a `supervise`-provided `Monitor`.
  class Connection(duplex: Duplex, window: Int = Connection.receiveWindow)(using Monitor, Probate):
    import Http2.Connection.*

    private val streams: Registry.Shared[Int, Http2.Stream] = Registry.Shared()
    private val nextId: Atomic[Int] = Atomic(1)
    private val outbound: Relay[Frame] = Relay()
    private val started: Promise[Unit] = Promise()

    // Consumed-but-unreplenished inbound bytes at connection level, and the
    // batching threshold: one WINDOW_UPDATE per half-window consumed, not one
    // per DATA frame.
    private val connPending: Atomic[Int] = Atomic(0)
    private val threshold: Int = (window/2).max(1)

    // Send-side flow control (RFC 7540 §6.9), as the server role: the
    // connection window, per-stream windows created lazily at the peer's
    // advertised initial size, and the peer's advertised limits from SETTINGS.
    private[telekinesis] val connWindow: FlowWindow = FlowWindow(defaultWindow)
    private[telekinesis] val streamWindows: Registry.Shared[Int, FlowWindow] = Registry.Shared()

    private[telekinesis] val peerInitialWindow: Atomic[Int] =
      Atomic(defaultWindow)

    private[telekinesis] val peerMaxFrame: Atomic[Int] =
      Atomic(defaultMaxFrame)

    private def send(frame: Frame): Unit = outbound.put(frame)

    // Consumption-driven replenishment: the body's accounted stream reports
    // each drained record's bytes, which accumulate per stream and per
    // connection until the threshold releases them as WINDOW_UPDATEs.
    private[telekinesis] def consumed(stream: Http2.Stream, count: Int): Unit =
      stream.unreplenished.since(_ + count)
      connPending.since(_ + count)
      replenish(stream.unreplenished, stream.id)
      replenish(connPending, 0)

    // CAS-drain: emit one WINDOW_UPDATE for everything pending once the
    // threshold is crossed; concurrent consumers of different streams race
    // safely on the connection counter.
    private def replenish(pending: Atomic[Int], id: Int): Unit =
      // The transition declines below the threshold, so no compare-and-set is issued at all in
      // the common case; above it, exactly one caller displaces the pending count and sends.
      val drained = pending.ere: value => if value < threshold then value else 0

      if drained >= threshold then send(Frame.WindowUpdate(id, drained))

    // Tear the connection down after an unrecoverable reader/writer failure: unblock a
    // pending handshake, end every open stream so awaiters of its headers/body/trailers
    // don't hang on a connection that can no longer make progress, and stop the outbound
    // spool so the writer exits.
    private def tearDown(): Unit =
      started.cancel()
      streams(_.values).each(_.end())
      outbound.stop()

    // The writer drains the outbound spool to the socket, serialising all writes (so no
    // lock is needed); the reader decodes inbound frames and dispatches them until the
    // socket ends, a GOAWAY arrives, or a protocol error occurs. Both run under a `trap`
    // that tears the connection down on failure, so a write, parse or HPACK error is
    // isolated to this connection — it neither escalates nor leaves a request awaiter
    // hanging — rather than being swallowed or escaping the daemon.
    private val (writer, reader) =
      contain:
        case _ => tearDown(); Remedy.Accept

      . protect:
        // Everything the fibers touch is bound to locals (or neutral carriers)
        // before they spawn: a daemon body may not capture the instance under
        // construction, and its context function must stay pure.
        val duplex0: Duplex = duplex
        val outbound0: Relay[Frame] = outbound
        val self: AnyRef = Universal.cast[AnyRef](this)

        val writer = daemon:
          duplex0.send(zephyrine.Stream(connectionPreface))

          outbound0.stream.records.each: frame => duplex0.send(zephyrine.Stream(frame.serialize))

        val frameReaderRef: AnyRef = Universal.cast[AnyRef](Http2.FrameReader(duplex0.source))

        val reader = daemon:
          // A protocol error tears down just this connection; throw it to the enclosing
          // `contain`, which runs `tearDown()` and stops the reader.
          given Tactic[Http2.Error] = AsyncTactic()

          val frameReader = Universal.cast[Http2.FrameReader^](frameReaderRef)
          val decoder = Hpack()
          var continue = true

          while continue do (frameReader.message(): @unchecked) match
            case Unset        => continue = false

            case frame: Frame =>
              continue = dispatch(Universal.cast[Http2.Connection](self), frame, decoder)

        (writer, reader)

    // Perform the connection handshake: emit our SETTINGS and await the peer's.
    // Plain using-parameters, de-sugared from `raises`: a context-function result may
    // not hide `this`.
    def start()(using Tactic[Async.Error]): Unit =
      send(Frame.Settings(initialSettings(window), ack = false))

      // The connection window has no SETTINGS entry: raise it from the RFC
      // default to our receive budget. It can only be raised, so a budget below
      // the default leaves the connection at the default and the stream window
      // is what gates.
      if window > defaultWindow then send(Frame.WindowUpdate(0, window - defaultWindow))
      started.await()

    // Open a new client stream, send its header block (and optional body), and return
    // the stream handle whose promises/spool the reader will populate.
    def request(headerBlock: List[Hpack.Entry], body: Optional[Bytes]): Http2.Stream =
      val id = nextId.ere(_ + 2)

      // The consumption callback reaches only JMM-safe state (atomic counters
      // and the thread-safe outbound relay), so it is laundered pure at this
      // rim rather than tracked into the stream.
      // [field-purity] consumption callback stored into stream
      val stream = Http2.Stream(id, scala.caps.unsafe.unsafeAssumePure(consumed))
      streams(_(id) = stream)
      val noBody = body.absent

      send(Frame.Headers(id, Hpack.encode(headerBlock), endStream = noBody, endHeaders = true))

      // The body drains under the peer's flow-control windows and frame-size
      // limit, so a large upload parks this (requesting) fiber at window
      // exhaustion until the peer's WINDOW_UPDATEs grant more.
      body.let: payload =>
        val streamWindow = streamWindows(_.establish(id)(FlowWindow(peerInitialWindow())))

        sendFlowControlled
          ( id, payload, endStream = true, connWindow, streamWindow, peerMaxFrame(), send )

      stream

    // Issue a telekinesis `Http.Request` over this connection and return the
    // `Http.Response`, blocking only until the response HEADERS arrive; the body
    // streams lazily from the stream's spool. `scheme`/`authority` supply the
    // pseudo-headers the request type doesn't carry. Trailers (e.g. gRPC status) are
    // available afterwards via `stream.trailers`.
    def fetch(request: Http.Request, scheme: Text, authority: Text)
      ( using Tactic[Http2.Error], Tactic[Async.Error], Tactic[Truncation.Error] )
    :   (Http2.Stream, Http.Response) =

      Log.fine(Http2.Event.RequestSent(authority))
      val headerBlock = PseudoHeaders.request(request, scheme, authority)
      val data = request.body().memoize

      val payload: Optional[Bytes] = if data.length == 0 then Unset else data

      val stream = this.request(headerBlock, payload)
      val responseHeaders = stream.headers.await()

      // [chain-bridge] the chain retains the relay's endpoint, which its type does not say
      val body: Chain[Data] = scala.caps.unsafe.unsafeAssumePure(stream.body.stream.records.chain)
      (stream, PseudoHeaders.response(responseHeaders, body))

    def close(): Unit =
      send(Frame.GoAway(0, ErrorCode.NoError.code, Array.empty[Byte]))
      outbound.stop()
      reader.cancel()
      writer.cancel()
      duplex.close()

  object Stream:
    // The inbound body buffer: an unbounded relay whose effective buffering is
    // bounded by protocol credit — the peer may have at most the advertised
    // receive window in flight beyond what the consumer has drained. Draining
    // through `stream` accounts each record's bytes via `onConsume` at the
    // point data actually leaves the buffer for the application, and the
    // connection turns the accumulation into deferred, batched WINDOW_UPDATEs.
    class Body(onConsume: Int -> Unit):
      private val relay: Relay[Bytes] = Relay()

      // Add to the body, and end it: for the reader of the connection the body arrives on.
      def put(data: Bytes): Unit = relay.put(data)
      def stop(): Unit = relay.stop()

      def stream
        ( using addressable: (Array[Bytes]^{}) is Addressable, buffering: Buffering )
      :   (zephyrine.Stream[Array[Bytes]^{}] over Credit)^ =

        accounted(relay.stream)

      // A pass-through wrapper counting the bytes of each record the consumer
      // skips past — the single point where records leave the relay's window.
      private def accounted
        ( consume underlying0: (zephyrine.Stream[Array[Bytes]^{}] over Credit)^ )
        ( using addressable: (Array[Bytes]^{}) is Addressable )
      :   (zephyrine.Stream[Array[Bytes]^{}] over Credit)^ =

        new zephyrine.Stream[Array[Bytes]^{}](using addressable):
          type Transport = Credit

          // The adopted stream is held through a neutral carrier: an exclusive
          // field would be read-only, so the accessor re-asserts the ownership
          // this wrapper took at construction.
          private val held: AnyRef = Universal.cast[AnyRef](underlying0)

          private def underlying: (zephyrine.Stream[Array[Bytes]^{}] over Credit)^ =
            Universal.cast[(zephyrine.Stream[Array[Bytes]^{}] over Credit)^](held)

          update def refill(demand: Credit): Optional[Int] = underlying.refill(demand)

          protected def storage0: AnyRef =
            val current = underlying
            Universal.cast[AnyRef](current.unsafeStorage(using Unsafe))

          def start: Int = underlying.start
          def limit: Int = underlying.limit

          update def skip(count: Int): Unit =
            val window = Universal.cast[scala.Array[AnyRef]](storage0)
            val offset = underlying.start
            var index = 0
            var bytes = 0

            while index < count do
              bytes += Universal.cast[Bytes](window(offset + index)).length
              index += 1

            underlying.skip(count)
            if bytes > 0 then onConsume(bytes)

          override update def close(): Unit = underlying.close()

  // Http2.Stream -> Http2.Stream
  class Stream(val id: Int, onConsume: (Http2.Stream, Int) -> Unit = (_, _) => ()):
    val headers: Promise[List[Hpack.Entry]] = Promise()
    val trailers: Promise[List[Hpack.Entry]] = Promise()

    // Consumed-but-unreplenished inbound bytes, drained by the connection's
    // batched replenishment.
    private[telekinesis] val unreplenished: Atomic[Int] = Atomic(0)

    val body: Stream.Body = Stream.Body: count => onConsume(this, count)

    // Untracked: written only by the connection's single reader daemon.
    // [synchronized] plain var written by single reader daemon
    @caps.unsafe.untrackedCaptures
    private var headersSeen: Boolean = false

    // Record an incoming HEADERS block: the first becomes the response headers, a
    // subsequent one (always end-stream) becomes the trailers.
    def acceptHeaders(block: List[Hpack.Entry]): Unit =
      if !headersSeen then
        headersSeen = true
        headers.offer(block)
      else
        trailers.offer(block)

    def acceptData(data: Bytes): Unit = body.put(data)

    // Close the receive side; resolve any unfulfilled promises so awaiters don't hang.
    def end(): Unit =
      if !headers.ready then headers.offer(Nil)
      if !trailers.ready then trailers.offer(Nil)
      body.stop()

  // Send `payload` as DATA frames on `streamId`, honouring the peer's
  // flow-control windows (RFC 7540 §6.9) and its maximum frame size (§6.5.2):
  // each chunk is bounded by the connection window, the stream window and
  // SETTINGS_MAX_FRAME_SIZE, and the calling fiber parks when a window is
  // exhausted until an inbound WINDOW_UPDATE tops it up. An empty payload
  // carries no data and is sent immediately (its only role is `endStream`);
  // otherwise `endStream` rides the final chunk. Shared by both roles: the
  // server's response bodies and the client's request bodies drain identically.
  private def sendFlowControlled
    ( streamId:     Int,
      payload:      Bytes,
      endStream:    Boolean,
      connWindow:   FlowWindow,
      streamWindow: FlowWindow,
      maxFrame:     Int,
      emit:         Frame => Unit )
  :   Unit =

    if payload.length == 0 then emit(Frame.Data(streamId, payload, endStream)) else
      var offset = 0

      while offset < payload.length do
        val remaining = (payload.length - offset).min(maxFrame.max(1))
        // Acquire connection credit first, then stream credit up to that, and
        // return any connection surplus the stream could not match.
        val connChunk = connWindow.acquire(remaining)
        val streamChunk = streamWindow.acquire(connChunk)
        if streamChunk < connChunk then connWindow.release(connChunk - streamChunk)

        val chunk: Bytes = payload.segment((offset).z till (offset + streamChunk).z)
        val last: Boolean = endStream && offset + streamChunk == payload.length
        emit(Frame.Data(streamId, chunk, last))
        offset += streamChunk

  // Http2ServerConnection → Http2.ServerConnection
  object ServerConnection:
    // Tear a connection down after an unrecoverable reader/writer failure, a bad preface or
    // the loss of its peer: unblock a pending handshake, end every open stream, and stop the
    // spools so the writer and the serve loop exit. It takes the connection's state rather
    // than the connection, which a daemon's body may not capture.
    private def drop
      ( started:  Promise[Unit],
        streams:  Registry.Shared[Int, Http2.Stream],
        outbound: Relay[Frame],
        accepted: Relay[Http2.Stream] )
    :   Unit =

      started.cancel()
      streams(_.values).each(_.end())
      outbound.stop()
      accepted.stop()

    // Our advertised SETTINGS: our receive-side stream window (see
    // `Connection.receiveWindow`). `EnablePush` is a client-only setting, so
    // the server sends only the window.
    private def serverSettings(window: Int): List[Setting] =
      List(Setting(SettingId.InitialWindowSize.id, window))

    // Dispatch one decoded frame, in the server role: the peer is a client, so a
    // HEADERS frame for an unknown (client-initiated, odd) stream id CREATES the
    // stream — its header block is the request head — and announces it on the
    // `accepted` relay for the serve loop to handle; a second HEADERS block on a
    // known stream carries request trailers. Lives on the companion — taking the
    // connection as a plain parameter — so the reader daemon's body stays free of
    // `this` captures. Returns false to stop the reader.
    private def dispatch(conn: Http2.ServerConnection, frame: Frame, decoder: Hpack^)
      ( using Tactic[Http2.Error] )
    :   Boolean =

      frame match
        case Frame.Settings(settings, ack) =>
          if !ack then
            // Adopt the peer's advertised initial per-stream send window; applies
            // to streams opened after this point (existing streams are not
            // retroactively adjusted — a deliberate simplification).
            settings.seek(_.id == SettingId.InitialWindowSize.id).let: setting =>
              conn.peerInitialWindow() = setting.value.toInt

            settings.seek(_.id == SettingId.MaxFrameSize.id).let: setting =>
              conn.peerMaxFrame() = setting.value.toInt

            conn.send(Frame.Settings(Nil, ack = true))
            conn.started.offer(())

          true

        case Frame.Ping(opaque, ack) =>
          if !ack then conn.send(Frame.Ping(opaque, ack = true))
          true

        case Frame.GoAway(lastStreamId, _, _) =>
          Log.warn(Http2.Event.GoAway(lastStreamId))
          false

        case Frame.Headers(id, block, endStream, _) =>
          conn.streams(_.at(id)) match
            case stream: Http2.Stream =>
              // A second HEADERS block on a live stream: request trailers.
              stream.acceptHeaders(decoder.decode(block))

              if endStream then
                stream.end()
                conn.streams(_.remove(id))

            case Unset =>
              val stream = Http2.Stream(id, conn.consumed)
              stream.acceptHeaders(decoder.decode(block))

              // A request which is complete already has nothing more to be given, so it is
              // not kept: most requests have no body, and would otherwise stay for as long as
              // the connection does.
              if endStream then stream.end() else conn.streams(_(id) = stream)
              conn.accepted.put(stream)

          true

        case Frame.Data(id, payload, endStream) =>
          conn.streams(_.at(id)).let: stream =>
            // No replenishment here: the peer's window refills only as the
            // handler drains the request body (see `Stream.Body`), so an
            // unread body backpressures the peer at the advertised window.
            stream.acceptData(payload)

            if endStream then
              stream.end()
              conn.streams(_.remove(id))

          true

        case Frame.RstStream(id, _) =>
          conn.streams(_.at(id)).let: stream =>
            stream.end()
            conn.streams(_.remove(id))

          conn.streamWindows(_.remove(id))
          true

        // An inbound WINDOW_UPDATE grants send credit: on stream 0 it tops up the
        // connection window, otherwise the named stream's window (RFC 7540 §6.9).
        case Frame.WindowUpdate(id, increment) =>
          if id == 0 then conn.connWindow.release(increment)
          else conn.streamWindows(_.at(id)).let(_.release(increment))

          true

        case Frame.Continuation(_, _, _) | Frame.Ignored(_, _) =>
          true

  // The server role of a multiplexed HTTP/2 connection over a persistent `Duplex`.
  // The reader daemon first validates the 24-byte client connection preface, then
  // parses inbound frames, creating a stream per client-initiated HEADERS block
  // and announcing it on `accepted`; the writer daemon drains the outbound spool.
  // The caller consumes `accepted` (one handler per stream, on its own virtual
  // thread) and writes responses back with `sendHeaders`/`sendData`, which may be
  // called concurrently for different streams — frames interleave by design, and
  // each header block is encoded with a fresh (always-literal) HPACK encoder, so
  // no encoder state is shared. Must be created within a `supervise`-provided
  // `Monitor`.
  class ServerConnection(duplex: Duplex^, window: Int = Connection.receiveWindow)
    ( using Monitor, Probate ):
    import Http2.ServerConnection.*
    import Http2.Connection.defaultWindow

    // A socket-backed `Duplex` captures its I/O capabilities, so it crosses into
    // the reader/writer daemons (and reaches `close`) as a neutral `AnyRef` rim.
    private val duplexRef: AnyRef = Universal.cast[AnyRef](duplex)

    private[telekinesis] val streams: Registry.Shared[Int, Http2.Stream] = Registry.Shared()
    private val outbound: Relay[Frame] = Relay()
    private[telekinesis] val started: Promise[Unit] = Promise()

    // Send-side flow control (RFC 7540 §6.9): the connection window, a per-stream
    // window created lazily at the peer's advertised initial size, and that
    // advertised size (updated by the peer's SETTINGS).
    private[telekinesis] val connWindow: FlowWindow = FlowWindow(defaultWindow)
    private[telekinesis] val streamWindows: Registry.Shared[Int, FlowWindow] = Registry.Shared()
    private[telekinesis] val peerInitialWindow: Atomic[Int] = Atomic(defaultWindow)

    private[telekinesis] val peerMaxFrame: Atomic[Int] =
      Atomic(Connection.defaultMaxFrame)

    // Streams opened by the client, in arrival order; the serve loop takes each
    // and runs its handler. Stopped when the connection ends.
    private[telekinesis] val accepted: Relay[Http2.Stream] = Relay()

    // Receive-side replenishment state, as `Connection`'s: consumed bytes
    // accumulate per stream and per connection, released as batched
    // WINDOW_UPDATEs at the half-window threshold.
    private val connPending: Atomic[Int] = Atomic(0)
    private val threshold: Int = (window/2).max(1)

    private[telekinesis] def send(frame: Frame): Unit = outbound.put(frame)

    private[telekinesis] def consumed(stream: Http2.Stream, count: Int): Unit =
      stream.unreplenished.since(_ + count)
      connPending.since(_ + count)
      replenish(stream.unreplenished, stream.id)
      replenish(connPending, 0)

    private def replenish(pending: Atomic[Int], id: Int): Unit =
      // The transition declines below the threshold, so no compare-and-set is issued at all in
      // the common case; above it, exactly one caller displaces the pending count and sends.
      val drained = pending.ere: value => if value < threshold then value else 0

      if drained >= threshold then send(Frame.WindowUpdate(id, drained))

    // Tear the connection down after an unrecoverable reader/writer failure or a
    // bad preface: unblock a pending handshake, end every open stream, and stop
    // the spools so the writer and the serve loop exit.
    private def tearDown(): Unit =
      started.cancel()
      streams(_.values).each(_.end())
      outbound.stop()
      accepted.stop()

    private val (writer, reader) =
      // The containment's handler runs from a failing daemon, so it may capture only shared
      // capabilities: the state it tears down is pure-typed, but `this` retains the duplex,
      // so the handler closes over that state rather than over the connection.
      val started0 = started
      val streams0 = streams
      val outbound0 = outbound
      val accepted0 = accepted

      contain:
        case _ =>
          drop(started0, streams0, outbound0, accepted0)
          Remedy.Accept

      . protect:
        // Everything the fibers touch is bound to locals (or neutral carriers)
        // before they spawn: a daemon body may not capture the instance under
        // construction, and its context function must stay pure.
        val duplex0Ref: AnyRef = duplexRef
        val outbound0: Relay[Frame] = outbound
        val self: AnyRef = Universal.cast[AnyRef](this)

        val started1 = started
        val streams1 = streams
        val accepted1 = accepted

        // The frames which have been queued since the last write go together in the next:
        // those of one response, and of every response which was ready with it. A peer
        // which has gone is no failure of the server's: the connection is torn down, and
        // nothing is raised.
        val writer = daemon:
          val duplex0 = Universal.cast[Duplex^](duplex0Ref)

          try outbound0.bursts().each: frames =>
            duplex0.send(zephyrine.Stream(Frame.serialize(frames)))
          catch case _: java.io.IOException => drop(started1, streams1, outbound0, accepted1)

        val frameReaderRef: AnyRef =
          Universal.cast[AnyRef](Http2.FrameReader(Universal.cast[Duplex^](duplexRef).source))

        val reader = daemon:
          // A protocol error tears down just this connection; throw it to the
          // enclosing `contain`, which runs `tearDown()` and stops the reader.
          given Tactic[Http2.Error] = AsyncTactic()

          val frameReader = Universal.cast[Http2.FrameReader^](frameReaderRef)

          try
            // The server's first read: consume and validate the client
            // connection preface before frame-parsing.
            frameReader.expectPreface(Http2.Connection.connectionPreface)

            val decoder = Hpack()
            var continue = true
            var ended = false

            while continue do (frameReader.message(): @unchecked) match
              case Unset =>
                continue = false
                ended = true

              case frame: Frame =>
                continue = dispatch(Universal.cast[Http2.ServerConnection](self), frame, decoder)

            // The peer has closed the connection, so there is nobody to write to; or it
            // has said that it is going, and is owed the responses to what it has asked.
            if ended then drop(started1, streams1, outbound0, accepted1) else accepted1.stop()

          // The peer has gone without saying so, or said nothing for too long.
          catch case _: java.io.IOException => drop(started1, streams1, outbound0, accepted1)

        (writer, reader)

    // Perform the server side of the connection handshake: emit our SETTINGS and
    // await the client's (which the dispatch acks). Plain using-parameters,
    // de-sugared from `raises`: a context-function result may not hide `this`.
    def start()(using Tactic[Async.Error]): Unit =
      send(Frame.Settings(serverSettings(window), ack = false))

      // Raise the connection window from the RFC default to our receive
      // budget, as `Connection.start` does.
      if window > defaultWindow then send(Frame.WindowUpdate(0, window - defaultWindow))
      started.await()

    // Run `handler` for each client-initiated stream as it arrives, on the
    // reader-driven serve loop; returns when the connection ends. The handler
    // typically spawns a per-stream fiber so requests multiplexed on the one
    // connection are served concurrently.
    def eachStream(handler: Http2.Stream => Unit): Unit =
      accepted.stream.records.each(handler)

    // Send a response header block on `streamId`, encoded with a fresh
    // (always-literal) HPACK encoder. `endStream` marks a bodiless response.
    def sendHeaders(streamId: Int, entries: List[Hpack.Entry], endStream: Boolean): Unit =
      send(Frame.Headers(streamId, Hpack.encode(entries), endStream, endHeaders = true))

    // Send `payload` as DATA on `streamId`, honouring the peer's flow-control
    // windows and frame-size limit; see `sendFlowControlled`. Blocks the
    // calling (per-stream) fiber at window exhaustion.
    def sendData(streamId: Int, payload: Bytes, endStream: Boolean): Unit =
      val streamWindow = streamWindows(_.establish(streamId)(FlowWindow(peerInitialWindow())))

      sendFlowControlled
        ( streamId, payload, endStream, connWindow, streamWindow, peerMaxFrame(), send )

      // The response is complete: its window is of no more use.
      if endStream then streamWindows(_.remove(streamId))

    // Abandon the response to `streamId`, telling the peer why.
    def reset(streamId: Int, code: ErrorCode): Unit =
      send(Frame.RstStream(streamId, code.code))
      streams(_.at(streamId)).let(_.end())
      streams(_.remove(streamId))
      streamWindows(_.remove(streamId))

    // Send a trailing HEADERS block (always end-stream) on `streamId` — the
    // response trailers, e.g. gRPC's `grpc-status`. A response with trailers must
    // leave `endStream` unset on its HEADERS and DATA, so this block closes the
    // stream. Encoded with a fresh (always-literal) HPACK encoder.
    def sendTrailers(streamId: Int, entries: List[Hpack.Entry]): Unit =
      send(Frame.Headers(streamId, Hpack.encode(entries), endStream = true, endHeaders = true))
      streamWindows(_.remove(streamId))

    def close(): Unit =
      send(Frame.GoAway(0, ErrorCode.NoError.code, Array.empty[Byte]))
      outbound.stop()
      accepted.stop()
      reader.cancel()
      writer.cancel()
      Universal.cast[Duplex^](duplexRef).close()
