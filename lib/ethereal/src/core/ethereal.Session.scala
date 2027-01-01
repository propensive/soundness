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
package ethereal

import java.io as ji
import java.lang as jl
import java.nio.file as jnf
import java.util as ju

import scala.caps
import scala.unsafeExceptions.canThrowAny

import anticipation.*
import coaxial.*
import contingency.*
import distillate.*
import fulminate.*
import galilei.*
import gossamer.*
import profanity.*
import quantitative.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

import errorDiagnostics.emptyDiagnostics
import galilei.Io.Error.Reason

@unexported
object Session:
  // The credit each stream opens with, in each direction, and the most bytes one `data`
  // document carries: the launcher's figures (xek's `spec/launcher.md`, *Flow control*).
  val window: Long = 65536L
  val chunk: Int = Launcher.maximumChunk

  // Which of the client's descriptors a path names, where it names one: the forms by which a
  // process refers to its own descriptor table. Any such path is the table's to answer
  // for, whether or not the client holds the descriptor, so that the daemon's own table is
  // never reached through it.
  def governed(path: Text): Optional[Int] = path match
    case "/dev/stdin"  => 0
    case "/dev/stdout" => 1
    case "/dev/stderr" => 2

    case other =>
      val prefix =
        if Primitive.startsWith(other, "/dev/fd/") then "/dev/fd/"
        else if Primitive.startsWith(other, "/proc/self/fd/") then "/proc/self/fd/"
        else ""

      if Primitive.isEmpty(prefix) then Unset else
        val number = Primitive.substring(other, prefix.length)

        if !Primitive.isEmpty(number) && number.stdlib.forall(_.isDigit) && number.length < 8
        then Integer.parseInt(number)
        else Unset

  // A daemon thread, named.
  private[ethereal] def thread(name: Text)(body: -> Unit): jl.Thread =
    val runnable: jl.Runnable = () => body
    jl.Thread.ofPlatform().nn.daemon(true).nn.name(name).nn.start(runnable).nn

// The chunks of one stream the launcher sends, between the session's reader thread and
// whatever reads the invocation's stdin, or a descriptor opened to read. Bounded by the
// credit this side has granted, which is only ever as much as it has consumed; `credit` says
// so to the launcher, in halves of the window rather than per chunk, to halve the chatter.
// `reading` is called as each read begins, before it waits for anything, for as long as the
// stream has not ended; `closed` when the invocation closes it.
class SessionInput
  ( stream:  Text,
    credit:  Long -> Unit,
    reading: () -> Unit = () => (),
    closed:  () -> Unit = () => () )
extends ji.InputStream:
  private val mutex: Mutex = Mutex()
  // A chunk has been pushed, or the stream has ended.
  private val arrived: Mutex.Condition = mutex.condition()
  private val chunks: ju.ArrayDeque[Data] = ju.ArrayDeque()
  // [synchronized] offset var in InputStream subclass, not Stateful
  @caps.unsafe.untrackedCaptures private var offset: Int = 0
  // [synchronized] ended flag in InputStream subclass, not Stateful
  @caps.unsafe.untrackedCaptures private var ended: Boolean = false
  // [synchronized] consumed counter in InputStream subclass, not Stateful
  @caps.unsafe.untrackedCaptures private var consumed: Long = 0L

  def push(bytes: Data): Unit = mutex:
    if !ended then chunks.addLast(bytes)
    arrived.broadcast()

  def end(): Unit = mutex:
    ended = true
    arrived.broadcast()

  def isEnded: Boolean = mutex(ended)

  // The invocation has finished with the stream: whatever has arrived unread is discarded, and
  // a read blocked on it returns the end of input, as does every read after it. This is how
  // `interactive` ends its keyboard pump, whose read would otherwise wait for a key that
  // nothing is left to receive. The launcher is told nothing of the stream, and carries on
  // sending what credit it has, which `push` drops. `closed` is called outside the lock: it
  // sends a document, and a read which is beginning must not wait on that.
  override def close(): Unit =
    mutex:
      ended = true
      chunks.clear()
      offset = 0
      arrived.broadcast()

    closed()

  override def read(): Int =
    val one: scala.Array[Byte] = new scala.Array[Byte](1)
    if read(one, 0, 1) < 0 then -1 else one(0) & 0xff

  // A read of a stream which has ended is no reading of the keyboard: it is answered at once,
  // and what `reading` asks for on a stream's behalf is not asked for again.
  override def read(buffer: scala.Array[Byte] | Null, start: Int, length: Int): Int =
    if !isEnded then reading()
    take(buffer, start, length)

  private def take(buffer: scala.Array[Byte] | Null, start: Int, length: Int): Int =
    mutex:
      if length == 0 then 0 else
        arrived.until(!chunks.isEmpty || ended)

        if chunks.isEmpty then -1 else
          val head: Data = chunks.peekFirst().nn
          val count = length.min(head.length - offset)
          jl.System.arraycopy(head, offset, buffer, start, count)
          offset += count

          if offset == head.length then
            chunks.pollFirst()
            offset = 0

          consumed += count

          if consumed >= Session.window/2 then
            credit(consumed)
            consumed = 0L

          count

  override def available(): Int = mutex:
    var total: Int = 0
    val iterator = chunks.iterator().nn
    while iterator.hasNext do total = total + iterator.next().nn.length
    (total - offset).max(0)

// A stream the daemon sends: buffered up to a chunk, and sent on `flush` — which the
// invocation's `PrintStream`s do after every write — or when full, each chunk once
// `allowance` grants it credit. Once the launcher reports the stream closed, or is gone, a
// write raises `Egress.Error`, as writing a broken pipe would end a process.
class SessionOutput(stream: Text, allowance: Int -> Int, emit: Data -> Unit)
extends ji.OutputStream:
  private val buffer: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream(Session.chunk)
  val severed: Atomic.Bool = Atomic(false)
  private val mutex: Mutex = Mutex()

  override def write(byte: Int): Unit = mutex:
    buffer.write(byte)
    if buffer.size >= Session.chunk then flush()

  override def write(bytes: scala.Array[Byte] | Null, start: Int, length: Int): Unit = mutex:
    var position = start
    val end = start + length

    while position < end do
      val space = Session.chunk - buffer.size
      val count = space.min(end - position)
      buffer.write(bytes, position, count)
      position += count
      if buffer.size >= Session.chunk then flush()

  override def flush(): Unit = mutex:
    if buffer.size > 0 then
      val bytes: scala.Array[Byte] = buffer.toByteArray.nn
      buffer.reset()
      var position = 0

      while position < bytes.length do
        val allowed = allowance(bytes.length - position)

        if allowed == 0 then
          severed() = true
          unsafely[Egress.Error](abort(Egress.Error(stream)))

        emit(Array.unsafeFrozen(ju.Arrays.copyOfRange(bytes, position, position + allowed).nn))
        position += allowed

  override def close(): Unit = flush()

// The daemon's half of an invocation's session: one connection, read by one thread and
// written by another, carrying every stream of the invocation as `data` documents under
// per-stream credit, with the control traffic in between. The launcher's half is `session.rs`
// in xek's runner, and the rules both follow are in its `spec/launcher.md`.
//
// The shape that keeps the one connection from blocking itself: the reader never waits on
// anything but the socket — it deposits each chunk with its stream and acts on each control
// document at once, handing a signal to a thread of its own, since a trap may sleep — and the
// writer is the only caller of `write`. A stream's producer waits for credit before it queues
// a chunk, outside any lock, so a stream the client is slow to drain stalls only its own
// producer: `mytool | less`, paused, still receives a signal.
//
// `composition` is what the launcher wrote `init` under, and so what everything else on the
// session is read and written under. `guarded` says that the client's stdin is a terminal whose
// keys the launcher has left generating signals, until it is asked for them: see `reading`.
class Session
  ( connection:  Connection,
    in:          ji.InputStream,
    descriptors: List[Launcher.Descriptor],
    dispatch:    Signal -> Signal.Response,
    log:         DaemonLogEvent -> Unit,
    composition: Launcher.Composition = Launcher.base,
    guarded:     Boolean              = false ):

  import Launcher.Message

  private def encode(message: Message): Data = Launcher.encode(message, composition)

  // ── The client's terminal ────────────────────────────────────────────────────────────────

  // The launcher puts a terminal into raw mode, but under the `interrupts` layer a guarded
  // one: Ctrl-C, Ctrl-\ and Ctrl-Z still generate signals, so that an invocation which is not
  // reading its keyboard — one that has not started, or is busy with something else — can be
  // interrupted from it. The keys become the application's, bytes on its stdin, when it first
  // reads stdin in raw mode: a read under `cooked` or `concealed` leaves them be, since the
  // terminal's own line editing has them then. They are given back when the application
  // closes its stdin, as `interactive` does when its block ends: nothing will read a key
  // again, so an invocation which goes on working can be interrupted as it could at first.
  private val keyboard: Mutex = Mutex()
  // [synchronized] the terminal's mode, in non-Stateful Session
  @caps.unsafe.untrackedCaptures private var tty: Tty = Tty.Raw
  // [synchronized] whether the keys are still the terminal's, in non-Stateful Session
  @caps.unsafe.untrackedCaptures private var keysLeft: Boolean = guarded

  // Asks the launcher for a terminal mode. Raw mode is guarded for as long as the keys have
  // not been taken, which a launcher that never guarded them is not told.
  def mode(mode: Tty): Unit = keyboard:
    tty = mode
    send(Message.Mode(mode.canonical, mode.echo, mode == Tty.Raw && keysLeft))

  // The application is reading its stdin: in raw mode, the keys are now its own.
  private def reading(): Unit = if guarded then keyboard:
    if keysLeft && tty == Tty.Raw then
      keysLeft = false
      send(Message.Mode(false, false, false))

  // The application has closed its stdin: the keys are the terminal's again. A launcher is
  // told only in raw mode, the one mode in which it had been told otherwise; `mode` says so
  // of any raw mode which is asked for later.
  private def released(): Unit = if guarded then keyboard:
    if !keysLeft then
      keysLeft = true
      if tty == Tty.Raw then send(Message.Mode(false, false, true))

  private val out: ji.OutputStream = connection.writer

  // ── The writer's queue: control documents go first ───────────────────────────────────────

  private val outbox: Mutex = Mutex()
  // There is a frame to write, or the queue is closing, or the launcher is gone.
  private val pending: Mutex.Condition = outbox.condition()
  private val control: ju.ArrayDeque[Data] = ju.ArrayDeque()
  private val data: ju.ArrayDeque[Data] = ju.ArrayDeque()
  // [synchronized] closing flag in non-Stateful Session
  @caps.unsafe.untrackedCaptures private var closing: Boolean = false
  // [synchronized] dead flag in non-Stateful Session
  @caps.unsafe.untrackedCaptures private var dead: Boolean = false

  def send(message: Message): Unit = enqueue(encode(message), priority = true)

  private def enqueue(frame: Data, priority: Boolean): Unit = outbox:
    if !dead && !closing then
      (if priority then control else data).addLast(frame)
      pending.broadcast()

  // Ends the session from this side: `exit-status` behind everything queued before it, then
  // the connection closes once it has been written.
  def finish(code: Int): Unit = outbox:
    if !dead && !closing then
      data.addLast(encode(Message.ExitStatus(code)))
      closing = true
      pending.broadcast()

  private lazy val writer: jl.Thread = Session.thread("session-writer"):
    var running = true

    while running do
      val frame: Optional[Data] = outbox:
        pending.until(!control.isEmpty || !data.isEmpty || closing || dead)

        if dead then Unset
        else if !control.isEmpty then control.pollFirst().nn
        else if !data.isEmpty then data.pollFirst().nn
        else Unset

      frame match
        case frame: Data @unchecked =>
          try
            out.write(Array.unsafeJvm(frame))
            out.flush()
          catch case _: ji.IOException =>
            gone()
            running = false

        case _ => running = false

  // Waits for the queue to drain after `finish`, so the exit status reaches the launcher
  // before the connection closes under it.
  def awaitWritten(): Unit = safely(writer.join())

  // ── Credit for the streams the daemon sends ─────────────────────────────────────────────

  private val creditLock: Mutex = Mutex()
  // A stream has been granted credit, or the launcher is gone.
  private val credited: Mutex.Condition = creditLock.condition()
  private val credits: Registry.Shared[Text, Long] = Registry.Shared()
  // Set once, by `gone`, while it holds `creditLock`, so that no waiter for credit can miss
  // it; an atomic cell because `terminal` also reads it, holding `exitLock` instead.
  private val launcherGone: Atomic.Bool = Atomic(false)

  private def openCredit(stream: Text): Unit = creditLock:
    credits(_(stream) = Session.window)

  private def grant(stream: Text, bytes: Long): Unit = creditLock:
    credits: credits =>
      credits.at(stream).let: credit => credits(stream) = credit + bytes

    credited.broadcast()

  // Waits until the stream has credit, then takes up to `want` of it; zero once the launcher
  // is gone, or the stream is not one this side sends.
  private def allowance(stream: Text, want: Int): Int = creditLock:
    var allowed = 0
    var waiting = true

    while waiting do
      val held: Optional[Long] = if launcherGone() then Unset else credits(_.at(stream))

      held.lay({ waiting = false }): credit =>
        if credit > 0 then
          allowed = want.min(credit.toInt).min(Session.chunk)
          credits(_(stream) = credit - allowed)
          waiting = false
        else
          credited.await()

    allowed

  // ── The streams ──────────────────────────────────────────────────────────────────────────

  private val inputs: Registry.Shared[Text, SessionInput] = Registry.Shared()
  private val outputs: Registry.Shared[Text, SessionOutput] = Registry.Shared()

  private def input(stream: Text): SessionInput =
    val credit: Long -> Unit = count => send(Message.Credit(stream, count))

    val reading0: () -> Unit = if stream == "stdin" then () => reading() else () => ()
    val closed0: () -> Unit = if stream == "stdin" then () => released() else () => ()

    val stream0 = SessionInput(stream, credit, reading0, closed0)
    inputs(_(stream) = stream0)
    stream0

  private def output(stream: Text): SessionOutput =
    openCredit(stream)
    val allowance0: Int -> Int = want => allowance(stream, want)

    val emit: Data -> Unit =
      chunk => enqueue(encode(Message.Data(stream, chunk)), priority = false)

    val stream0 = SessionOutput(stream, allowance0, emit)
    outputs(_(stream) = stream0)
    stream0

  val stdin: SessionInput = input("stdin")
  val stdout: SessionOutput = output("stdout")
  val stderr: SessionOutput = output("stderr")

  // The client terminal's size, as the launcher last measured it: at connection, and again
  // with every `WINCH` and `CONT`.
  val windowSize: Atomic.Ref[Optional[(Int, Int)]] = Atomic.Ref(Unset)

  // ── A command on the client's terminal ──────────────────────────────────────────────────

  // One at a time: `run`, then the launcher's `exited`, which the reader delivers here. A
  // launcher that is gone, or that never answers because it has gone, yields 127.
  private val terminalLock: Mutex = Mutex()
  private val exitLock: Mutex = Mutex()
  // The launcher has reported a command's exit, or is gone.
  private val reported: Mutex.Condition = exitLock.condition()
  private val exited: ju.ArrayDeque[Int] = ju.ArrayDeque()

  def terminal(command: Text, arguments: List[Text], pwd: Optional[Text]): Int =
    terminalLock:
      exitLock(exited.clear())
      send(Message.Run(command, arguments, pwd))

      exitLock:
        while exited.isEmpty && !launcherGone() do reported.await(250L)
        if exited.isEmpty then 127 else exited.pollFirst().nn

  private def exitedWith(code: Int): Unit = exitLock:
    exited.addLast(code)
    reported.broadcast()

  // ── The reader ───────────────────────────────────────────────────────────────────────────

  // The launcher closed the connection, or it failed: every stream from the client ends,
  // every stream to it is closed, and nothing waits for credit any longer.
  private def gone(): Unit =
    creditLock:
      launcherGone() = true
      credited.broadcast()

    outbox:
      dead = true
      pending.broadcast()

    inputs(_.values).each(_.end())
    outputs(_.values).each(_.severed() = true)
    exitLock(reported.broadcast())

  def start(): Unit =
    writer
    Session.thread("session-reader")(read())

  private def read(): Unit =
    var running = true

    // The connection's close — by the writer after `exit-status`, or by the launcher — ends
    // the read, however the stream reports it.
    def next(): Optional[Launcher.Message] =
      try Launcher.readDocument(in).let(Launcher.decode(_, composition))
      catch case _: ji.IOException => Unset

    while running do
      next() match
        case Message.Data(stream, bytes) =>
          inputs(_.at(stream)).let(_.push(bytes))

        case Message.End(stream) =>
          inputs(_.at(stream)).let(_.end())

        case Message.Credit(stream, bytes) =>
          grant(stream, bytes)

        case Message.Exited(code) =>
          exitedWith(code)

        case Message.Closed(stream) =>
          log(DaemonLogEvent.Closed(stream))
          outputs(_.at(stream)).let(_.severed() = true)

        case Message.Signal(name, columns, rows, deadline) =>
          val interrupt: UnixSignal | WindowsSignal =
            safely(name.as[UnixSignal]).or(name.as[WindowsSignal])

          log(DaemonLogEvent.ReceivedSignal(interrupt))

          // A `WINCH` or `CONT` carries the terminal's size, recorded before the signal is
          // dispatched so that a trap, or the termcap, reads the new size and not the old.
          columns.let: columns =>
            rows.let: rows => windowSize() = (columns, rows)

          val signal: Signal =
            Signal(interrupt, columns, rows, deadline.let(_.toDouble*Milli(Second)))

          // Off the reader: a trap may take its time, and the launcher's next document must
          // not wait on it. One signal is outstanding at a time; the launcher sees to that.
          Session.thread("session-signal"):
            val response = dispatch(signal)
            send(Message.SignalAck(response == Signal.Response.Accept))

        case Unset =>
          running = false

        case other =>
          log(DaemonLogEvent.UnrecognizedMessage)

    gone()

  // ── The client's descriptors ─────────────────────────────────────────────────────────────

  // The client's view of the paths that name its own descriptors, for galilei to consult
  // before it opens anything: `/dev/stdin` is the session's stdin, `/dev/fd/63` from
  // `mytool <(…)` is carried as a stream once the launcher is asked for it, and a regular
  // file behind a descriptor is opened by its real path. A descriptor the client did not
  // advertise names nothing, whatever the daemon's own table holds at that number.
  val fdtable: Fdtable = path => Session.governed(path).let(descriptor(_))

  private def descriptor(fd: Int): Fdtable.Descriptor = new Fdtable.Descriptor:
    def open[result](flags: List[OpenFlag])(lambda: Handle => result): result =
      val advertised: Launcher.Descriptor =
        descriptors.seek(_.fd == fd).or(throw Fdtable.Refusal(Reason.Nonexistent))

      val reading = flags.has(OpenFlag.Read)
      val writing = flags.has(OpenFlag.Write) || flags.has(OpenFlag.Append)

      if reading && !advertised.direction.contains('r')
      then throw Fdtable.Refusal(Reason.PermissionDenied)

      if writing && !advertised.direction.contains('w')
      then throw Fdtable.Refusal(Reason.PermissionDenied)

      advertised.path match
        case real: Text if advertised.kind == "file" => file(real)(lambda)

        case _ => fd match
          case 0 => lambda(handle(stdin, Unset))
          case 1 => lambda(handle(Unset, stdout))
          case 2 => lambda(handle(Unset, stderr))
          case _ => stream(fd, reading, writing)(lambda)

  // A regular file the client holds open: its real path, in this process. Opened for
  // writing only on the first write, so a file the client holds read-only is never touched.
  private def file[result](real: Text)(lambda: Handle => result): result =
    val path = jnf.Path.of(real).nn
    val reader: () -> Chain[Data] = () => Chain(Array.unsafeFrozen(jnf.Files.readAllBytes(path).nn))

    val out: ji.OutputStream = new ji.OutputStream:
      private lazy val target: ji.OutputStream =
        jnf.Files
        . newOutputStream(path, jnf.StandardOpenOption.WRITE, jnf.StandardOpenOption.CREATE)
        . nn

      def write(byte: Int): Unit = target.write(byte)

      override def write(bytes: scala.Array[Byte] | Null, start: Int, length: Int): Unit =
        target.write(bytes, start, length)

      override def flush(): Unit = target.flush()
      override def close(): Unit = target.close()

    try lambda(handleOf(reader, out)) finally out.close()

  // A descriptor carried as a stream: asked of the launcher, read to its end or written and
  // ended, and — if the invocation stops reading before the end — closed, so the launcher
  // stops carrying it.
  private def stream[result](fd: Int, reading: Boolean, writing: Boolean)
    ( lambda: Handle => result )
  :   result =

    val name = fd.show
    val source: Optional[SessionInput] = if reading then input(name) else Unset
    val sink: Optional[SessionOutput] = if writing then output(name) else Unset
    send(Message.Open(name))

    try lambda(handle(source, sink))
    finally
      source.let: source =>
        if !source.isEnded then send(Message.Closed(name))
        inputs(_.remove(name))

      sink.let: sink =>
        sink.flush()
        send(Message.End(name))
        outputs(_.remove(name))

  private def handle(source: Optional[SessionInput], sink: Optional[SessionOutput]): Handle =
    val reader: () -> Chain[Data] = () => source match
      case input: SessionInput => Chain(Array.unsafeFrozen(input.readAllBytes().nn))
      case _                   => Chain[Data]()

    val out: ji.OutputStream = sink match
      case output: SessionOutput => output
      case _                     => ji.OutputStream.nullOutputStream().nn

    handleOf(reader, out)

  private def handleOf(reader: () -> Chain[Data], out: ji.OutputStream): Handle =
    val writer: Chain[Data] -> Unit = chain =>
      chain.each: data => out.write(Array.unsafeJvm(data))
      out.flush()

    Handle.whole(reader, writer)
