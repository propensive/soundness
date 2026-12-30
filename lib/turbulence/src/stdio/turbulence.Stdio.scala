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
package turbulence

import java.io as ji

import scala.language.experimental.pureFunctions

import anticipation.*
import rudiments.*
import vacuous.*

object Stdio:
  // A source of a canonical `Stdio`: typically a CLI invocation, which is itself a tracked
  // capability but whose `stdio` member is a pure value. The conditional given lives here — in
  // the companion of the SEARCHED type, so it needs no import — making a pure `Stdio`
  // summonable wherever a `Provider` is ambient.
  trait Provider:
    val stdio: Stdio

  given provided: (provider: Provider^) => Stdio = provider.stdio

  // `errTermcap` is what standard error can render, where that is not what standard output can.
  def apply
    ( out:        ji.PrintStream | Null,
      err:        ji.PrintStream | Null,
      in:         ji.InputStream | Null,
      termcap:    Termcap,
      errTermcap: Optional[Termcap] = Unset )
  :   Stdio =

    val safeOut: ji.PrintStream = Optional(out).or(MutePrintStream)
    val safeErr: ji.PrintStream = Optional(err).or(MutePrintStream)
    val safeIn: ji.InputStream = Optional(in).or(MuteInputStream)
    val termcap2: Termcap = termcap
    val errTermcap2: Termcap = errTermcap.or(termcap)

    new Stdio:
      val termcap: Termcap = termcap2
      override def errTermcap: Termcap = errTermcap2
      val out: ji.PrintStream = safeOut
      val err: ji.PrintStream = safeErr
      val in: ji.InputStream = safeIn


  object MuteOutputStream extends ji.OutputStream:
    def write(byte: Int): Unit = ()
    override def write(array: scala.Array[Byte] | Null): Unit = ()
    override def write(array: scala.Array[Byte] | Null, offset: Int, length: Int): Unit = ()
    override def close(): Unit = ()

  lazy val MutePrintStream = ji.PrintStream(MuteOutputStream)

  // What a block printed through the JVM's own streams while they were captured, beside the
  // block's result. Both are decoded as UTF-8, the encoding the capturing streams wrote.
  case class Capture[result](result: result, out: Text, err: Text) derives Discernible

  // A diversion is the thread's, not the JVM's. The first one installs one dispatcher on each
  // of `System.out` and `System.err`, kept for the life of the JVM, through which every write
  // reaches the stream the writing thread is diverted to, or the original where it is not. A
  // thread started under a diversion starts diverted the same way (the binding is inheritable),
  // and parasite carries the diversion of the thread that spawns a task to whichever thread
  // runs it, so a diversion follows the hierarchy of structured concurrency, not the accident
  // of which thread a task lands on: a host may divert around several guests at once and their
  // output never crosses. Scala's own `println` is thread-local already (`Console.withOut`),
  // and `divert` binds it for the block as well;
  // this covers Java prints and anything else that writes to the `System` streams. Nothing
  // reaches a diversion through `stdios.fileDescriptorStdio`, which names the process's own
  // descriptors directly.
  private val diversions: InheritableThreadLocal[Stdio | Null] = InheritableThreadLocal()

  // One of a process's two output streams, `Out` or `Err`: each names its stream of a `Stdio`,
  // and can be diverted, for the length of a block, to the other's.
  trait Channel:
    private[turbulence] def stream(stdio: Stdio): ji.PrintStream

    // What this stream of a `Stdio` can render.
    private[turbulence] def termcap(stdio: Stdio): Termcap

    // The `Stdio` whose stream of this name is `target`'s stream of `stdio`, rendered for
    // where that goes.
    private[turbulence] def diverted(stdio: Stdio, target: Channel): Stdio

    // Sends what `block` writes to this stream to `target`'s instead, on this thread and the
    // threads it starts, so that `Err.divert(Out)` gives the two streams interleaved in one, in
    // the order they were written. It composes with a capture around it, whose `out` is then
    // that one text: `Stdio.capture(Err.divert(Out)(block))`.
    def divert[result](target: Channel)(block: => result): result =
      Stdio.divert(diverted(Stdio.current(), target))(block)

  // What this thread's `System` writes reach now: the stdio it is diverted to, or the streams
  // which were in place when the dispatchers were installed.
  private def current(): Stdio =
    install()

    diversions.get match
      case stdio: Stdio => stdio
      case null         => original.get.nn

  // Set under `install`'s lock, before any diversion is set.
  private val original: java.util.concurrent.atomic.AtomicReference[Stdio | Null] =
    java.util.concurrent.atomic.AtomicReference(null)

  private val mutex: Mutex = Mutex()

  private class Dispatcher(select: Stdio -> ji.PrintStream, original: ji.PrintStream)
  extends ji.OutputStream:
    private def target: ji.PrintStream = diversions.get match
      case null         => original
      case stdio: Stdio => select(stdio)

    def write(byte: Int): Unit = target.write(byte)

    override def write(bytes: scala.Array[Byte] | Null, offset: Int, length: Int): Unit =
      target.write(bytes, offset, length)

    override def flush(): Unit = target.flush()

  private class Dispatching(dispatcher: Dispatcher)
  extends ji.PrintStream(dispatcher, true, "UTF-8")

  // Installed afresh whenever the stream in place is not a dispatcher: anything else that sets
  // `System.out` — a host's own capture, say, which restores what it found when it is done —
  // would otherwise leave every later diversion writing to a dispatcher no longer attached.
  private def install(): Unit = mutex:
    val out0: ji.PrintStream = System.out.nn
    val err0: ji.PrintStream = System.err.nn

    out0 match
      case _: Dispatching => ()
      case out            => System.setOut(Dispatching(Dispatcher(_.out, out)))

    err0 match
      case _: Dispatching => ()
      case err            => System.setErr(Dispatching(Dispatcher(_.err, err)))

    // The undiverted streams, for `Channel#divert`: those the dispatchers fall back to. A
    // stream which was already a dispatcher keeps the original recorded when it was installed.
    val base: Stdio | Null = original.get

    val out1: ji.PrintStream = out0 match
      case _: Dispatching => if base == null then out0 else base.out
      case out            => out

    val err1: ji.PrintStream = err0 match
      case _: Dispatching => if base == null then err0 else base.err
      case err            => err

    original.set(Stdio(out1, err1, System.in, termcapDefinitions.basicTermcap))

  // The stdio this thread's `System` writes are diverted to, if any: what a task carries to
  // the thread it runs on.
  def diverted: Optional[Stdio] = Optional(diversions.get)

  def divert[result](stdio: Stdio)(block: => result): result =
    install()
    val previous: Stdio | Null = diversions.get
    diversions.set(stdio)

    // Scala's `Console` is bound for the block too, so that its `println` goes where the
    // `System` streams' writes do: it holds streams of its own, read from `System` when it was
    // first loaded, which the dispatchers do not reach if that was before they were installed.
    try scala.Console.withOut(stdio.out)(scala.Console.withErr(stdio.err)(block)) finally
      // A guest's streams need not auto-flush; what it printed last must not stay buffered.
      stdio.out.flush()
      stdio.err.flush()
      if previous == null then diversions.remove() else diversions.set(previous)

  def capture[result](block: => result): Capture[result] =
    val out: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
    val err: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()

    val stdio: Stdio =
      Stdio
        ( ji.PrintStream(out, true, "UTF-8"),
          ji.PrintStream(err, true, "UTF-8"),
          null,
          termcapDefinitions.basicTermcap )

    val result: result = divert(stdio)(block)
    Capture(result, String(out.toByteArray.nn, "UTF-8").tt, String(err.toByteArray.nn, "UTF-8").tt)

  object MuteInputStream extends ji.InputStream:
    def read(): Int = -1
    override def read(array: scala.Array[Byte] | Null): Int = 0
    override def read(array: scala.Array[Byte] | Null, offset: Int, length: Int): Int = 0
    override def reset(): Unit = ()
    override def close(): Unit = ()
    override def available(): Int = 0

// Not a capability trait: `Stdio` is mixed into exclusive types (`ultimatum.Tui.Extent`,
// `exoskeleton.Invocation`) as an interface, and a standard-streams value built from the JVM's
// own, thread-safe streams captures nothing, so it is a plain value; one that retains something
// (a terminal, a flow) says so with `Stdio^{…}`.
trait Stdio:
  val termcap: Termcap

  // What standard error can render. The two streams of one process need not end at the same
  // place: with standard output on a terminal and standard error in a file, or the reverse,
  // each is styled, wrapped and coloured for where it goes. It is standard output's unless a
  // `Stdio` says otherwise.
  def errTermcap: Termcap = termcap

  val out: ji.PrintStream
  val err: ji.PrintStream
  val in: ji.InputStream

  protected[turbulence] lazy val reader: ji.Reader = ji.InputStreamReader(in)

  // Held for the length of one `readLine`, so that two readers each get whole lines.
  private lazy val lines: Mutex = Mutex()

  // Whether a character is already readable without blocking. This consults
  // the same reader that character-level input streams from, so characters
  // buffered inside its decoder count — an `available()` check on the raw
  // `InputStream` would miss them.
  def ready(): Boolean = reader.ready()

  // Read one character from the shared reader (`-1` at end of input) — the
  // companion to `ready()`, for character-at-a-time consumers (a terminal).
  def readChar(): Int = reader.read()

  // Read one line from the shared reader, without the line break which ends it, or `Unset`
  // at the end of input. It reads no further than that line break, so whatever follows is
  // still there for the next read, of a line or of a character; a `BufferedReader` made for
  // the purpose would take more than the line from `in`, and lose it. A carriage return
  // before the line feed is not part of the line. Input which is closed during the read has
  // ended: the line read so far is returned, as it is when the input ends without a line break.
  def readLine(): Optional[Text] =
    val line = java.lang.StringBuilder()

    def next(): Int = try reader.read() catch case _: ji.IOException => -1

    def recur(): Optional[Text] = next() match
      case -1 =>
        if line.length == 0 then Unset else line.substring(0).nn.tt

      case '\n' =>
        val length = line.length
        if length > 0 && line.charAt(length - 1) == '\r' then line.setLength(length - 1)
        line.substring(0).nn.tt

      case char =>
        line.append(char.toChar)
        recur()

    lines(recur())

  // `PrintStream.write` reads the array it is handed, which its signature cannot say.
  def write(bytes: Data): Unit = out.write(Array.unsafeJvm(bytes), 0, bytes.length)
  def print(text: Text): Unit = out.print(text.s)
  def writeErr(bytes: Data): Unit = err.write(Array.unsafeJvm(bytes), 0, bytes.length)
  def printErr(text: Text): Unit = err.print(text.s)
  def read(array: scala.Array[Byte]): Int = in.read(array, 0, array.length)
  def read(array: scala.Array[Char]): Int = reader.read(array, 0, array.length)
  // Whether these are the JVM's own streams: the same objects, not streams equal to them.
  def platform: Boolean =
    Universal.eq(System.out, out) && Universal.eq(System.in, in) && Universal.eq(System.err, err)
