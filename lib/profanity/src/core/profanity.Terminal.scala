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
package profanity

import scala.caps

import ambience.*
import anticipation.*
import clavichord.Keypress
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import iridescence.*
import parasite.*
import rudiments.*
import spectacular.*
import turbulence.*
import vacuous.*
import zephyrine.*

object Terminal:
  // The escape sequence to query the terminal size; also used by `terminalSize`
  // (in `terminalFeatures`) and by the `Winch` (resize) signal handler below.
  def reportSize: Text = t"\e7\e[4095C\e[4095B\e[6n\e8"

  // The anchor query a resize sends BEFORE the size probe: a bare DSR, answered with
  // the cursor's position — which, after a reflow, is where the terminal moved the
  // cursor an inline renderer had parked on a known cell. It must precede
  // `reportSize`, whose corner-jam moves the cursor (its DECSC/DECRC bracket cannot
  // be trusted to survive a reflow), and both go out in one write. The two replies
  // are byte-identical in form; the `Report` expectation queue tells them apart by
  // arrival order.
  def anchorQuery: Text = t"\e[6n"

  // What the next cursor-position report answers: the resize trap queues an `Anchor`
  // then a `Size` per WINCH; the pump pops one per report. An empty queue means the
  // report answers a bare size probe (session start, `terminalSizeFeature`), which
  // queues no expectations.
  private[profanity] enum Report derives Discernible:
    case Anchor, Size

  // In the companion (not the class) so the pure pump-daemon body can call it without
  // charging `Terminal.this`.
  private[profanity] def dark(red: Int, green: Int, blue: Int): Boolean =
    (0.299*red + 0.587*green + 0.114*blue) < 32768

  // The terminal's size and brightness as they are now. The resize trap writes them on the
  // signal thread and the pump daemon as replies decode, while a session reads them from its
  // own: they are shared between threads, so each is an atomic cell, and the holder is a pure
  // value which a termcap, a board or a daemon may keep without keeping the terminal.
  final class Metrics private[profanity] ():
    private val rows0: java.util.concurrent.atomic.AtomicInteger =
      java.util.concurrent.atomic.AtomicInteger(-1)

    private val columns0: java.util.concurrent.atomic.AtomicInteger =
      java.util.concurrent.atomic.AtomicInteger(-1)

    private val mode0: java.util.concurrent.atomic.AtomicInteger =
      java.util.concurrent.atomic.AtomicInteger(-1)

    def rows: Optional[Int] =
      val value = rows0.get
      if value < 0 then Unset else value

    def columns: Optional[Int] =
      val value = columns0.get
      if value < 0 then Unset else value

    def mode: Optional[Brightness] =
      val ordinal = mode0.get
      if ordinal < 0 then Unset else Brightness.fromOrdinal(ordinal)

    private[profanity] def rows_=(value: Optional[Int]): Unit = rows0.set(value.or(-1))
    private[profanity] def columns_=(value: Optional[Int]): Unit = columns0.set(value.or(-1))

    private[profanity] def mode_=(value: Optional[Brightness]): Unit =
      mode0.set(value.let(_.ordinal).or(-1))

    // The size to draw at when none is known yet (no `LINES`/`COLUMNS` in the environment and
    // no size-probe reply): the classic 80×24. Conservative on purpose — drawing too few rows
    // is benign, while assuming a taller terminal than real scatters absolutely-addressed
    // output off-screen and into clamped garbage.
    def knownColumns: Int = columns.or(80)
    def knownRows: Int = rows.or(24)

    // Outstanding cursor-position-report expectations: appended by the resize trap
    // (signal thread), consumed by the pump daemon — hence a concurrent queue.
    private[profanity] val reports: java.util.concurrent.ConcurrentLinkedQueue[Report] =
      java.util.concurrent.ConcurrentLinkedQueue()

  // TerminalError → Terminal.Error
  case class Error()(using Diagnostics)
  extends fulminate.Error(95, 2, 0)(m"STDIN is not attached to a TTY")

  // TerminalFeature → Terminal.Feature
  // A terminal mode that can be turned on and off with a pair of escape sequences —
  // for example bracketed paste, mouse tracking, the alternative screen buffer, or
  // the kitty keyboard protocol. Instances are summoned collectively (as an
  // `Every[Terminal.Feature]`) and applied for the duration of an `interactive`
  // session; a feature can also be applied around a block in isolation with `apply`.
  // One-shot queries (a background-colour or size report) are modelled with an empty
  // `disable` sequence.
  case class Feature(enable: Text, disable: Text):
    // Emits the turn-on sequence, runs `body`, and always emits the turn-off sequence
    // afterwards. The sequences go to a `Stdio`, which inside a terminal session is the
    // terminal's (`terminalStdio`); the terminal itself is not taken, since the body is
    // what uses it, and uses it exclusively.
    def apply[result](body: => result)(using stdio: Stdio): result =
      Out.print(enable)
      try body finally Out.print(disable)

  // TerminalInfo → Terminal.Info
  enum Info:
    case WindowSize(rows: Int, columns: Int)
    case BgColor(red: Int, green: Int, blue: Int)
    case LoseFocus
    case GainFocus
    case Paste(text: Text)

    // Where the terminal reported the cursor, in 1-based screen coordinates: the reply
    // to the anchor query a resize sends before its size probe (classified by arrival
    // order in the pump), or to a DECXCPR (`?`-prefixed) report, should a terminal
    // volunteer one. A reflowing terminal keeps the cursor attached to the logical cell
    // it was on, so after a resize this reveals where that cell landed — the datum an
    // inline renderer needs to find its block again.
    case CursorPosition(row: Int, column: Int)

    // A synthetic event an application can put onto the terminal's event spool to
    // wake the event loop and request a repaint — e.g. after a background task has
    // changed the layout.
    case Redraw

  // TerminalEvent → Terminal.Event
  // A union rather than a sealed trait: `Keypress` lives in `clavichord`, so that a browser driver
  // can name a keypress without depending on a terminal library, and a type in another module
  // cannot extend a sealed one here. Matching is unaffected — the union of enums is still checked
  // for exhaustivity.
  type Event = Keypress | Info | Interrupt | WindowsSignal

// A `Terminal` is a *capability*: it holds the live raw-mode tty session — the `Monitor` and
// `Probate` of its input-pump daemon, the event spool, and mutable size/brightness state —
// whose lifetime is the `interactive` block that introduces it (raw mode and stdin are torn
// down in its `finally`). `Exclusive` because a tty session has a single owner; nothing may
// retain it past the teardown.
case class Terminal()
  ( using console: Console, monitor: Monitor, probate: Probate, environment: Environment )
extends Interactivity[Terminal.Event], caps.ExclusiveCapability, caps.Stateful:

  export console.stdio.{in, out, err}

  // ESC disambiguation consults the live reader — buffered input decides
  // instantly and only a quiet line waits briefly (see `Keyboard.Lookahead`)
  // — so the keyboard no longer runs `async` and retains no monitor.
  val keyboard: Keyboard.Standard =
    Keyboard.Standard()(using Keyboard.Lookahead.tty(console.stdio))

  // The live size and brightness, which are the terminal's but are not the terminal: what
  // only needs to know how large the terminal is keeps these, and leaves the terminal itself
  // to whoever drains its events.
  val metrics: Terminal.Metrics = new Terminal.Metrics()

  metrics.mode = safely:
    def hex(text: Text): Int = Integer.parseInt(text.s, 16)

    Environment.terminalBg.cut(t"/") match
      case red :: green :: blue :: Nil =>
        if Terminal.dark(hex(red), hex(green), hex(blue)) then Brightness.Dark else Brightness.Light

      case _ =>
        abort(Environment.Error(t"TERMINAL_BG"))

  // The size the termcap carries, when it carries one — a daemon invocation's termcap is fed
  // by the launcher, which measured the client's terminal — and otherwise whatever `LINES` and
  // `COLUMNS` say.
  metrics.rows =
    if console.stdio.termcap.height != Int.MaxValue then console.stdio.termcap.height
    else safely(Environment.lines.as[Int])

  metrics.columns =
    if console.stdio.termcap.width != Int.MaxValue then console.stdio.termcap.width
    else safely(Environment.columns.as[Int])

  def mode: Optional[Brightness] = metrics.mode
  update def mode_=(value: Optional[Brightness]): Unit = metrics.mode = value
  def rows: Optional[Int] = metrics.rows
  update def rows_=(value: Optional[Int]): Unit = metrics.rows = value
  def columns: Optional[Int] = metrics.columns
  update def columns_=(value: Optional[Int]): Unit = metrics.columns = value

  def knownColumns: Int = metrics.knownColumns
  def knownRows: Int = metrics.knownRows

  // `width` reads the live column count from the `Metrics` (bound to a block local, not read
  // through `this`), so the termcap — and the stdio built on it — stay pure, as `Stdio`'s
  // `termcap` member requires.
  val cap: Termcap =
    val metrics0 = metrics

    new Termcap:
      def ansi: Boolean = true
      def color: ColorDepth = ColorDepth.TrueColor
      override def width: Int = metrics0.knownColumns

  given stdio: Stdio = new Stdio:
    val termcap = cap
    override def errTermcap: Termcap = console.stdio.errTermcap
    val out = console.stdio.out
    val err = console.stdio.err
    val in = console.stdio.in

  val events: Relay[Terminal.Event] = Relay()

  // The one drain of the event queue, batching queued events into windows across the producer
  // boundary. A relay's stream is single-owner and is made once, so the terminal holds it, and
  // every call hands on the same iterator, as `Interactivity` says: the events are the
  // terminal's, and what reads them cannot outlive it or be shared apart from it.
  private val drain: Iterator[Terminal.Event]^ = events.stream.records

  update def eventIterator(): Iterator[Terminal.Event]^{this} = drain

  // The terminal's two handlers of signals. A change in the window's size is the terminal's
  // own, and it traps it. Any other signal is the program's first: a trap which was set
  // before the session, to end the program on an interrupt, still runs while the session is
  // open, and the terminal makes an event only of a signal which no trap decided, so that a
  // program with no trap of its own reads the interrupt as one of its events. Both are taken
  // back when the session ends (`untrap`).
  //
  // The handlers are bound over block locals (not fields) so they stay pure: `Console.trap`
  // takes a pure `PartialFunction`, and a reference to `out` or `events` through `this`
  // would charge the closure with the terminal capability.
  private val traps
  :   (PartialFunction[Signal, Signal.Response], PartialFunction[Signal, Signal.Response]) =

    val out0 = console.stdio.out
    val events0 = events
    val metrics0 = metrics
    val reports0 = metrics.reports

    val resized: PartialFunction[Signal, Signal.Response] =
      // A resize, or a resumption after a stop during which the window may have been
      // resized. The anchor query goes FIRST — the cursor still sits wherever the last
      // present parked it, and a size probe's corner-jam would move it. The expectations
      // are queued before the write, so a reply can never arrive to find them missing;
      // appends preserve arrival-order pairing across a burst.
      case Signal(interrupt@(Interrupt.Winch | Interrupt.Cont), columns, rows, _) =>
        reports0.add(Terminal.Report.Anchor)

        columns.let { columns => rows.let { rows => (columns, rows) } } match
          // The signal carries the terminal's size — a launcher measured it with an ioctl —
          // so no probe is needed: the size is recorded and announced directly, and only the
          // anchor query is sent.
          case (columns: Int, rows: Int) =>
            out0.print(Terminal.anchorQuery)
            metrics0.columns = columns
            metrics0.rows = rows
            events0.put(interrupt)
            events0.put(Terminal.Info.WindowSize(rows, columns))

          // No size on the signal: a process raised it on itself, or the terminal's size is
          // unknown to the launcher. The escape-sequence probe remains as the fallback.
          case _ =>
            reports0.add(Terminal.Report.Size)
            out0.print(t"${Terminal.anchorQuery}${Terminal.reportSize}")
            events0.put(interrupt)

        Signal.Response.Accept

    val unclaimed: PartialFunction[Signal, Signal.Response] =
      case Signal(interrupt, _, _, _) =>
        events0.put(interrupt)
        Signal.Response.Accept

    console.trap(resized)
    console.fallback(unclaimed)
    (resized, unclaimed)

  // The session is over: the terminal's handlers are no longer asked about any signal.
  private[profanity] def untrap(): Unit =
    console.untrap(traps(0))
    console.untrap(traps(1))

  // The keyboard pump runs as a daemon under a trap: if reading or decoding stdin fails,
  // the event spool is stopped so the session consuming `events.stream` sees the input end
  // and can exit cleanly, rather than blocking forever on a pump that has silently died.
  //
  // A daemon body must be a pure context function, so everything it needs is bound to
  // block locals first: the `Metrics` and `Spool` cross directly, the
  // capability-typed keyboard crosses as an `AnyRef` rim (the `AnyRef`-rim recipe), and the
  // stdin stream is a `Chain`, which is not capture-tracked, so it crosses as a plain
  // value.
  val pumpInput: Daemon^{monitor} =
    val keyboard0: AnyRef = keyboard
    val events0 = events
    val metrics0 = metrics
    // The terminal reads chars one at a time from the same stdio reader the
    // `Lookahead` consults (the former element-typed `Streamable by Char`
    // instance, now private to its one user).
    val chars: Chain[Char] =
      def recur(): Chain[Char] = console.stdio.readChar() match
        case -1  => Chain()
        case int => int.toChar #:: recur()

      Chain.defer(recur())

    contain:
      case _ => events0.stop(); Remedy.Accept

    . protect:
        daemon:
          // The teardown in `interactive` closes stdin under the pump. A stream which ends
          // its blocked read on the close, as an Ethereal invocation's does, gives the end
          // of input; the platform's surfaces as an `IOException`, which is the normal end
          // of the session's input, not a failure — so it must not escalate (a plain
          // `Throwable` bypasses the containment, which traps only typed `Error`s, and
          // would reach the uncaught handler and print a stack trace over the restored
          // terminal). The spool is stopped however the pump ends — exception, stdin EOF or
          // decode error — so the session consuming the events always sees the input end.
          try
            Universal.cast[Keyboard.Standard](keyboard0).process(chars).each:
              case resize@Terminal.Info.WindowSize(rows2, columns2) =>
                // An anchor query and a size probe elicit byte-identical replies,
                // which the decoder always parses as `WindowSize`; the expectation
                // queue written by the resize trap tells them apart by arrival
                // order. An anchor reply never touches the metrics — its
                // coordinates are a cursor cell, not a terminal size.
                if metrics0.reports.poll() == Terminal.Report.Anchor
                then events0.put(Terminal.Info.CursorPosition(rows2, columns2))
                else
                  metrics0.rows = rows2
                  metrics0.columns = columns2
                  events0.put(resize)

              case position@Terminal.Info.CursorPosition(_, _) =>
                // The unambiguous `?`-form report, should a terminal volunteer it
                // for a plain query: consume the outstanding anchor expectation so
                // the size reply that follows stays correctly classified.
                if metrics0.reports.peek() == Terminal.Report.Anchor then metrics0.reports.poll()
                events0.put(position)

              case bgColor@Terminal.Info.BgColor(red, green, blue) =>
                metrics0.mode =
                  if Terminal.dark(red, green, blue) then Brightness.Dark else Brightness.Light

                events0.put(bgColor)

              case other =>
                events0.put(other)
          catch case _: java.io.IOException => ()
          finally events0.stop()
