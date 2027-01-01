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

import anticipation.*
import denominative.*
import escapade.*
import gossamer.*
import turbulence.*

object Board:
  // The default surface for a terminal is an inline one: widgets summoned with a
  // `Terminal` in scope render in place at the cursor. A panel supplies its own
  // `Extent` (a `Board`) in a nearer scope, which shadows this default.
  given inlineBoard: (terminal: profanity.Terminal) => (Board^) = Inline(terminal)

  object Terminal:
    def apply(width: Int, height: Int)(using Stdio): Terminal^ =
      new Terminal(() => width, () => height)

    // Build a surface covering the whole terminal, reading its size live (so a
    // resize is reflected the next time the layout is solved) and writing through
    // its `Stdio`. The size thunks read the terminal's `metrics` and not the terminal, so
    // the canvas is a fresh exclusive capability which holds nothing of it: the terminal
    // is left to whoever drains its events while the canvas is drawn.
    def apply(terminal: profanity.Terminal): Terminal^ =
      val metrics = terminal.metrics
      new Terminal(() => metrics.knownColumns, () => metrics.knownRows)(using terminal.stdio)

  // A `Board` over a real terminal: every positioning operation maps to an
  // escapade `csi` sequence, written through the in-scope `Stdio`. It keeps no
  // cursor of its own — `put` lets the terminal advance the hardware cursor
  // naturally, while `move`/`showCaret` set absolute positions. `width`/`height`
  // are read on demand, so a terminal-backed canvas tracks the live size. The size thunks may
  // capture only read-only capabilities: `width`/`height` are read-only methods of a stateful
  // board, which may not reach an exclusive capability.
  class Terminal(widthFn: () ->{scala.caps.any.rd} Int, heightFn: () ->{scala.caps.any.rd} Int)
    ( using Stdio )
  extends Board:
    def width: Int = widthFn()
    def height: Int = heightFn()

    // `csi.cup` takes a 1-based (row, column); our coordinates are 0-based
    // `Ordinal`s, so `.n1` converts each.
    update def move(column: Ordinal, row: Ordinal): Unit = Out.print(csi.cup(row.n1, column.n1))

    update def put(text: Text): Unit = Out.print(text)
    update def put(text: Teletype): Unit = Out.print(text)
    update def clear(): Unit = Out.print(csi.ed(2))
    update def clearLine(): Unit = Out.print(csi.el(0))
    update def cursor(visible: Boolean): Unit = Out.print(csi.dectcem(visible))
    update def showCaret(column: Ordinal, row: Ordinal): Unit = move(column, row)
    update def flush(): Unit = ()

  object Inline:
    def apply(terminal: profanity.Terminal): Inline^ =
      new Inline(terminal.knownColumns, terminal.knownRows)(using terminal.stdio)

  // A `Board` that renders a widget "inline" at the terminal's current cursor
  // position, using relative cursor motion. Local coordinates are interpreted
  // relative to the line where rendering began (local row 0) and absolute column 0,
  // so a standalone widget redraws in place — exactly as profanity's widgets did
  // with hand-written escape codes — while being driven through the same move/put
  // `Board` API as a panel's `Extent`. The surface tracks its own cursor so that
  // each `move` can be expressed as relative vertical motion plus an absolute
  // column, which is what keeps the widget anchored to the prompt rather than the
  // top-left of the screen.
  class Inline(val width: Int, val height: Int)(using Stdio) extends Board:
    private var row: Int = 0
    private var column: Int = 0

    update def move(column2: Ordinal, row2: Ordinal): Unit =
      val targetRow = row2.n0
      val targetColumn = column2.n0

      if targetRow < row then Out.print(csi.cuu(row - targetRow))
      else if targetRow > row then Out.print(csi.cud(targetRow - row))

      Out.print(csi.cha(targetColumn + 1))
      row = targetRow
      column = targetColumn

    update def put(text: Text): Unit =
      val string = text
      var i = 0

      while i < string.length do
        val char = Primitive.charAt(string, i)

        if char == '\n' then
          Out.print("\r\n")
          row += 1
          column = 0
        else
          Out.print(t"$char")
          column += 1

          if column >= width then
            column = 0
            row += 1

        i += 1

    update def put(text: Teletype): Unit = put(text.plain)
    update def clear(): Unit = Out.print(csi.ed(0))
    update def clearLine(): Unit = Out.print(csi.el(0))
    update def cursor(visible: Boolean): Unit = Out.print(csi.dectcem(visible))
    update def showCaret(column2: Ordinal, row2: Ordinal): Unit = move(column2, row2)
    update def flush(): Unit = ()

// The single abstraction every renderer draws through. All positioning happens
// by calling `move` (never by printing escape codes inline), so the same widget
// code can target the real terminal or a clipped sub-rectangle (an `Extent`)
// without change. Coordinates are surface-local, top-origin `Ordinal`s: `column`
// is the horizontal cell (x) and `row` the vertical cell (y), both zero-based.
// A board is a stateful exclusive capability: drawing mutates it, so every drawing operation
// is an `update` method, callable only through an exclusive reference (`Board^`), and an
// implementation's own state needs no `untrackedCaptures`. `Stateful` rather than `Mutable`
// because a board captures its terminal or `Stdio`, which `Mutable` would not allow.
trait Board extends scala.caps.ExclusiveCapability, scala.caps.Stateful:
  def width: Int
  def height: Int

  // Position the cursor at a surface-local cell.
  update def move(column: Ordinal, row: Ordinal): Unit

  // Write at the current cursor, advancing it.
  update def put(text: Text): Unit
  update def put(text: Teletype): Unit

  // Erase the whole surface, or the current row from the cursor onwards.
  update def clear(): Unit
  update def clearLine(): Unit

  // Show or hide the hardware cursor.
  update def cursor(visible: Boolean): Unit

  // Leave the visible caret at a surface-local cell (after a frame is drawn).
  update def showCaret(column: Ordinal, row: Ordinal): Unit

  // Commit a frame; a no-op on an unbuffered surface.
  update def flush(): Unit
