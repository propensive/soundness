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
package yossarian

import scala.math
import scala.reflect.*

import anticipation.*
import denominative.*
import gossamer.*
import rudiments.*
import spectacular.*
import vacuous.*

object internal:
  opaque type Style = Long

  object Screen:
    def apply[styling: ClassTag](width: Int, height: Int, blank: styling): Screen[styling]^ =
      val graphemes: scala.Array[Grapheme]^ =
        scala.Array.fill[Grapheme](width*height)(Grapheme(" "))

      val styles: scala.Array[styling]^ = scala.Array.fill[styling](width*height)(blank)
      val links: scala.Array[Text]^ = scala.Array.fill[Text](width*height)(t"")
      new Screen(width, blank, styles, graphemes, links)

    // The terminal-emulator buffer: cells are `yossarian.Style` blanked to the
    // default style.
    def apply(width: Int, height: Int): Screen[Style]^ = apply(width, height, Style())

  // A cell-aligned screen buffer. Each cell holds one grapheme cluster (per
  // UAX #29) — an ASCII character, an East-Asian-Wide CJK glyph, an emoji, or
  // a base + combining marks. Wide graphemes occupy two adjacent cells: the
  // leading cell holds the grapheme; the trailing cell holds an empty
  // Grapheme("") sentinel, distinguishable via isWideTrailing. The per-cell style
  // type is generic, so the same buffer backs both yossarian's terminal emulator
  // (`Screen[Style]`) and a TUI surface (`Screen[escapade.StyleWord]`); `blank` is
  // the style a vacated cell takes.
  //
  // A mutable class which owns its three buffers: `set` and `scroll` are `update` methods,
  // so they need the exclusive reference `Screen[styling]^`, and no two screens share a
  // buffer. A screen which is to be kept as a value — a `Pty`'s, or a snapshot of what was
  // last drawn — is frozen, as `Screen[styling]^{}`, and can then only be read.
  class Screen[styling]
    ( val width:                  Int,
      blank:                      styling,
      private val styleBuffer:    scala.Array[styling]^,
      private val graphemeBuffer: scala.Array[Grapheme]^,
      private val linkBuffer:     scala.Array[Text]^ )
  extends scala.caps.Mutable:

    def capacity: Int = graphemeBuffer.length
    def height: Int = capacity/width
    def offset(x: Ordinal, y: Ordinal): Int = y.n0*width + x.n0
    def style(x: Ordinal, y: Ordinal): styling = styleBuffer(offset(x, y))
    def link(x: Ordinal, y: Ordinal): Text = linkBuffer(offset(x, y))

    // The grapheme stored at this cell. An empty Grapheme("") value marks the
    // trailing half of a wide character whose leading cell is at column x-1.
    def grapheme(x: Ordinal, y: Ordinal): Grapheme = graphemeBuffer(offset(x, y))

    // First Char of the cell's grapheme, or ' ' for trailing-half cells.
    // Convenience accessor for narrow-ASCII assertions.
    def char(x: Ordinal, y: Ordinal): Char =
      graphemeBuffer(offset(x, y)).text.head.or(' ')

    // True if this cell is the trailing half of a wide grapheme stored in the
    // cell to the left.
    def isWideTrailing(x: Ordinal, y: Ordinal): Boolean =
      graphemeBuffer(offset(x, y)).text.nil

    // The whole screen as a single row, in a screen of its own.
    def line: Screen[styling]^ =
      new Screen
        ( capacity, blank, styleBuffer.clone(), graphemeBuffer.clone(), linkBuffer.clone() )

    def render: Text = rendered(width)

    // The graphemes in rows of `columns` cells, the rows separated by newlines.
    private def rendered(columns: Int): Text =
      val rows = capacity/columns
      val sb = TextBuilder()
      var y = 0

      while y < rows do
        var x = 0

        while x < columns do
          val s = graphemeBuffer(y*columns + x).text.s
          if s.nonEmpty then sb.append(s.tt)
          x += 1

        if y < rows - 1 then sb.append('\n')
        y += 1

      sb()

    // The cells which first show `text`, as a frozen screen of one row.
    def find(text: Text): Optional[Screen[styling]^{}] =
      rendered(capacity).offsetOf(text).let: ordinal =>
        val index = ordinal.n0

        val found: Screen[styling]^ =
          new Screen
            ( text.length, blank, styleBuffer.slice(index, index + text.length),
              graphemeBuffer.slice(index, index + text.length),
              linkBuffer.slice(index, index + text.length) )

        scala.caps.freeze(found)

    def styles: Array[styling]^{} = Array.unsafeFrozen(styleBuffer.clone())

    update def scroll(n: Int): Unit = scroll(n, 0, height - 1)

    update def scroll(n: Int, top: Int, bottom: Int): Unit =
      val regionRows = bottom - top + 1
      val absN = math.abs(n).min(regionRows)
      val offset = width*absN
      val length = width*(regionRows - absN)
      val regionStart = top*width

      val source = if n < 0 then regionStart else regionStart + offset
      val destination = if n < 0 then regionStart + offset else regionStart

      System.arraycopy(styleBuffer, source, styleBuffer, destination, length)
      System.arraycopy(graphemeBuffer, source, graphemeBuffer, destination, length)
      System.arraycopy(linkBuffer, source, linkBuffer, destination, length)

      val fillStart = if n < 0 then regionStart else regionStart + length

      var i = 0

      while i < offset do
        styleBuffer(fillStart + i) = blank
        graphemeBuffer(fillStart + i) = Grapheme(" ")
        linkBuffer(fillStart + i) = t""
        i += 1

    update def set(x: Ordinal, y: Ordinal, grapheme: Grapheme, style: styling, link: Text)
    :   Unit =

      styleBuffer(offset(x, y)) = style
      graphemeBuffer(offset(x, y)) = grapheme
      linkBuffer(offset(x, y)) = link

    update def set(cursor: Ordinal, grapheme: Grapheme, style: styling, link: Text): Unit =
      styleBuffer(cursor.n0) = style
      graphemeBuffer(cursor.n0) = grapheme
      linkBuffer(cursor.n0) = link

    // A screen of its own with the same cells, which the caller may write.
    def copy(): Screen[styling]^ =
      new Screen(width, blank, styleBuffer.clone(), graphemeBuffer.clone(), linkBuffer.clone())

  extension (style: Style)
    def bold: Boolean = Style.Bit.Bold(style)

    def italic: Boolean = Style.Bit.Italic(style)
    def blink: Boolean = Style.Bit.Blink(style)
    def faint: Boolean = Style.Bit.Faint(style)
    def conceal: Boolean = Style.Bit.Conceal(style)
    def strike: Boolean = Style.Bit.Strike(style)
    def underline: Boolean = Style.Bit.Underline(style)
    def reverse: Boolean = Style.Bit.Reverse(style)
    def foreground: Chroma = Style.Foreground(style)
    def background: Chroma = Style.Background(style)

    // Whether the colour is the terminal's own default rather than one the output set: the
    // chroma is then only what this terminal shows for it, and a renderer may use its own.
    def defaultForeground: Boolean = Style.Bit.DefaultForeground(style)
    def defaultBackground: Boolean = Style.Bit.DefaultBackground(style)

  object Style:
    // White on black, both marked as the defaults.
    def apply(): Style =
      val colored: Style = Background(Foreground(0L) = Chroma(255, 255, 255)) = Chroma(0, 0, 0)
      Bit.DefaultBackground(Bit.DefaultForeground(colored) = true) = true

    class Bits(offset: Int, mask: Long):
      def apply(style: Style): Chroma = Chroma(((style >>> offset) & 0xffffff).toInt)

      def update(style: Style, color: Chroma): Style =
        (color.underlying.toLong << offset) + (style & mask)

    val Foreground = Bits(40, 0x000000ffffffffffL)
    val Background = Bits(16, 0xffffff000000ffffL)

    // An explicit instance to avoid deriving `Inspectable[Chroma]`, whose derived anon class the
    // Scala.js pipeline rejects (the `text` parameter acquires a fresh capture var, unlike the JVM
    // pipeline). Hand-written SAMs like this one are unaffected. (Compiler divergence; see #1520.)
    given chromaInspectable: Chroma is Inspectable = _.underlying.inspect

    given inspectable: Style is Inspectable = style =>
      Map
        ( t"Bo" -> Bit.Bold(style),
          t"F"  -> Bit.Faint(style),
          t"I"  -> Bit.Italic(style),
          t"S"  -> Bit.Strike(style),
          t"Bl" -> Bit.Blink(style),
          t"U"  -> Bit.Underline(style),
          t"C"  -> Bit.Conceal(style),
          t"R"  -> Bit.Reverse(style),
          t"DF" -> Bit.DefaultForeground(style),
          t"DB" -> Bit.DefaultBackground(style) )

      .   remap: (key, value) => if value then key else t"!$key"
      .   join(t"[", t" ", t" ${Foreground(style).inspect} ${Background(style).inspect}]")

    enum Bit:
      case Bold, Faint, Italic, Strike, Blink, Underline, Conceal, Reverse

      // Set while the colour is the terminal's default (SGR 39 and 49, and at a reset), and
      // cleared by any colour the output sets.
      case DefaultForeground, DefaultBackground

      def bit: Int = 15 - ordinal
      def apply(style: Style): Boolean = ((style >>> bit) & 1L) == 1L

      def update(style: Style, boolean: Boolean): Style =
        if boolean then (style | (1L << bit)) else (style & ~(1L << bit))
