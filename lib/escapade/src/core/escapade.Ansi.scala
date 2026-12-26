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
package escapade

import scala.collection.mutable as scm
import scala.compiletime
import scala.language.experimental.pureFunctions

import anticipation.*
import beneficence.*
import contextual.*
import contingency.*
import denominative.*
import fulminate.*
import gossamer.*
import hieroglyph.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

trait Ansi2:
  class TeletypeSubstitution[value](teletype: value -> Teletype)
  extends Substitution[Ansi.Input, value, "t"]:
    def embed(value: value) = Ansi.Input.TextInput(teletype(value))

  inline given teletype: [value] => Substitution[Ansi.Input, value, "t"] =
    val teletype: value -> Teletype = value => compiletime.summonFrom:
      case given (`value` is Teletypeable) => value.teletype
      case given (`value` is Showable)     => Teletype(value.show)

    TeletypeSubstitution[value](teletype)

object Ansi extends Ansi2:
  type Transform = TextStyle -> TextStyle

  def strip(txt: Text): Text = txt.sub(t"""\e\\[?.*?[\\@-~]""", t"")

  given escape: Stylize[Escape] = identity(_)

  given chromatic: [color: Chromatic as color] => Stylize[color] =
    color => Stylize(_.copy(fg = color.chroma))

  given bg: Stylize[Bg] = bgColor => Stylize(_.copy(bg = bgColor.color))
  given fg: Stylize[Fg] = fgColor => Stylize(_.copy(fg = fgColor.color))
  given bold: Stylize[Bold.type] = _ => Stylize(_.copy(bold = true))
  given italic: Stylize[Italic.type] = _ => Stylize(_.copy(italic = true))
  given underline: Stylize[Underline.type] = _ => Stylize(_.copy(underline = true))
  given strike: Stylize[Strike.type] = _ => Stylize(_.copy(strike = true))
  given conceal: Stylize[Conceal.type] = _ => Stylize(_.copy(conceal = true))
  given reverse: Stylize[Reverse.type] = _ => Stylize(_.copy(reverse = true))
  given faint: Stylize[Faint.type] = _ => Stylize(_.copy(faint = true))

  given doubleUnderline: Stylize[DoubleUnderline.type] =
    _ => Stylize(_.copy(doubleUnderline = true))

  given blinkSlow: Stylize[BlinkSlow.type] = _ => Stylize(_.copy(blinkSlow = true))
  given blinkFast: Stylize[BlinkFast.type] = _ => Stylize(_.copy(blinkFast = true))
  given overline: Stylize[Overline.type] = _ => Stylize(_.copy(overline = true))

  given hyperlink: Substitution[Input, Hyperlink, "esc"] = h => Input.Hyperlink(h.url)

  enum Input:
    case TextInput(text: Teletype)
    case Markup(transform: Transform)
    case Escape(on: Text, off: Text)
    case Hyperlink(url: Text)

  enum Pending:
    case Style(transform: Transform)
    case Link(url: Text)
    case Escape(on: Text, off: Text)

  enum Frame(val bracket: Char):
    case Style(override val bracket: Char)              extends Frame(bracket)
    case Link(override val bracket: Char)               extends Frame(bracket)
    case Escape(override val bracket: Char, off: Text)  extends Frame(bracket)

  // The machine an e-interpolator runs over its parts: exclusive, since every step changes it.
  class State extends scala.caps.Mutable:
    val plain: TextBuilder^ = TextBuilder()
    val styles: Scroll[Long] = Scroll[Long]()
    val hyperlinks: Registry.Shared[Int, Text] = Registry.Shared()
    val insertions: scm.TreeMap[Int, Text] = scm.TreeMap.empty
    var last: Optional[Pending] = Unset

    var stack: List[Frame] = Nil

    var styleStack: List[TextStyle] = Nil

    var currentStyle: TextStyle = TextStyle()

    var linkArmed: Boolean = false

    update def appendChar(char: Char): Unit =
      plain.append(char)
      val base = currentStyle.styleWord
      val styled = if linkArmed then base | StyleWord.HyperlinkChange else base
      styles.append(styled)
      linkArmed = false

    update def appendChars(text: Text): Unit =
      var i = 0
      val s = text.s

      while i < s.length do
        appendChar(s.charAt(i))
        i += 1

    update def appendTeletype(text: Teletype): Unit =
      val outer = currentStyle.styleWord
      val n = plain.length
      var i = 0
      val triggerLink = linkArmed

      while i < text.plain.length do
        plain.append(text.plain.s.charAt(i))
        var combined = StyleWord.combine(outer, text.styleAt(i))
        if i == 0 && triggerLink then combined = combined | StyleWord.HyperlinkChange
        styles.append(combined)
        i += 1

      if triggerLink && text.plain.length > 0 then linkArmed = false

      // A link which ends the text it is in is closed at that text's end, which is no position
      // of this one's yet: it is closed where what comes next begins.
      if (text.trailingStyle & StyleWord.HyperlinkChange) != 0 then linkArmed = true

      if !text.hyperlinks.nil then text.hyperlinks.each: (k, v) => hyperlinks(_(n + k) = v)

      if text.insertions.nonEmpty then text.insertions.each: (k, v) => insertions(n + k) = v

    update def addInsertion(position: Int, content: Text): Unit =
      insertions.updateWith(position):
        case None             => Some(content)
        case Some(existing)   => Some(existing+content)

    update def pushStyleFrame(bracket: Char, transform: Transform): Unit =
      stack = Frame.Style(bracket) :: stack
      styleStack = currentStyle :: styleStack
      currentStyle = transform(currentStyle)

    update def pushLinkFrame(bracket: Char, url: Text): Unit =
      stack = Frame.Link(bracket) :: stack
      val start = plain.length
      hyperlinks(_(start) = url)
      linkArmed = true

    update def pushEscapeFrame(bracket: Char, on: Text, off: Text): Unit =
      stack = Frame.Escape(bracket, off) :: stack
      addInsertion(plain.length, t"\e"+on)

    update def popFrame(): Unit = stack.absolve match
      case (_: Frame.Style) :: tail =>
        stack = tail

        styleStack.absolve match
          case style :: styleTail =>
            currentStyle = style
            styleStack = styleTail

          case Nil =>
            ()

      case (_: Frame.Link) :: tail =>
        stack = tail
        linkArmed = true

      case (escape: Frame.Escape) :: tail =>
        stack = tail
        if escape.off.length > 0 then addInsertion(plain.length, t"\e"+escape.off)

      case Nil =>
        ()

    update def applyOnce(transform: Transform): Unit =
      currentStyle = transform(currentStyle)

  object Runtime:
    import unsafeExceptions.canThrowAny
    // Total over the closed set of opening brackets admitted by the branches below.
    private def complement(bracket: Char): Char = bracket match
      case '[' => ']'
      case '(' => ')'
      case '{' => '}'
      case '<' => '>'
      case '«' => '»'
      case _   => panic(m"the complement function covers every opening bracket")

    def initial: State^ = State()

    // The three steps as the interpolator's expansion chains them, each taking the state and
    // handing it on.
    def parse(consume state: State^, text: Text): State^ =
      advance(state, text)
      state

    def insert(consume state: State^, value: Input): State^ =
      admit(state, value)
      state

    def skip(consume state: State^): State^ = insert(state, Input.TextInput(Teletype.empty))

    // The same steps upon a state which is kept, as the interpolator checks its parts with while
    // it is expanded.
    def advance(state: State^, text: Text): Unit =
      (state.last: @scala.unchecked) match
        case Unset =>
          closures(state, text)

        case Pending.Style(transform) =>
          text(Prim) match
            case Bsl =>
              state.last = Unset
              closures(state, text.skip(1))

            case char @ ('[' | '(' | '<' | '«' | '{') =>
              state.pushStyleFrame(complement(char), transform)
              state.last = Unset
              closures(state, text.skip(1))

            case _ =>
              state.applyOnce(transform)
              state.last = Unset
              closures(state, text)

        case Pending.Link(url) =>
          text(Prim) match
            case Bsl =>
              state.last = Unset
              closures(state, text.skip(1))

            case char @ ('[' | '(' | '<' | '«' | '{') =>
              state.pushLinkFrame(complement(char), url)
              state.last = Unset
              closures(state, text.skip(1))

            case _ =>
              state.last = Unset
              closures(state, text)

        case Pending.Escape(on, off) =>
          text(Prim) match
            case Bsl =>
              state.last = Unset
              closures(state, text.skip(1))

            case char @ ('[' | '(' | '<' | '«' | '{') =>
              state.pushEscapeFrame(complement(char), on, off)
              state.last = Unset
              closures(state, text.skip(1))

            case _ =>
              state.addInsertion(state.plain.length, t"\e"+on)
              state.last = Unset
              closures(state, text)

    private def closures(state: State^, text: Text): Unit =
      try state.stack.absolve match
        case Nil =>
          state.appendChars(TextEscapes.escape(text))

        case frame :: _ =>
          safely(text.where(_ == frame.bracket)).let(_.n0) match
            case index: Int =>
              state.appendChars(text.keep(index))
              state.popFrame()
              state.last = Unset
              closures(state, text.skip(index + 1))

            case _ =>
              state.appendChars(text)

      catch case error: TextEscapes.Error => error match
        case TextEscapes.Error(message) => throw Error(message)

    def admit(state: State^, value: Input): Unit = value match
      case Input.TextInput(text) =>
        state.appendTeletype(text)
        state.last = Unset

      case Input.Markup(transform) =>
        state.last = Pending.Style(transform)

      case Input.Escape(on, off) =>
        state.last = Pending.Escape(on, off)

      case Input.Hyperlink(url) =>
        state.last = Pending.Link(url)

    def complete(state: State^): Teletype =
      if !state.stack.nil then throw Error(m"the closing brace does not match an opening brace")

      val tail = if state.linkArmed then StyleWord.HyperlinkChange else 0L
      state.styles.append(tail)

      val plainText = state.plain()
      val denseStyles = state.styles.freeze
      val (newStyles, newBoundaries) = Teletype.compressIfBeneficial(plainText, denseStyles)

      Teletype
        ( plainText,
          newStyles,
          state.hyperlinks(_.snapshot()),
          state.insertions.to(TreeMap),
          newBoundaries )

  case class Error(detail: Message)
  extends Exception(detail.text.s)

  // TerminalEscapes → Ansi.Escapes, StandardEscapes → Ansi.Escapes.Standard
  object Escapes:
    object Standard extends Escapes:
      def bold(state: Boolean): Text = if state then t"\e[1m" else t"\e[22m"
      def italic(state: Boolean): Text = if state then t"\e[3m" else t"\e[23m"
      def underline(state: Boolean): Text = if state then t"\e[4m" else t"\e[24m"
      def reverse(state: Boolean): Text = if state then t"\e[7m" else t"\e[27m"
      def conceal(state: Boolean): Text = if state then t"\e[8m" else t"\e[28m"
      def strike(state: Boolean): Text = if state then t"\e[9m" else t"\e[29m"
      def foreground(color: Chroma): Text = t"\e[38;2;${color.red};${color.green};${color.blue}m"
      def background(color: Chroma): Text = t"\e[48;2;${color.red};${color.green};${color.blue}m"

  trait Escapes extends Findable:
    def bold(state: Boolean): Text
    def italic(state: Boolean): Text
    def underline(state: Boolean): Text
    def reverse(state: Boolean): Text
    def conceal(state: Boolean): Text
    def strike(state: Boolean): Text
    def foreground(color: Chroma): Text
    def background(color: Chroma): Text
