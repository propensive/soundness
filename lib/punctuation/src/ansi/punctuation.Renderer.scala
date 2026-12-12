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
package punctuation

import anticipation.*
import denominative.*
import escapade.*
import gigantism.*
import gossamer.*
import hieroglyph.textMetrics.wideCharacterWidthMetric
import polysyllabic.*
import prepositional.*
import rudiments.*
import denominative.dysasymptotics.linearSize
import symbolism.*
import tessellate.*
import vacuous.*
import murmuration.to

// Renders a parsed `Markdown` document into an Escapade `Teletype`, suitable
// for printing to a terminal. Inline elements (emphasis, strong, code, links,
// images) gain styling and OSC 8 hyperlinks; blocks (headings, lists,
// blockquotes, thematic breaks) gain Unicode glyphs; paragraphs are wrapped
// to the given column width using Polysyllabic for end-of-line hyphenation;
// code blocks are syntax-highlighted via `TeletypeFormattable` givens.
object Renderer:

  // U+2010 HYPHEN — the visible-but-not-soft variant used at wrap points.
  private val Hyphen: Text = t"‐"
  private val Space: Teletype = Teletype(t" ")
  private val Newline: Teletype = Teletype(t"\n")

  def render
    ( markdown: Markdown of Layout, width: Int )
    ( using hyphenation: Hyphenation,
            formattables: Every[TeletypeFormattable],
            palette: MarkdownPalette )
  :   Teletype =

    val rendered: List[List[Teletype]] = markdown.children.map(layoutLines(_, width))
    val blocks:   List[List[Teletype]] = rendered.filter(!_.nil)
    val joined:   List[Teletype]       = blocks.map(joinLines(_))

    joined.join(e"\n\n")

  // -- inline ---------------------------------------------------------------

  // Renders inline `Prose` to a `Teletype` with the appropriate styling.
  // Softbreaks become a literal space (the wrap pass treats them as word
  // boundaries); linebreaks become the sentinel '\n' so the wrap pass can
  // split on them.
  private def inlineProse(node: Prose)(using palette: MarkdownPalette): Teletype = node match
    case Prose.Textual(text) =>
      Teletype(text)

    case Prose.Softbreak =>
      Space

    case Prose.Linebreak =>
      Newline

    case Prose.Code(code) =>
      e"${Bg(palette.codeBg)}(${Fg(palette.code)}($code))"

    case Prose.Emphasis(children*) =>
      val inner = children.map(inlineProse(_)).to(List).join
      e"$Italic($inner)"

    case Prose.Strong(children*) =>
      val inner = children.map(inlineProse(_)).to(List).join
      e"$Bold($inner)"

    case Prose.Link(destination, _, children*) =>
      val inner = children.map(inlineProse(_)).to(List).join
      val link = Hyperlink(destination)
      e"$link(${Fg(palette.link)}($Underline($inner)))"

    case Prose.Image(destination, title, children*) =>
      val alt = children.map(plainTextOf(_)).to(List).join
      val label = if alt.length == 0 then title.or(t"image") else alt
      val link = Hyperlink(destination)
      e"$link(${Fg(palette.subdued)}([$label]))"

    case Prose.HtmlInline(html) =>
      e"${Fg(palette.subdued)}($html)"

  // For image alt-text and similar uses where we need the plain text inside
  // an inline subtree without any markup.
  private def plainTextOf(node: Prose): Text = node match
    case Prose.Textual(text)                  => text
    case Prose.Code(code)                     => code
    case Prose.Softbreak                      => t" "
    case Prose.Linebreak                      => t" "
    case Prose.HtmlInline(_)                  => t""
    case Prose.Emphasis(children*)            => children.map(plainTextOf(_)).to(List).join
    case Prose.Strong(children*)              => children.map(plainTextOf(_)).to(List).join
    case Prose.Link(_, _, children*)          => children.map(plainTextOf(_)).to(List).join

    case Prose.Image(_, title, children*) =>
      val inner = children.map(plainTextOf(_)).to(List).join
      if inner.length == 0 then title.or(t"") else inner

  // -- block ---------------------------------------------------------------

  // Render a single block to a non-empty list of physical lines. Lines do
  // NOT carry trailing newlines; the outer driver joins them.
  private def layoutLines
    ( node: Layout, width: Int )
    ( using hyphenation: Hyphenation,
            formattables: Every[TeletypeFormattable],
            palette: MarkdownPalette )
  :   List[Teletype] = node match

    case Layout.Heading(_, level, children*) =>
      val text = (children.map(inlineProse(_)).toList).to(List).join
      val styled = e"$Bold(${Fg(palette.heading)}($text))"
      val wrapped = wrap(styled, width)

      level match
        case 1 =>
          val rule = e"${Fg(palette.heading)}(${t"━"*width})"
          wrapped + List(rule)

        case 2 =>
          val rule = e"${Fg(palette.heading)}(${t"─"*width})"
          wrapped + List(rule)

        case _ =>
          val prefix = e"${Fg(palette.subdued)}(${t"#"*level} )"

          wrapped.absolve match
            case Nil =>
              List(prefix)

            case head :: tail =>
              (prefix + head) :: tail.map(indent(_, t" "*(level + 1)))

    case Layout.Paragraph(_, children*) =>
      val styled = children.map(inlineProse(_)).to(List).join
      wrap(styled, width)

    case Layout.ThematicBreak(_) =>
      List(e"${Fg(palette.rule)}(${t"─"*width})")

    case Layout.BlockQuote(_, children*) =>
      val bar = e"${Fg(palette.quoteBar)}(▎)"
      val innerWidth = (width - 2).max(1)
      val innerBlocks = children.map(layoutLines(_, innerWidth)).filter(!_.nil)
      val joined = interleaveBlanks(innerBlocks.to(List))

      joined.map: line => if line.plain.length == 0 then bar else bar + Space + line

    case Layout.BulletList(_, tight, items*) =>
      renderList(items.to(List), tight, width, _ => bullet(palette))

    case Layout.OrderedList(_, start, tight, delimiter, items*) =>
      val delim = delimiter.or('.')
      renderList(items.to(List), tight, width, n => e"${Fg(palette.subdued)}(${start + n}$delim)")

    case Layout.CodeBlock(_, info, code) =>
      val available = summon[Every[TeletypeFormattable]].values

      val formatted = available.foldLeft(Unset: Optional[Teletype]):
        (acc, fmt) => acc.or(fmt.format(info, code))

      val body: Teletype = formatted.or:
        e"${Fg(palette.subdued)}($code)"

      val raw = body.cut(t"\n")
      // Drop a trailing empty line that comes from a final '\n' in `code`. A cut is never
      // empty, so its `last` is total.
      val lines = if raw.last.plain.length == 0 then raw.skip(1, Bidi.Rtl) else raw

      lines.map: line => e"  ${line: Teletype}"

    case Layout.HtmlBlock(_, html) =>
      val text: Teletype = e"${Fg(palette.subdued)}($html)"

      text.cut(t"\n").absolve match
        case Nil => Nil

        case lines @ _ :: _ =>
          if lines.last.plain.length == 0 then lines.skip(1, Bidi.Rtl) else lines

  private def bullet(palette: MarkdownPalette): Teletype =
    e"${Fg(palette.subdued)}(•)"

  // Renders a list, dispatching to the marker-generator `marker` (called with
  // the zero-based index). Continuation lines of each item are hung off the
  // marker by `markerWidth + 1` spaces. `tight` lists omit the blank line
  // between items.
  private def renderList
    ( items:  List[List[Layout]],
      tight:  Boolean,
      width:  Int,
      marker: Int => Teletype )
    ( using hyphenation: Hyphenation,
            formattables: Every[TeletypeFormattable],
            palette: MarkdownPalette )
  :   List[Teletype] =

    if items.nil then Nil
    else
      val rendered = items.indexed.map: (item, ordinal) =>
        val mk = marker(ordinal.n0)
        val markerSize = mk.plain.length + 1   // marker + one space
        val hang = t" "*markerSize
        val inner = item.map(layoutLines(_, (width - markerSize).max(1))).filter(!_.nil)
        val joined = if tight then concatItems(inner) else interleaveBlanks(inner)

        joined.absolve match
          case Nil            => List(mk)

          case head :: tail =>
            (mk + Space + head) :: tail.map(indent(_, hang))

      if tight then rendered.flat else interleaveBlanks(rendered)


  // -- helpers --------------------------------------------------------------

  // Concatenate per-block line lists with no separator (used for tight lists).
  private def concatItems(blocks: List[List[Teletype]]): List[Teletype] =
    blocks.flat

  // Concatenate per-block line lists with a single blank line between blocks.
  private def interleaveBlanks(blocks: List[List[Teletype]]): List[Teletype] =
    blocks.absolve match
      case Nil          => Nil
      case head :: Nil  => head
      case head :: tail => head + (Teletype.empty :: interleaveBlanks(tail))

  // Prefix a single line's content with `prefix` (no newlines should appear
  // in `line`).
  private def indent(line: Teletype, prefix: Text): Teletype =
    if line.plain.length == 0 then Teletype(prefix) else Teletype(prefix)+line

  // Join a list of lines into one Teletype with embedded newlines.
  private def joinLines(lines: List[Teletype]): Teletype =
    lines.join(Newline)

  // Wrap an inline `Teletype` into width-bounded lines via the shared `tessellate` flow
  // engine: display-width measurement (wide characters occupy two cells), soft hyphenation
  // via `polysyllabic`, and embedded '\n' hard breaks.
  private def wrap
    ( content: Teletype, width: Int )
    ( using hyphenation: Hyphenation )
  :   List[Teletype] =

    val lines: Sequence[Teletype] = Flow.wrap(content, width, hyphen = Hyphen)

    if lines.nil then List(Teletype.empty) else lines.to[List]
