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

import scala.caps

import anticipation.*
import denominative.*
import gossamer.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*
import zephyrine.*

// Round-trips a `Markdown` AST back into CommonMark source text. The output is not byte-identical
// to whatever the parser originally consumed, but is meant to re-parse to an equal AST (modulo
// `Ordinal` `line` metadata); the test suite lists the examples of the specification for which
// it does not yet. This is internal machinery driving the `Markdown … is
// Showable` instances (use `markdown.show`); it is shared by the `Layout` and `Prose` instances,
// so it stays a single private engine rather than being inlined into each.
//
// Every character is written once, to the producer: a block nested in a quote or a list item is
// not rendered apart and copied in, but written through the `Writer`, which knows the prefix
// each of its lines begins with; and an inline construct is written as it is walked.
private[punctuation] object Serializer:
  type Sink = Producer[Text] { type Operand = Char }

  def apply(markdown: Markdown of Layout)(using formatting: Markdown.Formatting): Text =
    Producer.collect[Text](): producer =>
      val writer = Writer(producer, formatting.width.lay(Int.MaxValue) { c => c })
      blocks(writer, markdown.children)
      linkRefs(writer, markdown.linkRefs)

  @scala.annotation.targetName("applyProse")
  def apply(markdown: Markdown of Prose)(using formatting: Markdown.Formatting): Text =
    Producer.collect[Text](): producer =>
      flow
        ( Writer(producer, formatting.width.lay(Int.MaxValue) { c => c }),
          markdown.children,
          protectFirst = false )

  // A sequence of blocks, each parted from the last by a blank line.
  private def blocks(writer: Writer^, nodes: List[Layout]): Unit =
    var first = true

    nodes.each: node =>
      if !first then writer.blankLine()
      first = false
      layout(writer, node)

  private def linkRefs(writer: Writer^, refs: List[Markdown.LinkRef]): Unit =
    if !refs.nil then
      if writer.written && !writer.atLineStart then writer.newline()

      refs.each: (ref: Markdown.LinkRef) =>
        writer.emit('[')
        writer.escaped(ref.label, 0, ref.label.length)(labelSpecial(_))
        writer.emit("]: ")
        destination(writer, ref.destination)
        title(writer, ref.title)
        writer.newline()

  // Characters that, if unescaped in a `Textual` node, could start a new
  // inline construct when the output is re-parsed. We escape conservatively:
  // every occurrence, not only "active" ones. CommonMark is happy to accept
  // backslash escapes ahead of any ASCII punctuation character.
  //
  private inline def inlineSpecial(char: Char): Boolean = char match
    case '\\' | '`' | '*' | '_' | '[' | ']' | '<' | '>' | '&' => true
    case _                                                    => false

  // Block-start characters: a paragraph whose first line begins with one of
  // these would re-parse as a different block (heading, list, blockquote,
  // thematic break, etc.). We rewrite the first character with a backslash
  // escape so the round-trip lands on `Paragraph` again.
  private inline def blockStart(char: Char): Boolean = char match
    case '#' | '>' | '-' | '+' | '*' | '=' | '_' | '~' | '`' | '|' => true
    case _                                                         => false

  private inline def labelSpecial(char: Char): Boolean = char == '\\' || char == '[' || char == ']'
  private inline def titleSpecial(char: Char): Boolean = char == '"'

  // Whether a character which opens a paragraph or a heading must be escaped to stay text: one
  // which could begin a block, unless it is escaped as an inline character already.
  private inline def guarded(char: Char): Boolean = blockStart(char) && !inlineSpecial(char)

  // The heading markers and the indents of list items, which are few and always the same.
  private def hashes(level: Int): Text = level match
    case 1 => "# "
    case 2 => "## "
    case 3 => "### "
    case 4 => "#### "
    case 5 => "##### "
    case _ => "###### "

  private def indent(size: Int): Text = size match
    case 3 => "   "
    case 4 => "    "
    case _ => " "*size

  // A destination is written bare unless it contains characters that would break the bare
  // form; then it is written between angle brackets, inside which only `<`, `>` and the
  // backslash need escaping, and a newline cannot appear at all.
  private def destination(writer: Writer^, destination: Text): Unit =
    val s = destination
    var bare = !Primitive.isEmpty(s)
    var i = 0

    while bare && i < s.length do
      val c = Primitive.charAt(s, i)
      if c <= 0x20 || c == '(' || c == ')' || c == '<' || c == '>' then bare = false
      i += 1

    if bare then writer.span(destination, 0, s.length) else
      writer.emit('<')
      var run = 0
      i = 0

      while i < s.length do
        val c = Primitive.charAt(s, i)

        if c == '\n' then
          writer.span(destination, run, i)
          run = i + 1
        else if c == '<' || c == '>' || c == '\\' then
          writer.span(destination, run, i)
          writer.emit('\\')
          run = i

        i += 1

      writer.span(destination, run, s.length)
      writer.emit('>')

  private def title(writer: Writer^, title: Optional[Text]): Unit = title.let: title =>
    writer.emit(" \"")
    writer.escaped(title, 0, title.length)(titleSpecial(_))
    writer.emit('"')

  // The longest run of backticks in `code`, which a delimiter around it must be longer than
  // (CommonMark §6.1).
  private def backticks(code: Text): Int =
    val s = code
    var longest = 0
    var current = 0
    var i = 0

    while i < s.length do
      if Primitive.charAt(s, i) == '`' then
        current += 1
        if current > longest then longest = current
      else
        current = 0

      i += 1

    longest

  // The needed extra-space padding for code spans whose content begins or
  // ends with a backtick or is wholly whitespace.
  private def codeSpanNeedsPadding(code: Text): Boolean =
    val s = code

    if Primitive.isEmpty(s) then false
    else if Primitive.startsWith(s, "`") || Primitive.endsWith(s, "`") then true
    else
      var blank = true
      var i = 0

      while i < s.length && blank do
        val c = Primitive.charAt(s, i)
        if c != ' ' && c != '\n' then blank = false
        i += 1

      blank

  // One inline node, written where the writer's inline output goes: to the producer, or, while
  // wrapping, to the unbreakable run the word-wrapper is gathering.
  private def prose(writer: Writer^, node: Prose): Unit = node match
    case Prose.Textual(text) =>
      writer.escaped(text, 0, text.length)(inlineSpecial(_))

    case Prose.Softbreak =>
      writer.emit('\n')

    case Prose.Linebreak =>
      writer.emit('\\')
      writer.emit('\n')

    case Prose.Code(code) =>
      val fence = backticks(code) + 1
      val padded = codeSpanNeedsPadding(code)
      writer.fill('`', fence)
      if padded then writer.emit(' ')
      writer.emit(code)
      if padded then writer.emit(' ')
      writer.fill('`', fence)

    case Prose.Emphasis(children*) =>
      writer.emit('*')
      children.each(prose(writer, _))
      writer.emit('*')

    case Prose.Strong(children*) =>
      writer.emit("**")
      children.each(prose(writer, _))
      writer.emit("**")

    case Prose.Link(target, caption, children*) =>
      writer.emit('[')
      children.each(prose(writer, _))
      writer.emit("](")
      destination(writer, target)
      title(writer, caption)
      writer.emit(')')

    case Prose.Image(target, caption, children*) =>
      writer.emit("![")
      children.each(prose(writer, _))
      writer.emit("](")
      destination(writer, target)
      title(writer, caption)
      writer.emit(')')

    case Prose.HtmlInline(html) =>
      writer.emit(html)

  // The inline content of a heading, on one line and never wrapped. A leading block-start
  // character of its text is escaped, as a paragraph's is.
  private def heading(writer: Writer^, children: List[Prose]): Unit =
    var leading = true

    children.each: child =>
      if leading then child match
        case Prose.Textual(text) =>
          if text.length > 0 then
            leading = false
            if guarded(Primitive.charAt(text, 0)) then writer.emit('\\')

        case _ =>
          leading = false

      prose(writer, child)

  // Word-wrap a paragraph's inline content: textual nodes break at their spaces, inline constructs
  // are atomic. `protectFirst` backslash-escapes a leading block-start character.
  private def flow(writer: Writer^, children: List[Prose], protectFirst: Boolean): Unit =
    if protectFirst then writer.protectNext()

    children.each:
      case Prose.Textual(text) => writer.text(text)
      case Prose.Softbreak     => writer.soft()
      case Prose.Linebreak     => writer.hard()

      case node =>
        writer.atom()
        prose(writer, node)
        writer.atomEnd()

    writer.endFlow()

  private def layout(writer: Writer^, node: Layout): Unit = node match
    case Layout.Heading(_, level, children*) =>
      writer.emit(hashes(level))
      heading(writer, children)
      writer.newline()

    case Layout.Paragraph(_, children*) =>
      flow(writer, children, protectFirst = true)
      writer.newline()

    case Layout.ThematicBreak(_) =>
      writer.emit("---")
      writer.newline()

    case Layout.CodeBlock(_, info, code) =>
      val fence = backticks(code).max(2) + 1
      writer.fill('`', fence)
      if !info.nil then writer.emit(info.join(" "))
      writer.newline()
      writer.emit(code)
      if !code.ends("\n") then writer.newline()
      writer.fill('`', fence)
      writer.newline()

    case Layout.BlockQuote(_, children*) =>
      writer.open("> ", "> ", quote = true)
      blocks(writer, children)
      writer.close()

    case Layout.HtmlBlock(_, html) =>
      writer.emit(html)
      if !html.ends("\n") then writer.newline()

    case Layout.BulletList(_, tight, items*) =>
      var first = true

      items.each: item =>
        if !first && !tight then writer.blankLine()
        first = false
        listItem(writer, item, "- ", "  ")

    case Layout.OrderedList(_, start, tight, delimiter, items*) =>
      var n = start
      var first = true

      items.each: item =>
        if !first && !tight then writer.blankLine()
        first = false
        val marker = t"$n${delimiter.or('.')} "
        listItem(writer, item, marker, indent(marker.length))
        n += 1

  // A list item: its first line carries the marker, and those after it the hanging indent.
  private def listItem(writer: Writer^, item: List[Layout], marker: Text, hanging: Text): Unit =
    if item.nil then writer.newline() else
      writer.open(marker, hanging, quote = false)
      blocks(writer, item)
      writer.close()

  // One level of nesting, a block quote or a list item, which every line written within it
  // begins with a prefix for: `marker` on the first, `hanging` on the rest.
  private final class Frame
    ( val marker: Text, val hanging: Text, val quote: Boolean, val depth: Int,
      enclosing: Frame | Null ):

    def outer: Frame = enclosing.nn

  private val Outermost: Frame = Frame("", "", false, 0, null)

  // A streaming sink for Markdown source. Block separation, indentation and the first-character
  // block-start escape are carried as state (no looking back at emitted output), and paragraph text
  // is word-wrapped at `width` (the default `Int.MaxValue` never wraps, preserving the AST).
  // Holds the exclusive producer it drives, so the writer is itself a stateful
  // capability with update-classified writes.
  //
  // `written`, `trailing` and the column are those of the innermost level of nesting: a block
  // in a quote is separated from its neighbours, and wrapped, as it would be alone, and the
  // prefixes of the levels around it are written at the start of each of its lines.
  class Writer(producer: Sink^, val width: Int)
  extends caps.ExclusiveCapability, caps.Stateful:
    private val wraps = width != Int.MaxValue
    private var trailing = 0          // consecutive trailing newlines just emitted
    private var col = 0               // current column within the level, for wrapping
    private var pendingSpaces = 0     // spaces buffered before the current word
    private val seg = TextBuilder()   // while wrapping, the unbreakable run (word + adjacent atoms)
    private var buffered = false      // whether inline output is gathered in `seg`
    private var protect = false       // escape the next word's leading block-start char
    private var frame: Frame = Outermost
    private var settled = 0           // how many levels have written their first line
    private var due = false           // whether this line's prefixes are still to be written
    var written: Boolean = false

    update def atLineStart: Boolean = col == 0

    // The prefixes of `level` and of those around it, outermost first.
    private update def prefix(level: Frame): Unit =
      if level.depth > 0 then
        prefix(level.outer)
        producer.put(if level.depth > settled then level.marker else level.hanging)

    // Begins a line which has content.
    private update def lead(): Unit =
      prefix(frame)
      settled = frame.depth
      due = false

    // Opens a level of nesting, at the start of a line.
    update def open(marker: Text, hanging: Text, quote: Boolean): Unit =
      frame = Frame(marker, hanging, quote, frame.depth + 1, frame)
      written = false
      trailing = 0
      due = true

    // Closes the innermost level, which always ends a line: one with nothing in it is a line
    // of its prefix alone.
    update def close(): Unit =
      if trailing == 0 then newline()
      frame = frame.outer
      if settled > frame.depth then settled = frame.depth
      written = true
      trailing = 1
      due = frame.depth > 0

    // A part of `text` which has no newline in it, written to the line as it stands.
    private update def direct(text: Text, from: Int, to: Int): Unit =
      if to > from then
        if due then lead()
        producer.put(text, from.z, to - from)
        col += to - from
        trailing = 0
        written = true

    private update def direct(char: Char): Unit =
      if char == '\n' then newline() else
        if due then lead()
        producer.push(char)
        col += 1
        trailing = 0
        written = true

    // Emit text verbatim (it may contain newlines), a line at a time, so that each line begins
    // with its prefixes and the trailing-newline count and column follow from the lines written.
    update def raw(text: Text): Unit =
      val s = text
      var from = 0
      var next = Primitive.indexOf(s, '\n')

      while next >= 0 do
        direct(text, from, next)
        newline()
        from = next + 1
        next = Primitive.indexOf(s, '\n', from)

      direct(text, from, s.length)

    update def newline(): Unit =
      if due then
        // A line with nothing on it: an innermost quote's marker has no space after it.
        if frame.quote then
          prefix(frame.outer)
          producer.push('>')
        else
          prefix(frame)

        settled = frame.depth

      producer.push('\n')
      written = true
      trailing += 1
      col = 0
      due = frame.depth > 0

    // Ensure blocks are separated by a blank line (two trailing newlines), once content exists.
    update def blankLine(): Unit =
      if written then
        if trailing == 0 then
          newline()
          newline()
        else if trailing == 1 then
          newline()

    // Inline output: verbatim, to the line or, while a word is being gathered, to the word.
    update def emit(char: Char): Unit = if buffered then seg.append(char) else direct(char)
    update def emit(text: Text): Unit = if buffered then seg.append(text) else raw(text)

    update def span(text: Text, from: Int, to: Int): Unit =
      if buffered then seg.append(text, from, to) else direct(text, from, to)

    update def fill(char: Char, count: Int): Unit = repeat(count)(emit(char))

    // The part of `text` from `from` to `to`, with a backslash before each `special`
    // character. The runs between them are written whole.
    inline update def escaped(text: Text, from: Int, to: Int)(inline special: Char => Boolean)
    :   Unit =

      val s = text
      var run = from
      var i = from

      while i < to do
        val c = Primitive.charAt(s, i)

        if c == '\n' then
          span(text, run, i)
          emit('\n')
          run = i + 1
        else if special(c) then
          span(text, run, i)
          emit('\\')
          run = i

        i += 1

      span(text, run, to)

    update def protectNext(): Unit = protect = true

    // Escapes the character which opens a paragraph's text, if it could begin a block.
    private update def guard(char: Char): Unit =
      if protect then
        protect = false
        if guarded(char) then direct('\\')

    // The text of a paragraph, which breaks at its spaces if the paragraph is wrapped. Spaces
    // are held back until something follows them on the line, so that none ends a line.
    update def text(content: Text): Unit =
      val s = content

      if wraps then
        // A word which this text both begins and ends is measured where it lies and never
        // copied apart: the words which fit on a line are one run of the text, written whole
        // when the line breaks. A word which may run on into the next node, or which began in
        // the last, or which has a newline in it, is gathered in `seg` as an inline construct
        // is. `ahead` is the width of the run not yet written.
        val size = s.length
        val plain = Primitive.indexOf(s, '\n') < 0
        var i = 0
        var from = -1
        var to = 0
        var ahead = 0

        while i < size do
          var char = Primitive.charAt(s, i)

          if char == ' ' then
            // A space ends whatever word an earlier node left unfinished.
            flushSeg()
            pendingSpaces += 1
            i += 1
          else
            val start = i
            val first = char
            var escapes = 0

            while i < size && char != ' ' do
              if inlineSpecial(char) then escapes += 1
              i += 1
              if i < size then char = Primitive.charAt(s, i)

            if i == size || seg.length > 0 || !plain then
              if from >= 0 then
                escaped(content, from, to)(inlineSpecial(_))
                from = -1
                ahead = 0

              buffered = true
              escaped(content, start, i)(inlineSpecial(_))
              buffered = false
              if i < size then flushSeg()
            else
              val width = i - start + escapes
              val column = col + ahead

              if pendingSpaces > 0 && column > 0 && column + pendingSpaces + width > this.width
              then
                if from >= 0 then escaped(content, from, to)(inlineSpecial(_))
                newline()
                guard(first)
                from = start
                ahead = width
              else if from >= 0 then
                ahead += pendingSpaces + width
              else
                fill(' ', pendingSpaces)
                guard(first)
                from = start
                ahead = width

              to = i
              pendingSpaces = 0

        if from >= 0 then escaped(content, from, to)(inlineSpecial(_))
      else
        var end = s.length
        while end > 0 && Primitive.charAt(s, end - 1) == ' ' do end -= 1

        if end == 0 then pendingSpaces += s.length else
          var start = 0
          while Primitive.charAt(s, start) == ' ' do start += 1
          fill(' ', pendingSpaces + start)

          guard(Primitive.charAt(s, start))
          escaped(content, start, end)(inlineSpecial(_))
          pendingSpaces = s.length - end

    // Before an inline construct, which is never broken, and which is not the start of a block
    // even where it opens a paragraph.
    update def atom(): Unit =
      if wraps then
        if seg.length == 0 then protect = false
        buffered = true
      else
        fill(' ', pendingSpaces)
        pendingSpaces = 0
        protect = false

    update def atomEnd(): Unit = buffered = false

    update def soft(): Unit =
      flushSeg()
      pendingSpaces = 0
      newline()

    update def hard(): Unit =
      flushSeg()
      pendingSpaces = 0
      direct('\\')
      newline()

    update def endFlow(): Unit =
      flushSeg()
      pendingSpaces = 0
      protect = false

    private update def flushSeg(): Unit =
      if seg.length > 0 then
        val word = seg()
        seg.clear()

        if pendingSpaces > 0 then
          if col > 0 && col + pendingSpaces + word.length > width then newline()
          else fill(' ', pendingSpaces)

          pendingSpaces = 0

        if protect then
          protect = false
          if blockStart(Primitive.charAt(word, 0)) then direct('\\')

        raw(word)
