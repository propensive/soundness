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

import java.util.regex as jur

import anticipation.*
import denominative.*
import distillate.*
import gossamer.*
import rudiments.*
import vacuous.*

private[punctuation] case class EntityMatch(decoded: String, end: Int)
private[punctuation] case class CodeSpanMatch(content: Text, end: Int)
private[punctuation] case class AutolinkMatch(link: Prose, end: Int)

private[punctuation] object InlineSupport:

  // CommonMark "ASCII punctuation": !"#$%&'()*+,-./:;<=>?@[\]^_`{|}~
  def isAsciiPunctuation(c: Char): Boolean = c match
    case '!' | '"' | '#' | '$' | '%' | '&' | '\'' | '(' | ')' | '*' | '+' | ',' => true
    case '-' | '.' | '/' | ':' | ';' | '<' | '=' | '>' | '?' | '@' | '[' | '\\' => true
    case ']' | '^' | '_' | '`' | '{' | '|' | '}' | '~'                          => true
    case _                                                                      => false

  private inline def isSpacing(c: Char): Boolean = c == ' ' || c == '\t' || c == '\n'

  inline def isDecDigit(c: Char): Boolean = c >= '0' && c <= '9'

  inline def isHexDigit(c: Char): Boolean =
    (c >= '0' && c <= '9') || (c >= 'A' && c <= 'F') || (c >= 'a' && c <= 'f')

  inline def isAsciiAlpha(c: Char): Boolean =
    (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

  inline def isAsciiAlnum(c: Char): Boolean = isAsciiAlpha(c) || isDecDigit(c)

  // Try to parse an HTML entity at position `start` (which points at `&`).
  // Returns the decoded string and index past the closing `;`, or Unset.
  def parseEntity(s: String, start: Int, end: Int): Optional[EntityMatch] =
    var i = start + 1
    if i >= end then return Unset

    if Primitive.charAt(s, i) == '#' then
      i += 1
      if i >= end then return Unset
      val isHex = Primitive.charAt(s, i) == 'x' || Primitive.charAt(s, i) == 'X'
      if isHex then i += 1
      val digitStart = i
      val maxDigits = if isHex then 6 else 7

      def hasDigit: Boolean =
        if isHex then isHexDigit(Primitive.charAt(s, i)) else isDecDigit(Primitive.charAt(s, i))

      while i < end && (i - digitStart) < maxDigits && hasDigit do i += 1

      if i == digitStart then return Unset
      if i >= end || Primitive.charAt(s, i) != ';' then return Unset
      val numStr = Primitive.substring(s, digitStart, i)

      val codePoint =
        Numerals.int(numStr, if isHex then 16 else 10)(return Unset)

      val ch =
        if codePoint == 0 || codePoint > 0x10FFFF then "�"
        else String.valueOf(java.lang.Character.toChars(codePoint).nn).nn

      EntityMatch(ch, i + 1)
    else
      val nameStart = i
      while i < end && isAsciiAlnum(Primitive.charAt(s, i)) do i += 1
      if i == nameStart then return Unset
      if i >= end || Primitive.charAt(s, i) != ';' then return Unset
      val name = Primitive.substring(s, nameStart, i)
      val decoded: Optional[String] = HtmlEntities.lookup(name)
      decoded.let(EntityMatch(_, i + 1))

  // Try to parse a code span starting at the run of backticks at position
  // `start`. Returns the content text and index past the closing run.
  def parseCodeSpan(s: String, start: Int, end: Int): Optional[CodeSpanMatch] =
    var i = start
    while i < end && Primitive.charAt(s, i) == '`' do i += 1
    val openerLen = i - start
    val contentStart = i

    while i < end do
      while i < end && Primitive.charAt(s, i) != '`' do i += 1
      if i >= end then return Unset
      val closerStart = i
      while i < end && Primitive.charAt(s, i) == '`' do i += 1
      val closerLen = i - closerStart

      if closerLen == openerLen then
        val raw = Primitive.substring(s, contentStart, closerStart)
        // Replace newlines with spaces (CommonMark §6.1)
        val noNewlines = Primitive.replace(raw, '\n', ' ')

        // Strip one leading + one trailing space if both ends have space and
        // content is not all spaces
        val needsTrim =
          noNewlines.length >= 2 &&
            Primitive.charAt(noNewlines, 0) == ' ' &&
            Primitive.charAt(noNewlines, noNewlines.length - 1) == ' ' &&
            existsNonSpace(noNewlines)

        val stripped =
          if needsTrim
          then Primitive.substring(noNewlines, 1, noNewlines.length - 1)
          else noNewlines

        return CodeSpanMatch(stripped, i)

    Unset

  // `spot` finds the first index satisfying the predicate, confined to the text, so the read
  // inside it is total and the search needs no bound of its own.
  private def existsNonSpace(text: Text): Boolean =
    text.spot{ index => text(index) != ' ' }.present

  // Email autolink pattern from the CommonMark spec (§6.4)
  private val EmailRegex: jur.Pattern =
    val local = "[a-zA-Z0-9.!#$%&'*+/=?^_`{|}~-]+"
    val labelChars = "[a-zA-Z0-9](?:[a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?"
    jur.Pattern.compile(s"^${local}@${labelChars}(?:\\.${labelChars})*$$").nn

  // Try to parse an autolink starting at `<` at position `start`.
  // Returns a `Prose.Link` and index past `>`, or Unset.
  def parseAutolink(s: String, start: Int, end: Int): Optional[AutolinkMatch] =
    var i = start + 1
    var keep = true

    while keep && i < end do
      val c = Primitive.charAt(s, i)

      if c == '>' || c <= 0x20 || c == '<' then keep = false else i += 1

    if i >= end || Primitive.charAt(s, i) != '>' then return Unset
    val content = Primitive.substring(s, start + 1, i)

    if isUriAutolink(content) then
      val text = content
      val link = Prose.Link(text, Unset, Prose.Textual(text))
      AutolinkMatch(link, i + 1)
    else if EmailRegex.matcher(content).nn.matches then
      val text = content
      val mailto = t"mailto:$content"
      val link = Prose.Link(mailto, Unset, Prose.Textual(text))
      AutolinkMatch(link, i + 1)
    else
      Unset

  // Scheme: [A-Za-z][A-Za-z0-9+.-]{1,31} followed by `:` then a body of
  // characters that are neither whitespace, controls, `<`, nor `>` (already
  // ensured by the caller).
  private def isUriAutolink(content: String): Boolean =
    val n = content.length
    if n < 3 then return false
    if !isAsciiAlpha(Primitive.charAt(content, 0)) then return false
    var i = 1

    while i < n && i <= 32 do
      val c = Primitive.charAt(content, i)
      val isSchemeChar = isAsciiAlnum(c) || c == '+' || c == '.' || c == '-'

      if c == ':' then
        if i < 2 then return false
        return validateUriBody(content, i + 1, n)

      if !isSchemeChar then return false
      i += 1

    false

  private def validateUriBody(content: String, start: Int, end: Int): Boolean =
    var i = start

    while i < end do
      val c = Primitive.charAt(content, i)
      if c <= 0x20 || c == '<' || c == '>' then return false
      i += 1

    true

  // Parse a single-line link reference definition: `[label]: dest "title"`.
  // Multi-line link refs are not yet supported. Returns the definition and
  // the consumed-character count, or Unset.
  def parseLinkRefDef(line: Text): Optional[Markdown.LinkRef] =
    val s = line
    val n = s.length
    var i = 0
    var indent = 0
    while i < n && Primitive.charAt(s, i) == ' ' && indent < 4 do { i += 1; indent += 1 }
    if indent >= 4 then return Unset
    if i >= n || Primitive.charAt(s, i) != '[' then return Unset
    i += 1

    val labelStart = i
    var labelDone = false

    while i < n && !labelDone do
      val c = Primitive.charAt(s, i)

      if c == ']' then labelDone = true
      else if c == '[' then return Unset
      else if c == '\\' && i + 1 < n then i += 2
      else i += 1

    if !labelDone then return Unset
    if i == labelStart then return Unset
    val label = Primitive.substring(s, labelStart, i)
    i += 1

    if i >= n || Primitive.charAt(s, i) != ':' then return Unset
    i += 1

    while i < n && (Primitive.charAt(s, i) == ' ' || Primitive.charAt(s, i) == '\t') do i += 1
    if i >= n then return Unset

    val destMatch = parseLinkDestination(s, i, n).absolve match
      case dest: DestMatch => dest
      case Unset           => return Unset

    val (destination, afterDest) = (destMatch.dest, destMatch.end)
    i = afterDest

    val beforeWs = i
    while i < n && (Primitive.charAt(s, i) == ' ' || Primitive.charAt(s, i) == '\t') do i += 1

    var title: Optional[Text] = Unset

    if i > beforeWs && i < n then
      (parseLinkTitle(s, i, n): @unchecked) match
        case Unset =>
          // No title: backtrack to before the whitespace to allow trailing-only
          i = beforeWs

        case t: TitleMatch =>
          title = t.title
          i = t.end

    while i < n && (Primitive.charAt(s, i) == ' ' || Primitive.charAt(s, i) == '\t') do i += 1
    if i < n then return Unset

    Markdown.LinkRef(label, title, destination)

  case class DestMatch(dest: Text, end: Int)
  case class TitleMatch(title: String, end: Int)

  // Link destination: either `<...>` (allows escapes; no unescaped < or >),
  // or a sequence of non-whitespace characters with balanced parentheses.
  // Backslash escapes and HTML entity references are decoded inline per
  // CommonMark §6.6 (entity references are recognised in URLs).
  def parseLinkDestination(s: String, start: Int, end: Int): Optional[DestMatch] =
    if start >= end then return Unset

    if Primitive.charAt(s, start) == '<' then
      var i = start + 1
      val buf = TextBuilder()

      while i < end do
        val c = Primitive.charAt(s, i)

        if c == '>' then return DestMatch(buf(), i + 1)
        else if c == '<' || c == '\n' then return Unset
        else if c == '\\' && i + 1 < end && isAsciiPunctuation(Primitive.charAt(s, i + 1)) then
          buf.append(Primitive.charAt(s, i + 1))
          i += 2
        else if c == '&' then
          (parseEntity(s, i, end): @unchecked) match
            case e: EntityMatch =>
              buf.append(e.decoded); i = e.end

            case Unset =>
              buf.append(c); i += 1
        else
          buf.append(c)
          i += 1

      Unset
    else
      var i = start
      var depth = 0
      val buf = TextBuilder()

      while i < end do
        val c = Primitive.charAt(s, i)

        if c <= 0x20 then
          if i == start then return Unset
          return DestMatch(buf(), i)
        else if c == '\\' && i + 1 < end && isAsciiPunctuation(Primitive.charAt(s, i + 1)) then
          buf.append(Primitive.charAt(s, i + 1))
          i += 2
        else if c == '&' then
          (parseEntity(s, i, end): @unchecked) match
            case e: EntityMatch =>
              buf.append(e.decoded); i = e.end

            case Unset =>
              buf.append(c); i += 1
        else if c == '(' then
          depth += 1; buf.append(c); i += 1
        else if c == ')' then
          if depth == 0 then return DestMatch(buf(), i)
          depth -= 1; buf.append(c); i += 1
        else
          buf.append(c)
          i += 1

      if depth != 0 then return Unset
      if i == start then Unset else DestMatch(buf(), i)

  // Link title: `"..."`, `'...'`, or `(...)` with backslash-escapes and
  // HTML entity references decoded inline.
  def parseLinkTitle(s: String, start: Int, end: Int): Optional[TitleMatch] =
    if start >= end then return Unset
    val opener = Primitive.charAt(s, start)

    val closer = opener match
      case '"'  => '"'
      case '\'' => '\''
      case '('  => ')'
      case _    => return Unset

    var i = start + 1
    val buf = TextBuilder()

    while i < end do
      val c = Primitive.charAt(s, i)

      if c == closer then return TitleMatch(buf(), i + 1)
      else if c == opener && opener == '(' then return Unset  // unbalanced inner (
      else if c == '\\' && i + 1 < end && isAsciiPunctuation(Primitive.charAt(s, i + 1)) then
        buf.append(Primitive.charAt(s, i + 1))
        i += 2
      else if c == '&' then
        (parseEntity(s, i, end): @unchecked) match
          case e: EntityMatch => buf.append(e.decoded); i = e.end
          case Unset          => buf.append(c); i += 1
      else
        buf.append(c)
        i += 1

    Unset

  // Decode backslash-escapes (ASCII punctuation) and HTML entity references
  // in a text fragment such as a fenced code block info string.
  def decodeEscapesAndEntities(text: Text): Text =
    val s = text
    val n = s.length
    val out = TextBuilder()
    var i = 0

    while i < n do
      val c = Primitive.charAt(s, i)

      if c == '\\' && i + 1 < n && isAsciiPunctuation(Primitive.charAt(s, i + 1)) then
        out.append(Primitive.charAt(s, i + 1))
        i += 2
      else if c == '&' then
        (parseEntity(s, i, n): @unchecked) match
          case e: EntityMatch =>
            out.append(e.decoded); i = e.end

          case Unset =>
            out.append(c); i += 1
      else
        out.append(c)
        i += 1

    out()

  case class HtmlInlineMatch(html: Text, end: Int)

  // Try to parse a raw-HTML inline starting at `<` (position `start`).
  // Recognises open tags, close tags, HTML comments, processing
  // instructions, declarations, and CDATA sections, per CommonMark §6.5.
  def parseRawHtml(s: String, start: Int, end: Int): Optional[HtmlInlineMatch] =
    if start >= end || Primitive.charAt(s, start) != '<' then return Unset
    if start + 1 >= end then return Unset

    val c = Primitive.charAt(s, start + 1)

    val matchedEnd: Int =
      if c == '!' then parseHtmlBangForm(s, start, end)
      else if c == '?' then parseHtmlProcessingInstruction(s, start, end)
      else if c == '/' then parseHtmlClosingTag(s, start, end)
      else if isAsciiAlpha(c) then parseHtmlOpenTag(s, start, end)
      else -1

    if matchedEnd < 0 then Unset
    else HtmlInlineMatch(Primitive.substring(s, start, matchedEnd), matchedEnd)

  private def parseHtmlBangForm(s: String, start: Int, end: Int): Int =
    // <!-- ... -->  /  <![CDATA[ ... ]]>  /  <! ... >  (declaration)
    if start + 4 < end && Primitive.charAt(s, start + 2) == '-' &&
      Primitive.charAt(s, start + 3) == '-'
    then
      // HTML comment
      var i = start + 4

      while i + 2 < end do
        if Primitive.startsWith(s, "-->", i) then return i + 3
        i += 1
      -1
    else if start + 9 < end && Primitive.regionMatches(s, start + 2, "[CDATA[", 0, 7) then
      var i = start + 9

      while i + 2 < end do
        if Primitive.startsWith(s, "]]>", i) then return i + 3
        i += 1
      -1
    else if start + 2 < end && isAsciiUpper(Primitive.charAt(s, start + 2)) then
      var i = start + 2

      while i < end do
        if Primitive.charAt(s, i) == '>' then return i + 1
        i += 1
      -1
    else
      -1

  private def parseHtmlProcessingInstruction(s: String, start: Int, end: Int): Int =
    var i = start + 2

    while i + 1 < end do
      if Primitive.charAt(s, i) == '?' && Primitive.charAt(s, i + 1) == '>' then return i + 2
      i += 1
    -1

  private def parseHtmlClosingTag(s: String, start: Int, end: Int): Int =
    // </ tag-name space* >
    var i = start + 2
    if i >= end || !isAsciiAlpha(Primitive.charAt(s, i)) then return -1
    i += 1

    while i < end && (isAsciiAlnum(Primitive.charAt(s, i)) || Primitive.charAt(s, i) == '-')
    do i += 1

    while i < end && isSpacing(Primitive.charAt(s, i)) do i += 1

    if i < end && Primitive.charAt(s, i) == '>' then i + 1 else -1

  private def parseHtmlOpenTag(s: String, start: Int, end: Int): Int =
    // < tag-name (attr)* space* /? >
    var i = start + 1
    if i >= end || !isAsciiAlpha(Primitive.charAt(s, i)) then return -1
    i += 1

    while i < end && (isAsciiAlnum(Primitive.charAt(s, i)) || Primitive.charAt(s, i) == '-')
    do i += 1

    var done = false
    var failed = false

    while !done && !failed do
      val before = i

      while i < end && isSpacing(Primitive.charAt(s, i)) do i += 1

      if i >= end then failed = true
      else if Primitive.charAt(s, i) == '>' then done = true
      else if Primitive.charAt(s, i) == '/' then
        if i + 1 < end && Primitive.charAt(s, i + 1) == '>'
        then { i += 2; return i }
        else failed = true
      else
        // attribute requires preceding whitespace
        if i == before then failed = true
        else
          val attrEnd = parseHtmlAttribute(s, i, end)

          if attrEnd < 0 then failed = true else i = attrEnd

    if failed then -1 else if done then i + 1 else -1

  private inline def isAttrNameChar(c: Char): Boolean =
    isAsciiAlnum(c) || c == '_' || c == '.' || c == ':' || c == '-'

  private inline def isUnquotedValueChar(c: Char): Boolean =
    c != ' ' && c != '\t' && c != '\n' &&
      c != '"' && c != '\'' &&
      c != '=' && c != '<' && c != '>' && c != '`'

  private def parseHtmlAttribute(s: String, start: Int, end: Int): Int =
    var i = start
    val c = Primitive.charAt(s, i)
    if !(isAsciiAlpha(c) || c == '_' || c == ':') then return -1
    i += 1
    while i < end && isAttrNameChar(Primitive.charAt(s, i)) do i += 1

    // Optional value
    val nameEnd = i

    while i < end && isSpacing(Primitive.charAt(s, i)) do i += 1

    if i < end && Primitive.charAt(s, i) == '=' then
      i += 1

      while i < end && isSpacing(Primitive.charAt(s, i)) do i += 1

      if i >= end then return -1
      val q = Primitive.charAt(s, i)

      if q == '"' || q == '\'' then
        i += 1
        while i < end && Primitive.charAt(s, i) != q do i += 1
        if i >= end then return -1
        i + 1
      else
        // unquoted value: no whitespace, ", ', =, <, >, `
        val vstart = i
        while i < end && isUnquotedValueChar(Primitive.charAt(s, i)) do i += 1
        if i == vstart then -1 else i
    else
      nameEnd

  private def isAsciiUpper(c: Char): Boolean = c >= 'A' && c <= 'Z'

  case class InlineLinkBody(dest: Text, title: Optional[Text], end: Int)

  // Parse the body of an inline link `(dest "title")` starting at the `(`.
  // Returns the destination, optional title, and the index past the closing
  // `)`, or Unset if the body doesn't parse.
  def parseInlineLinkBody(s: String, start: Int, end: Int): Optional[InlineLinkBody] =
    if start >= end || Primitive.charAt(s, start) != '(' then return Unset
    var i = start + 1
    i = skipLinkWhitespace(s, i, end)

    val (dest: Text, afterDest: Int) =
      if i < end && Primitive.charAt(s, i) != ')' then
        (parseLinkDestination(s, i, end): @unchecked) match
          case Unset        => return Unset
          case d: DestMatch => (d.dest, d.end)
      else
        ("", i)

    i = afterDest
    val beforeWs = i
    i = skipLinkWhitespace(s, i, end)

    var title: Optional[Text] = Unset

    if i > beforeWs && i < end then
      (parseLinkTitle(s, i, end): @unchecked) match
        case t: TitleMatch =>
          title = t.title
          i = t.end

        case Unset =>
          // No title; rewind to before the inter-token whitespace
          i = beforeWs

    i = skipLinkWhitespace(s, i, end)
    if i >= end || Primitive.charAt(s, i) != ')' then return Unset
    InlineLinkBody(dest, title, i + 1)

  case class RefLabelMatch(label: Text, end: Int)

  case class LinkRefDefMatch(ref: Markdown.LinkRef, end: Int)

  // Parse a single CommonMark link reference definition, possibly spanning
  // multiple lines, starting at `start` of the (joined) source. Returns the
  // definition and the index past the LRD's last consumed character (which
  // is either a newline, `\0`, or `end`).
  def parseLinkRefDefMulti(s: String, start: Int, end: Int): Optional[LinkRefDefMatch] =
    var i = start
    // Skip up to 3 leading spaces (no tabs).
    var indent = 0
    while i < end && Primitive.charAt(s, i) == ' ' && indent < 4 do { i += 1; indent += 1 }
    if indent >= 4 then return Unset
    if i >= end || Primitive.charAt(s, i) != '[' then return Unset
    i += 1

    // Label: chars until `]`, allowing `\` escapes. Newlines allowed, but
    // not a blank line. Reject `[` inside.
    val labelStart = i
    var labelDone = false
    var sawContent = false

    while i < end && !labelDone do
      val c = Primitive.charAt(s, i)

      if c == ']' then labelDone = true
      else if c == '[' then return Unset
      else if c == '\\' && i + 1 < end then
        sawContent = true; i += 2
      else if c == '\n' then
        // Reject blank lines inside the label
        if i + 1 < end && Primitive.charAt(s, i + 1) == '\n' then return Unset
        i += 1
      else
        if c != ' ' && c != '\t' then sawContent = true
        i += 1

    if !labelDone then return Unset
    if !sawContent then return Unset
    val label = Primitive.substring(s, labelStart, i)
    i += 1  // skip ]

    if i >= end || Primitive.charAt(s, i) != ':' then return Unset
    i += 1

    // Skip whitespace incl. up to one newline before destination.
    i = skipLinkWhitespace(s, i, end)
    if i >= end then return Unset

    val destMatch = parseLinkDestination(s, i, end).absolve match
      case dest: DestMatch => dest
      case Unset           => return Unset

    val (destination, afterDest) = (destMatch.dest, destMatch.end)

    // Compute both options up front: dest-only (no title) and dest+title.
    // Prefer dest+title if its trailing content is valid; otherwise fall
    // back to dest-only. (Per CommonMark: a malformed title attempt doesn't
    // invalidate the LRD itself.)
    val noTitleEnd = checkLrdTrailing(s, afterDest, end)

    val tentativeWsEnd = skipLinkWhitespace(s, afterDest, end)

    val titleOpener =
      tentativeWsEnd < end &&
        { val c = Primitive.charAt(s, tentativeWsEnd); c == '"' || c == '\'' || c == '(' }

    var resultTitle: Optional[Text] = Unset
    var resultEnd: Int = -1

    if titleOpener then
      (parseLinkTitle(s, tentativeWsEnd, end): @unchecked) match
        case t: TitleMatch =>
          val titleTrailEnd = checkLrdTrailing(s, t.end, end)

          if titleTrailEnd >= 0 then
            resultTitle = t.title
            resultEnd = titleTrailEnd

        case Unset => ()

    if resultEnd < 0 then
      if noTitleEnd < 0 then return Unset
      resultEnd = noTitleEnd

    LinkRefDefMatch(Markdown.LinkRef(label, resultTitle, destination), resultEnd)

  // Returns the index past trailing spaces/tabs if `start` is followed only
  // by whitespace and a newline (or end-of-input), or -1 if there's other
  // content on the line.
  private def checkLrdTrailing(s: String, start: Int, end: Int): Int =
    var i = start
    while i < end && (Primitive.charAt(s, i) == ' ' || Primitive.charAt(s, i) == '\t') do i += 1
    if i >= end || Primitive.charAt(s, i) == '\n' then i else -1

  // Parse a reference link label `[label]` starting at the `[`. Returns the
  // raw label text (or empty for `[]`) and the index past the closing `]`,
  // or Unset if no valid label parses.
  def parseRefLabel(s: String, start: Int, end: Int): Optional[RefLabelMatch] =
    if start >= end || Primitive.charAt(s, start) != '[' then return Unset
    var i = start + 1
    val labelStart = i
    var done = false

    while i < end && !done do
      val c = Primitive.charAt(s, i)

      if c == ']' then done = true
      else if c == '[' then return Unset
      else if c == '\\' && i + 1 < end then i += 2
      else i += 1

    if !done then return Unset
    val label = if i == labelStart then "" else Primitive.substring(s, labelStart, i)
    RefLabelMatch(label, i + 1)

  // Skip whitespace allowed in link bodies — spaces, tabs, and up to one
  // newline (per CommonMark §6.6).
  private def skipLinkWhitespace(s: String, start: Int, end: Int): Int =
    var i = start
    var newlines = 0
    var done = false

    while i < end && !done do
      val c = Primitive.charAt(s, i)

      if c == ' ' || c == '\t' then i += 1
      else if c == '\n' && newlines < 1 then
        newlines += 1
        i += 1
      else
        done = true

    i
