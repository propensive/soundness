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

import scala.collection.mutable.ArrayBuffer

import anticipation.*
import denominative.*
import gossamer.*
import vacuous.*

// Mutable builder hierarchy for the block-parse pass. Containers hold a
// child buffer and "pass through" continuation lines (after stripping their
// own prefix) to the next-deeper open block. Leaves accumulate raw line
// content and finalize to a single `Layout` value.

private[punctuation] sealed trait BlockBuilder:
  val line: Ordinal

private[punctuation] sealed trait LeafBuilder extends BlockBuilder:
  def finish(refs: LinkRefs): Optional[Layout]

private[punctuation] sealed trait ContainerBuilder extends BlockBuilder:
  val children: ArrayBuffer[Layout] = ArrayBuffer()
  // Try to continue this container on the given line. Returns the remaining
  // (post-prefix) line content if it continues, or `Unset` if it doesn't.
  def tryContinue(line: Text): Optional[Text]
  def finish(refs: LinkRefs): Optional[Layout]
  // Whether a blank line at this point closes the container.
  def closesOnBlank: Boolean = false

// Document is the always-open root container; never closes until end-of-input.
private[punctuation] final class DocumentBuilder extends ContainerBuilder:
  val line: Ordinal = denominative.Prim
  def tryContinue(line: Text): Optional[Text] = line
  def finish(refs: LinkRefs): Optional[Layout] = Unset

// `> ` blockquote container.
private[punctuation] final class BlockQuoteBuilder(val line: Ordinal) extends ContainerBuilder:
  def tryContinue(line: Text): Optional[Text] =
    val s = line
    val n = s.length
    var i = 0
    var indent = 0
    while i < n && Primitive.charAt(s, i) == ' ' && indent < 4 do { i += 1; indent += 1 }
    if indent >= 4 || i >= n || Primitive.charAt(s, i) != '>' then return Unset
    i += 1
    val colAfterMarker = indent + 1
    var leftover = 0
    var startCol = colAfterMarker

    if i < n then
      Primitive.charAt(s, i) match
        case ' ' =>
          i += 1
          startCol = colAfterMarker + 1

        case '\t' =>
          // Tab follow: consume 1 visual col, leftover expansion becomes
          // residual spaces.
          val advance = 4 - (colAfterMarker & 3)
          leftover = advance - 1
          i += 1
          startCol = colAfterMarker + advance

        case _ => ()

    val rest = if i >= n then "" else Primitive.substring(s, i, n)
    ParserSupport.buildResidual(rest, startCol, leftover)

  def finish(refs: LinkRefs): Optional[Layout] =
    Layout.BlockQuote(line, children.toSeq*)

// A list item with a known content-indent column count. The marker has
// already been stripped by the dispatcher when the item was opened.
private[punctuation] final class ListItemBuilder(val line: Ordinal, val indent: Int)
extends ContainerBuilder:

  // Tracks blank lines for tight/loose detection at the list level.
  // [hidden-state] builder flag var in non-Stateful class
  @scala.caps.unsafe.untrackedCaptures
  var hadBlank: Boolean = false

  def tryContinue(line: Text): Optional[Text] =
    if ParserSupport.isBlank(line) then
      // a blank line continues the item; pass through empty. The dispatcher
      // sets `hadBlank` after determining the blank wasn't absorbed by a
      // nested code block.
      return ""
    // CommonMark §5.2: an empty list item that has seen a blank line cannot
    // accept further content. Returning Unset causes the dispatcher to close
    // the item; the residual then becomes content outside the list.
    if hadBlank && children.nil then return Unset
    // Strip `indent` visual cols of leading whitespace, allowing partial
    // consumption of a tab. Use buildResidual so the returned text starts
    // with leftover-tab expansion + further leading-tab expansion (with
    // absolute column positions preserved).
    val s = line
    val n = s.length
    var i = 0
    var col = 0

    while i < n && col < indent &&
      (Primitive.charAt(s, i) == ' ' || Primitive.charAt(s, i) == '\t')
    do
      if Primitive.charAt(s, i) == ' ' then col += 1 else col += 4 - (col & 3)

      i += 1

    if col < indent then return Unset
    val leftover = col - indent
    val tail = if i >= n then "" else Primitive.substring(s, i, n)
    ParserSupport.buildResidual(tail, col, leftover)

  def finish(refs: LinkRefs): Optional[Layout] =
    Layout.Paragraph(line)  // placeholder; lists assemble items, not Paragraph

// Bullet list container holding a sequence of `ListItemBuilder` children
// (each finalised to a `List[Layout]` for the `Layout.BulletList` items*).
private[punctuation] final class BulletListBuilder(val line: Ordinal, val marker: Char)
extends ContainerBuilder:

  // Each entry is the children of one list item, in document order.
  val items: ArrayBuffer[List[Layout]] = ArrayBuffer()
  // True if any blank line is observed between blocks of the list (between
  // items or between blocks within an item) — makes the list loose.
  // [hidden-state] builder flag var in non-Stateful class
  @scala.caps.unsafe.untrackedCaptures
  var loose: Boolean = false
  // Set when an item closes with hadBlank=true; the next sibling-item open
  // will promote this to `loose`.
  // [hidden-state]
  @scala.caps.unsafe.untrackedCaptures
  var pendingBlank: Boolean = false

  def tryContinue(line: Text): Optional[Text] = line

  def finish(refs: LinkRefs): Optional[Layout] =
    Layout.BulletList(line, !loose, items.toList*)

// Ordered list container; `delimiter` is `.` or `)`; `start` is the first
// item's number.
private[punctuation] final class OrderedListBuilder
  ( val line:      Ordinal,
    val start:     Int,
    val delimiter: '.' | ')' )
extends ContainerBuilder:
  val items: ArrayBuffer[List[Layout]] = ArrayBuffer()
  // [hidden-state] builder flag var in non-Stateful class
  @scala.caps.unsafe.untrackedCaptures
  var loose: Boolean = false
  // [hidden-state]
  @scala.caps.unsafe.untrackedCaptures
  var pendingBlank: Boolean = false

  def tryContinue(line: Text): Optional[Text] = line

  def finish(refs: LinkRefs): Optional[Layout] =
    val delim: Optional['.' | ')'] = delimiter
    Layout.OrderedList(line, start, !loose, delim, items.toList*)

private[punctuation] final class ParagraphBuilder(val line: Ordinal) extends LeafBuilder:
  private val lines: ArrayBuffer[Text] = ArrayBuffer()

  def addLine(text: Text): Unit =
    // CommonMark §4.8: leading whitespace on each line of a paragraph is
    // stripped before forming the paragraph's raw content. Trailing
    // whitespace is preserved per-line so the inline parser can detect
    // hard line breaks (two-trailing-spaces rule).
    val s = text
    val n = s.length
    var i = 0
    while i < n && (Primitive.charAt(s, i) == ' ' || Primitive.charAt(s, i) == '\t') do i += 1
    val stripped = if i == 0 then text else Primitive.substring(s, i, n)
    lines += stripped

  def isEmpty: Boolean = lines.nil

  // Stored after `extractLinkRefs` — the byte-position in the joined-lines
  // text where link-reference definitions end and paragraph content begins.
  // [hidden-state] builder state var in non-Stateful class
  @scala.caps.unsafe.untrackedCaptures
  private var linkRefEnd: Int = 0
  // [hidden-state]
  @scala.caps.unsafe.untrackedCaptures
  private var joinedText: String = ""

  private def joined: Text =
    if linkRefEnd >= joinedText.length then "" else Primitive.substring(joinedText, linkRefEnd)

  // Try to consume leading link reference definitions from the joined
  // paragraph text. CommonMark allows LRDs to span multiple lines, so the
  // parser works on the joined text rather than line-by-line.
  private def extractLinkRefs(refs: LinkRefs): Unit =
    val builder = TextBuilder()
    var first = true

    for line <- lines do
      if first then first = false else builder.append('\n')
      builder.append(line)

    joinedText = builder()

    val n = joinedText.length
    var pos = 0
    var keepGoing = true

    while keepGoing && pos < n do
      InlineSupport.parseLinkRefDefMulti(joinedText, pos, n) match
        case lr: InlineSupport.LinkRefDefMatch =>
          refs.add(lr.ref)
          pos = lr.end
          if pos < n && Primitive.charAt(joinedText, pos) == '\n' then pos += 1

        case _ =>
          keepGoing = false

    linkRefEnd = pos

  // Stores the joined raw paragraph text as a single `Prose.Textual`
  // placeholder. Inline parsing is deferred to a post-pass so link-reference
  // definitions discovered later in the document are visible.
  def finish(refs: LinkRefs): Optional[Layout] =
    extractLinkRefs(refs)

    if linkRefEnd >= joinedText.length then Unset else Layout.Paragraph(line, Prose.Textual(joined))

  // Setext headings rewrite an open paragraph as a heading; the underline
  // line itself is consumed by the dispatcher. Link reference definitions
  // at the start of the paragraph are extracted before promotion. Returns
  // Unset if the entire paragraph turned out to be link reference
  // definitions (the setext underline has nothing to promote).
  def toHeading(level: 1 | 2 | 3 | 4 | 5 | 6, refs: LinkRefs): Optional[Layout] =
    extractLinkRefs(refs)

    if linkRefEnd >= joinedText.length then Unset
    else Layout.Heading(line, level, Prose.Textual(joined))

private[punctuation] final class FencedCodeBlockBuilder
  ( val line:      Ordinal,
    val fenceChar: Char,
    val fenceLen:  Int,
    val indent:    Int,
    val info:      List[Text] )
extends LeafBuilder:
  private val content: ArrayBuffer[Text] = ArrayBuffer()

  def addLine(text: Text): Unit = content += text

  def finish(refs: LinkRefs): Optional[Layout] =
    val builder = TextBuilder()

    for line <- content do
      builder.append(line)
      builder.append('\n')

    Layout.CodeBlock(line, info, builder())

private[punctuation] final class IndentedCodeBlockBuilder(val line: Ordinal) extends LeafBuilder:
  // Holds raw content lines after stripping the 4-column indent. Trailing
  // blank lines are stripped at finish-time per the CommonMark spec.
  private val content: ArrayBuffer[Text] = ArrayBuffer()

  def addLine(text: Text): Unit = content += text

  def finish(refs: LinkRefs): Optional[Layout] =
    while content.nonEmpty && ParserSupport.isBlank(content.last) do content.dropRightInPlace(1)

    val builder = TextBuilder()

    for line <- content do
      builder.append(line)
      builder.append('\n')

    Layout.CodeBlock(line, Nil, builder())
