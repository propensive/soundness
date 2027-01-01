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
package tessellate


import anticipation.*
import denominative.*
import gossamer.*
import gossamer.Textual.concatenable
import hieroglyph.*
import polysyllabic.*
import rudiments.*
import symbolism.*

// Arranges a line of textual content within a fixed width: `wrap` flows a paragraph into
// width-bounded lines (breaking preferentially at hyphenation points, then at spaces, and
// honoring embedded hard line breaks), while `fit` confines a single line (truncating with an
// ellipsis or padding by alignment). All measurement is by grapheme cluster, so joiner-glued
// content (ZWJ emoji, flags, combining marks) and East Asian wide characters occupy their true
// display width under the contextual metric.
//
// Positions are char offsets into `content.plain`, sliced back out with `Textual.segment`, so
// the textual's element indexing must coincide with `plain`'s chars (true of `Text`, `Ascii`
// and `Teletype`; not of `Writing`, which indexes by grapheme).
object Flow:
  // Cumulative display width by grapheme cluster: entry `k` is the width of the first `k`
  // clusters. `boundaries` is `GraphemeBreak.boundaries(plain)`: each cluster's starting char
  // offset, with a final entry of `plain.length`.
  private def prefixWidths(plain: String, boundaries: Array[Int]^{})
    ( using measurable: Char is Measurable )
  :   Array[Int]^{} =

    val clusters = boundaries.length - 1
    val buffer = Array.allocate[Int](clusters + 1)
    var total = 0
    var i = 0
    buffer(0) = 0

    while i < clusters do
      total += clusterWidth(plain, boundaries.readUnchecked(i), boundaries.readUnchecked(i + 1))
      buffer(i + 1) = total
      i += 1

    Array.freeze(buffer)

  // Width of one grapheme cluster: the maximum width of its constituent codepoints, as in
  // `Grapheme.measurable` — combining marks ride on their base character, and joiner-glued
  // clusters (RI flag pairs, ZWJ emoji families) count once rather than per codepoint.
  private def clusterWidth(plain: String, start: Int, limit: Int)
    ( using measurable: Char is Measurable )
  :   Int =

    var max = 0
    var i = start

    while i < limit do
      val codepoint = Primitive.codePointAt(plain, i)

      val width =
        if java.lang.Character.charCount(codepoint) == 2
        then
          measurable.width(Primitive.charAt(plain, i)) +
            measurable.width(Primitive.charAt(plain, i + 1))

        else measurable.width(Primitive.charAt(plain, i))

      if width > max then max = width
      i += java.lang.Character.charCount(codepoint)

    max

  // The index of the cluster starting at char offset `position`, or `-1` if `position` is not
  // a cluster boundary.
  private def clusterAt(boundaries: Array[Int]^{}, position: Int): Int =
    var low = 0
    var high = boundaries.length - 1

    while low <= high do
      val mid = (low + high)/2
      val value = boundaries.readUnchecked(mid)

      if value == position then return mid
      else if value < position then low = mid + 1
      else high = mid - 1

    -1

  private def charMetric(using metric: Text is Measurable): Char is Measurable =
    char => metric.width(t"$char")

  // Flow `content` into lines no wider than `width`. Hard breaks (`\n`, `\r\n`) always force a
  // new line. When a soft break is needed, the latest hyphenation point of the overflowing
  // word that still fits (with `hyphen` appended) is preferred; failing that, the line wraps
  // at the last space; failing that, the over-long word runs on beyond `width`.
  //
  // `unbreakable` names spans of `content.plain` (char offsets, as `segment` takes them) that
  // must survive intact — a verbatim code sample amid prose. No soft break is admitted inside
  // one: its spaces are not break opportunities and its hyphenation points are ignored, so it
  // wraps as a single word, moving whole to the next line when it does not fit and running on
  // beyond `width` when it cannot. A hard break inside a span still breaks the line, since a
  // newline in verbatim content is one of its lines ending.
  def wrap[textual: Textual { type Result = Char }]
    ( content: textual, width: Int, hyphen: Text = "-", unbreakable: List[Interval] = Nil )
    ( using metric: Text is Measurable, hyphenation: Hyphenation )
  :   Sequence[textual] =

    given Char is Measurable = charMetric
    val plain = content.plain
    val boundaries = GraphemeBreak.boundaries(content.plain)
    val widths = prefixWidths(plain, boundaries)
    val clusters = boundaries.length - 1
    val hyphenText = textual(hyphen)
    val hyphenWidth = hyphen.metrics
    val leftMin = hyphenation.leftMin
    val rightMin = hyphenation.rightMin

    def charStart(cluster: Int): Int = boundaries.readUnchecked(cluster)

    // Whether the char offset `position` lies strictly inside `span`: either edge of a span is
    // a fine place to break, since the span is then whole on one side.
    def inside(span: Interval, position: Int): Boolean =
      span.start.n0 < position && position < span.limit.n0

    // Whether a line may end before `cluster`: a break there is inside no unbreakable span.
    def breakable(cluster: Int): Boolean =
      val position = charStart(cluster)
      unbreakable.all(!inside(_, position))

    // A space the line may be broken at; a space inside an unbreakable span is not one.
    def spaceBreak(cluster: Int): Boolean =
      Primitive.charAt(plain, charStart(cluster)) == ' ' && breakable(cluster)

    def segment(fromCluster: Int, toCluster: Int): textual =
      if fromCluster == toCluster then textual("")
      else content.segment(charStart(fromCluster).z thru charStart(toCluster).u)

    // A line emitted at a SOFT break: the break absorbs the spaces it broke on, so they are
    // dropped entirely. The walk skips space clusters without a width check (correctly — a
    // break there would absorb them), so a segment ending in spaces can exceed `width`.
    def line(fromCluster: Int, toCluster: Int): textual =
      var end = toCluster
      while end > fromCluster && Primitive.charAt(plain, charStart(end - 1)) == ' ' do end -= 1
      segment(fromCluster, end)

    // A line emitted at a hard break or at the end of the content, where no break consumed
    // the trailing spaces and they are therefore meaningful — a styled badge cell such as
    // `e"$Bg(green)( ✓ )"` depends on keeping all three cells, and the column was already
    // sized to include them (`natural` measures the full width). Spaces are dropped only as
    // far as the line's cell budget, which `Alignment.pad` cannot claw back afterwards
    // (padding never truncates).
    def budgeted(fromCluster: Int, toCluster: Int): textual =
      var end = toCluster

      while end > fromCluster && Primitive.charAt(plain, charStart(end - 1)) == ' ' &&
        widths.readUnchecked(end) - widths.readUnchecked(fromCluster) > width
      do end -= 1

      segment(fromCluster, end)

    def hardBreak(cluster: Int): Boolean =
      val char = Primitive.charAt(plain, charStart(cluster))
      char == '\n' || char == '\r'

    // The cluster after the end of the word containing `cluster` (the next breakable space or
    // hard break, or the end of the content); a space inside an unbreakable span is part of the
    // word.
    def wordEnd(cluster: Int): Int =
      var end = cluster
      while end < clusters && !spaceBreak(end) && !hardBreak(end) do end += 1
      end

    // The latest hyphenation point of the word spanning clusters [wordStart, wordEnd0) which,
    // measured from `lineStart` and with the hyphen appended, still fits in `width`; `-1` if
    // none does. Break offsets are char positions, admitted only on cluster boundaries.
    def hyphenationBreak(lineStart: Int, wordStart: Int, wordEnd0: Int): Int =
      val start = charStart(wordStart)

      val breaks =
        Hyphenation.breakPoints
          ( plain, start, charStart(wordEnd0) - start, hyphenation, leftMin, rightMin )

      var best = -1
      var index = 0

      while index < breaks.length do
        val candidate = clusterAt(boundaries, start + breaks.readUnchecked(index))

        if candidate > 0 && breakable(candidate) then
          val breakWidth =
            widths.readUnchecked(candidate) - widths.readUnchecked(lineStart) + hyphenWidth

          if breakWidth <= width && candidate > best then best = candidate

        index += 1

      best

    // Walk the clusters, accumulating display width since `lineStart`; `lastSpace` is the most
    // recent breakable space cluster on the current line (a space inside an unbreakable span
    // is an ordinary cluster, measured but never broken at). Each line is put after the last
    // in `lines`, the buffer the sequence is built in.
    @tailrec
    def recur(cluster: Int, lineStart: Int, lastSpace: Int, lines: Buffer[textual]^): Unit =
      if cluster >= clusters then
        if lineStart != cluster then lines.add(budgeted(lineStart, cluster))
      else if hardBreak(cluster) then
        lines.add(budgeted(lineStart, cluster))
        recur(cluster + 1, cluster + 1, cluster + 1, lines)
      else if spaceBreak(cluster) then
        recur(cluster + 1, lineStart, cluster, lines)
      else
        val widthSoFar = widths.readUnchecked(cluster + 1) - widths.readUnchecked(lineStart)

        if widthSoFar > width then
          val wordStart = if lastSpace > lineStart then lastSpace + 1 else lineStart
          val wordEnd0 = wordEnd(cluster)
          val breakAt = hyphenationBreak(lineStart, wordStart, wordEnd0)

          if breakAt > lineStart then
            lines.add(segment(lineStart, breakAt) + hyphenText)
            recur(breakAt, breakAt, breakAt, lines)
          else if lastSpace > lineStart then
            lines.add(line(lineStart, lastSpace))
            recur(lastSpace + 1, lastSpace + 1, lastSpace + 1, lines)
          else
            recur(cluster + 1, lineStart, lastSpace, lines)
        else
          recur(cluster + 1, lineStart, lastSpace, lines)

    if width < 1 then Sequence(content) else Sequence.build[textual](recur(0, 0, 0, _))

  // Truncate content wider than `width` cells, marking the cut with `ellipsis`; content that
  // already fits is returned unchanged. Truncation is by cluster, so a wide character never
  // straddles the cut.
  def shorten[textual: Textual { type Result = Char }]
    ( content: textual, width: Int, ellipsis: Text = "…" )
    ( using metric: Text is Measurable )
  :   textual =

    if content.plain.metrics <= width then content else
      given Char is Measurable = charMetric
      val plain = content.plain
      val boundaries = GraphemeBreak.boundaries(content.plain)
      val widths = prefixWidths(plain, boundaries)
      val room = (width - ellipsis.metrics).max(0)
      var keep = 0

      while keep < boundaries.length - 1 && widths.readUnchecked(keep + 1) <= room do keep += 1

      val kept =
        if keep == 0 then textual("")
        else content.segment(0.z thru boundaries.readUnchecked(keep).u)

      kept + textual(ellipsis)

  // Confine a single line of content to exactly `width` cells: content wider than `width` is
  // truncated with `shorten`; anything narrower is padded per `alignment`.
  def fit[textual: Textual { type Result = Char }]
    ( content:   textual,
      width:     Int,
      alignment: Alignment = Alignment.Left,
      ellipsis:  Text = "…",
      last:      Boolean = true )
    ( using metric: Text is Measurable )
  :   textual =

    alignment.pad(shorten(content, width, ellipsis), width, last)

  // Chop content into lines of at most `width` cells with no regard for word boundaries:
  // character flow, by cluster, as a terminal itself would wrap it.
  def chop[textual: Textual { type Result = Char }](content: textual, width: Int)
    ( using Text is Measurable )
  :   Sequence[textual] =

    given Char is Measurable = charMetric
    val plain = content.plain
    val boundaries = GraphemeBreak.boundaries(content.plain)
    val widths = prefixWidths(plain, boundaries)
    val clusters = boundaries.length - 1

    def segment(fromCluster: Int, toCluster: Int): textual =
      content.segment
        ( boundaries.readUnchecked(fromCluster).z thru boundaries.readUnchecked(toCluster).u )

    @tailrec
    def recur(cluster: Int, lineStart: Int, lines: Buffer[textual]^): Unit =
      if cluster >= clusters then
        if lineStart != cluster then lines.add(segment(lineStart, cluster))
      else if cluster > lineStart &&
        widths.readUnchecked(cluster + 1) - widths.readUnchecked(lineStart) > width
      then
        lines.add(segment(lineStart, cluster))
        recur(cluster + 1, cluster, lines)
      else
        recur(cluster + 1, lineStart, lines)

    if width < 1 || clusters == 0 then Sequence(content)
    else Sequence.build[textual](recur(0, 0, _))

  // The narrowest width into which `content` can wrap without overflow: the display width of
  // its widest space-delimited word (hard breaks also delimit).
  def minContent[textual: Textual { type Result = Char }](content: textual)
    ( using Text is Measurable )
  :   Int =

    given Char is Measurable = charMetric
    val plain = content.plain
    val boundaries = GraphemeBreak.boundaries(content.plain)
    val widths = prefixWidths(plain, boundaries)
    val clusters = boundaries.length - 1
    var max = 0
    var wordStart = 0
    var i = 0

    while i < clusters do
      val char = Primitive.charAt(plain, boundaries.readUnchecked(i))

      if char == ' ' || char == '\n' || char == '\r' then
        val wordWidth = widths.readUnchecked(i) - widths.readUnchecked(wordStart)
        if wordWidth > max then max = wordWidth
        wordStart = i + 1

      i += 1

    val tailWidth = widths.readUnchecked(clusters) - widths.readUnchecked(wordStart)
    if tailWidth > max then max = tailWidth
    max

  // The width `content` occupies unwrapped: the display width of its widest hard line.
  def natural[textual: Textual { type Result = Char }](content: textual)
    ( using Text is Measurable )
  :   Int =

    given Char is Measurable = charMetric
    val plain = content.plain
    val boundaries = GraphemeBreak.boundaries(content.plain)
    val widths = prefixWidths(plain, boundaries)
    val clusters = boundaries.length - 1
    var max = 0
    var lineStart = 0
    var i = 0

    while i < clusters do
      val char = Primitive.charAt(plain, boundaries.readUnchecked(i))

      if char == '\n' || char == '\r' then
        val lineWidth = widths.readUnchecked(i) - widths.readUnchecked(lineStart)
        if lineWidth > max then max = lineWidth
        lineStart = i + 1

      i += 1

    val tailWidth = widths.readUnchecked(clusters) - widths.readUnchecked(lineStart)
    if tailWidth > max then max = tailWidth
    max

  // Both intrinsic widths in one pass over the content.
  def metrics[textual: Textual { type Result = Char }](content: textual)
    ( using Text is Measurable )
  :   Metrics =

    Metrics(minContent(content), natural(content))
