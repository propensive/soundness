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
package caesura

import scala.caps
import scala.compiletime.*

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import escritoire.*
import gossamer.*
import hieroglyph.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import turbulence.*
import vacuous.*
import zephyrine.*
import murmuration.to

object Sheet:
  // A cell's place in a sheet: its row, and the name of its column. A decoder that reads a
  // product from a row accrues its errors against this focus.
  case class Cell(ordinal: Ordinal, column: Text)

  private enum State:
    case Fresh, Quoted, DoubleQuoted

  given abstractable: (Codepage, Dsv.Format)
  =>  Sheet is Abstractable across HttpStreams to HttpStreams.Content =

    new Abstractable:
      type Self = Sheet
      type Domain = HttpStreams
      type Result = HttpStreams.Content

      def genericize(dsv: Sheet): HttpStreams.Content =
        val mediaType: Text =
          dsv.format.let(_.delimiter) match
            case '\t' => t"text/tab-separated-values"
            case _    => t"text/csv"

        val stream: (Stream[Data] over Credit)^ =
          dsv.source[Text].via(summon[Codepage])

        (mediaType, HttpStreams.Body(stream.chain))

  given tabular: Sheet is Tabular[Text]:
    type Element = Dsv

    def rows(value: Sheet): List[Dsv] = value.rows.to[List]

    def table(dsv: Sheet): Scaffold[Dsv, Text] =
      val columns: List[Text] =
        dsv.columns.let(_.to[List]).or:
          dsv.rows.head.let: head => (1 to head.data.length).to(List).map(_.show)

        . or(Nil)

      Scaffold[Dsv]
        ( ( columns.map: name =>
              Column[Dsv, Text, Text](name, sizing = columnar.Collapsible(0.5))
                ( _[Text](name).or(t"") ) )* )

  // Captures the tactic it raises through, and the tasks of a `Dsv.Parallelism` which has
  // them. A sheet is read from its source as it arrives, a block at a time, unless it may be
  // read in parts, which needs all its text: then the text is gathered first.
  given aggregable: (format: Dsv.Format)
  =>  ( tactic: Tactic[Dsv.Error], parallelism: Dsv.Parallelism^ )
  =>  ( (Sheet is Aggregable by Text)^{tactic, parallelism} ) =
    new Aggregable:
      type Self = Sheet
      type Operand = Text

      def aggregate(text: Chain[Text]): Sheet =
        if parallelism.divides then entire(Aggregable.textText.aggregate(text))
        else sheet(parseRows(Stream(text)))

      override def accept(consume stream: (Stream[Text] over Credit)^): Sheet =
        if parallelism.divides then entire(Aggregable.textText.accept(stream))
        else sheet(parseRows(stream))

      private def sheet(consume iterator: Iterator[Dsv]^): Sheet =
        assemble(iterator.to[Array], format)

  // Text which is all in memory is read where it is, and not as a stream of one chunk: the
  // `Readable.dataData` precedent. Concrete in `Text`, so it is chosen before the pipeline
  // `Readable` composes from `aggregable`, for its specificity. This is where a sheet may be
  // read in parts with no copy of its text: the `Dsv.Parallelism` is asked first, and
  // declines a sheet it would not divide, or could not.
  given readable: (format: Dsv.Format)
  =>  ( tactic: Tactic[Dsv.Error], parallelism: Dsv.Parallelism^ )
  =>  ( (Text is Readable to Sheet)^{tactic, parallelism} ) =
    text => entire(text)

  given showable: Dsv.Format => Sheet is Showable = _.rows.to[List].map(_.show).join(t"\n")

  // The `Showable` above needs a `Dsv.Format` to know which delimiter to write and which cells
  // to quote, and it produces the serialized form — in which a cell containing a delimiter is
  // indistinguishable from two cells. Inspection needs no format: each row's cells are shown
  // as inspected `Text`s inside `⟨ ⟩`, the rows inside `⟦ ⟧` (the sheet is ordered), preceded
  // by the column headings and the format, if either is set.
  given inspectable: [sheet <: Sheet] => sheet is Inspectable = sheet =>
    def cells(row: Array[Text]^{}): Text =
      row.to[List].map(_.inspect).join(t"⟨ ", t" ", t" ⟩")

    val rows = sheet.rows.to[List].map { row => cells(row.data) }.join(t"⟦", t", ", t"⟧")
    val columns = sheet.columns.lay(t"○")(cells(_))

    t"Sheet(format:${sheet.format.lay(t"○")(_.inspect)} ╱ columns:$columns ╱ rows:$rows)"

  given streamable: Dsv.Format => Sheet is Streamable by Text over Credit = sheet =>
    Stream(sheet.rows.map(_.show+t"\n").to[Chain])

  // The sheet of a text which is all in memory: read in parts, where the `Dsv.Parallelism`
  // would, and could; and by one parser otherwise.
  private[caesura] def entire(text: Text)
    ( using format:      Dsv.Format,
            parallelism: Dsv.Parallelism^,
            tactic:      Tactic[Dsv.Error] )
  :   Sheet =

    parallelism.attempt(text, format).or(whole(text))

  // The class of a cell, for the array each row is copied to. It is found once, here: found
  // for each row, as it is where an array of an opaque type is made, it is looked up through
  // a `ClassValue`, which takes a lock, and the tasks which read the parts of one sheet at
  // once would spend more of their time waiting for that lock than reading.
  private val cell: ClassTag[Text] = summon[ClassTag[Text]]

  // The headings a sheet was read under: each in the order of its column, and the column
  // each names.
  private[caesura] final class Headings(val names: Array[Text]^{}, val indices: Map[Text, Int])

  // What a parser loads which is given all its text at once: nothing more.
  private[caesura] val exhausted: () -> Optional[Text] = () => Unset

  // The sheet read by one parser.
  private[caesura] def whole(text: Text)(using format: Dsv.Format, tactic: Tactic[Dsv.Error])
  :   Sheet =

    val parser: Parser^ = Parser(exhausted)
    parser.resume(text, 0, Unset)
    assemble(rowIterator(parser).to[Array], format)

  private[caesura] def assemble(rows: Array[Dsv]^{}, format: Dsv.Format): Sheet =
    if format.header then Sheet(rows, format, rows.head.let(_.header)) else Sheet(rows, format)

  // Parse rows from a pull endpoint as a single-consumer iterator, one
  // block-credit refill per chunk. Each call builds a fresh parser over the
  // stream; the iterator owns both for its lifetime.
  private[caesura] def parseRows(consume stream: (Stream[Text] over Credit)^)
    ( using format: Dsv.Format, tactic: Tactic[Dsv.Error], buffering: Buffering )
  :   Iterator[Dsv]^ =

    val block = buffering.capacity(Substrate.Chars)

    rowIterator:
      Parser: () =>
        stream.refill(Credit(block)) match
          case count: Int =>
            val text = stream.lend: region => range => region.materialize(range.capped(count))
            stream.skip(count)
            text

          case _ =>
            Unset

  // Constructed in a helper: a local binding of the fresh parser would hide it
  // from the anonymous class (the statement rule); consume parameters carry
  // explicit capture sets and hide nothing.
  // A token reader for direct (AST-free) parsing, over a fresh parser: the
  // `Dsv.Parsable` counterpart of `parseRows`. Same rim discipline as above.
  private[caesura] def directReader(consume stream: (Stream[Text] over Credit)^)
    ( using format: Dsv.Format, tactic: Tactic[Dsv.Error], buffering: Buffering )
  :   DsvReader^ =

    val block = buffering.capacity(Substrate.Chars)

    DsvReader(format = format, tactic = tactic, parser =
      Parser: () =>
        stream.refill(Credit(block)) match
          case count: Int =>
            val text = stream.lend: region => range => region.materialize(range.capped(count))
            stream.skip(count)
            text

          case _ =>
            Unset)

  private def rowIterator(consume parser: Parser^): Iterator[Dsv]^ =
    new Iterator[Dsv]:
      private var row: Dsv = Universal.cast[Dsv](null)

      update def advance(): Boolean = parser.nextRow().lay(false): next =>
        row = next
        true

      def current: Dsv = row

  private[caesura] class Parser(load: () => Optional[Text])
    ( using format: Dsv.Format, tactic: Tactic[Dsv.Error] )
  extends caps.ExclusiveCapability, caps.Stateful:
    private var current: String = ""
    private var currentLen: Int = 0
    private var pos: Int = 0
    private var consumed: Int = 0
    private var rowOrdinal: Ordinal = Prim
    private val builder: TextBuilder^ = TextBuilder(64)
    private val cellsBuf: Scroll[Text] = Scroll[Text]()
    private var state: State = State.Fresh
    private var headings: Optional[Map[Text, Int]] = Unset
    private var names: Optional[Array[Text]^{}] = Unset

    private val delim: Char = format.delimiter
    private val quoteChar: Char = format.quote
    private val isHeader: Boolean = format.header

    update private def loadChunk(): Boolean =
      if pos < currentLen then true else
        var continue = true
        var result = false

        while continue do
          val next = load()

          if next.absent then continue = false else
            consumed += currentLen
            current = next.or(t"").s
            currentLen = current.length
            pos = 0

            if currentLen > 0 then
              continue = false
              result = true

        result

    update private def closeCell(): Unit =
      cellsBuf.append(builder())
      builder.clear()

    // The completed row's cells remain in `cellsBuf` (reused across rows):
    // the direct parser reads them in place; `materialize()` copies them out
    // for the `Dsv` row path.
    update private def endRow(): Unit =
      rowOrdinal = rowOrdinal.next

    private[caesura] def cellCount: Int = cellsBuf.length

    private[caesura] def cellAt(index: Int): Optional[Text] =
      if index >= 0 && index < cellsBuf.length then cellsBuf(index) else Unset

    private[caesura] def columnIndex(name: Text): Optional[Int] =
      headings.let(_(name))

    private[caesura] def materialize(): Dsv =
      val n = cellsBuf.length
      val arr = Array.allocate[Text](n)(using cell)
      cellsBuf.copy(arr.raw, 0)
      Dsv(Array.freeze(arr), headings, names)

    // Scan ahead in Fresh state for the next delimiter, quote, or line-ending,
    // bulk-appending the run of regular characters in one operation, then
    // dispatch on the trigger char. Returns true when a row has just been
    // closed (its cells left in `cellsBuf`).
    update private def scanFresh(): Boolean =
      val str = current
      val len = currentLen
      val d = delim
      val q = quoteChar
      val s = pos
      var p = s

      while p < len do
        val ch = str.charAt(p)

        if ch == d || ch == q || ch == '\n' || ch == '\r' then
          if p > s then builder.append(str.tt, s, p)
          pos = p + 1

          if ch == d then
            closeCell()
            return false
          else if ch == q then
            if builder.length > 0 then
              val reason = Dsv.Error.Reason.MisplacedQuote
              // Pre-read into locals: the error's context-function argument may
              // not read the parser's state from inside `raise`'s
              // capture-polymorphic parameter.
              val row = rowOrdinal
              val cell = cellsBuf.length.z
              val position = consumed + p
              raise(Dsv.Error(format, reason, row, cell, position))

            state = State.Quoted
            return false
          else
            if cellsBuf.isEmpty && builder.length == 0 then return false
            else
              closeCell()
              endRow()
              return true

        p += 1

      if p > s then builder.append(str.tt, s, p)
      pos = p
      false

    // Scan ahead in Quoted state for the next quote, bulk-appending all other
    // characters (including delimiters and newlines) verbatim.
    update private def scanQuoted(): Unit =
      val str = current
      val len = currentLen
      val q = quoteChar
      val s = pos
      var p = s
      while p < len && str.charAt(p) != q do p += 1
      if p > s then builder.append(str.tt, s, p)

      if p < len then
        pos = p + 1
        state = State.DoubleQuoted
      else
        pos = p

    update private def handleDoubleQuoted(): Boolean =
      val ch = current.charAt(pos)
      pos += 1

      if ch == quoteChar then
        builder.append(quoteChar)
        state = State.Quoted
        false
      else if ch == delim then
        closeCell()
        state = State.Fresh
        false
      else if ch == '\n' || ch == '\r' then
        closeCell()
        state = State.Fresh
        endRow()
        true
      else
        builder.append(ch)
        false

    // Parse the next row into `cellsBuf`, returning false at the end of the
    // input. The previous row's cells are discarded on entry.
    private[caesura] update def advance(): Boolean =
      cellsBuf.clear()

      while loadChunk() do
        val complete: Boolean = state match
          case State.Fresh        => scanFresh()
          case State.Quoted       => scanQuoted(); false
          case State.DoubleQuoted => handleDoubleQuoted()

        if complete then return true

      if !cellsBuf.isEmpty || builder.length > 0 then
        closeCell()
        endRow()
        true
      else
        false

    // Advance to the next DATA row: when the format has a header, the first
    // parsed row is consumed into `headings` so data rows can be addressed by
    // column name.
    private[caesura] update def advanceData(): Boolean =
      if advance() then
        if isHeader && headings.absent then
          adopt()
          advanceData()
        else
          true
      else
        false

    // The row just read becomes the headings: every one of them in the order of its column,
    // and the column each names, which for a heading that is repeated is the last it heads.
    update private def adopt(): Unit =
      val array = Array.allocate[Text](cellsBuf.length)(using cell)
      cellsBuf.copy(array.raw, 0)
      names = Array.freeze(array)

      headings = Map.build[Text, Int]: columns =>
        var i = 0

        while i < cellsBuf.length do
          columns(cellsBuf(i)) = i
          i += 1

    // Begins at `start` in `text`, which is all the input there is, as at the start of a row,
    // under headings which have been read already, if any have.
    private[caesura] update def resume(text: Text, start: Int, columns: Optional[Headings])
    :   Unit =

      current = text.s
      currentLen = current.length
      pos = start
      consumed = 0
      state = State.Fresh
      builder.clear()
      cellsBuf.clear()
      headings = columns.let(_.indices)
      names = columns.let(_.names)

    private[caesura] def columns: Optional[Headings] =
      names.let: names => headings.let(Headings(names, _))

    // Passes the line breaks which follow a row, each of them an empty line, which is no row:
    // the position it returns is where the next row begins, or the end of the input.
    private[caesura] update def margin(): Int =
      val text = current.tt

      pos =
        text.survey: surveyor =>
          surveyor.take(pos)
          surveyor.pace(Division.break(_))
          surveyor.passed

      consumed + pos

    // Reads the row of headings of a format which has one, and returns where the rows begin.
    private[caesura] update def heading(): Int =
      if isHeader && headings.absent && advance() then adopt()
      margin()

    // The next data row, or `Unset` at the end of the input.
    update def nextRow(): Optional[Dsv] =
      if advanceData() then materialize() else Unset

// A fully-instantiated sheet of DSV data: every row is in memory, replayable
// and indexable. The streaming counterpart is `stream.rows`, an
// `Iterator[Dsv]` over a live pull endpoint, which never builds a `Sheet`.
case class Sheet
  ( rows:    Array[Dsv]^{},
    format:  Optional[Dsv.Format]    = Unset,
    columns: Optional[Array[Text]^{}] = Unset )
derives Discernible:

  def as[value](using decodable: (value is Decodable in Dsv)^)
    ( using Tactic[Dsv.Error], Foci[Sheet.Cell] )
  :   List[value] =

    rows.to[List].map(_.as[value])
