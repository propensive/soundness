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

import soundness.*

import rudiments.Scroll

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import threads.virtualThreads
import probates.cancelProbate

// A sheet cut into parts, each part read on its own and the parts followed one to the next,
// must be the sheet one parser reads. These tests cut small sheets of every awkward shape at
// every place, whether or not a row begins there, and at many sets of places.
object DivisionTests extends Suite("dsv-division", m"Caesura sheets read in parts") uses soundness.threads:
  // A sheet is written with `¶` for a line feed and `¬` for a carriage return.
  def sheet(text: String): String = text.replace("¶", "\n").nn.replace("¬", "\r").nn

  def cells(row: Array[Text]^{}): String =
    val builder = new java.lang.StringBuilder
    builder.append("<")

    row.each: cell =>
      builder.append(cell.s.length)
      builder.append(":")
      builder.append(cell.s)
      builder.append("|")

    builder.append(">")
    Universal.toString(builder).nn

  // Everything a sheet holds: its headings, and each row's cells and the headings it is
  // read under.
  def describe(sheet: Sheet): String =
    val builder = new java.lang.StringBuilder
    builder.append(sheet.columns.lay("-")(cells(_)))

    sheet.rows.each: row =>
      builder.append(";")
      builder.append(cells(row.data))
      builder.append(row.header.lay("-")(cells(_)))

    Universal.toString(builder).nn

  // What one parser makes of a sheet whose text is all in memory, or that it is in error.
  def whole(text: String)(using Dsv.Format): String =
    try describe(text.tt.read[Sheet]) catch case error: Dsv.Error => "error"

  // A text as it would arrive from a source which is read a block at a time.
  def blocks(text: String, size: Int): Chain[Text] =
    def recur(start: Int): List[Text] =
      if start >= text.length then Nil
      else text.substring(start, (start + size).min(text.length)).nn.tt :: recur(start + size)

    recur(0).to[Chain]

  // What one parser makes of a sheet which arrives five characters at a time.
  def streamed(text: String)(using Dsv.Format): String =
    try describe(blocks(text, 5).read[Sheet]) catch case error: Dsv.Error => "error"

  // A `Dsv.Parallelism` which reads nothing, and counts the sheets it is asked to.
  class Witness(divided: Boolean) extends Dsv.Parallelism:
    val asked: java.util.concurrent.atomic.AtomicInteger =
      new java.util.concurrent.atomic.AtomicInteger(0)

    private[caesura] def divides: Boolean = divided

    private[caesura] def attempt(text: Text, format: Dsv.Format): Optional[Sheet] =
      asked.incrementAndGet()
      Unset

  def scroll(first: Int): Scroll[Int] =
    val scroll: Scroll[Int] = Scroll()
    scroll.append(first)
    scroll

  // What a sheet is which is cut at exactly the places given, wherever they fall: "declined"
  // if it could not be read in parts.
  def forced(text: String, places: Scroll[Int])(using format: Dsv.Format): String =
    Division.read(text.tt, places, format).lay("declined"): joined =>
      describe(Sheet.assemble(joined.rows, format))

  // What a sheet is which is cut where the scan from each of the places given finds the start
  // of a row.
  def scanned(text: String, places: Scroll[Int])(using format: Dsv.Format): String =
    Division.prelude(text.tt, format).lay("declined"): prelude =>
      forced(text, Division.cuts(text.tt, prelude.origin, places, format))

  // A sheet in error must be declined however it is cut.
  def right(found: String, expected: String): Boolean =
    if expected == "error" then found == "declined" else found == expected

  // The sets of places, among those which `sets` visits, at which a sheet read in parts is
  // not what it is read whole: none, for a parser which is right.
  def faults(text: String, read: (String, Scroll[Int]) => String)
    ( sets: (Scroll[Int] => Unit) => Unit )
    ( using Dsv.Format )
  :   String =

    val expected = whole(text)
    val builder = new java.lang.StringBuilder
    var count = 0

    sets: places =>
      val found = read(text, places)

      if !right(found, expected) then
        count += 1

        if count <= 3 then
          builder.append("at ")
          var index = 0

          while index < places.length do
            builder.append(places(index))
            builder.append(" ")
            index += 1

          builder.append("found ")
          builder.append(found)
          builder.append("; ")

    if count > 3 then
      builder.append(count - 3)
      builder.append(" more")

    Universal.toString(builder).nn

  // Every place on its own.
  def singles(text: String)(visit: Scroll[Int] => Unit): Unit =
    var place = 1

    while place < text.length do
      visit(scroll(place))
      place += 1

  // Parts of every equal length, from one character to the whole.
  def strides(text: String)(visit: Scroll[Int] => Unit): Unit =
    var stride = 1

    while stride < text.length do
      val places: Scroll[Int] = Scroll()
      var place = stride

      while place < text.length do
        places.append(place)
        place += stride

      visit(places)
      stride += 1

  // Every pair of places.
  def pairs(text: String)(visit: Scroll[Int] => Unit): Unit =
    var first = 1

    while first < text.length do
      var second = first + 1

      while second < text.length do
        val places = scroll(first)
        places.append(second)
        visit(places)
        second += 1

      first += 1

  // Sets of places chosen by a generator which always chooses the same.
  def scattered(text: String, sets: Int)(visit: Scroll[Int] => Unit): Unit =
    var seed = 0x2545F4914F6CDD1DL
    var set = 0

    while set < sets do
      val places: Scroll[Int] = Scroll()
      var place = 0

      while place < text.length do
        seed ^= seed << 13
        seed ^= seed >>> 7
        seed ^= seed << 17
        place += 1 + ((seed >>> 33)%(1 + text.length/(1 + set%7))).toInt
        if place < text.length then places.append(place)

      visit(places)
      set += 1

  // Where rows begin, by a reading of the whole text which keeps nothing else: `flags(n)` is
  // whether a row begins at `n`.
  def starts(text: String)(using format: Dsv.Format): scala.Array[Boolean] =
    val flags = new scala.Array[Boolean](text.length + 1)
    var state = 0
    var pending = false
    var index = 0

    while index < text.length do
      val char = text.charAt(index)
      val break = char == '\n' || char == '\r'

      if state != 1 && !break && pending then
        flags(index) = true
        pending = false

      state match
        case 0 =>
          if char == format.delimiter then ()
          else if char == format.quote then state = 1
          else if break then pending = true

        case 1 =>
          if char == format.quote then state = 2

        case _ =>
          if char == format.quote then state = 1
          else if char == format.delimiter then state = 0
          else if break then
            state = 0
            pending = true

      index += 1

    flags

  // How many places there are from which the scan finds a row to begin where none does.
  def miscuts(text: String)(using format: Dsv.Format): Int =
    val flags = starts(text)
    var count = 0
    var from = 1

    while from < text.length do
      val cut = Division.cut(text.tt, from, text.length, format)
      if cut >= 0 && !flags(cut) then count += 1
      from += 1

    count

  // How many of the places a row begins at are found by the scan from the place before.
  def found(text: String)(using format: Dsv.Format): Int =
    val flags = starts(text)
    var count = 0
    var from = 2

    while from < text.length do
      if flags(from) && Division.cut(text.tt, from - 1, text.length, format) == from then count += 1
      from += 1

    count

  def rows(text: String)(using format: Dsv.Format): Int =
    val flags = starts(text)
    var count = 0
    var from = 2

    while from < text.length do
      if flags(from) then count += 1
      from += 1

    count

  // Sheets of the usual kinds, in which a quote is only ever where a sheet should have one.
  val plain = sheet("hamlet,5,true¶macbeth,5,true¶puck,1,false¶lear,5,true¶")
  val ragged = sheet("hamlet,5¶macbeth¶puck,1,false,athens¶lear,5")
  val returns = sheet("hamlet,5¬¶macbeth,5¬¶puck,1¬¶lear,5¬¶")
  val blanks = sheet("¶¶hamlet,5¶¶¶macbeth,5¶¬¶¬puck,1¶¶")
  val empties = sheet(",,¶,\"\",¶\"\",,¶,,\"\"¶")
  val single = sheet("hamlet¶macbeth¶¶puck¶lear")
  val quoted = sheet("\"hamlet\",\"prince of denmark\"¶\"macbeth\",\"thane, then king\"¶")
  val doubled = sheet("\"say \"\"ay\"\", or \"\"no\"\"\",1¶\"\"\"puck\"\"\",2¶\"a \"\"\",3¶")

  val verses =
    sheet("\"to be,¶or not to be\",\"that is¶the question\"¶")+
      sheet("ophelia,\"get thee¶¶to a nunnery\"¶")

  val mixed = sheet("1,\"a¶b\",2¶3,\"c,d\",4¶\"e\"\"f\",5,¶6,\"¶\",7¬¶8,9,\"g¬¶h\"¶")

  val usual: List[(Text, String)] =
    List
      ( t"plain"   -> plain,
        t"ragged"  -> ragged,
        t"returns" -> returns,
        t"blanks"  -> blanks,
        t"empties" -> empties,
        t"single"  -> single,
        t"quoted"  -> quoted,
        t"doubled" -> doubled,
        t"verses"  -> verses,
        t"mixed"   -> mixed )

  // Sheets which a parser reads without complaint, and which mislead a reader who begins in
  // the middle: more after a closing quote, a quote which is never closed, and quoted cells
  // which look like rows of their own.
  val trailing = sheet("\"hamlet\"x,1¶\"mac\"beth,2¶\"puck\"\"\"y,3¶lear,4¶")
  val unclosed = sheet("hamlet,5¶\"macbeth,5¶puck,1¶lear,5¶")
  val rowlike = sheet("x,\"1,2¶3,4¶5,6¶\",y¶7,8¶9,10¶11,12¶")
  val edged = sheet("\"a¶b,\",1,2¶3,4¶5,6¶7,8¶")
  val quotes = sheet("\"\"\"\",\"\"\"\"\"\"¶\"\",\"\"\"\"¶\"¶\"\"¶\"¶")

  // Sheets in which a quote is misplaced: an error, which reading in parts must leave to be
  // reported by a reading of the whole.
  val misplaced = sheet("hamlet,pr\"ince¶macbeth,thane¶puck,sprite¶")
  val late = sheet("a,b¶c,d¶ef,g\"h¶i,j¶k,l¶")

  val every: List[(Text, String)] =
    List
      ( t"plain"     -> plain,
        t"ragged"    -> ragged,
        t"returns"   -> returns,
        t"blanks"    -> blanks,
        t"empties"   -> empties,
        t"single"    -> single,
        t"quoted"    -> quoted,
        t"doubled"   -> doubled,
        t"verses"    -> verses,
        t"mixed"     -> mixed,
        t"trailing"  -> trailing,
        t"unclosed"  -> unclosed,
        t"rowlike"   -> rowlike,
        t"edged"     -> edged,
        t"quotes"    -> quotes,
        t"misplaced" -> misplaced,
        t"late"      -> late )

  // The headings of a sheet which has them: no two the same.
  val headings = "act,scene,line,speaker,word\n"

  // A sheet of many rows, some of them with cells which are quoted and run over lines.
  def cast(rows: Int): String =
    val builder = new java.lang.StringBuilder
    var row = 0

    while row < rows do
      builder.append(row)
      builder.append(",")
      builder.append(if row%3 == 0 then "\"speech, of\nmany \"\"lines\"\"\"" else "aside")
      builder.append(",")
      builder.append(row*7%13)
      builder.append(if row%5 == 0 then "\r\n" else "\n")
      row += 1

    Universal.toString(builder).nn

  def run(): Unit =
    suite(m"Reading a sheet from its text"):
      import dsvFormats.csvFormat

      every.each: (name, text) =>
        test(m"The text is read as a stream of it is ($name)"):
          whole(text)
        . assert(_ == streamed(text))

      test(m"A misplaced quote is the same error in text as in a stream of it"):
        val text = "puck,sprite\noberon,ki\"ng\ntitania,queen\n"
        capture[Dsv.Error](text.tt.read[Sheet])
      . assert: error =>
          val text = "puck,sprite\noberon,ki\"ng\ntitania,queen\n"
          error == capture[Dsv.Error](blocks(text, 5).read[Sheet])

      test(m"The text of a sheet with headings is read as a stream of it is"):
        import dsvFormats.csvWithHeaderFormat
        every.map { (name, text) => whole(headings+text) }
      . assert: found =>
          import dsvFormats.csvWithHeaderFormat
          found == every.map { (name, text) => streamed(headings+text) }

    suite(m"The scan for the start of a row"):
      import dsvFormats.csvFormat

      usual.each: (name, text) =>
        test(m"No row is found to begin where none does ($name)"):
          miscuts(text)
        . assert(_ == 0)

        test(m"A row is found from the place before it ($name)"):
          found(text)
        . assert(_ == rows(text))

    suite(m"Cut at any place"):
      import dsvFormats.csvFormat

      every.each: (name, text) =>
        test(m"A sheet cut once, anywhere, is the sheet ($name)"):
          faults(text, forced(_, _))(singles(text))
        . assert(_ == "")

        test(m"A sheet cut into equal parts of every length is the sheet ($name)"):
          faults(text, forced(_, _))(strides(text))
        . assert(_ == "")

        test(m"A sheet cut twice, anywhere, is the sheet ($name)"):
          faults(text, forced(_, _))(pairs(text))
        . assert(_ == "")

        test(m"A sheet cut at scattered places is the sheet ($name)"):
          faults(text, forced(_, _))(scattered(text, 400))
        . assert(_ == "")

    suite(m"Cut where the scan finds a row"):
      import dsvFormats.csvFormat

      every.each: (name, text) =>
        test(m"A sheet cut from one place is the sheet ($name)"):
          faults(text, scanned(_, _))(singles(text))
        . assert(_ == "")

        test(m"A sheet cut from places at every stride is the sheet ($name)"):
          faults(text, scanned(_, _))(strides(text))
        . assert(_ == "")

        test(m"A sheet cut from scattered places is the sheet ($name)"):
          faults(text, scanned(_, _))(scattered(text, 400))
        . assert(_ == "")

      usual.each: (name, text) =>
        test(m"Every part of a usual sheet is followed ($name)"):
          val format = summon[Dsv.Format]
          var wasted = 0

          Division.prelude(text.tt, format).let: prelude =>
            strides(text): places =>
              val cuts = Division.cuts(text.tt, prelude.origin, places, format)

              Division.read(text.tt, cuts, format).let: joined =>
                if joined.links != cuts.length + 1 then wasted += 1

          wasted
        . assert(_ == 0)

    suite(m"Other formats"):
      every.each: (name, text) =>
        test(m"A sheet with headings, cut anywhere, is the sheet ($name)"):
          import dsvFormats.csvWithHeaderFormat
          val headed = headings+text
          val once = faults(headed, forced(_, _))(singles(headed))
          once+faults(headed, scanned(_, _))(strides(headed))
        . assert(_ == "")

        test(m"A sheet of tabs, cut anywhere, is the sheet ($name)"):
          import dsvFormats.tsvFormat
          val tabs = text.replace(",", "\t").nn
          faults(tabs, forced(_, _))(singles(tabs))+faults(tabs, scanned(_, _))(strides(tabs))
        . assert(_ == "")

    suite(m"Reading with tasks"):
      import dsvFormats.csvFormat
      val long = cast(3000)

      test(m"A sheet is read by four tasks as it is by one"):
        supervise:
          given (Dsv.Parallelism^) = Dsv.Parallelism(4, 64)
          describe(long.tt.read[Sheet])
      . check(_ == whole(long))

      test(m"A sheet is read by seven tasks as it is by one"):
        supervise:
          given (Dsv.Parallelism^) = Dsv.Parallelism(7, 64)
          describe(long.tt.read[Sheet])
      . check(_ == whole(long))

      test(m"A sheet with headings is read by tasks as it is by one"):
        import dsvFormats.csvWithHeaderFormat

        supervise:
          given (Dsv.Parallelism^) = Dsv.Parallelism(4, 64)
          describe((headings+long).tt.read[Sheet])
      . check: found =>
          import dsvFormats.csvWithHeaderFormat
          found == whole(headings+long)

      test(m"A sheet with a heading repeated is read by tasks as it is by one"):
        import dsvFormats.csvWithHeaderFormat

        supervise:
          given (Dsv.Parallelism^) = Dsv.Parallelism(4, 64)
          describe(("speaker,line,speaker\n"+long).tt.read[Sheet])
      . check: found =>
          import dsvFormats.csvWithHeaderFormat
          found == whole("speaker,line,speaker\n"+long)

      test(m"A sheet is read in parts through the given which is imported"):
        import performanceTuning.parallelDsvParsing
        val longer = cast(40000)
        supervise(describe(longer.tt.read[Sheet])) == whole(longer)
      . check(_ == true)

      test(m"A sheet which arrives in blocks is read by tasks as it is by one"):
        supervise:
          given (Dsv.Parallelism^) = Dsv.Parallelism(4, 64)
          describe(blocks(long, 1000).read[Sheet])
      . check(_ == whole(long))

      test(m"A sheet which arrives as bytes is read by tasks as it is by one"):
        import charsets.utf8Charset
        import textSanitizers.skipSanitizer

        supervise:
          given (Dsv.Parallelism^) = Dsv.Parallelism(4, 64)
          describe(long.tt.sysData.read[Sheet])
      . check(_ == whole(long))

      // Only text which is all in memory is offered to a `Dsv.Parallelism` which would not
      // divide a sheet: so it is read where it is, and not as a stream of it.
      test(m"A sheet read from its text is offered to be read in parts"):
        val witness = Witness(false)
        given Dsv.Parallelism = witness
        long.tt.read[Sheet]
        witness.asked.get
      . assert(_ == 1)

      test(m"A sheet which arrives in blocks is offered to be read in parts"):
        val witness = Witness(true)
        given Dsv.Parallelism = witness
        describe(blocks(long, 1000).read[Sheet])
      . assert(_ == whole(long))

      test(m"A sheet which arrives in blocks is offered once"):
        val witness = Witness(true)
        given Dsv.Parallelism = witness
        blocks(long, 1000).read[Sheet]
        witness.asked.get
      . assert(_ == 1)

      test(m"A sheet in blocks is not gathered where none would be divided"):
        val witness = Witness(false)
        given Dsv.Parallelism = witness
        blocks(long, 1000).read[Sheet]
        witness.asked.get
      . assert(_ == 0)

      test(m"A sheet of the length of four parts is divided"):
        supervise:
          Dsv.Parallelism(4, 64).attempt(long.tt, summon[Dsv.Format]).present
      . check(_ == true)

      test(m"A sheet shorter than two grains is not divided"):
        supervise:
          Dsv.Parallelism(4, 1000000).attempt(long.tt, summon[Dsv.Format]).absent
      . check(_ == true)

      test(m"A sheet is not divided where none is asked for"):
        Dsv.Parallelism.Sequential.attempt(long.tt, summon[Dsv.Format]).absent
      . assert(_ == true)

      test(m"A misplaced quote is the error it is to one parser"):
        val text = long+"puck,sp\"rite\n"+long

        capture[Dsv.Error]:
          supervise:
            given (Dsv.Parallelism^) = Dsv.Parallelism(4, 64)
            text.tt.read[Sheet]
      . check: error =>
          val text = long+"puck,sp\"rite\n"+long
          error == capture[Dsv.Error](text.tt.read[Sheet])
