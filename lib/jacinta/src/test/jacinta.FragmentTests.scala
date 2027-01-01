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
package jacinta

import soundness.*

import rudiments.Scroll

import pathInterfaces.pathOnLocal
import strategies.throwUnsafely
import logging.silentLogging
import codepages.utf8Codepage
import environments.javaBaseEnvironment
import gitCommands.searchpathGitCommand
import gitBackends.commandlineGit
import systems.javaBaseSystem
import workingDirectories.javaBaseWorkingDirectory
import internetAccess.online
import errorDiagnostics.stackTracesDiagnostics
import filesystemBackends.javaBaseFilesystem
import threads.virtualThreads
import probates.cancelProbate

// A document cut into parts, each part read on its own and the parts joined, must be the
// document one parser reads: the same nodes, held the same way. These tests cut small documents
// of every awkward shape at every place they can be cut, and at many sets of places.
object FragmentTests extends Suite("json-fragment", m"Jacinta JSON fragment parsing tests"):
  // A document is written with `§` for a backslash and `¶` for a line feed.
  def json(text: String): String = Primitive.replace(Primitive.replace(text, "§", "\\"), "¶", "\n")

  def data(text: String): Data = text.in[Data]
  def length(text: String): Int = Primitive.getBytes(text, "UTF-8").length

  // How a node is held, as well as what it holds: the class of every array and scalar, an
  // array's padding, and the table of keys a large object has.
  def storage(node: Any): String =
    val builder = new java.lang.StringBuilder
    describe(node, builder)
    Universal.toString(builder).nn

  private def describe(node: Any, builder: java.lang.StringBuilder): Unit = node match
    case ints: scala.Array[Int] =>
      builder.append("I")
      builder.append(java.util.Arrays.toString(ints))

    case longs: scala.Array[Long] =>
      builder.append("L")
      builder.append(java.util.Arrays.toString(longs))

    case bytes: scala.Array[Byte] =>
      builder.append("B")
      builder.append(java.util.Arrays.toString(bytes))

    case doubles: scala.Array[Double] =>
      builder.append("D")
      builder.append(java.util.Arrays.toString(doubles))

    case values: scala.Array[AnyRef] @unchecked =>
      val odd = (values.length & 1) == 1
      builder.append(if odd then "A[" else "O{")
      var index = 0

      while index < values.length do
        if index > 0 then builder.append(",")
        describe(values(index), builder)
        index += 1

      builder.append(if odd then "]" else "}")

    case string: String =>
      builder.append("S\"")
      builder.append(string)
      builder.append("\"")

    case null =>
      builder.append("null")

    case other =>
      val name = Universal.getClass(other).getSimpleName

      if name == "Object" then builder.append("#") else
        builder.append(name)
        builder.append(":")
        builder.append(Universal.toString(other))

  // What one parser makes of a document, or that it is in error.
  def whole(document: Data)(using Json.NumberMode): String =
    try storage(Json.Ast.parse(document)) catch case error: Parse.Error => "error"

  // A document as it would arrive from a source which is read a block at a time.
  def blocks(text: String, size: Int): Chain[Data] =
    def recur(start: Int): List[Data] =
      if start >= text.length then Nil
      else data(Primitive.substring(text, start, (start + size).min(text.length))) :: recur(start + size)

    recur(0).to[Chain]

  // A `Json.Parallelism` which reads nothing, and counts the documents it is asked to.
  class Witness(divided: Boolean) extends Json.Parallelism:
    val asked: java.util.concurrent.atomic.AtomicInteger =
      new java.util.concurrent.atomic.AtomicInteger(0)

    private[jacinta] def divides: Boolean = divided

    private[jacinta] def gather(source: Chain[Data]): Data =
      Aggregable.bytesData.aggregate(source)

    private[jacinta] def gather(stream: Stream[Data] over Credit): Data =
      Aggregable.bytesData.accept(stream)

    private[jacinta] def attempt(source: Data, mode: Json.NumberMode, tuning: Json.Tuning): Any =
      asked.incrementAndGet()
      Json.Parallelism.Declined

  def scroll(first: Int): Scroll[Int] =
    val scroll: Scroll[Int] = Scroll()
    scroll.append(first)
    scroll

  def scroll(first: Int, second: Int): Scroll[Int] =
    val scroll: Scroll[Int] = Scroll()
    scroll.append(first)
    scroll.append(second)
    scroll

  // What a document read in parts from the given boundaries is: "uncut" if no boundary has a
  // comma to cut at, and "declined" if its parts could not be read or joined.
  def parted(document: Data, boundaries: Scroll[Int])(using mode: Json.NumberMode): String =
    val cuts = Fragment.cuts(document, boundaries)

    if cuts.isEmpty then "uncut" else
      Parser.parseParts(document, cuts, mode, Json.Tuning.Scalar).lay("declined"): whole =>
        storage(whole.root)

  // Whether what was found is right, given what the whole document is: a document in error
  // must be declined however it is cut.
  def right(found: String, expected: String): Boolean =
    found == "uncut" || (if expected == "error" then found == "declined" else found == expected)

  // The sets of boundaries, among those which `sets` visits, at which a document read in
  // parts is not what it is read whole: none, for a parser which is right.
  def faults(text: String)(sets: (Scroll[Int] => Unit) => Unit)(using Json.NumberMode): String =
    val document = data(text)
    val expected = whole(document)
    val builder = new java.lang.StringBuilder
    var count = 0

    sets: boundaries =>
      val found = parted(document, boundaries)

      if !right(found, expected) then
        count += 1

        if count <= 3 then
          builder.append("at ")
          var index = 0

          while index < boundaries.length do
            builder.append(boundaries(index))
            builder.append(" ")
            index += 1

          builder.append("found ")
          builder.append(found)
          builder.append("; ")

    if count > 3 then
      builder.append(count - 3)
      builder.append(" more")

    Universal.toString(builder).nn

  // How many of the sets of boundaries cut the document at all.
  def cuttable(text: String)(sets: (Scroll[Int] => Unit) => Unit): Int =
    val document = data(text)
    var count = 0
    sets: boundaries => if !Fragment.cuts(document, boundaries).isEmpty then count += 1
    count

  // Every boundary on its own.
  def singles(text: String)(visit: Scroll[Int] => Unit): Unit =
    val size = length(text)
    var boundary = 1

    while boundary < size do
      visit(scroll(boundary))
      boundary += 1

  // Parts of every equal size, from one byte to the whole.
  def strides(text: String)(visit: Scroll[Int] => Unit): Unit =
    val size = length(text)
    var stride = 1

    while stride < size do
      val boundaries: Scroll[Int] = Scroll()
      var boundary = stride

      while boundary < size do
        boundaries.append(boundary)
        boundary += stride

      visit(boundaries)
      stride += 1

  // Every pair of boundaries `step` apart.
  def pairs(text: String, step: Int)(visit: Scroll[Int] => Unit): Unit =
    val size = length(text)
    var first = 1

    while first < size do
      var second = first + 1

      while second < size do
        visit(scroll(first, second))
        second += step

      first += step

  // Sets of up to twelve boundaries, chosen by a generator which is seeded.
  def scattered(text: String, count: Int)(visit: Scroll[Int] => Unit): Unit =
    val size = length(text)
    val random = new java.util.Random(1599L)
    var set = 0

    while set < count do
      val chosen = new scala.Array[Int](1 + random.nextInt(12))
      var index = 0

      while index < chosen.length do
        chosen(index) = 1 + random.nextInt(size - 1)
        index += 1

      java.util.Arrays.sort(chosen)
      val boundaries: Scroll[Int] = Scroll()
      index = 0

      while index < chosen.length do
        boundaries.append(chosen(index))
        index += 1

      visit(boundaries)
      set += 1

  // A document with a line for each item, indented.
  def indented(text: String): String =
    val builder = new java.lang.StringBuilder
    var depth = 0
    var quoted = false
    var escaped = false
    var index = 0

    def line(): Unit =
      builder.append('\n')
      var count = 0

      while count < depth do
        builder.append("  ")
        count += 1

    while index < text.length do
      val char = Primitive.charAt(text, index)

      if quoted then
        builder.append(char)
        if escaped then escaped = false
        else if char == '\\' then escaped = true
        else if char == '"' then quoted = false
      else if char == '"' then
        quoted = true
        builder.append(char)
      else if char == '{' || char == '[' then
        builder.append(char)
        val next = Primitive.charAt(text, index + 1)

        if next == '}' || next == ']' then
          builder.append(next)
          index += 1
        else
          depth += 1
          line()
      else if char == '}' || char == ']' then
        depth -= 1
        line()
        builder.append(char)
      else if char == ',' then
        builder.append(char)
        line()
      else if char == ':' then builder.append(": ")
      else builder.append(char)

      index += 1

    Universal.toString(builder).nn

  // A document with every kind of whitespace about its tokens.
  def spaced(text: String): String =
    val builder = new java.lang.StringBuilder
    val gaps = scala.Array(" ", "\t", "\r\n", "  \n ", "")
    var quoted = false
    var escaped = false
    var index = 0
    var gap = 0

    while index < text.length do
      val char = Primitive.charAt(text, index)

      if quoted then
        builder.append(char)
        if escaped then escaped = false
        else if char == '\\' then escaped = true
        else if char == '"' then
          quoted = false
          builder.append(gaps(gap%gaps.length))
          gap += 1
      else if char == '"' then
        quoted = true
        builder.append(char)
      else if char == '{' || char == '[' || char == '}' || char == ']' || char == ',' || char == ':'
      then
        builder.append(gaps(gap%gaps.length))
        builder.append(char)
        builder.append(gaps((gap + 2)%gaps.length))
        gap += 1
      else builder.append(char)

      index += 1

    Universal.toString(builder).nn

  // Where the commas which separate items are: the cuts a scan may make.
  def commas(text: String): scala.Array[Boolean] =
    val bytes = Primitive.getBytes(text, "UTF-8")
    val found = new scala.Array[Boolean](bytes.length)
    var quoted = false
    var escaped = false
    var index = 0

    while index < bytes.length do
      val byte = bytes(index)

      if quoted then
        if escaped then escaped = false
        else if byte == '\\' then escaped = true
        else if byte == '"' then quoted = false
      else if byte == '"' then quoted = true
      else if byte == ',' then found(index) = true

      index += 1

    found

  // The offsets from which a scan gives anything but the first comma which separates items
  // at or after it, or nothing.
  def miscuts(text: String): String =
    val document = data(text)
    val separators = commas(text)
    val builder = new java.lang.StringBuilder
    var from = separators.length - 1
    var next = -1

    while from >= 1 do
      if separators(from) then next = from
      val found = Fragment.cut(document, from, separators.length)

      if found != -1 && found != next then
        builder.append(from)
        builder.append("->")
        builder.append(found)
        builder.append(" ")

      from -= 1

    Universal.toString(builder).nn

  // How many offsets a scan can cut from, of those which have a comma after them: the
  // percentage.
  def certain(text: String): Int =
    val document = data(text)
    val separators = commas(text)
    var cut = 0
    var total = 0
    var from = separators.length - 1
    var next = -1

    while from >= 1 do
      if separators(from) then next = from

      if next >= 0 then
        total += 1
        if Fragment.cut(document, from, separators.length) == next then cut += 1

      from -= 1

    cut*100/total

  val play: String = json:
    """{"play":"Hamlet","acts":5,"written":1599.5,"tragedy":true,"comedy":false,"sequel":null,"""
    + """"roles":["Hamlet","Ophelia","Horatio, friend to Hamlet","Rosencrantz & §"Guildenstern§"","""
    + """"a §§ b","ends with §§","§§§"","tab§there","§u0041§u00e9§ud83c§udfad","é–ü 😀","""
    + """"[1,2,{§"x§":§"]§"}]","","  ","}{][,:","12","true",",1,",", ","§/§b§f§n§r"],"""
    + """"lines":[1,22,333,4444,55555,666666,7777777],"long":[1,12345678,123456789012,99999999999999],"""
    + """"huge":[1,123456789012345678901234567890,2],"""
    + """"mixed":[1,"two",3.5,[4,[5,[6,[]]]],{"seven":7},null,true,false,-8,9e10,1E-5,0.0,-0],"""
    + """"longmixed":[123456789,2,"x",3,1234567890123],"intmixed":[1,2,"x",3],"late":["x",1,123456789],"""
    + """"empty":{},"none":[],"nested":{"a":{"b":{"c":{"d":[{"e":[]},{},[[[]]],[{}]]}}}},"""
    + """"cast":[{"name":"Hamlet","age":30,"lines":[1,2,3]},{"name":"Ophelia","age":18,"lines":[]},"""
    + """{"name":"Yorick","age":-1,"lines":[0.5,"alas",null]}],"again":{"a":1,"a":2,"b":{"a":3}},"""
    + """"numbers":{"zero":0,"neg":-1,"dec":3.14159,"exp":6.02e23,"big":12345678901234567890,"tiny":1e-7}}"""

  // Short documents, each of one shape.
  val shapes: List[String] = List
    ( """[1,2]""",
      """[1,2,3,4,5,6,7,8,9,10]""",
      """{"a":1,"b":2}""",
      """[[1,2],[3,4],[5,6]]""",
      """[[[[[[1,2]]]]],3]""",
      """{"a":{"b":{"c":{"d":1,"e":2},"f":3},"g":4},"h":5}""",
      """[{"a":[{"b":[{"c":[1,2,3]},4]},5]},6]""",
      """[1,12345678,2,123456789012345678,3,"x",4]""",
      """[12345678,1,"x",2,3]""",
      """["x",1,12345678,123456789012345678]""",
      """[1.5,2.25,-3.125,4e5,5E-6,-0.0,7]""",
      """[true,false,null,true,false,null]""",
      """["a,b","c,d",",",",,",""]""",
      json("""["§"","§§","§§§"","§§§§",",§",",",","§§,"]"""),
      """[[],[],{},{},[[]],[{}],{"a":[]},{"a":{}}]""",
      """["12","34",56,"78",9]""",
      """{"1":"2","3":"4","5":"6"}""",
      """{"a":"b","c":"d","e":["f","g"],"h":{"i":"j","k":"l"}}""",
      """[",1,2,",[",3,4,"],",5,6"]""",
      """ [ 1 , 2 ] """,
      "\uFEFF[1,2,3]",
      """[1,2]
      """ )

  // Documents which a part may not be cut from, or which have nothing to cut.
  val scalars: List[String] = List
    ( """12""", """true""", """null""", """"Hamlet, Prince of Denmark"""", """[]""", """{}""", """[1]""",
      """{"a":1}""", """[[[[]]]]""" )

  val invalid: List[String] = List
    ( """[1,2""", """[1,2]]""", """[1,2}""", """{"a":1,"b":2]""", """[1,,2]""", """[1,2,]""",
      """{"a":1,}""", """{"a":1,"b"}""", """{"a":1,2}""", """[1,"a":2]""", json("""["a¶b",1,2]"""),
      """[1,2] ,3""", """[1,2],[3,4]""", """{"a":[1,2,3}""", """[{"a":1,"b":2],3]""",
      """["x","a,b" "c",1,2]""", """[1,2,"unterminated, 3, 4]""", """[1,2,tru,3]""",
      """[1,2,01,3]""", """{"a":1,"b":2,"c"}""", """[1,2]x""", """[1,2,3 4,5]""",
      """{"a" 1,"b":2}""", """{"a":1 "b":2,"c":3}""", """[1,2,[3,4,5]""", """{"a":{"b":1,"c":2}""",
      """[1,2,3,}""", """[,1,2,3]""", """[1,2,3],""", """{"a":1,"b":2},""", """[1,2,{"a":1,"b":]]""",
      """[[1,2],[3,4]]]""", """{"a":[1,2],"b":[3,4]}}""", """[1,2,"a":3,4]""",
      """{"a":1,"b":2,3:4}""", json("""["a","b§x",1,2]"""), json("""[1,2,"a§",3,4]"""),
      """[1,2,3,4""", """{"a":1,"b":2""", """["a","b","c""", """[1,2,3,4,""" )

  // An object of more keys than are searched one by one, which has a table of them.
  def keyed(count: Int): String =
    val builder = new java.lang.StringBuilder("{")
    var index = 0

    while index < count do
      if index > 0 then builder.append(',')
      builder.append("\"line")
      builder.append(index)
      builder.append("\":")
      builder.append(index*index)
      index += 1

    builder.append('}')
    Universal.toString(builder).nn

  // An array nested to a depth, with items at every level.
  def nested(depth: Int): String =
    val builder = new java.lang.StringBuilder
    var index = 0

    while index < depth do
      builder.append("[")
      builder.append(index)
      builder.append(",{\"scene\":")
      index += 1

    builder.append("[1,2,3]")

    while index > 0 do
      builder.append(",\"exit\":")
      builder.append(index)
      builder.append("},\"")
      builder.append(index)
      builder.append("\"]")
      index -= 1

    Universal.toString(builder).nn

  // Records of several shapes: what a large document is, most often.
  def cast(count: Int): String =
    val names =
      scala.Array("Hamlet", "Ophelia", "Horatio", "Gertrude", "Claudius", "Laertes", "Polonius")

    val builder = new java.lang.StringBuilder("[")
    var index = 0

    while index < count do
      if index > 0 then builder.append(',')
      val name = names(index%names.length)
      builder.append("{\"name\":\"")
      builder.append(name)
      builder.append("\",\"scene\":")
      builder.append(index)
      builder.append(",\"lines\":[")
      var line = 0

      while line < index%5 do
        if line > 0 then builder.append(',')
        builder.append(line*index*1001)
        line += 1

      builder.append("],\"aside\":")

      if index%3 == 0 then builder.append("null") else
        builder.append('"')
        builder.append(name)
        builder.append(", aside\"")

      if index%4 == 0 then
        builder.append(",\"exit\":{\"pursued\":true,\"by\":[\"a bear\",")
        builder.append(index)
        builder.append("]}")

      builder.append('}')
      index += 1

    builder.append(']')
    Universal.toString(builder).nn

  // A long array of small numbers.
  def numbers(count: Int): String =
    val builder = new java.lang.StringBuilder("[")
    var index = 0

    while index < count do
      if index > 0 then builder.append(',')
      builder.append(index*7919L%100000)
      index += 1

    builder.append("]")
    Universal.toString(builder).nn

  def run(): Unit =
    given Json.NumberMode = Json.NumberMode.Full

    val documents: List[(Text, String)] = List
      ( ("the play", play),
        ("the play, indented", indented(play)),
        ("the play, spaced", spaced(play)),
        ("records", cast(20)),
        ("records, indented", indented(cast(20))),
        ("a large object", keyed(70)),
        ("a large object, indented", indented(keyed(70))),
        ("a deep document", nested(40)) )

    suite(m"The scan for a cut"):
      documents.each: (name, text) =>
        test(m"From every offset of $name a cut is the next separating comma"):
          miscuts(text)
        . assert(_ == "")

      shapes.each: text =>
        test(m"From every offset of ${text} a cut is the next separating comma"):
          miscuts(text)
        . assert(_ == "")

      test(m"Most offsets of an indented document can be cut from"):
        certain(indented(play))
      . assert(_ > 90)

      test(m"Most offsets of a document of records can be cut from"):
        certain(cast(20))
      . assert(_ > 90)

      test(m"A scan which runs out of bytes cuts nothing"):
        Fragment.cut(data("""["a long string which holds no comma at all","b"]"""), 5, 8)
      . assert(_ == -1)

      test(m"A string to the end of the document is no place to cut"):
        Fragment.cut(data("""["a, b, c"""), 3, 100)
      . assert(_ == -1)

    suite(m"One cut"):
      documents.each: (name, text) =>
        test(m"$name is the same cut anywhere"):
          faults(text)(singles(text))
        . assert(_ == "")

      shapes.each: text =>
        test(m"${text} is the same cut anywhere"):
          faults(text)(singles(text))
        . assert(_ == "")

      scalars.each: text =>
        test(m"${text} is the same cut anywhere"):
          faults(text)(singles(text))
        . assert(_ == "")

      test(m"Most cuts of the play are made"):
        cuttable(play)(singles(play))*100/length(play)
      . assert(_ > 90)

    suite(m"Many cuts"):
      documents.each: (name, text) =>
        test(m"$name is the same in parts of every size"):
          faults(text)(strides(text))
        . assert(_ == "")

        test(m"$name is the same cut at random"):
          faults(text)(scattered(text, 2000))
        . assert(_ == "")

        test(m"$name is the same cut in three"):
          faults(text)(pairs(text, 7))
        . assert(_ == "")

      shapes.each: text =>
        test(m"${text} is the same in parts of every size"):
          faults(text)(strides(text))
        . assert(_ == "")

        test(m"${text} is the same cut in three anywhere"):
          faults(text)(pairs(text, 1))
        . assert(_ == "")

      test(m"A long array of records is the same cut at random"):
        val text = cast(400)
        faults(text)(scattered(text, 300))
      . assert(_ == "")

      test(m"A long array of numbers is the same cut at random"):
        val text = numbers(3000)
        faults(text)(scattered(text, 300))
      . assert(_ == "")

    suite(m"Number modes"):
      test(m"The play is the same in parts, its numbers as digits"):
        given Json.NumberMode = Json.NumberMode.Bcd

        faults(play): visit =>
          singles(play)(visit)
          scattered(play, 500)(visit)
      . assert(_ == "")

      test(m"The play is the same in parts, its numbers as doubles"):
        given Json.NumberMode = Json.NumberMode.Double

        faults(play): visit =>
          singles(play)(visit)
          scattered(play, 500)(visit)
      . assert(_ == "")

    suite(m"Invalid documents"):
      invalid.each: text =>
        test(m"${text} is declined however it is cut"):
          faults(text): visit =>
            singles(text)(visit)
            pairs(text, 1)(visit)
            strides(text)(visit)
        . assert(_ == "")

    suite(m"The JSON test suite"):
      val work: Path on Local = workingDirectory
      val localSuite: Path on Local = work/"tests"/"JSONTestSuite"

      val jsonSuite: Path on Local =
        if (localSuite/"test_parsing").existent() then localSuite
        else Xdg.cacheHome[Path on Local]/"soundness"/"JSONTestSuite"

      if !(jsonSuite/"test_parsing").existent() then
        Git.clone(url"https://github.com/nst/JSONTestSuite", jsonSuite)

      val tests: Path on Local = jsonSuite/"test_parsing"

      val deeplyNested: Set[Text] =
        Set("n_structure_100000_opening_arrays.json", "n_structure_open_array_object.json")

      // The boundaries, among a document's first thousand bytes, at which it is not what it
      // is read whole.
      def unfit(document: Data): String =
        val expected = whole(document)
        val builder = new java.lang.StringBuilder
        var boundary = 1

        while boundary < document.length && boundary < 1000 do
          val found = parted(document, scroll(boundary))

          if !right(found, expected) && builder.length < 200 then
            builder.append(boundary)
            builder.append(": ")
            builder.append(found)
            builder.append("; ")

          boundary += 1

        Universal.toString(builder).nn

      tests.children.filter(_.name.starts("y_")).each: file =>
        val document = file.read[Data]

        test(m"${file.name.skip(5, Rtl)} is the same cut anywhere"):
          unfit(document)
        . assert(_ == "")

      tests.children.filter(_.name.starts("n_")).filter { file => !deeplyNested.has(file.name) }.each: file =>
        val document = file.read[Data]

        test(m"${file.name.skip(5, Rtl)} is declined however it is cut"):
          unfit(document)
        . assert(_ == "")

    suite(m"Reading with tasks"):
      val records = data(cast(3000))
      val sparse = data(indented(cast(2000)))
      val broken = data(cast(3000)+"]")

      test(m"A document is read by four tasks as it is by one"):
        supervise:
          val parallelism = Json.Parallelism(4, 1.kib)
          storage(parallelism.attempt(records, Json.NumberMode.Full, Json.Tuning.Scalar))
      . assert(_ == whole(records))

      test(m"An indented document is read by seven tasks as it is by one"):
        supervise:
          val parallelism = Json.Parallelism(7, 1.kib)
          storage(parallelism.attempt(sparse, Json.NumberMode.Full, Json.Tuning.Scalar))
      . assert(_ == whole(sparse))

      test(m"A document is read in parallel through the given"):
        supervise:
          given Json.Parallelism = Json.Parallelism(4, 1.kib)
          storage(records.read[Json.Ast])
      . assert(_ == whole(records))

      test(m"A document is read as Json in parallel through the given"):
        supervise:
          given Json.Parallelism = Json.Parallelism(4, 1.kib)
          storage(records.read[Json].root)
      . assert(_ == whole(records))

      test(m"A document which arrives in blocks is read by tasks as by one"):
        supervise:
          given Json.Parallelism = Json.Parallelism(4, 1.kib)
          storage(blocks(cast(3000), 1000).read[Json.Ast])
      . assert(_ == whole(records))

      test(m"A document in blocks is read as Json by tasks as by one"):
        supervise:
          given Json.Parallelism = Json.Parallelism(4, 1.kib)
          storage(blocks(cast(3000), 1000).read[Json].root)
      . assert(_ == whole(records))

      test(m"A document which arrives as text is read by tasks as by one"):
        supervise:
          given Json.Parallelism = Json.Parallelism(4, 1.kib)
          storage(cast(3000).read[Json].root)
      . assert(_ == whole(records))

      test(m"A document in blocks is read by one parser as it is whole"):
        storage(blocks(cast(3000), 1000).read[Json].root)
      . assert(_ == whole(records))

      // Only a document which is all in memory is offered to a `Json.Parallelism` which
      // would not divide one: so it is read where it is, and not as a stream of it.
      test(m"A document read from its bytes is offered to be read in parts"):
        val witness = Witness(false)
        given Json.Parallelism = witness
        records.read[Json.Ast]
        witness.asked.get
      . assert(_ == 1)

      test(m"A document read as Json from its bytes is offered"):
        val witness = Witness(false)
        given Json.Parallelism = witness
        records.read[Json]
        witness.asked.get
      . assert(_ == 1)

      test(m"A document which arrives in blocks is offered once"):
        val witness = Witness(true)
        given Json.Parallelism = witness
        blocks(cast(3000), 1000).read[Json.Ast]
        witness.asked.get
      . assert(_ == 1)

      test(m"A document in blocks, read as Json, is offered once"):
        val witness = Witness(true)
        given Json.Parallelism = witness
        blocks(cast(3000), 1000).read[Json]
        witness.asked.get
      . assert(_ == 1)

      test(m"A document in blocks is not gathered where none would be divided"):
        val witness = Witness(false)
        given Json.Parallelism = witness
        blocks(cast(3000), 1000).read[Json.Ast]
        blocks(cast(3000), 1000).read[Json]
        witness.asked.get
      . assert(_ == 0)

      test(m"A document whose positions are recorded is read by one parser"):
        import parsing.trackPositions
        val witness = Witness(true)
        given Json.Parallelism = witness
        records.read[Json]
        blocks(cast(3000), 1000).read[Json]
        witness.asked.get
      . assert(_ == 0)

      test(m"A declined document in blocks is the document"):
        val witness = Witness(true)
        given Json.Parallelism = witness
        storage(blocks(cast(3000), 1000).read[Json].root)
      . assert(_ == whole(records))

      test(m"A document shorter than two grains is not divided"):
        supervise:
          val parallelism = Json.Parallelism(4, 1.mib)

          parallelism.attempt(records, Json.NumberMode.Full, Json.Tuning.Scalar)
          . isInstanceOf[Json.Parallelism.Declination]
      . assert(_ == true)

      test(m"Nothing is divided by default"):
        summon[Json.Parallelism].attempt(records, Json.NumberMode.Full, Json.Tuning.Scalar)
        . isInstanceOf[Json.Parallelism.Declination]
      . assert(_ == true)

      test(m"An invalid document is declined by tasks"):
        supervise:
          val parallelism = Json.Parallelism(4, 1.kib)

          parallelism.attempt(broken, Json.NumberMode.Full, Json.Tuning.Scalar)
          . isInstanceOf[Json.Parallelism.Declination]
      . assert(_ == true)

      test(m"An invalid document has the same error read in parallel"):
        supervise:
          given Json.Parallelism = Json.Parallelism(4, 1.kib)
          capture[Parse.Error](broken.read[Json.Ast]).message.text
      . assert(_ == capture[Parse.Error](broken.read[Json.Ast]).message.text)

      test(m"A document is read many times over by tasks"):
        supervise:
          val parallelism = Json.Parallelism(8, 1.kib)
          val expected = whole(records)
          var wrong = 0
          var count = 0

          while count < 200 do
            val found =
              storage(parallelism.attempt(records, Json.NumberMode.Full, Json.Tuning.Scalar))

            if found != expected then wrong += 1
            count += 1

          wrong
      . assert(_ == 0)
