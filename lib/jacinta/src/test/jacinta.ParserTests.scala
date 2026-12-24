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

import scala.math

import soundness.*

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

import scala.compiletime.*


import filesystemBackends.javaBaseFilesystem

// A record with one string, read directly, and never through the AST.
case class Verse(line: Text)

object Verse:
  given parsable: Verse is Json.Parsable = Json.Parsable.derived

// A record whose keys are of the lengths at which the recognition of an expected key changes:
// within one word with its quote and colon (4 and 6 bytes), with its colon or its quote in the
// second word (7 and 8), across two words (9, 12 and 14), with a byte or two beyond them (15
// and 16), and too long to be packed at all (17 and 18).
case class Lengths
  ( lear:               Int,
    hamlet:             Int,
    macbeth:            Int,
    prospero:           Int,
    cymbeline:          Int,
    guildenstern:       Int,
    romeoAndJuliet:     Int,
    troilusCressida:    Int,
    merchantOfVenice:   Int,
    theTempestActFive:  Int,
    loveLaboursLostTwo: Int ) derives Discernible

object Lengths:
  given parsable: Lengths is Json.Parsable = Json.Parsable.derived

object ParserTests extends Suite("json-parser", m"Jacinta JSON parser tests"):
  def run(): Unit =
    val work: Path on Local = workingDirectory
    val localSuite: Path on Local = work/"tests"/"JSONTestSuite"

    // The corpus lives in `tests/` where present (established dev checkouts);
    // otherwise in the per-machine `~/.cache/soundness` cache, which — like
    // the proscala toolchain cache — survives the throwaway attest worktrees,
    // so only the very first run on a machine needs network access.
    val jsonSuite: Path on Local =
      if (localSuite/"test_parsing").existent() then localSuite
      else Xdg.cacheHome[Path on Local]/"soundness"/"JSONTestSuite"

    if !(jsonSuite/"test_parsing").existent() then
      Git.clone(url"https://github.com/nst/JSONTestSuite", jsonSuite)

    val tests: Path on Local = jsonSuite/"test_parsing"

    val deeplyNested: Set[Text] =
      Set(t"n_structure_100000_opening_arrays.json", t"n_structure_open_array_object.json")

    val positiveCases: List[(Text, Data)] =
      tests.children
        . filter(_.name.starts(t"y_"))
        . map: file =>
            (file.name, file.read[Data])
        . to[List]

    val negativeCases: List[(Text, Data)] =
      tests.children
        . filter(_.name.starts(t"n_"))
        . filter { file => !deeplyNested.has(file.name) }
        . map: file =>
            (file.name, file.read[Data])
        . to[List]

    suite(m"Positive tests"):
      positiveCases.each: (name, data) =>
        test(Message(name.skip(5, Rtl))):
          Json.Ast.parse(data)
        .check()

    suite(m"Negative tests"):
      negativeCases.each: (name, data) =>
        test(Message(name.skip(5, Rtl))):
          capture[Parse.Error](Json.Ast.parse(data))
        .matches:
          case Parse.Error(_, _, _) => true

    suite(m"Number tests"):
      test(m"Parse 0e+1"):
        t"0e+1".read[Json.Ast]
      . assert(_ == Json.Ast(0L))

      test(m"Parse 0e1"):
        t"0e1".read[Json.Ast]
      . assert(_ == Json.Ast(0L))

      test(m"Parse ' 4'"):
        t" 4".read[Json.Ast]
      . assert(_ == Json.Ast(4L))

      test(m"Parse small negative number"):
        // Number exceeds 15 nibbles, so the parser hands back a `Bcd`
        // (high-precision representation) rather than a `Double`. The Bcd
        // round-trips back to the same `Double` the old fallback path used
        // to return.
        val raw =
          t"-0.000000000000000000000000000000000000000000000000000000000000000000000000000001"
          . read[Json.Ast]
        Universal.cast[Bcd](raw).toDouble
      . assert(_.coincides(-1.0e-78))

      test(m"Parse 20e1"):
        t"20e1".read[Json.Ast]
      . assert(_ == Json.Ast(200L))

      test(m"Parse 123e65"):
        t"123e65".read[Json.Ast]
      . assert(_ == Json.Ast(1.23e67))

      test(m"Parse -0"):
        t"-0".read[Json.Ast]
      . assert(_ == Json.Ast(-0.0))

      test(m"Parse -123"):
        t"-123".read[Json.Ast]
      . assert(_ == Json.Ast(-123L))

      test(m"Parse -1"):
        t"-1".read[Json.Ast]
      . assert(_ == Json.Ast(-1L))

      test(m"Parse 1E22"):
        t"1E22".read[Json.Ast]
      . assert(_ == Json.Ast(1.0E22))

      test(m"Parse 1E-2"):
        t"1E-2".read[Json.Ast]
      . assert(_ == Json.Ast(1.0E-2))

      test(m"Parse 1E+2"):
        t"1E+2".read[Json.Ast]
      . assert(_ == Json.Ast(1.0E2))

      test(m"Parse 123e45"):
        t"123e45".read[Json.Ast]
      . assert(_ == Json.Ast(1.23E47))

      test(m"Parse 123.456e78"):
        t"123.456e78".read[Json.Ast]
      . assert(_ == Json.Ast(1.23456E80))

      test(m"Parse 1e-2"):
        t"1e-2".read[Json.Ast]
      . assert(_ == Json.Ast(1.0E-2))

      test(m"Parse 1e+2"):
        t"1e+2".read[Json.Ast]
      . assert(_ == Json.Ast(1.0E2))

      test(m"Parse 123"):
        t"123".read[Json.Ast]
      . assert(_ == Json.Ast(123L))

      test(m"Parse 123.456789"):
        t"123.456789".read[Json.Ast]
      . assert(_ == Json.Ast(123.456789))

      test(m"Parse \"Hello World\""):
        t"\"Hello World\"".read[Json.Ast]
      . assert(_ == Json.Ast("Hello World"))

      test(m"Parse \"\""):
        t"\"\"".read[Json.Ast]
      . assert(_ == Json.Ast(""))

    // The UTF-8 of a text, whole and in chunks of the given sizes.
    def chunks(text: Text, sizes: Int*): Iterator[Data] =
      val bytes = text.s.getBytes("UTF-8").nn
      var offset = 0

      sizes.iterator.flatMap: size =>
        if offset >= bytes.length then List() else
          val end = math.min(offset + size, bytes.length)
          val slice: Data = Array.unsafeFrozen(bytes.slice(offset, end))
          offset = end
          List(slice)

    def bytes(text: Text): Data = Array.unsafeFrozen(text.s.getBytes("UTF-8").nn)

    suite(m"Streaming over multi-block input"):
      test(m"Number split across two blocks"):
        Json.Ast.parse(chunks(t"123456", 3, 3))
      . assert(_ == Json.Ast(123456L))

      test(m"String split mid-content across two blocks"):
        Json.Ast.parse(chunks(t"\"hello world\"", 4, 9))
      . assert(_ == Json.Ast("hello world"))

      test(m"String split mid-escape across two blocks"):
        Json.Ast.parse(chunks(t"\"a\\nb\"", 2, 4))
      . assert(_ == Json.Ast("a\nb"))

      test(m"Keyword true split across blocks"):
        Json.Ast.parse(chunks(t"true", 1, 1, 1, 1))
      . assert(_ == Json.Ast(true))

      test(m"Keyword false split across blocks"):
        Json.Ast.parse(chunks(t"false", 2, 3))
      . assert(_ == Json.Ast(false))

      test(m"Keyword null split across blocks"):
        Json.Ast.parse(chunks(t"null", 1, 1, 2))
      . assert(_ == Json.Ast(Json.JsonNull))

      test(m"Decimal number split at decimal point"):
        Json.Ast.parse(chunks(t"123.456", 3, 4))
      . assert(_ == Json.Ast(123.456))

      test(m"Whitespace then value across blocks"):
        Json.Ast.parse(chunks(t"   42", 2, 3))
      . assert(_ == Json.Ast(42L))

    suite(m"Hole-mode parsing"):

      // A hole-mode tree written out as text, so that it can be compared: `_` for a hole, a
      // number array as `[…]`, an object as `{key:value,…}` and an array as `[…]`.
      def shape(node: Any): Text = node.asMatchable match
        case nums: scala.Array[Double] @unchecked =>
          // Number-only array: recover Long for whole values, Double for the rest.
          scala.Predef.wrapDoubleArray(nums).toList.map: d =>
            if d.isWhole && d >= Long.MinValue.toDouble && d <= Long.MaxValue.toDouble
            then Universal.toString(d.toLong)
            else Universal.toString(d)
          . mkString("[", ",", "]").tt
        case arr: Array[?] @unchecked =>
          val raw = arr.stdlib.toList
          // An array has an odd length, padded where it would otherwise be even.
          if (raw.size & 1) == 0 then
            // Object: alternating key/value
            (0 until raw.size/2).toList.map: i =>
              Universal.cast[String](raw(i*2))+":"+shape(raw(i*2 + 1)).s
            . mkString("{", ",", "}").tt
          else
            // A mixed array of even length carries a pad as its last element, which is not one
            // of its elements: it is told by its identity, as `arrayElements` tells it.
            val elements =
              if raw.nonEmpty && Universal.eq(Universal.cast[AnyRef](raw.last), Json.Ast.arrayPad)
              then raw.init
              else raw

            elements.map(shape(_).s).mkString("[", ",", "]").tt
        case Unset         => t"_"
        case text: String  => ("\""+text+"\"").tt
        case other         => Universal.toString(other).tt

      test(m"Hole as a top-level value"):
        shape(Json.Ast.parse(bytes(t"\u0000"), holes = true))
      . assert(_ == t"_")

      test(m"Hole as an array element"):
        shape(Json.Ast.parse(bytes(t"[\u0000]"), holes = true))
      . assert(_ == t"[_]")

      test(m"Hole in a mixed array of even length"):
        shape(Json.Ast.parse(bytes(t"[\u0000, \"Hamlet\"]"), holes = true))
      . assert(_ == t"[_,\"Hamlet\"]")

      test(m"Hole as an object value"):
        shape(Json.Ast.parse(bytes(t"""{"a": \u0000 }"""), holes = true))
      . assert(_ == t"{a:_}")

      test(m"Hole as an object rest, no other entries"):
        shape(Json.Ast.parse(bytes(t"{\u0000}"), holes = true))
      . assert(_ == t"{\u0000:_}")

      test(m"Hole as an object rest after literal entry"):
        shape(Json.Ast.parse(bytes(t"""{"a": 1, \u0000 }"""), holes = true))
      . assert(_ == t"{a:1,\u0000:_}")

      test(m"Hole inside a string is preserved"):
        shape(Json.Ast.parse(bytes(t""" "x\u0000y" """), holes = true))
      . assert(_ == t"\"x\u0000y\"")

      test(m"Plain mode rejects a value-position hole"):
        capture[Parse.Error](Json.Ast.parse(bytes(t"\u0000")))
      . matches:
          case Parse.Error(_, _, _) => true

      test(m"Plain mode rejects a hole inside a string"):
        capture[Parse.Error](Json.Ast.parse(bytes(t""" "a\u0000b" """)))
      . matches:
          case Parse.Error(_, _, _) => true

    suite(m"Position ranges"):
      def asBytes(text: Text): Data = Array.unsafeFrozen(text.s.getBytes("UTF-8").nn)
      def position(input: Text): Json.Ast.Position =
        Universal.cast[Json.Ast.Position]:
          capture[Parse.Error](Json.Ast.parse(asBytes(input)))
          . position

      // Bad escape \q after the opening quote (raw to avoid Text-interpolator escaping).
      val badEscape = t""" "abc${"\\"}q" """

      test(m"Bad escape in string carries a non-empty range"):
        position(badEscape).length
      . assert(_ != Unset)

      test(m"Bad escape range covers the string token start"):
        position(badEscape).offset
      . assert(_ == (1: Int))

    suite(m"Number-only arrays"):
      def parseRaw(text: Text): Any = Json.Ast.parse(Array.unsafeFrozen(text.s.getBytes("UTF-8").nn))

      test(m"Pure integer array uses the unboxed small-BCD scala.Array[Int] form"):
        runtimeClass(parseRaw(t"[1, 2, 3]")).getName
      . assert(_ == "[I")

      test(m"Array with an 8-nibble number widens to the scala.Array[Long] form"):
        runtimeClass(parseRaw(t"[12345678, 2]")).getName
      . assert(_ == "[J")

      test(m"Pure integer array decodes back to the original numbers"):
        t"[1, 2, 3]".read[Json].as[List[Int]]
      . assert(_ == List(1, 2, 3))

      test(m"Decimal-only array uses the unboxed form and round-trips"):
        given Json.Formatting = Json.Formatting(Unset, false)
        val raw = parseRaw(t"[1.5, 2.25, 3.125]")
        runtimeClass(raw).getName == "[I"
        && Universal.cast[Json.Ast](raw).show == t"[1.5,2.25,3.125]"
      . assert(identity)

      test(m"Exponent-bearing numbers stay in the unboxed form"):
        val raw = parseRaw(t"[1e2, 2.5e-3]")
        runtimeClass(raw).getName
      . assert(_ == "[I")

      test(m"Negative numbers stay in the unboxed form and round-trip"):
        t"[-1, -2, -3]".read[Json].as[List[Int]]
      . assert(_ == List(-1, -2, -3))

      test(m"Empty array uses the parity-padded boxed form, not a number array"):
        val raw = parseRaw(t"[]")
        Universal.cast[Json.Ast](raw).isArray && !Universal.cast[Json.Ast](raw).isNumberArray
      . assert(identity)

      test(m"Single-element number array uses the unboxed form"):
        runtimeClass(parseRaw(t"[42]")).getName
      . assert(_ == "[I")

      test(m"Non-number after numbers triggers fallback to the boxed form"):
        val raw = parseRaw(t"""[1, 2, "three"]""")
        Universal.cast[Json.Ast](raw).isArray && !Universal.cast[Json.Ast](raw).isNumberArray
      . assert(identity)

      test(m"Fallback array preserves the leading numbers' values"):
        // The boxed node keeps the small-BCD `Int` form; its numeric value
        // surfaces through the accessors.
        t"""[1, 2, "three"]""".read[Json].root.arrayElement(0).long
      . assert(_ == 1L)

      test(m"Bcd-overflow number triggers fallback to the boxed form"):
        // 16-digit value overflows the 15-nibble in-Long fast path and
        // forces a Bcd fallback, which doesn't fit the unboxed forms.
        val raw = parseRaw(t"[1, 1234567890123456]")
        Universal.cast[Json.Ast](raw).isArray && !Universal.cast[Json.Ast](raw).isNumberArray
      . assert(identity)

      test(m"Fallback retains the Bcd-overflow number as Bcd"):
        val raw = parseRaw(t"[1, 1234567890123456]")
        Universal.cast[Json.Ast](raw).arrayElement(1).isBcd
      . assert(identity)

      test(m"15-nibble integer exceeds the 14-nibble BCD-Long cap and boxes"):
        // 15 digits fit the parser's in-Long fast path but not the 14-nibble
        // single-Long BCD packing, so the element materializes as a `Bcd`
        // and the array falls back to the boxed form.
        val raw = parseRaw(t"[1, 123456789012345]")
        Universal.cast[Json.Ast](raw).isArray && !Universal.cast[Json.Ast](raw).isNumberArray
      . assert(identity)

      test(m"14-nibble integer stays in the unboxed scala.Array[Long] form"):
        val raw = parseRaw(t"[1, 12345678901234]")
        runtimeClass(raw).getName
      . assert(_ == "[J")

      test(m"Non-number first element keeps the boxed buffer"):
        val raw = parseRaw(t"""["a", 1, 2]""")
        Universal.cast[Json.Ast](raw).isArray && !Universal.cast[Json.Ast](raw).isNumberArray
      . assert(identity)

      test(m"Hand-built boxed array of Longs equals a parsed number array"):
        val elements: Array[Any] = Array(Json.Ast(1L), Json.Ast(2L), Json.Ast(3L))
        val handBuilt = Json.ast(Json.Ast.arr(elements))
        handBuilt == t"[1, 2, 3]".read[Json]
      . assert(identity)

    suite(m"Boxed-array storage"):
      def parseRaw(text: Text): Any = Json.Ast.parse(Array.unsafeFrozen(text.s.getBytes("UTF-8").nn))

      test(m"Empty array round-trips via the printer"):
        given Json.Formatting = Json.Formatting(Unset, false)
        Universal.cast[Json.Ast](parseRaw(t"[]")).show
      . assert(_ == t"[]")

      test(m"Even-length mixed array reports its user-visible length"):
        // [1, "x"] mixes a number and a string, so it must use the boxed
        // (parity-padded) form. The user-visible length is 2 even though
        // the underlying array carries a sentinel pad to keep the length
        // odd (and so distinguishable from an object).
        Universal.cast[Json.Ast](parseRaw(t"""[1, "x"]""")).arrayLength
      . assert(_ == 2)

      test(m"Object equality is preserved"):
        t"""{"a": 1, "b": 2}""".read[Json] == t"""{"b": 2, "a": 1}""".read[Json]
      . assert(identity)

      // #1576: a >7-nibble number that arrives *after* the array is already
      // boxed (a leading non-number) must be decoded to its scalar value, not
      // stored as a raw packed BCD-Long that `double`/`long` then misread.
      test(m"Boxed fractional element decodes to its scalar Double"):
        t"""["x", 1016.865234375]""".read[Json].root.arrayElement(1).double
      . assert(_.coincides(1016.865234375))

      test(m"Boxed multi-digit integer element decodes to its scalar Long"):
        t"""["x", 12345678901234]""".read[Json].root.arrayElement(1).long
      . assert(_ == 12345678901234L)

      // The pre-boxed migration path (number buffered first, then boxed) was
      // already correct — guard it against regressions.
      test(m"Pre-boxed fractional element decodes to its scalar Double"):
        t"""[1016.865234375, "x"]""".read[Json].root.arrayElement(0).double
      . assert(_.coincides(1016.865234375))

      // The purely-numeric (unboxed Array[Long]) path was also already
      // correct — guard it too.
      test(m"Unboxed fractional array element decodes to its scalar Double"):
        t"""[1016.865234375]""".read[Json].root.arrayElement(0).double
      . assert(_.coincides(1016.865234375))

    // Strings of every length up to 150 bytes, with one thing which is not plain ASCII at
    // every place in each, and each begun at each of eight alignments: every point at which a
    // scan changes from words to lanes and back, or gives way to the general path, is crossed.
    suite(m"String content"):
      def plain(length: Int): String =
        val builder = new java.lang.StringBuilder
        var index = 0

        while index < length do
          builder.append(('a' + index%26).toChar)
          index += 1

        Universal.toString(builder).nn

      // How many strings, written with `written` at some place in them, are not read as the
      // same string with `meant` there.
      def failures(written: String, meant: String)(read: (Text, Int) => String): Int =
        var count = 0
        var length = 0

        while length <= 150 do
          var place = 0

          while place <= length do
            val text = plain(length)
            val before = text.substring(0, place).nn
            val after = text.substring(place).nn
            val padding = " ".repeat(length%8).nn
            val json = padding+"{\"line\":\""+before+written+after+"\"}"
            if read(json.tt, padding.length + 9 + place) != before+meant+after then count += 1
            place += 1

          length += 1

        count

      def line(ast: Any): String = ast match
        case fields: scala.Array[Any] => Universal.cast[String](fields(1))
        case other                    => Universal.toString(other).nn

      def tree(json: Text, split: Int): String = line(Json.Ast.parse(bytes(json)))
      def direct(json: Text, split: Int): String = bytes(json).read[Verse in Json].line.s

      // The same bytes in two chunks, parted just before the thing which is not plain.
      def chunked(json: Text, split: Int): String =
        line(Json.Ast.parse(chunks(json, split, json.s.length*4)))

      // The same three, tuned to hand a string's bytes after the first 64 to a vector search.
      def tunedTree(json: Text, split: Int): String =
        import performanceTuning.simdJsonParsing
        line(Json.Ast.parse(bytes(json)))

      def tunedDirect(json: Text, split: Int): String =
        import performanceTuning.simdJsonParsing
        bytes(json).read[Verse in Json].line.s

      def tunedChunked(json: Text, split: Int): String =
        import performanceTuning.simdJsonParsing
        line(Json.Ast.parse(chunks(json, split, json.s.length*4)))

      val cases: scala.List[(String, String, String)] = scala.List
        ( ("nothing but ASCII",          "",                ""),
          ("a two-byte character",       "\u00e6",          "\u00e6"),
          ("a three-byte character",     "\u2019",          "\u2019"),
          ("a four-byte character",      "\ud834\udd1e",    "\ud834\udd1e"),
          ("an escaped line break",      "\\n",             "\n"),
          ("an escaped quote",           "\\\"",            "\""),
          ("an escaped character",       "\\u00e6",         "\u00e6"),
          ("an escaped surrogate pair",  "\\ud834\\udd1e",  "\ud834\udd1e"),
          ("an escape and a character",  "\\n\u2019",       "\n\u2019") )

      cases.foreach: (name, written, meant) =>
        test(m"The AST parser reads strings with ${name.tt}"):
          failures(written, meant)(tree)
        . assert(_ == 0)

        test(m"The direct parser reads strings with ${name.tt}"):
          failures(written, meant)(direct)
        . assert(_ == 0)

        test(m"The chunked parser reads strings with ${name.tt}"):
          failures(written, meant)(chunked)
        . assert(_ == 0)

        test(m"Tuned AST parser reads strings with ${name.tt}"):
          failures(written, meant)(tunedTree)
        . assert(_ == 0)

        test(m"Tuned direct parser reads strings with ${name.tt}"):
          failures(written, meant)(tunedDirect)
        . assert(_ == 0)

        test(m"Tuned chunked parser reads strings with ${name.tt}"):
          failures(written, meant)(tunedChunked)
        . assert(_ == 0)

      // A parse which begins while another is in progress on the same thread must not be given
      // the parser in use (#2905).
      test(m"A parse begun during another is lent a parser of its own"):
        Parser.pool.lend: outer =>
          Parser.pool.lend: inner =>
            Universal.eq(outer, inner)
      . assert(!_)

      test(m"The parser lent last is the one lent next"):
        val first = Parser.pool.lend(java.lang.System.identityHashCode(_))
        val second = Parser.pool.lend(java.lang.System.identityHashCode(_))
        first == second
      . assert(_ == true)

      test(m"A document which parses another while it is read is read whole"):
        val whole: String = t"\"Nothing will come of nothing: speak again\"".s
        var offset = 0

        // The source yields the document a few bytes at a time, and parses another before each.
        def source(sizes: Int*): Iterator[Data] = sizes.iterator.flatMap: size =>
          Json.Ast.parse(bytes(t"""{"line":"How sharper than a serpent's tooth it is"}"""))

          if offset >= whole.length then List() else
            val end = math.min(offset + size, whole.length)
            val slice: Data = bytes(whole.substring(offset, end).nn.tt)
            offset = end
            List(slice)

        Json.Ast.parse(source(5, 5, 5, 5, 5, 5, 5, 5, 5, 5))
      . assert(_ == Json.Ast("Nothing will come of nothing: speak again"))

      // Each way in to the parser hands it the tuning in scope, and none without an import.
      def tuned(read: => Unit): Boolean =
        read
        Parser.pool.lend(_.simd)

      val json = t"""{"line":"Now is the winter of our discontent"}"""

      test(m"Without an import, every parser is scalar"):
        scala.List
          ( tuned(Json.Ast.parse(bytes(json))),
            tuned(bytes(json).read[Verse in Json]),
            tuned(bytes(json).read[Json]),
            tuned(Json.Ast.parse(chunks(json, 9, 64))) )

      . assert(_ == scala.List(false, false, false, false))

      test(m"The tuning import reaches every parser"):
        import performanceTuning.simdJsonParsing

        scala.List
          ( tuned(Json.Ast.parse(bytes(json))),
            tuned(bytes(json).read[Verse in Json]),
            tuned(bytes(json).read[Json]),
            tuned(Json.Ast.parse(chunks(json, 9, 64))) )

      . assert(_ == scala.List(true, true, true, true))

      test(m"The tuning import reaches the derived and strict codecs"):
        import performanceTuning.simdJsonParsing

        scala.List
          ( tuned { import codecs.derived; bytes(json).read[Verse in Json] },
            tuned { bytes(json).read[Verse in Json] } )

      . assert(_ == scala.List(true, true))

      // The same for the number mode, which the read givens once resolved where they were
      // defined, so that an import of `numberModes` never reached `read`.
      def moded(read: => Unit): Json.NumberMode =
        read
        Parser.pool.lend(_.numberMode)

      def everyParser: scala.List[Json.NumberMode] = scala.List
        ( moded(Json.Ast.parse(bytes(json))),
          moded(bytes(json).read[Verse in Json]),
          moded(bytes(json).read[Json]),
          moded(Json.Ast.parse(chunks(json, 9, 64))) )

      test(m"Without an import, every parser reads numbers in full"):
        everyParser

      . assert(_ == scala.List.fill(4)(Json.NumberMode.Full))

      test(m"The number-mode import reaches every parser"):
        import numberModes.doubleNumberMode

        scala.List
          ( moded(Json.Ast.parse(bytes(json))),
            moded(bytes(json).read[Verse in Json]),
            moded(bytes(json).read[Json]),
            moded(Json.Ast.parse(chunks(json, 9, 64))),
            moded { import codecs.derived; bytes(json).read[Verse in Json] },
            moded { bytes(json).read[Verse in Json] } )

      . assert(_ == scala.List.fill(6)(Json.NumberMode.Double))

    // Numbers of the shape which is read in one pass from the window, and of the shapes which
    // it leaves to the state machine: at fourteen nibbles and beyond, with a leading zero, with
    // an exponent, and broken across two chunks at every place.
    suite(m"Plain numbers"):
      given Json.Formatting = Json.Formatting(Unset, false)

      val plain: scala.List[String] = scala.List
        ( "0", "7", "-7", "10", "0.5", "-0.5", "1.5", "123456", "1234567", "12345678",
          "7001.337", "-7001.337", "0.001", "1234567.890123", "12345678901234",
          "123456789012345", "1234567890123456", "12345678.9012345", "-12345678901234567890" )

      val others: scala.List[String] = scala.List("1e2", "2.5e-3", "-1E+5", "0e0", "1.25E10")

      def show(ast: Any): Text = Universal.cast[Json.Ast](ast).show

      test(m"An array of plain numbers is printed as it was written"):
        val json = plain.mkString("[", ",", "]")
        show(Json.Ast.parse(bytes(json.tt))).s
      . assert(_ == plain.mkString("[", ",", "]"))

      test(m"Plain numbers as the values of an object are printed as written"):
        plain.filter: number =>
          val json = "{\"n\":"+number+",\"m\":"+number+"}"
          show(Json.Ast.parse(bytes(json.tt))).s != json
      . assert(_ == scala.Nil)

      test(m"A plain number alone is printed as written"):
        plain.filter: number =>
          show(Json.Ast.parse(bytes(number.tt))).s != number
      . assert(_ == scala.Nil)

      test(m"Numbers broken across two chunks are read as they are whole"):
        val json = (plain ++ others).mkString("[", ", ", "]")
        val whole = show(Json.Ast.parse(bytes(json.tt)))
        var failures = 0
        var split = 1

        while split < json.length do
          if show(Json.Ast.parse(chunks(json.tt, split, json.length))) != whole then failures += 1
          split += 1

        failures
      . assert(_ == 0)

      test(m"A digit after a leading zero is refused in an array"):
        capture[Parse.Error](Json.Ast.parse(bytes(t"[01]")))
      . matches:
          case Parse.Error(_, _, _) => true

      test(m"A point with no digit after it is refused in an array"):
        capture[Parse.Error](Json.Ast.parse(bytes(t"[1.]")))
      . matches:
          case Parse.Error(_, _, _) => true

      test(m"Two points in a number are refused in an array"):
        capture[Parse.Error](Json.Ast.parse(bytes(t"[1.2.3]")))
      . matches:
          case Parse.Error(_, _, _) => true

    // Indentation is passed over a word at a time after each line break.
    suite(m"Indentation"):
      test(m"Values indented by every width up to 40 spaces are read"):
        var failures = 0
        var width = 0

        while width <= 40 do
          val indent = " ".repeat(width).nn
          val json = "[\n"+indent+"1,\n"+indent+"\"two\",\n"+indent+"[\n"+indent+"3\n"+indent+"]\n]"
          val ast = Json.Ast.parse(bytes(json.tt))
          given Json.Formatting = Json.Formatting(Unset, false)
          if Universal.cast[Json.Ast](ast).show != t"[1,\"two\",[3]]" then failures += 1
          width += 1

        failures
      . assert(_ == 0)

      test(m"A line break at the very end of the input is read"):
        Json.Ast.parse(bytes(t"42\n"))
      . assert(_ == Json.Ast(42L))

      test(m"Tabs and carriage returns after a line break are read"):
        Json.Ast.parse(bytes(t"\n\t\r\n  \t42"))
      . assert(_ == Json.Ast(42L))

    // A derived parser expects each key to be the one declared after the last it found, and
    // recognizes it by comparing words; any other key, and any key not written compactly, must
    // be found as it was before.
    // An object of more than sixty-four keys keeps a table of them, of bytes while it has
    // fewer than 256 keys and of `Int`s beyond: objects on every side of those.
    suite(m"Object keys"):
      def member(index: Int): String = "\"part"+index+"\": "+index

      def document(count: Int, repeated: Int = -1): Data =
        val members =
          (0 until count).map: index =>
            member(if index == count - 1 && repeated >= 0 then repeated else index)

        bytes(("{"+members.mkString(", ")+"}").tt)

      val sizes: scala.List[Int] = (0 to 100).toList ++ scala.List(255, 256, 257, 600)

      test(m"An object of any number of keys is read, and has them all"):
        sizes.count: count =>
          val ast = Json.Ast.parse(document(count))

          ast.objectSize != count || (0 until count).exists: index =>
            ast.objectIndexOf("part"+index) != index
            || Json.ast(ast.objectValue(index)).as[Int] != index
      . assert(_ == 0)

      test(m"A key which is not in an object is not found in it"):
        sizes.count: count =>
          val ast = Json.Ast.parse(document(count))
          ast.objectIndexOf("part"+count) != -1 || ast.objectIndexOf("") != -1
      . assert(_ == 0)

      test(m"The first of a repeated key is the one found, in an object of any size"):
        sizes.filter(_ >= 2).count: count =>
          scala.List(0, (count - 1)/2, count - 2).exists: repeated =>
            val ast = Json.Ast.parse(document(count, repeated))
            ast.objectSize != count || ast.objectIndexOf("part"+repeated) != repeated
      . assert(_ == 0)

      test(m"An object is written as it was read, whatever its size"):
        import formatting.compactJsonFormatting

        scala.List(1, 64, 65, 66, 120, 255, 256, 600).count: count =>
          val text = document(count).utf8
          text.read[Json].show != text.read[Json].show.read[Json].show
          || text.read[Json].show.read[Json].root.objectSize != count
      . assert(_ == 0)

      test(m"A field set in a large object is found in it, and the others still are"):
        scala.List(64, 65, 120, 300).count: count =>
          val json = document(count).utf8.read[Json]
          val added = json.modify("last", Json.ast(Json.Ast(7L)))
          val changed = json.modify("part3", Json.ast(Json.Ast(7L)))

          added.root.objectSize != count + 1 || added.root.objectIndexOf("last") != count
          || added.root.objectIndexOf("part9") != 9 || changed.root.objectSize != count
          || changed.root.objectIndexOf("part"+(count - 1)) != count - 1
          || Json.ast(changed.root.objectValue(3)).as[Int] != 7
      . assert(_ == 0)

      test(m"A field removed from a large object is gone, and the others are still found"):
        scala.List(65, 66, 120, 300).count: count =>
          val removed = document(count).utf8.read[Json].delete("part3")

          removed.root.objectSize != count - 1 || removed.root.objectIndexOf("part3") != -1
          || removed.root.objectIndexOf("part"+(count - 1)) != count - 2
      . assert(_ == 0)

    suite(m"Expected keys"):
      val names: scala.List[String] = scala.List
        ( "lear", "hamlet", "macbeth", "prospero", "cymbeline", "guildenstern", "romeoAndJuliet",
          "troilusCressida", "merchantOfVenice", "theTempestActFive", "loveLaboursLostTwo" )

      val expected = Lengths(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11)

      def entries(separator: String): scala.List[String] =
        names.zipWithIndex.map: (name, index) =>
          "\""+name+"\""+separator+(index + 1)

      def read(json: String): Lengths = bytes(json.tt).read[Lengths in Json]

      test(m"Keys in the order they are declared are found"):
        read(entries(":").mkString("{", ",", "}"))
      . assert(_ == expected)

      test(m"Keys in the reverse of the order they are declared are found"):
        read(entries(":").reverse.mkString("{", ",", "}"))
      . assert(_ == expected)

      test(m"Keys with whitespace about them are found"):
        read(entries(" : ").mkString("{ ", " , ", " }"))
      . assert(_ == expected)

      test(m"Keys on lines of their own are found"):
        read(entries(": ").mkString("{\n  ", ",\n  ", "\n}"))
      . assert(_ == expected)

      test(m"A key which only begins as the expected one is passed over"):
        val extended = names.map: name => "\""+name+"s\":0"

        val both = extended.zip(entries(":")).flatMap: (unknown, known) =>
          scala.List(unknown, known)

        read(both.mkString("{", ",", "}"))
      . assert(_ == expected)

      test(m"A key which is only the start of the expected one is passed over"):
        val shortened = names.map: name => "\""+name.substring(0, name.length - 1).nn+"\":0"

        val both = shortened.zip(entries(":")).flatMap: (unknown, known) =>
          scala.List(unknown, known)

        read(both.mkString("{", ",", "}"))
      . assert(_ == expected)

      test(m"Records are found at every distance from the end of the input"):
        val record = entries(":").mkString("{", ",", "}")
        var failures = 0
        var padding = 0

        while padding <= 24 do
          if read(record+" ".repeat(padding).nn) != expected then failures += 1
          padding += 1

        failures
      . assert(_ == 0)

      test(m"A record broken across two chunks at every place is read"):
        val record = entries(":").mkString("{", ",", "}")
        var failures = 0
        var split = 1

        while split < record.length do
          val before = bytes(record.substring(0, split).nn.tt)
          val after = bytes(record.substring(split).nn.tt)
          if Chain(before, after).read[Lengths in Json] != expected then failures += 1
          split += 1

        failures
      . assert(_ == 0)
