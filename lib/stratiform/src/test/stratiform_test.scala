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
package stratiform

import scala.language.unsafeNulls

import java.lang as jl

import adversaria.name
import anticipation.*
import aperture.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize // the suite reads list sizes; the cost is irrelevant here
import fulminate.*
import larceny.*
import gossamer.*
import hieroglyph.*
import panopticon.*
import parasite.*

// The `Tel` lens and optic instances live in `stratiform.optics` now, outside `Tel`'s implicit
// scope, so they must be imported by name.
import stratiform.optics.{telEachOptical, telLens, telOrdinalOptical}
import prepositional.*
import probably.*
import rudiments.*
import spectacular.*
import turbulence.*
import vacuous.*
import zephyrine.*
import murmuration.to

import zephyrine.lineation.linefeedByte

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import codepages.utf8Codepage
import threads.virtualThreads
import probates.cancelProbate
import Tel.given

object Tests extends Suite("tel", m"Stratiform Tests"):
  case class Person(name: Text, age: Int) derives Discernible
  case class Renamed(@name[Tel](t"full_name") fullName: Text, @name(t"yob") year: Int)
  derives Discernible
  case class PersonAge(name: Text, age: Int) derives Discernible
  case class Troupe(name: Text, players: List[Person]) derives Discernible

  // Recursion through a collection (#1429), direct recursion via Optional, and a generic product
  // used over a recursive type (which must stay structurally derived, not mis-read as a codec).
  case class Tree(value: Text, children: List[Tree]) derives Discernible
  case class TreeOpt(value: Text, child: Optional[TreeOpt]) derives Discernible
  case class Boxed[value](value: value) derives Discernible

  // Fixtures for the direct-parsing suite: a declared default, camel→kebab
  // keywords, a nested record, an `Optional` field, and a type with only a
  // custom decoder (read through the AST bridge).
  case class WithDefault(name: Text, age: Int = 18) derives Discernible
  case class KebabRecord(firstName: Text, shoeSize: Int) derives Discernible
  case class Play(title: Text, hero: Person) derives Discernible
  case class OptField(x: Int, note: Optional[Text]) derives Discernible

  // Wide enough that a generated parser finds its fields by a perfect hash of their keywords
  // rather than by comparing with each in turn.
  case class Census
    ( acts: Int, scenes: Int, lines: Int, songs: Int, deaths: Int, duels: Int, ghosts: Int, fools: Int )
  derives Discernible
  case class Scene(place: Text, number: Int) derives Discernible
  case class Act(scene: Scene, size: Int) derives Discernible

  // Model types for the BinTEL direct-parsing suite: a scalar list, and a
  // sum without singleton variants (which the generator does not support).
  case class Readings(values: List[Int], label: Text) derives Discernible

  enum BShape derives Discernible:
    case BCircle(radius: Int)
    case BRect(width: Int, height: Int)

  enum Shape2 derives Discernible:
    case Circle(radius: Int)
    case Rectangle(width: Int, height: Int)
    case Dot

  // An in-memory writable TEL source for the `open[Tel]` suite: readable
  // through its current content, and counting each write-back.
  // [test-harness] in-memory test Cell content var
  class Cell(@scala.caps.unsafe.untrackedCaptures var content: Text):
    // [test-harness] in-memory test Cell write counter
    @scala.caps.unsafe.untrackedCaptures var writes: Int = 0

  given cellStreamable: Cell is Streamable by Text over Credit = cell => Stream(cell.content)

  given cellWritable: Cell is Writable by Data = (cell, stream) =>
    val bytes = summon[Data is Aggregable by Data].accept(stream)
    cell.content = Text(jl.String(Array.unsafeJvm(bytes), java.nio.charset.StandardCharsets.UTF_8))
    cell.writes += 1

  def run(): Unit =
    // A missing `Inspectable` is never a compile error, so coverage is held in place by
    // asserting on the renderings: `fallbacks` returns those which used a marked fallback.
    suite(m"Native-rendering coverage"):
      test(m"a Tel document inspects on one line, with its breaks escaped"):
        t"name Kate\n".read[Tel].inspect
      . assert(_ == t"tel\"name Kate\\n\"")

      test(m"stratiform's types inspect natively"):
        Inspectable.fallbacks(t"name Kate\n".read[Tel].inspect, Tel.empty.inspect)
      . assert(_ == Nil)

      test(m"emit streams exactly the text show renders"):
        val source = t"tel 1.0\n\n# people\nperson Kate  # lead\n  age 21\n\nperson Hal\n"
        val parsed = source.read[Tel]
        supervise(Tel.emit(parsed).to[List].join) == parsed.show
      . assert(identity)

      test(m"emit of an encoded value wraps it in a document, as show does"):
        val parsed = t"name Kate\n".read[Tel]
        supervise(Tel.emit(parsed).to[List].join) == parsed.show
      . assert(identity)

      test(m"the push form of emit delivers exactly the text show renders"):
        val parsed = t"tel 1.0\n\n# people\nperson Kate  # lead\n  age 21\n".read[Tel]
        val builder = new jl.StringBuilder()
        Tel.emit[Text](parsed, chunk => builder.append(chunk.s))
        String(builder).tt == parsed.show
      . assert(identity)

      test(m"lend hands out borrowed blocks whose bytes equal the encoded text"):
        val parsed = t"name Cæsar ☃ 😀\nage 21\n".read[Tel]
        val out = new java.io.ByteArrayOutputStream()

        Tel.lend(parsed): region =>
          interval =>
            val extent: Interval = interval
            out.write(unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw)), extent.start.n0, extent.size)

        java.util.Arrays.equals(out.toByteArray, parsed.show.s.getBytes("UTF-8"))
      . assert(identity)

      test(m"emit as UTF-8 bytes matches the encoded text, including non-ASCII"):
        val parsed = t"name Cæsar ☃ 😀\n".read[Tel]
        val out = new java.io.ByteArrayOutputStream()
        Tel.emit[Data](parsed, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        java.util.Arrays.equals(out.toByteArray, parsed.show.s.getBytes("UTF-8"))
      . assert(identity)

    // Positive fixtures whose reference dump differs from this implementation's
    // presentation model by design; each is explained in the corpus
    // DIVERGENCES note. Their structure is still checked by the round-trip and
    // streaming-parity suites below.
    val treeDivergences: List[Text] = List
      ( t"schema-with-encoding" )          // a blank line after a source atom ends its block

    suite(m"Positive corpus"):
      CorpusLoader.positive.each: testcase =>
        if !treeDivergences.has(testcase.stem) then
          test(m"parses ${testcase.stem}"):
            val parsed = testcase.source.read[Tel]
            TelCheckTree.of(parsed)
          . assert(_ == CheckFormat.parse(testcase.check).tree)

    suite(m"Round-trip print → parse"):
      CorpusLoader.positive.each: testcase =>
        test(m"round-trip ${testcase.stem}"):
          val first = testcase.source.read[Tel]
          val printed = first.show
          val reparsed = printed.s.tt.read[Tel]
          TelCheckTree.of(reparsed)
        . assert(_ == TelCheckTree.of(testcase.source.read[Tel]))

    // The byte-level writer copies parsed atoms from the parser's arena rather than rendering
    // them as text, so every fixture checks that it writes exactly the encoding of `show`.
    suite(m"Leading spaces"):
      def source(text: Text): Text =
        import strategies.throwUnsafely
        text.read[Tel].childCompounds.to[List].head.let(_.atoms.to[List].last).lay(t""):
          case Tel.Atom.Source(text) => text
          case _                     => t""

      test(m"a `!` after a source atom's indentation is its content"):
        source(t"title\n    - a\n    ! b\n")
      . assert(_ == t"- a\n! b")

      test(m"a source atom may begin with a `!`"):
        source(t"title\n    ! a\n    - b\n")
      . assert(_ == t"! a\n- b")

      test(m"a `!` alone is a source atom's content"):
        source(t"title\n    - a\n    !\n")
      . assert(_ == t"- a\n!")

    // A source atom's lines are gathered as bytes and decoded together, once it ends.
    suite(m"Source atoms of many lines"):
      def block(text: Text): Text =
        import strategies.throwUnsafely
        text.read[Tel].childCompounds.to[List].head.let(_.atoms.to[List].last).lay(t""):
          case Tel.Atom.Source(text) => text
          case _                     => t""

      test(m"a source atom longer than its first buffer is read whole"):
        val lines = scala.List.fill(40)("To be, or not to be, that is the question")
        val text = block(("speech\n"+lines.map("    "+_).mkString("\n")+"\n").tt)
        text == lines.mkString("\n").tt
      . assert(_ == true)

      test(m"the spaces which end a line of a source atom are not its content"):
        block(t"speech\n    To be,   \n    or not to be \n")
      . assert(_ == t"To be,\nor not to be")

      test(m"blank lines within a source atom and deeper indentation are its content"):
        block(t"speech\n    To be,\n\n\n      or not\n    to be\n")
      . assert(_ == t"To be,\n\n\n  or not\nto be")

      test(m"a source atom holds characters which are not ASCII"):
        block(t"speech\n    Être ou ne pas être,\n    telle est la question — 𝄞\n")
      . assert(_ == t"Être ou ne pas être,\ntelle est la question — 𝄞")

    // An atom which follows two spaces holds its single spaces as content, and is read as one
    // run, a word at a time; these are the places where that run must end, or must not.
    suite(m"Spaced atoms"):
      def atoms(text: Text): List[Text] =
        import strategies.throwUnsafely
        text.read[Tel].childCompounds.to[List].head.lay(List[Text]()): compound =>
          compound.atoms.to[List].map:
            case Tel.Atom.Inline(text, _) => text
            case _                        => t"?"

      val speech =
        "to be or not to be that is the question whether tis nobler in the mind to suffer"

      test(m"a spaced atom is read whole"):
        atoms(t"line  To be, or not to be\n")
      . assert(_ == List(t"To be, or not to be"))

      test(m"a spaced atom of every length is read whole, after a keyword of every length"):
        var failures = 0
        var length = 1

        while length <= speech.length do
          val value = speech.substring(0, length).nn

          if !value.endsWith(" ") then
            var width = 1

            while width <= 9 do
              val keyword = "guildenstern".substring(0, width).nn
              val document = keyword+"  "+value+"\nnext  to be\n"
              if atoms(document.tt) != List(value.tt) then failures += 1
              width += 1

          length += 1

        failures
      . assert(_ == 0)

      test(m"two spaces at any place end a spaced atom and begin another"):
        var failures = 0
        var length = 1

        while length <= 40 do
          val first = speech.substring(0, length).nn

          if !first.endsWith(" ") then
            val document = "line  "+first+"  or not to be\n"
            if atoms(document.tt) != List(first.tt, t"or not to be") then failures += 1

          length += 1

        failures
      . assert(_ == 0)

      test(m"a sigil within a spaced atom is content"):
        atoms(t"line  see # the third act, and # the fifth\n")
      . assert(_ == List(t"see # the third act, and # the fifth"))

      test(m"a spaced atom ends at a carriage return and line feed"):
        atoms(t"line  to be or not to be that is the question\r\nnext  to be\r\n")
      . assert(_ == List(t"to be or not to be that is the question"))

      test(m"a spaced atom ends at the end of the input"):
        atoms(t"line  to be or not to be that is the question")
      . assert(_ == List(t"to be or not to be that is the question"))

      test(m"a spaced atom holds characters which are not ASCII"):
        atoms(t"line  être ou ne pas être, telle est la question — Hamlet\n")
      . assert(_ == List(t"être ou ne pas être, telle est la question — Hamlet"))

    suite(m"Byte-level serialization"):
      def lent(tel: Tel): scala.Array[Byte] =
        val out = new java.io.ByteArrayOutputStream()

        Tel.lend(tel): region =>
          interval =>
            val extent: Interval = interval
            val raw = unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw))
            out.write(raw, extent.start.n0, extent.size)

        out.toByteArray.nn

      CorpusLoader.positive.each: testcase =>
        test(m"lend writes the encoding of show for ${testcase.stem}"):
          val parsed = testcase.source.read[Tel]
          java.util.Arrays.equals(lent(parsed), parsed.show.s.getBytes("UTF-8"))
        . assert(identity)

      test(m"lend writes the encoding of show for an encoded value"):
        val encoded = Person(t"Cæsar ☃", 30).encode
        java.util.Arrays.equals(lent(encoded), encoded.show.s.getBytes("UTF-8"))
      . assert(identity)

    suite(m"Blank-then-deeper layout (§9, issue #1834)"):
      // Blank lines have no structural effect: a blank run before a deeper
      // line neither errors nor (formerly) silently ends the document. The
      // blanks are preserved as a blank-only block, so these documents must
      // round-trip byte-for-byte.
      test(m"a blank line before a first child round-trips byte-for-byte"):
        t"parent\n\n  child\n".read[Tel].show
      . assert(_ == t"parent\n\n  child\n")

      test(m"a blank line before a deeper comment round-trips byte-for-byte"):
        t"parent\n\n  # note\n  child\n".read[Tel].show
      . assert(_ == t"parent\n\n  # note\n  child\n")

      test(m"a blank line before a grandchild round-trips byte-for-byte"):
        t"parent\n  a\n\n    b\n".read[Tel].show
      . assert(_ == t"parent\n  a\n\n    b\n")

      test(m"two blank lines before a first child round-trip byte-for-byte"):
        t"parent\n\n\n  child\n".read[Tel].show
      . assert(_ == t"parent\n\n\n  child\n")

      test(m"a blank line before an over-indented line fails fast with E111"):
        capture[Tel.Error](t"parent\n\n    too-deep\n".read[Tel]).reason.number
      . assert(_ == 111)

      test(m"the streaming parser agrees on a blank-then-deeper document"):
        val source = t"parent\n\n  child value\n"
        val bytes: Data = summon[Codepage].encoded(source)
        TelCheckTree.of(Tel.make(Tel.Parser.parse(Cursor[Data](bytes))))
        == TelCheckTree.of(source.read[Tel])
      . assert(identity)

    suite(m"Line endings and blank lines after a source atom"):
      test(m"a document ending in a source atom keeps its final line ending"):
        t"note\n    first\n    second\n".read[Tel].show
      . assert(_ == t"note\n    first\n    second\n")

      test(m"a document ending in a source atom with no final line ending gains none"):
        t"note\n    first\n    second".read[Tel].show
      . assert(_ == t"note\n    first\n    second")

      test(m"a nested source atom at the end keeps the final line ending"):
        t"play\n  note\n      first\n      second\n".read[Tel].show
      . assert(_ == t"play\n  note\n      first\n      second\n")

      test(m"a CRLF document ending in a source atom keeps its final line ending"):
        t"note\r\n    first\r\n    second\r\n".read[Tel].show
      . assert(_ == t"note\r\n    first\r\n    second\r\n")

      test(m"a blank line after a source atom survives a round trip"):
        t"detail\n    All about it.\n\nentry Text\n".read[Tel].show
      . assert(_ == t"detail\n    All about it.\n\nentry Text\n")

      test(m"two blank lines after a source atom survive a round trip"):
        t"detail\n    All about it.\n\n\nentry Text\n".read[Tel].show
      . assert(_ == t"detail\n    All about it.\n\n\nentry Text\n")

      test(m"a blank line after a nested source atom survives a round trip"):
        t"play\n  detail\n      All about it.\n\n  entry Text\n".read[Tel].show
      . assert(_ == t"play\n  detail\n      All about it.\n\n  entry Text\n")

      test(m"blank lines after a source atom are not part of its text"):
        t"detail\n    All about it.\n\nentry Text\n".read[Tel].field(t"detail").let(_.primaryAtom)
      . assert(_ == t"All about it.")

      test(m"a blank line inside a source atom is still part of its text"):
        t"detail\n    one\n\n    two\nentry Text\n".read[Tel].field(t"detail").let(_.primaryAtom)
      . assert(_ == t"one\n\ntwo")

      test(m"a blank line after a source atom ends its block"):
        t"detail\n    All about it.\n\nentry Text\n".read[Tel].blocks.length
      . assert(_ == 2)

      test(m"a comment after a source atom and a blank line survives a round trip"):
        t"code\n    src\n\n# note\nnext\n".read[Tel].show
      . assert(_ == t"code\n    src\n\n# note\nnext\n")

      test(m"blank lines at the end of a document after a source atom survive"):
        t"note\n    first\n\n".read[Tel].show
      . assert(_ == t"note\n    first\n\n")

      test(m"a blank line at the end of a document survives a round trip"):
        t"a\n\n".read[Tel].show
      . assert(_ == t"a\n\n")

    suite(m"The document tree"):
      val source = t"tel 1.0\n\n# cast\nrole Viola\n\n# setting\nplace\n  name Illyria\n"

      test(m"a parsed value gives its document"):
        source.read[Tel].document.let(_.pragma.let(_.version))
      . assert(_ == (1, 0))

      test(m"a navigated value has no document"):
        source.read[Tel].field(t"place").let(_.document)
      . assert(_.absent)

      test(m"blocks keep the comments which childCompounds drops"):
        source.read[Tel].blocks.to[List].map(_.comments.to[List].map(_.text))
      . assert(_ == List(List(t"cast"), List(t"setting")))

      test(m"blocks keep the blank lines after each block"):
        source.read[Tel].blocks.to[List].map(_.trailingBlankLines)
      . assert(_ == List(1, 0))

      test(m"transform renames every keyword and keeps the layout"):
        source.read[Tel].transform { compound => compound.copy(keyword = compound.keyword.upper) }.show
      . assert(_ == t"tel 1.0\n\n# cast\nROLE Viola\n\n# setting\nPLACE\n  NAME Illyria\n")

      test(m"transform gives a compound its transformed children"):
        var seen: List[Text] = Nil

        source.read[Tel].transform: compound =>
          seen = compound.keyword :: seen
          compound

        seen.reverse
      . assert(_ == List(t"role", t"name", t"place"))

      test(m"transform with the identity changes nothing"):
        source.read[Tel].transform(identity).show
      . assert(_ == source)

    suite(m"Reading from a stream as it arrives"):
      // The bytes as a stream of `size`-byte chunks, so that every token straddles a chunk
      // boundary somewhere, and the readers' `accept` (not `aggregate`) is the path taken.
      def dribble(bytes: Data, size: Int): Stream[Data] over Credit =
        Iterator.range(0, bytes.length, size)
        . map: start =>
            bytes.segment(start.z till (start + size).min(bytes.length).z)
        . stream

      CorpusLoader.positive.each: testcase =>
        if !treeDivergences.has(testcase.stem) then
          List(1, 3, 64).each: size =>
            test(m"${testcase.stem} parses in $size-byte chunks"):
              val tel = summon[Tel is Aggregable by Data].accept(dribble(testcase.source, size))
              TelCheckTree.of(tel)
            . assert(_ == CheckFormat.parse(testcase.check).tree)

      val person: Data = summon[Codepage].encoded(t"name Percy\nage 30\n")

      test(m"a value decodes from a one-byte-chunk stream"):
        summon[(Tests.Person in Tel) is Aggregable by Data].accept(dribble(person, 1))
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"a value parses directly from a one-byte-chunk stream"):
        given Tests.Person is Tel.Parsable = Tel.Parsable.derived
        summon[(Tests.Person in Tel) is Aggregable by Data].accept(dribble(person, 1))
      . assert(_ == Tests.Person(t"Percy", 30))

      CorpusLoader.streaming.filter(!_.check.s.contains("errors:")).each: testcase =>
        test(m"${testcase.stem} yields its documents one at a time from one-byte chunks"):
          dribble(testcase.source, 1).documents.map(TelCheckTree.of).to[List]
        . assert(_ == CheckFormat.parseStream(testcase.check).map(_.tree))

      CorpusLoader.streaming.filter(!_.check.s.contains("errors:")).each: testcase =>
        test(m"${testcase.stem} parses as documents in one-byte chunks"):
          summon[List[Tel] is Aggregable by Data].accept(dribble(testcase.source, 1))
          . map(TelCheckTree.of)
        . assert(_ == CheckFormat.parseStream(testcase.check).map(_.tree))

      test(m"a document loads from a one-byte-chunk stream"):
        summon[Tel is Loadable by Data].load(dribble(person, 1)).root.as[Tests.Person]
      . assert(_ == Tests.Person(t"Percy", 30))

    suite(m"Streaming parser — positive corpus"):
      CorpusLoader.positive.each: testcase =>
        if !treeDivergences.has(testcase.stem) then
          test(m"streaming parses ${testcase.stem}"):
            val cursor = Cursor[Data](testcase.source)
            val doc = Tel.Parser.parse(cursor)
            TelCheckTree.of(Tel.make(doc))
          . assert(_ == CheckFormat.parse(testcase.check).tree)

    suite(m"Streaming parser — parity with Tel.Parser"):
      CorpusLoader.positive.each: testcase =>
        test(m"streaming matches Tel.Parser on ${testcase.stem}"):
          val a = TelCheckTree.of(testcase.source.read[Tel])
          val b = TelCheckTree.of(Tel.make(
            Tel.Parser.parse(Cursor[Data](testcase.source))))
          a == b
        . assert(identity)

    suite(m"Streaming parser — round-trip"):
      CorpusLoader.positive.each: testcase =>
        test(m"streaming round-trip ${testcase.stem}"):
          val first = Tel.Parser.parse(Cursor[Data](testcase.source))
          val printed = Tel.make(first).show
          val bytes: Data = summon[Codepage].encoded(printed)
          val reparsed = Tel.Parser.parse(Cursor[Data](bytes))
          TelCheckTree.of(Tel.make(reparsed)) == TelCheckTree.of(Tel.make(first))
        . assert(identity)

    suite(m"Streaming parser — negative corpus (E1xx)"):
      CorpusLoader.negative.each: testcase =>
        val codes = CorpusLoader.expectedCodes(testcase)
        if !codes.nil && codes.all(_ < 200) then
          test(m"streaming raises an expected E1xx error on ${testcase.stem}"):
            codes.has:
              capture[Tel.Error](Tel.Parser.parse(Cursor[Data](testcase.source)))
              .reason.number
          . assert(_ == true)

    suite(m"Streaming parser — chunk-boundary fuzz"):
      def chunkedCursor(data: Data, n: Int): Cursor[Data, ?] =
        val it = new Iterator[Data]:
          var p: Int = 0
          var head: Data = Data()

          def advance(): Boolean = p < data.length && {
            val end = (p + n).min(data.length)
            head = data.segment(p.z till end.z)
            p = end
            true }

          def current: Data = head

        Cursor(it)

      CorpusLoader.positive.each: testcase =>
        test(m"all chunk sizes parse identically on ${testcase.stem}"):
          val baseline = TelCheckTree.of(Tel.make(
            Tel.Parser.parse(Cursor[Data](testcase.source))))
          val sizes = List(1, 7, 64, 1024, testcase.source.length.max(1))
          sizes.all: n =>
            val tree = TelCheckTree.of(Tel.make(
              Tel.Parser.parse(chunkedCursor(testcase.source, n))))
            tree == baseline
        . assert(identity)

      // Diagnostics must be chunking-invariant too: the fail-fast first error
      // is the same whatever the chunk boundaries.
      CorpusLoader.negative.each: testcase =>
        val codes = CorpusLoader.expectedCodes(testcase)
        if !codes.nil && codes.all(_ < 200) then
          test(m"all chunk sizes raise the same error on ${testcase.stem}"):
            val baseline =
              capture[Tel.Error](Tel.Parser.parse(Cursor[Data](testcase.source))).reason.number
            val sizes = List(1, 7, 64, 1024, testcase.source.length.max(1))
            sizes.all: n =>
              capture[Tel.Error](Tel.Parser.parse(chunkedCursor(testcase.source, n)))
              . reason.number == baseline
          . assert(identity)

    suite(m"Document streams (§6.1)"):
      // Each `.check` fixture holds a `=== document N ===` sequence; the parsed
      // documents must match it document-for-document. Fixtures whose `.check`
      // carries an `errors:` section exercise per-document error *recovery* in
      // streaming mode (the reference still yields a recovered document and
      // reports its errors). Stratiform's `Chain[Tel]`/`List[Tel]` model is
      // deliberately fail-fast (see "a malformed document in a stream raises"
      // below) and carries no per-document error list, so those fixtures are
      // skipped pending the in-progress upstream error-isolation work.
      CorpusLoader.streaming.filter(!_.check.s.contains("errors:")).each: testcase =>
        test(m"read[List[Tel]] parses ${testcase.stem}"):
          testcase.source.read[List[Tel]].map(TelCheckTree.of)
        . assert(_ == CheckFormat.parseStream(testcase.check).map(_.tree))

        // `Chain[Tel]` is proscenium's `Chain[Tel]`; this file doesn't
        // import the predef alias, so spell it out.
        test(m"read[Chain[Tel]] parses ${testcase.stem}"):
          testcase.source.read[Chain[Tel]].map(TelCheckTree.of).to[List]
        . assert(_ == CheckFormat.parseStream(testcase.check).map(_.tree))

      test(m"two documents yield a list of two"):
        CorpusLoader.caseByStem(t"stream", t"two-documents").source.read[List[Tel]].size
      . assert(_ == 2)

      test(m"a trailing separator yields no empty trailing document"):
        CorpusLoader.caseByStem(t"stream", t"trailing-separator").source.read[List[Tel]].size
      . assert(_ == 1)

      test(m"two consecutive separators yield an empty document between them"):
        CorpusLoader.caseByStem(t"stream", t"empty-between").source.read[List[Tel]].size
      . assert(_ == 3)

      test(m"a malformed document in a stream raises (fail-fast)"):
        // The second document has an odd indentation (E107); reading the whole
        // list eagerly surfaces it.
        capture[Tel.Error](t"a 1\n##\nparent\n   bad".read[List[Tel]]).reason.number
      . assert(_ == 107)

      test(m"read[Chain[Tel]] is lazy past a malformed later document"):
        val source = t"first ok\n##\nparent\n   bad"
        source.read[Chain[Tel]].head.let(TelCheckTree.of(_))
      . assert(_ == TelCheckTree.of(t"first ok".read[Tel]))

    suite(m"Encode/decode primitives"):
      test(m"Text round-trip"):
        t"hello".encode.as[Text]
      . assert(_ == t"hello")

      test(m"Int round-trip"):
        42.encode.as[Int]
      . assert(_ == 42)

      test(m"Boolean round-trip"):
        true.encode.as[Boolean]
      . assert(identity)

      test(m"Long round-trip"):
        1234567890123L.encode.as[Long]
      . assert(_ == 1234567890123L)

    suite(m"Wisteria derivation"):
      test(m"case class round-trip"):
        Tests.Person(t"Percy", 30).encode.as[Tests.Person]
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"@name[Tel] keyword is used verbatim (overriding camel→kebab)"):
        t"full_name Nym\nyob 1984\n".read[Tel].as[Tests.Renamed]
      . assert(_ == Tests.Renamed(t"Nym", 1984))

      test(m"@name renames round-trip"):
        Tests.Renamed(t"Nym", 1984).encode.as[Tests.Renamed]
      . assert(_ == Tests.Renamed(t"Nym", 1984))

      test(m"a List field encodes as one repeated compound per element"):
        val troupe =
          Tests.Troupe(t"Athens", List(Tests.Person(t"Quince", 30), Tests.Person(t"Bottom", 25)))
        troupe.encode.childCompounds.filter(_.keyword == t"players").length
      . assert(_ == 2)

      test(m"an empty List field encodes as no compounds"):
        Tests.Troupe(t"Athens", Nil).encode.childCompounds.filter(_.keyword == t"players").length
      . assert(_ == 0)

      test(m"an unset Optional field encodes as no compounds"):
        Tests.OptField(7, Unset).encode.childCompounds.filter(_.keyword == t"note").length
      . assert(_ == 0)

      test(m"an unset Optional field round-trips as Unset through the text format"):
        Tests.OptField(7, Unset).encode.as[Tests.OptField]
      . assert(_ == Tests.OptField(7, Unset))

      test(m"a present empty Optional field round-trips as empty text"):
        Tests.OptField(7, t"").encode.as[Tests.OptField]
      . assert(_ == Tests.OptField(7, t""))

      test(m"a sum encodes its variant as a child keyed by the variant name"):
        val shape: Tests.Shape2 = Tests.Shape2.Circle(7)
        shape.encode.childCompounds.head.let(_.keyword)
      . assert(_ == t"circle")

      test(m"a single-field sum variant round-trips"):
        val shape: Tests.Shape2 = Tests.Shape2.Circle(7)
        shape.encode.as[Tests.Shape2]
      . assert(_ == Tests.Shape2.Circle(7))

      test(m"a multi-field sum variant round-trips"):
        val shape: Tests.Shape2 = Tests.Shape2.Rectangle(3, 4)
        shape.encode.as[Tests.Shape2]
      . assert(_ == Tests.Shape2.Rectangle(3, 4))

      test(m"a fieldless sum variant round-trips"):
        val shape: Tests.Shape2 = Tests.Shape2.Dot
        shape.encode.as[Tests.Shape2]
      . assert(_ == Tests.Shape2.Dot)

      test(m"an anchored decoder reads a singleton variant"):
        val value: Anchored = Anchored.Blank
        value.encode.as[Anchored]
      . assert(_ == Anchored.Blank)

      test(m"an anchored decoder reads a product variant"):
        val value: Anchored = Anchored.Measure(2.5)
        value.encode.as[Anchored]
      . assert(_ == Anchored.Measure(2.5))

      test(m"decoding a sum from an empty node raises Absent, not a crash"):
        capture[Tel.Error](t"\n".read[Tel].as[Tests.Shape2]).reason
      . assert(_ == Tel.Error.Reason.Absent)

      val tree =
        Tests.Tree(t"root", List(Tests.Tree(t"a", Nil),
            Tests.Tree(t"b", List(Tests.Tree(t"c", Nil)))))

      test(m"a type recursive through a List round-trips"):
        tree.encode.as[Tests.Tree]
      . assert(_ == tree)

      test(m"a directly-recursive type via Optional round-trips"):
        val value = Tests.TreeOpt(t"a", Tests.TreeOpt(t"b", Unset))
        value.encode.as[Tests.TreeOpt]
      . assert(_ == Tests.TreeOpt(t"a", Tests.TreeOpt(t"b", Unset)))

      test(m"a generic product over a recursive type stays structurally derived"):
        Tests.Boxed(tree).encode.as[Tests.Boxed[Tests.Tree]]
      . assert(_ == Tests.Boxed(tree))

      test(m"a decoder for a collection of a recursive type summons at the top level"):
        summon[List[Tests.Tree] is Tel.Decodable]
      . assert(_ != null)

    suite(m"sum-type schema derivation"):
      test(m"a sum derives a select with one variant per case"):
        Tels.tels[Tests.Shape2](t"shape").selects.bind(_.variants).map(_.keyword).to[List]
      . assert(_ == List(t"circle", t"rectangle", t"dot"))

      test(m"each product variant references its registered record"):
        val schema = Tels.tels[Tests.Shape2](t"shape")
        schema.selects.head.lay(-1): select =>
          select.variants.seek(_.keyword == t"rectangle").let(_.variantType) match
            case Tels.Reference(name) => schema.records.seek(_.name == name).lay(-1)(_.members.size)
            case _                    => -1
      . assert(_ == 2)

      test(m"the document root references the select"):
        Tels.tels[Tests.Shape2](t"shape").document.members.map:
          case ref: Tels.SelectRef => ref.reference
          case _                   => t""
        . to[List]
      . assert(_ == List(t"Shape2"))

    suite(m"`in Tel` decoder shorthand"):
      test(m"`read[T in Tel]` resolves a value directly from text"):
        t"name Percy\nage 30\n".read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Percy", 30))

    suite(m"Direct parsing tests"):
      given Tests.Person is Tel.Parsable = Tel.Parsable.derived
      given Tests.Troupe is Tel.Parsable = Tel.Parsable.derived
      given Tests.Renamed is Tel.Parsable = Tel.Parsable.derived
      given Tests.WithDefault is Tel.Parsable = Tel.Parsable.derived
      given Tests.KebabRecord is Tel.Parsable = Tel.Parsable.derived
      given Tests.Play is Tel.Parsable = Tel.Parsable.derived
      given Tests.OptField is Tel.Parsable = Tel.Parsable.derived
      given Tests.Tree is Tel.Parsable = Tel.Parsable.derived
      given Tests.TreeOpt is Tel.Parsable = Tel.Parsable.derived

      // The acceptance criterion for derivation: the direct read must equal
      // the AST-path read, for the same input.
      inline def parity[value: Discernible](tel: Text)
        ( using value is Tel.Parsable, value is Tel.Decodable )
      :   Boolean =
        tel.read[value in Tel] == tel.read[Tel].as[value]

      test(m"Derive a direct product parser"):
        t"name Percy\nage 30\n".read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"Derived parser accepts reordered fields, equally on both paths"):
        parity[Tests.Person](t"age 30\nname Percy\n")
      . assert(identity)

      test(m"Field names map to kebab-case keywords"):
        t"first-name Hal\nshoe-size 9\n".read[Tests.KebabRecord in Tel]
      . assert(_ == Tests.KebabRecord(t"Hal", 9))

      test(m"@name renames apply to direct parsing"):
        parity[Tests.Renamed](t"full_name Hal\nyob 1983\n")
      . assert(identity)

      test(m"A missing field takes the declared default"):
        t"name Nym\n".read[Tests.WithDefault in Tel]
      . assert(_ == Tests.WithDefault(t"Nym", 18))

      test(m"A missing required field raises Tel.Error Absent"):
        capture[Tel.Error](t"age 30\n".read[Tests.Person in Tel]).reason
      . assert(_ == Tel.Error.Reason.Absent)

      test(m"A repeatable field gathers scattered occurrences, as on the AST path"):
        val doc = t"players\n  name Quince\n  age 1\nname Athens\nplayers\n  name Bottom\n  age 2\n"
        (doc.read[Tests.Troupe in Tel], parity[Tests.Troupe](doc))
      . assert(_ == (Tests.Troupe(t"Athens", List(Tests.Person(t"Quince", 1),
          Tests.Person(t"Bottom", 2))), true))

      test(m"A duplicate non-repeatable keyword keeps the first match, as on the AST path"):
        val doc = t"name Hal\nname Nym\nage 50\n"
        (doc.read[Tests.Person in Tel], parity[Tests.Person](doc))
      . assert(_ == (Tests.Person(t"Hal", 50), true))

      test(m"Nested records parse directly"):
        val doc = t"title Henry\nhero\n  name Hal\n  age 40\n"
        (doc.read[Tests.Play in Tel], parity[Tests.Play](doc))
      . assert(_ == (Tests.Play(t"Henry", Tests.Person(t"Hal", 40)), true))

      test(m"A blank line before a nested record's children parses directly (#1834)"):
        val doc = t"title Henry\nhero\n\n  name Hal\n  age 40\n"
        (doc.read[Tests.Play in Tel], parity[Tests.Play](doc))
      . assert(_ == (Tests.Play(t"Henry", Tests.Person(t"Hal", 40)), true))

      test(m"An absent Optional field reads as Unset, equally on both paths"):
        val doc = t"x 1\n"
        (doc.read[Tests.OptField in Tel], parity[Tests.OptField](doc))
      . assert(_ == (Tests.OptField(1, Unset), true))

      test(m"A present Optional field reads its value, equally on both paths"):
        val doc = t"x 1\nnote hello\n"
        (doc.read[Tests.OptField in Tel], parity[Tests.OptField](doc))
      . assert(_ == (Tests.OptField(1, t"hello"), true))

      test(m"A source atom supplies a scalar field, equally on both paths"):
        val doc = t"name\n    Harry\n    Percy\nage 30\n"
        (doc.read[Tests.Person in Tel], parity[Tests.Person](doc))
      . assert(_ == (Tests.Person(t"Harry\nPercy", 30), true))

      test(m"A literal atom supplies a scalar field, equally on both paths"):
        val doc = t"name\n      ---\nHarry  Percy\n      ---\nage 30\n"
        (doc.read[Tests.Person in Tel], parity[Tests.Person](doc))
      . assert(_ == (Tests.Person(t"Harry  Percy", 30), true))

      test(m"A source atom supplies a numeric field, equally on both paths"):
        val doc = t"name Hal\nage\n    30\n"
        (doc.read[Tests.Person in Tel], parity[Tests.Person](doc))
      . assert(_ == (Tests.Person(t"Hal", 30), true))

      test(m"A source atom gives an Optional field substance, equally on both paths"):
        val doc = t"x 1\nnote\n    hello there\n"
        (doc.read[Tests.OptField in Tel], parity[Tests.OptField](doc))
      . assert(_ == (Tests.OptField(1, t"hello there"), true))

      test(m"Unknown keywords are skipped, including their child subtrees"):
        t"name Hal\nextra one two\n  deep 1\n  deeper\n    x 9\nage 50\n"
        . read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Hal", 50))

      test(m"Comments and blank lines between fields are transparent"):
        parity[Tests.Person](t"# leading\nname Hal\n\n# interlude\nage 50\n")
      . assert(identity)

      test(m"Recursive types parse directly"):
        val doc = t"value a\nchildren\n  value b\nchildren\n  value c\n"
        (doc.read[Tests.Tree in Tel], parity[Tests.Tree](doc))
      . assert(_ == (Tests.Tree(t"a", List(Tests.Tree(t"b", Nil), Tests.Tree(t"c", Nil))), true))

      test(m"Recursion through an Optional parses directly"):
        val doc = t"value a\nchild\n  value b\n"
        (doc.read[Tests.TreeOpt in Tel], parity[Tests.TreeOpt](doc))
      . assert(_ == (Tests.TreeOpt(t"a", Tests.TreeOpt(t"b", Unset)), true))

      test(m"A top-level collection reads every entry as an element"):
        val doc = t"p\n  name Hal\n  age 1\nq\n  name Nym\n  age 2\n"
        (doc.read[List[Tests.Person] in Tel], parity[List[Tests.Person]](doc))
      . assert(_ == (List(Tests.Person(t"Hal", 1), Tests.Person(t"Nym", 2)), true))

      test(m"A field type with only a custom Decodable reads through the bridge"):
        // The documented escape hatch for a type whose hand-written decoder
        // must win over structural derivation.
        given Tests.Scene is Tel.Decodable =
          Tel.Decodable(() => Morphology.Str) { tel => Tests.Scene(tel.primaryAtom, 0) }

        given Tests.Scene is Tel.Parsable =
          Tel.Parsable.fromDecodable(summon[Tests.Scene is Tel.Decodable])

        given Tests.Act is Tel.Parsable = Tel.Parsable.derived

        val doc = t"scene Heath\nsize 3\n"
        (doc.read[Tests.Act in Tel], parity[Tests.Act](doc))
      . assert(_ == (Tests.Act(Tests.Scene(t"Heath", 0), 3), true))

    suite(m"Staged direct parsing tests"):
      given Tests.Person is Tel.Parsable = Tel.Parsable.staged
      given Tests.Troupe is Tel.Parsable = Tel.Parsable.staged
      given Tests.Renamed is Tel.Parsable = Tel.Parsable.staged
      given Tests.WithDefault is Tel.Parsable = Tel.Parsable.staged
      given Tests.KebabRecord is Tel.Parsable = Tel.Parsable.staged
      given Tests.Play is Tel.Parsable = Tel.Parsable.staged
      given Tests.OptField is Tel.Parsable = Tel.Parsable.staged
      given Tests.Tree is Tel.Parsable = Tel.Parsable.staged
      given Tests.TreeOpt is Tel.Parsable = Tel.Parsable.staged

      // The acceptance criterion for staged generation: the staged read must
      // equal the AST-path read, for the same input.
      inline def parity[value: Discernible](tel: Text)
        ( using value is Tel.Parsable, value is Tel.Decodable )
      :   Boolean =
        tel.read[value in Tel] == tel.read[Tel].as[value]

      test(m"A staged parser reads a simple record"):
        t"name Percy\nage 30\n".read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"A staged parser accepts reordered fields, equally on both paths"):
        parity[Tests.Person](t"age 30\nname Percy\n")
      . assert(identity)

      test(m"A staged parser reads a wide record, skipping keywords nearly its fields"):
        given Tests.Census is Tel.Parsable = Tel.Parsable.staged

        val document =
          t"fools 8\nfool 0\nghosts 7\nduels 6\ndeaths 5\nsongs 4\nlines 3\nscenes 2\nacts 1\n"

        document.read[Tests.Census in Tel]
      . assert(_ == Tests.Census(1, 2, 3, 4, 5, 6, 7, 8))

      test(m"Staged field names map to kebab-case keywords"):
        t"first-name Hal\nshoe-size 9\n".read[Tests.KebabRecord in Tel]
      . assert(_ == Tests.KebabRecord(t"Hal", 9))

      test(m"@name renames apply to staged parsing"):
        parity[Tests.Renamed](t"full_name Hal\nyob 1983\n")
      . assert(identity)

      test(m"A staged parser takes declared defaults"):
        t"name Nym\n".read[Tests.WithDefault in Tel]
      . assert(_ == Tests.WithDefault(t"Nym", 18))

      test(m"A staged parser raises Tel.Error Absent for missing required fields"):
        capture[Tel.Error](t"age 30\n".read[Tests.Person in Tel]).reason
      . assert(_ == Tel.Error.Reason.Absent)

      test(m"A staged parser gathers a repeatable field's scattered occurrences"):
        val doc = t"players\n  name Quince\n  age 1\nname Athens\nplayers\n  name Bottom\n  age 2\n"
        (doc.read[Tests.Troupe in Tel], parity[Tests.Troupe](doc))
      . assert(_ == (Tests.Troupe(t"Athens", List(Tests.Person(t"Quince", 1),
          Tests.Person(t"Bottom", 2))), true))

      test(m"A staged parser keeps the first match of a duplicate keyword"):
        val doc = t"name Hal\nname Nym\nage 50\n"
        (doc.read[Tests.Person in Tel], parity[Tests.Person](doc))
      . assert(_ == (Tests.Person(t"Hal", 50), true))

      test(m"Nested records parse through sibling staged instances"):
        val doc = t"title Henry\nhero\n  name Hal\n  age 40\n"
        (doc.read[Tests.Play in Tel], parity[Tests.Play](doc))
      . assert(_ == (Tests.Play(t"Henry", Tests.Person(t"Hal", 40)), true))

      test(m"A staged parser reads absent and present Optional fields"):
        ( t"x 1\n".read[Tests.OptField in Tel],
          t"x 1\nnote hello\n".read[Tests.OptField in Tel] )
      . assert(_ == (Tests.OptField(1, Unset), Tests.OptField(1, t"hello")))

      test(m"A staged parser skips unknown keywords with their subtrees"):
        t"name Hal\nextra one two\n  deep 1\n  deeper\n    x 9\nage 50\n"
        . read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Hal", 50))

      test(m"Comments and blank lines are transparent to a staged parser"):
        parity[Tests.Person](t"# leading\nname Hal\n\n# interlude\nage 50\n")
      . assert(identity)

      test(m"Recursive types parse through a staged instance"):
        val doc = t"value a\nchildren\n  value b\nchildren\n  value c\n"
        (doc.read[Tests.Tree in Tel], parity[Tests.Tree](doc))
      . assert(_ == (Tests.Tree(t"a", List(Tests.Tree(t"b", Nil), Tests.Tree(t"c", Nil))), true))

      test(m"Recursion through an Optional parses through a staged instance"):
        val doc = t"value a\nchild\n  value b\n"
        (doc.read[Tests.TreeOpt in Tel], parity[Tests.TreeOpt](doc))
      . assert(_ == (Tests.TreeOpt(t"a", Tests.TreeOpt(t"b", Unset)), true))

      test(m"A top-level collection reads staged elements"):
        val doc = t"p\n  name Hal\n  age 1\nq\n  name Nym\n  age 2\n"
        (doc.read[List[Tests.Person] in Tel], parity[List[Tests.Person]](doc))
      . assert(_ == (List(Tests.Person(t"Hal", 1), Tests.Person(t"Nym", 2)), true))

      test(m"A keyword longer than eight bytes dispatches through the text step"):
        // `first-name` cannot pack into a single word, so it exercises the
        // `KeywordOpaque` fallback; `shoe-size` stays on the packed chain.
        parity[Tests.KebabRecord](t"shoe-size 9\nfirst-name Hal\n")
      . assert(identity)

    suite(m"tel\"…\" interpolator"):
      test(m"simple literal"):
        val parsed = tel"hello"
        parsed.childCompounds.head.let(_.keyword).or(t"")
      . assert(_ == t"hello")

      test(m"keyword with atom and hole"):
        val percy = t"Percy"
        val parsed = tel"name $percy"
        parsed.childCompounds.head.let(c =>
          (c.keyword, c.atoms.reap { case Tel.Atom.Inline(t, _) => t }.or(t"")))
          .or((t"", t""))
      . assert(_ == (t"name", t"Percy"))

      test(m"multi-line tel literal parses"):
        val parsed = tel"""parent
  child
"""
        parsed.childCompounds.head.let(_.keyword).or(t"")
      . assert(_ == t"parent")

    suite(m"tel\"…\" extractor"):
      test(m"literal pattern matches"):
        val input = tel"hello"
        input match
          case tel"hello" => true
          case _          => false
      . assert(identity)

      test(m"literal pattern non-match"):
        val input = tel"hello"
        input match
          case tel"goodbye" => true
          case _            => false
      . assert(!_)

      test(m"single capture binds atom text"):
        val input = tel"name Percy"
        input match
          case tel"name $name" => name.primaryAtom
          case _               => t""
      . assert(_ == t"Percy")

      test(m"two captures across separate atoms"):
        val input = tel"contact Percy percy@example.com"
        input match
          case tel"contact $name $email" => (name.primaryAtom, email.primaryAtom)
          case _                          => (t"", t"")
      . assert(_ == (t"Percy", t"percy@example.com"))

      test(m"multiple captures within a single atom — split on hyphen"):
        val input = tel"item hal-nym"
        input match
          case tel"item $prefix-$suffix" => (prefix.primaryAtom, suffix.primaryAtom)
          case _                          => (t"", t"")
      . assert(_ == (t"hal", t"nym"))

      test(m"three captures within a single atom — split on dots"):
        val input = tel"version 1.2.3"
        input match
          case tel"version $major.$minor.$patch" =>
            (major.primaryAtom, minor.primaryAtom, patch.primaryAtom)
          case _ => (t"", t"", t"")
      . assert(_ == (t"1", t"2", t"3"))

      test(m"multi-marker non-match falls through"):
        val input = tel"item hal"  // no hyphen, no second capture site
        input match
          case tel"item $prefix-$suffix" => true
          case _                          => false
      . assert(!_)

    suite(m"tels self-consistency"):
      // Phase-3 partial: parse the canonical tels.tel and verify
      // it produces a valid presentation AST. Full self-consistency
      // (type-assign against the axiom and reconstruct a Tels
      // value equal to Tels.Axiom.tels) is the phase-3 merge
      // blocker — it requires the axiom's Definition shapes to match
      // the canonical document's vocabulary verbatim, including the
      // `Body` record indirection and the `Member` / `SelectChild`
      // top-level Selects.
      test(m"canonical tels.tel parses without error"):
        val stream = runtimeClass(this).getResourceAsStream("/stratiform/corpus/tels.tel").nn
        val bytes  =
          val arr = stream.readAllBytes().nn
          stream.close()
          Array.unsafeFrozen(arr)

        bytes.read[Tel].childCompounds.length
      . assert(_ > 0)

      test(m"canonical tels.tel type-assigns against the axiom"):
        // §20.5 self-consistency: the canonical document must type-assign
        // cleanly under the hand-encoded axiom.
        val stream = runtimeClass(this).getResourceAsStream("/stratiform/corpus/tels.tel").nn
        val bytes  =
          val arr = stream.readAllBytes().nn
          stream.close()
          Array.unsafeFrozen(arr)

        val doc = bytes.read[Tel]
        try
          Tel.Type.assign(doc, Tels.Axiom.tels)
          "ok"
        catch case e: Tel.Error => s"failed-with-${e.reason}"
      . assert(_ == "ok")

      test(m"canonical tels.tel reconstructs structurally equal to the axiom"):
        // The strongest §20.5 property: reconstruct a Tels from the
        // canonical document and assert it is structurally identical to
        // the hand-encoded axiom.
        val stream = runtimeClass(this).getResourceAsStream("/stratiform/corpus/tels.tel").nn
        val bytes  =
          val arr = stream.readAllBytes().nn
          stream.close()
          Array.unsafeFrozen(arr)

        val doc = bytes.read[Tel]
        val reconstructed = doc.as[Tels]
        Tels.Reconstructor.equivalent(reconstructed, Tels.Axiom.tels)
      . assert(identity)

    suite(m"Schema axiom"):
      test(m"tels axiom has the documented name"):
        Tels.Axiom.tels.name
      . assert(_ == t"tels")

      test(m"axiom declares the Field record"):
        Tels.Axiom.tels.records.exists(_.name == t"Field")
      . assert(identity)

      test(m"axiom declares the four built-in scalars"):
        Tels.Axiom.tels.scalars.map(_.name).to[Set]
      . assert: scalars =>
          scalars == Set(t"Identifier", t"TypeName", t"Sigil", t"String")

    suite(m"E107 schema-aware recovery (§19.5)"):
      // A schema where a root-level `parent` field references a
      // `Parent` record, and the `Parent` record contains a field
      // `child`. The keyword `child` is admissible inside Parent but
      // NOT at the document root, so an odd-indented `child` line
      // following a `parent` line must be recovered to the deeper
      // candidate.
      val recoverSchema = Tels(
        name     = t"recover",
        document = Tels.Struct(
          members = Array(
            Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Loose,
               t"parent",
               Tels.Reference(t"Parent"),
               Unset )),
          validators = Array.empty),
        layers   = Array.empty,
        sigil    = Unset,
        records  = Array(Tels.RecordDefinition(
          t"Parent",
          Array(Tels.Field
                 ( Tels.Polarity.Loose, Tels.Polarity.Loose,
                   t"child", Tels.Scalar(Array(t"string")), Unset )),
          Array.empty)),
        scalars  = Array.empty,
        selects  = Array.empty)

      test(m"picks deeper when only deeper is valid"):
        // `child` at one space of indent (=odd) is invalid as a root
        // sibling but valid as a child of `parent`; the parser
        // recovers to the deeper interpretation, and the printer
        // re-emits at the canonical two-space indent.
        val src = summon[Codepage].encoded(t"parent\n child Percy\n")
        val tel = Tel.parse(src, recoverSchema)
        tel.show
      . assert(_ == t"parent\n  child Percy\n")

      test(m"prefers shallower on tie"):
        // A `thing` keyword admissible at both depths via a
        // self-referential record; shallower must win.
        val tieSchema = Tels(
          name     = t"tie",
          document = Tels.Struct(
            members = Array(Tels.Field
                            ( Tels.Polarity.Loose, Tels.Polarity.Loose,
                              t"thing", Tels.Reference(t"Thing"), Unset )),
            validators = Array.empty),
          layers   = Array.empty,
          sigil    = Unset,
          records  = Array(Tels.RecordDefinition(
            t"Thing",
            Array(Tels.Field
                   ( Tels.Polarity.Loose, Tels.Polarity.Loose,
                     t"thing", Tels.Reference(t"Thing"), Unset )),
            Array.empty)),
          scalars  = Array.empty,
          selects  = Array.empty)

        // Open one level (`thing`), then an odd-indented `thing`.
        // Both depths admit `thing`; shallower wins per the
        // tie-breaker.
        val src = summon[Codepage].encoded(t"thing\n thing\n")
        val tel = Tel.parse(src, tieSchema)
        // The output's child compound is the shallower interpretation
        // (sibling at root) — its keyword is "thing".
        tel.childCompounds.length
      . assert(_ == 2)

      test(m"without schema, original shallower-wins still raises E107"):
        // The schema-independent parse path still aborts on odd indent.
        capture[Tel.Error](t"parent\n child Percy\n".read[Tel]).reason
      . assert(_ == Tel.Error.Reason.OddIndentation)

    suite(m"Error spans"):
      // Parse-time errors carry a `Span` covering the offending text, so callers
      // can highlight it (not merely the line) in the source. Validation
      // (post-parse) errors leave the span empty because they apply to AST nodes
      // rather than source bytes. `Span`'s coordinates are 0-based.

      test(m"BOM error is at line 1, column 1"):
        capture[Tel.Error](t"﻿tel 1.0\n".read[Tel]).span
      . assert(_ == Tel.Error.spanAt(1, 1, 1))

      test(m"OddIndentation error reports the offending line"):
        capture[Tel.Error](t"parent\n child Percy\n".read[Tel]).span.startLine
      . assert(_ == 1.z)

      test(m"OddIndentation error spans the odd indent"):
        capture[Tel.Error](t"parent\n child Percy\n".read[Tel]).span.length
      . assert(_ == 1)

      test(m"BadVersion error reports the pragma line"):
        capture[Tel.Error](t"tel notaversion\n".read[Tel]).span.startLine
      . assert(_ == 0.z)

      test(m"BadVersion error spans the malformed version phrase"):
        val span = capture[Tel.Error](t"tel notaversion\n".read[Tel]).span
        (span.startColumn.let(_.n1), span.length)
      . assert(_ == (5, 11))

      test(m"PragmaNotFirst error reports the misplaced pragma's line"):
        capture[Tel.Error](t"hal nym\ntel 1.0\nned\n".read[Tel]).span.startLine
      . assert(_ == 1.z)

      test(m"PragmaNotFirst error spans the `tel` keyword"):
        capture[Tel.Error](t"hal nym\ntel 1.0\nned\n".read[Tel]).span.length
      . assert(_ == 3)

      test(m"TrailingSpaces error reports the offending line"):
        capture[Tel.Error](t"good\nbad   \n".read[Tel]).span.startLine
      . assert(_ == 1.z)

      test(m"TrailingSpaces error spans exactly the trailing spaces"):
        val span = capture[Tel.Error](t"good\nbad   \n".read[Tel]).span
        (span.startColumn.let(_.n1), span.length)
      . assert(_ == (4, 3))

      test(m"Validation error (Type.assign) leaves the span empty"):
        val schema = Tels(
          name     = t"person",
          document = Tels.Struct(
            members = Array(
              Tels.Field
               ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
                 t"name", Tels.Scalar(Array(t"string")), Unset )),
            validators = Array.empty),
          layers   = Array.empty,
          sigil    = Unset,
          records  = Array.empty,
          scalars  = Array.empty,
          selects  = Array.empty)
        val doc = t"age 30\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, schema)).span
      . assert(_ == Span.empty)

    suite(m"Type assignment"):
      // A small hand-built schema for a `person` document with required
      // name (Scalar String) and optional age (Scalar Identifier).
      val personSchema = Tels(
        name     = t"person",
        document = Tels.Struct(
          members = Array(
            Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
               t"name", Tels.Scalar(Array(t"string")), Unset ),
            Tels.Field
             ( Tels.Polarity.Loose, Tels.Polarity.Implicit,
               t"age", Tels.Scalar(Array(t"identifier")), Unset )),
          validators = Array.empty),
        layers   = Array.empty,
        sigil    = Unset,
        records  = Array.empty,
        scalars  = Array.empty,
        selects  = Array.empty)

      test(m"assigns Value for present scalar field"):
        val doc = t"name Percy\nage 30\n".read[Tel]
        val root = Tel.Type.assign(doc, personSchema)
        root match
          case Tel.Element.Node(_, _, children) =>
            children.sweep { case Tel.Element.Value(_, _, t) => t }.to[List]

          case _ => Nil
      . assert(_ == List(t"Percy", t"30"))

      test(m"raises E307 when required scalar field is missing"):
        val doc = t"age 30\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, personSchema)).reason
      . assert(_ == Tel.Error.Reason.RequiredMemberAbsent)

      // A schema with a Status SelectRef whose variants are all Flag,
      // exercising sum-type handling.
      val statusSchema = Tels(
        name     = t"status",
        document = Tels.Struct(
          members = Array(Tels.SelectRef
           ( required   = Tels.Polarity.Implicit,
             repeatable = Tels.Polarity.Implicit,
             reference  = t"Status" )),
          validators = Array.empty),
        layers   = Array.empty,
        sigil    = Unset,
        records  = Array.empty,
        scalars  = Array.empty,
        selects  = Array(Tels.SelectDefinition(
          name     = t"Status",
          variants = Array(
            Tels.Variant(t"active",   Tels.Flag),
            Tels.Variant(t"archived", Tels.Flag)),
          validators = Array.empty)))

      test(m"SelectRef variant matches compound child"):
        val doc = t"active\n".read[Tel]
        val root = Tel.Type.assign(doc, statusSchema)
        root match
          case Tel.Element.Node(_, _, children) => children.length
          case _                               => -1
      . assert(_ == 1)

      test(m"unknown SelectRef variant raises E306"):
        val doc = t"unknown\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, statusSchema)).reason
      . assert(_ == Tel.Error.Reason.UnknownKeyword)

      test(m"scalar compound with two atoms raises E302"):
        val doc = t"name Percy Hal\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, personSchema)).reason
      . assert(_ == Tel.Error.Reason.TooManyAtoms)

      test(m"scalar compound with a child raises E301"):
        val doc = t"name Percy\n  extra x\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, personSchema)).reason
      . assert(_ == Tel.Error.Reason.NonStructCompound)

      test(m"flag compound with an atom raises E311"):
        val doc = t"active hal\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, statusSchema)).reason
      . assert(_ == Tel.Error.Reason.FlagWithContent)

      // Two repeatable scalar members, for the §20.2 step 4c contiguity rule.
      val contiguitySchema = Tels(
        name     = t"doc",
        document = Tels.Struct(
          members = Array(
            Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Loose,
               t"a", Tels.Scalar(Array(t"string")), Unset ),
            Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Loose,
               t"b", Tels.Scalar(Array(t"string")), Unset )),
          validators = Array.empty),
        layers   = Array.empty,
        sigil    = Unset,
        records  = Array.empty,
        scalars  = Array.empty,
        selects  = Array.empty)

      test(m"non-contiguous member children raise E309"):
        val doc = t"a x\na y\nb z\na w\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, contiguitySchema)).reason
      . assert(_ == Tel.Error.Reason.MembersNonContiguous)

      test(m"contiguous runs of repeatable members do not raise E309"):
        val doc = t"a x\na y\nb z\n".read[Tel]
        Tel.Type.assign(doc, contiguitySchema) match
          case Tel.Element.Node(_, _, children) => children.length
          case _                                => -1
      . assert(_ == 3)

      // A repeatable all-Flag SelectRef: its variants share a member index,
      // so they interleave freely without E309.
      val repeatableStatusSchema = Tels(
        name     = t"status",
        document = Tels.Struct(
          members = Array(Tels.SelectRef
           ( required   = Tels.Polarity.Implicit,
             repeatable = Tels.Polarity.Loose,
             reference  = t"Status" )),
          validators = Array.empty),
        layers   = Array.empty,
        sigil    = Unset,
        records  = Array.empty,
        scalars  = Array.empty,
        selects  = Array(Tels.SelectDefinition(
          name     = t"Status",
          variants = Array(
            Tels.Variant(t"active",   Tels.Flag),
            Tels.Variant(t"archived", Tels.Flag)),
          validators = Array.empty)))

      test(m"interleaved variants of one SelectRef do not raise E309"):
        val doc = t"active\narchived\nactive\n".read[Tel]
        Tel.Type.assign(doc, repeatableStatusSchema) match
          case Tel.Element.Node(_, _, children) => children.length
          case _                                => -1
      . assert(_ == 3)

      test(m"non-repeatable member filled twice raises E308"):
        val doc = t"name Percy\nname Hal\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, personSchema)).reason
      . assert(_ == Tel.Error.Reason.NonRepeatableTooMany)

      test(m"repeatable member filled three times is accepted"):
        val doc = t"a x\na y\na z\nb w\n".read[Tel]
        Tel.Type.assign(doc, contiguitySchema) match
          case Tel.Element.Node(_, _, children) => children.length
          case _                                => -1
      . assert(_ == 4)

      test(m"absent required SelectRef raises E307"):
        val doc = t"\n".read[Tel]
        capture[Tel.Error](Tel.Type.assign(doc, statusSchema)).reason
      . assert(_ == Tel.Error.Reason.RequiredMemberAbsent)

      // A self-referential schema describing arbitrarily deep nesting, for
      // the §20.2 recursion-depth limit.
      val treeSchema = Tels(
        name     = t"tree",
        document = Tels.Struct(
          members = Array(Tels.Field
           ( Tels.Polarity.Loose, Tels.Polarity.Implicit,
             t"node", Tels.Reference(t"Node"), Unset )),
          validators = Array.empty),
        layers   = Array.empty,
        sigil    = Unset,
        records  = Array(Tels.RecordDefinition(
          t"Node",
          Array(Tels.Field
           ( Tels.Polarity.Loose, Tels.Polarity.Implicit,
             t"node", Tels.Reference(t"Node"), Unset )),
          Array.empty)),
        scalars  = Array.empty,
        selects  = Array.empty)

      def deepDocument(levels: Int): Tel =
        val sb = new java.lang.StringBuilder
        var n = 0

        while n < levels do
          var s = 0

          while s < n*2 do
            sb.append(' ')
            s += 1

          sb.append("node\n")
          n += 1

        Universal.toString(sb).tt.read[Tel]

      test(m"nesting beyond 256 levels fail-stops type assignment"):
        capture[Tel.Error](Tel.Type.assign(deepDocument(300), treeSchema)).reason
      . assert(_ == Tel.Error.Reason.NestingLimitExceeded)

      test(m"nesting within the depth limit assigns"):
        Tel.Type.assign(deepDocument(10), treeSchema) match
          case Tel.Element.Node(_, _, children) => children.length
          case _                                => -1
      . assert(_ == 1)

    suite(m"Atom phase (§20.2 step 3)"):
      // Wraps the record under test as the single root member `item`: the
      // document root never carries atoms (§20.2), so the atom phase is
      // exercised one level down.
      def itemSchema
        ( members: Array[Tels.Member],
          selects: Array[Tels.SelectDefinition] = Array.empty )
      :   Tels =

        Tels(
          name     = t"test",
          document = Tels.Struct(
            members = Array(Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
               t"item", Tels.Reference(t"Item"), Unset )),
            validators = Array.empty),
          layers   = Array.empty,
          sigil    = Unset,
          records  = Array(Tels.RecordDefinition(t"Item", members, Array.empty)),
          scalars  = Array.empty,
          selects  = selects)

      // Projects the `item` node's children to (keywordIndex, text) pairs,
      // with flags carrying empty text.
      def project(root: Tel.Element) = root match
        case Tel.Element.Node(_, _, children) if children.length == 1 =>
          children.head match
            case Tel.Element.Node(_, _, inner) =>
              inner.sweep:
                case Tel.Element.Value(idx, _, text) => (idx, text)
                case Tel.Element.Node(idx, _, _)     => (idx.or(-1), t"")
              . to[List]

            case _ => Nil

        case _ => Nil

      test(m"atom skips optional flag and fills scalar (worked example)"):
        val schema = itemSchema(Array(
          Tels.Field(Tels.Polarity.Implicit, Tels.Polarity.Implicit, t"a", Tels.Flag, Unset),
          Tels.Field(Tels.Polarity.Loose, Tels.Polarity.Implicit, t"b", Tels.Flag, Unset),
          Tels.Field
           ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
             t"c", Tels.Scalar(Array(t"string")), Unset )))

        project(Tel.Type.assign(t"item a xyz\n".read[Tel], schema))
      . assert(_ == List((0, t""), (2, t"xyz")))

      test(m"repeatable scalar consumes every remaining atom"):
        val schema = itemSchema(Array(
          Tels.Field
           ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
             t"label", Tels.Scalar(Array(t"string")), Unset ),
          Tels.Field
           ( Tels.Polarity.Implicit, Tels.Polarity.Loose,
             t"values", Tels.Scalar(Array(t"string")), Unset )))

        project(Tel.Type.assign(t"item lbl 1 2 3\n".read[Tel], schema))
      . assert(_ == List((0, t"lbl"), (1, t"1"), (1, t"2"), (1, t"3")))

      test(m"optional scalar is never skipped (§20.8)"):
        val schema = itemSchema(Array(
          Tels.Field
           ( Tels.Polarity.Loose, Tels.Polarity.Implicit,
             t"first", Tels.Scalar(Array(t"string")), Unset ),
          Tels.Field
           ( Tels.Polarity.Loose, Tels.Polarity.Implicit,
             t"second", Tels.Scalar(Array(t"string")), Unset )))

        project(Tel.Type.assign(t"item hello\n".read[Tel], schema))
      . assert(_ == List((0, t"hello")))

      test(m"source atom participates in positional assignment"):
        val schema = itemSchema(Array(
          Tels.Field
           ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
             t"body", Tels.Scalar(Array(t"string")), Unset )))

        project(Tel.Type.assign(t"item\n    payload\n".read[Tel], schema))
      . assert(_ == List((0, t"payload")))

      test(m"excess atoms raise E302"):
        val schema = itemSchema(Array(
          Tels.Field
           ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
             t"only", Tels.Scalar(Array(t"string")), Unset )))

        capture[Tel.Error](Tel.Type.assign(t"item x y\n".read[Tel], schema)).reason
      . assert(_ == Tel.Error.Reason.TooManyAtoms)

      test(m"atom at required struct-typed member raises E303"):
        val schema = itemSchema(Array(
          Tels.Field
           ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
             t"address", Tels.Struct(Array.empty, Array.empty), Unset )))

        capture[Tel.Error](Tel.Type.assign(t"item x\n".read[Tel], schema)).reason
      . assert(_ == Tel.Error.Reason.AtomAtNonAssignablePos)

      test(m"unmatched variant at required SelectRef raises E304"):
        val schema = itemSchema(
          Array(Tels.SelectRef
           ( required   = Tels.Polarity.Implicit,
             repeatable = Tels.Polarity.Implicit,
             reference  = t"Status" )),
          selects = Array(Tels.SelectDefinition(
            name     = t"Status",
            variants = Array(
              Tels.Variant(t"active",   Tels.Flag),
              Tels.Variant(t"archived", Tels.Flag)),
            validators = Array.empty)))

        capture[Tel.Error](Tel.Type.assign(t"item pending\n".read[Tel], schema)).reason
      . assert(_ == Tel.Error.Reason.AtomVariantUnmatched)

      test(m"mismatched atom at required flag raises E305"):
        val schema = itemSchema(Array(
          Tels.Field(Tels.Polarity.Implicit, Tels.Polarity.Implicit, t"a", Tels.Flag, Unset)))

        capture[Tel.Error](Tel.Type.assign(t"item xyz\n".read[Tel], schema)).reason
      . assert(_ == Tel.Error.Reason.AtomFlagKeywordMismatch)

      test(m"atom plus child for a non-repeatable member raises E308"):
        val schema = itemSchema(Array(
          Tels.Field
           ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
             t"only", Tels.Scalar(Array(t"string")), Unset )))

        capture[Tel.Error](Tel.Type.assign(t"item x\n  only y\n".read[Tel], schema)).reason
      . assert(_ == Tel.Error.Reason.NonRepeatableTooMany)

    suite(m"Schema default-field"):
      // Like `personSchema`, but the required `name` field carries a default,
      // so a document omitting it is filled with the default rather than
      // raising `RequiredMemberAbsent`.
      val defaultingSchema = Tels(
        name     = t"person",
        document = Tels.Struct(
          members = Array(
            Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Implicit,
               t"name", Tels.Scalar(Array(t"string")), t"Anonymous" ),
            Tels.Field
             ( Tels.Polarity.Loose, Tels.Polarity.Implicit,
               t"age", Tels.Scalar(Array(t"identifier")), Unset )),
          validators = Array.empty),
        layers   = Array.empty,
        sigil    = Unset,
        records  = Array.empty,
        scalars  = Array.empty,
        selects  = Array.empty)

      test(m"applies the schema default when the field is omitted"):
        val doc = t"age 30\n".read[Tel]
        Tel.Type.assign(doc, defaultingSchema) match
          case Tel.Element.Node(_, _, children) =>
            children.sweep { case Tel.Element.Value(_, _, t) => t }.to[Set]

          case _ => Set()
      . assert(_ == Set(t"Anonymous", t"30"))

      test(m"an explicit value overrides the schema default"):
        val doc = t"name Percy\nage 30\n".read[Tel]
        Tel.Type.assign(doc, defaultingSchema) match
          case Tel.Element.Node(_, _, children) =>
            children.sweep { case Tel.Element.Value(_, _, t) => t }.to[List]

          case _ => Nil
      . assert(_ == List(t"Percy", t"30"))

    suite(m"Validators"):
      val reg = Tel.Validator.Registry.builtins

      test(m"string validator accepts any text"):
        reg(Tel.Validator.Request.Scalar(t"string", t"anything"))
      . assert(_ == Tel.Validator.Response.Valid)

      test(m"identifier accepts kebab-case"):
        reg(Tel.Validator.Request.Scalar(t"identifier", t"first-name"))
      . assert(_ == Tel.Validator.Response.Valid)

      test(m"identifier rejects leading hyphen"):
        reg(Tel.Validator.Request.Scalar(t"identifier", t"-leading")) match
          case Tel.Validator.Response.Invalid(_) => true
          case _                                => false
      . assert(identity)

      test(m"type-name accepts PascalCase"):
        reg(Tel.Validator.Request.Scalar(t"type-name", t"PhoneNumber"))
      . assert(_ == Tel.Validator.Response.Valid)

      test(m"type-name rejects leading lowercase"):
        reg(Tel.Validator.Request.Scalar(t"type-name", t"phoneNumber")) match
          case Tel.Validator.Response.Invalid(_) => true
          case _                                => false
      . assert(identity)

      test(m"sigil accepts a permitted symbol"):
        reg(Tel.Validator.Request.Scalar(t"sigil", t"#"))
      . assert(_ == Tel.Validator.Response.Valid)

      test(m"sigil rejects letters"):
        reg(Tel.Validator.Request.Scalar(t"sigil", t"a")) match
          case Tel.Validator.Response.Invalid(_) => true
          case _                                => false
      . assert(identity)

      test(m"type assignment with identifier validator rejects bad identifier"):
        val schemaWithValidator = Tels(
          name     = t"ident",
          document = Tels.Struct(
            members = Array(Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Implicit, t"name",
               Tels.Scalar(Array(t"identifier")), Unset )),
            validators = Array.empty),
          layers  = Array.empty,
          sigil   = Unset,
          records = Array.empty,
          scalars = Array.empty,
          selects = Array.empty)

        val doc = t"name -bad\n".read[Tel]
        capture[Tel.Error]:
          Tel.Type.assign(doc, schemaWithValidator, Tel.Validator.Registry.builtins)
        .reason match
          case Tel.Error.Reason.ValidatorRejected(_) => true
          case _                                     => false
      . assert(identity)

    suite(m"Layer composition"):
      test(m"a layer adding a field extends the document Struct"):
        val base = Tels(
          name     = t"base",
          document = Tels.Struct(
            members = Array(Tels.Field
             ( Tels.Polarity.Implicit, Tels.Polarity.Implicit, t"name",
               Tels.Scalar(Array(t"string")), Unset )),
            validators = Array.empty),
          layers = Array(Tels.Layer(
            name     = t"extra",
            overlay  = Tels.Struct(
              members = Array(Tels.Field
               ( Tels.Polarity.Loose, Tels.Polarity.Implicit, t"email",
                 Tels.Scalar(Array(t"string")), Unset )),
              validators = Array.empty),
            records = Array.empty, scalars = Array.empty, selects = Array.empty)),
          sigil    = Unset,
          records  = Array.empty,
          scalars  = Array.empty,
          selects  = Array.empty)

        val composed = Tels.Layers.compose(base)
        composed.document.members.length
      . assert(_ == 2)

      test(m"plain as[Person] decodes a conforming document"):
        val tel = t"name Percy\nage 30\n".read[Tel]
        tel.as[Tests.PersonAge]
      . assert(_ == Tests.PersonAge(t"Percy", 30))

      test(m"asValidated validates and decodes a conforming document"):
        val schema = Tels(
          name     = t"person",
          document = Tels.Struct(
            members = Array(
              Tels.Field
               ( Tels.Polarity.Implicit, Tels.Polarity.Implicit, t"name",
                 Tels.Scalar(Array(t"string")), Unset ),
              Tels.Field
               ( Tels.Polarity.Implicit, Tels.Polarity.Implicit, t"age",
                 Tels.Scalar(Array(t"string")), Unset )),
            validators = Array.empty),
          layers  = Array.empty,
          sigil   = Unset,
          records = Array.empty,
          scalars = Array.empty,
          selects = Array.empty)

        given Tels = schema
        import Tels.Decoder.asValidated
        val tel = t"name Percy\nage 30\n".read[Tel]
        tel.asValidated[Tests.PersonAge]
      . assert(_ == Tests.PersonAge(t"Percy", 30))

      test(m"duplicate layer name raises E204"):
        val layer = Tels.Layer
         ( name    = t"dup",
           overlay = Tels.Struct(Array.empty, Array.empty),
           records = Array.empty, scalars = Array.empty, selects = Array.empty )

        val base = Tels(
          name = t"base",
          document = Tels.Struct(Array.empty, Array.empty),
          layers = Array(layer, layer),
          sigil = Unset,
          records = Array.empty, scalars = Array.empty, selects = Array.empty)

        capture[Tel.Error](Tels.Layers.compose(base)).reason
      . assert(_ == Tel.Error.Reason.DuplicateLayerName)

    suite(m"TEL specification conformance (upstream 8380ef7)"):
      def schemaOf(source: Text): Tels =
        Tels.Validation.validate(source.read[Tel].as[Tels])

      def indices(root: Tel.Element): List[Int] = root match
        case Tel.Element.Node(_, _, children) =>
          children.to[List].map:
            case Tel.Element.Node(i, _, _)  => i.or(-1)
            case Tel.Element.Value(i, _, _) => i
        case _ => Nil

      test(m"§18.3: children are in member order, not document order"):
        val schema = schemaOf(t"name order\n\ndocument\n  field alpha String\n  field beta String\n")
        indices(Tel.Type.assign(t"beta 1\nalpha 2\n".read[Tel], schema))
      . assert(_ == List(0, 1))

      test(m"§18.3: a default-supplied value takes its member's place"):
        val schema = schemaOf(t"name order\n\ndocument\n  field alpha String required Nym\n  field beta String\n")
        indices(Tel.Type.assign(t"beta 1\n".read[Tel], schema))
      . assert(_ == List(0, 1))

      test(m"§18.3: variant fills of one SelectRef keep their source order"):
        val schema = schemaOf(Text("""|name pets
                                     |
                                     |select Pet
                                     |  variant dog String
                                     |  variant cat String
                                     |
                                     |document
                                     |  field owner String
                                     |  select Pet repeatable
                                     |""".stripMargin))
        indices(Tel.Type.assign(t"owner hal\ncat graymalkin\ndog crab\n".read[Tel], schema))
      . assert(_ == List(0, 2, 1))

      test(m"§20.3: a layer field colliding with a variant keyword is E205"):
        val source = Text("""|name collision
                            |
                            |select Status
                            |  variant name Flag
                            |  variant other Flag
                            |
                            |document
                            |  field name String
                            |
                            |layer
                            |  name extension
                            |  overlay
                            |    select Status
                            |""".stripMargin)
        capture[Tel.Error](Tels.Layers.compose(source.read[Tel].as[Tels])).reason
      . assert(_ == Tel.Error.Reason.LayerKeywordCollision)

      test(m"§20.3: a layer field restating a variant keyword is E205"):
        val source = Text("""|name collision
                            |
                            |select Status
                            |  variant active Flag
                            |  variant retired Flag
                            |
                            |document
                            |  select Status
                            |
                            |layer
                            |  name extension
                            |  overlay
                            |    field active String
                            |""".stripMargin)
        capture[Tel.Error](Tels.Layers.compose(source.read[Tel].as[Tels])).reason
      . assert(_ == Tel.Error.Reason.LayerKeywordCollision)

      test(m"§20.3: a layer field restating a field with another type is E206"):
        val source = Text("""|name mismatch
                            |
                            |document
                            |  field hal String
                            |
                            |layer
                            |  name extension
                            |  overlay
                            |    field hal Identifier
                            |""".stripMargin)
        capture[Tel.Error](Tels.Layers.compose(source.read[Tel].as[Tels])).reason
      . assert(_ == Tel.Error.Reason.LayerFieldTypeMismatch)

      test(m"§20.1: a select declared empty in a layer is E202"):
        val source = Text("""|name empty
                            |
                            |document
                            |  field name String
                            |
                            |layer
                            |  name extension
                            |  select Nothing
                            |""".stripMargin)
        capture[Tel.Error](schemaOf(source)).reason
      . assert(_ == Tel.Error.Reason.EmptySelectVariants)

      test(m"§16.2: the keyword portion overflowing the first column is E118"):
        capture[Tel.Error](t"# ID  # Name\nCleopatra 30\n".read[Tel]).reason
      . assert(_ == Tel.Error.Reason.ColumnValueTooWide)

      test(m"§16.2: a value reaching the separator positions is E118"):
        capture[Tel.Error](t"# ID    # Name  # Age\nPercy   Hotspur 30\n".read[Tel]).reason
      . assert(_ == Tel.Error.Reason.ColumnValueTooWide)

      test(m"§17: the document margin is recorded"):
        t"  alpha 1\n  beta 2\n".read[Tel].document.let(_.margin)
      . assert(_ == 2)

      test(m"§6.1: the continuation line follows the separator"):
        t"alpha 1\n##\nbeta 2\n".read[Tel].document.let(_.continuation)
      . assert(_ == 3)

      test(m"§6.1: a document ended by end of input has no continuation"):
        t"alpha 1\n".read[Tel].document.let(_.continuation).absent
      . assert(_ == true)

      test(m"§15: the closing delimiter is the opening line without trailing spaces"):
        val source = t"code\n      EOF  \nline one\n      EOF\nnext 1\n"
        source.read[Tel].document.let(_.children.head).let(_.compounds.size)
      . assert(_ == 2)

    suite(m"Dynamic access"):
      import dynamicAccess.dynamicTel

      test(m"select-dynamic on encoded case class"):
        val doc = Tests.Person(t"Percy", 30).encode
        doc.name.as[Text]
      . assert(_ == t"Percy")

      test(m"camelCase → kebab-case keyword lookup"):
        case class CamelCase(firstName: Text, lastName: Text) derives Discernible
        val cc = CamelCase(t"Nick", t"Bottom").encode
        cc.firstName.as[Text]
      . assert(_ == t"Nick")

    // A block's blank lines are written after its compounds and their children, and where a
    // document ends inside a compound's children its final line ending belongs to the innermost
    // block there. A mutation adds no line of its own to the first, and keeps the second at
    // the end of the document, whatever it puts after that compound or in its place.
    suite(m"Mutation and the lines which end a subtree"):
      def changed(source: Text, op: Tel.Mutation.Op): Text = Tel.Mutation(source.read[Tel], op).show

      def compound(keyword: Text, value: Text): Tel.Compound =
        Tel.Compound(keyword, Array(Tel.Atom.Inline(value, 1)), Unset, Array.empty)

      val seat = compound(t"seat", t"Dover")
      val earl = compound(t"earl", t"Kent")
      val king = Tel.Pointer.of(t"king")
      val duke = Tel.Pointer.of(t"duke")

      test(m"Insert into a compound with no children adds no empty line"):
        changed(t"king Lear\nduke Albany\n", Tel.Mutation.Op.Insert(king, seat))
      . assert(_ == t"king Lear\n  seat Dover\nduke Albany\n")

      test(m"Insert into the last compound of a document adds no empty line"):
        changed(t"king Lear\nduke Albany\n", Tel.Mutation.Op.Insert(duke, seat))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover\n")

      test(m"Insert into a nested compound with no children adds no empty line"):
        val pointer = Tel.Pointer.Empty / (t"court", 0) / (t"king", 0)
        val source = t"court\n  king Lear\n  duke Albany\nheath\n"
        changed(source, Tel.Mutation.Op.Insert(pointer, seat))
      . assert(_ == t"court\n  king Lear\n    seat Dover\n  duke Albany\nheath\n")

      test(m"Insert into a compound keeps the blank line which follows it"):
        changed(t"king Lear\n\nduke Albany\n", Tel.Mutation.Op.Insert(king, seat))
      . assert(_ == t"king Lear\n  seat Dover\n\nduke Albany\n")

      test(m"Insert into a compound of a document with no final line ending adds none"):
        changed(t"king Lear\nduke Albany", Tel.Mutation.Op.Insert(duke, seat))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover")

      test(m"Insert into an empty document ends it with a line ending"):
        changed(t"", Tel.Mutation.Op.Insert(Tel.Pointer.Empty, seat))
      . assert(_ == t"seat Dover\n")

      val ended = t"king Lear\nduke Albany\n  seat Dover\n"

      test(m"Insert after a compound whose child ends the document keeps the ending"):
        changed(ended, Tel.Mutation.Op.Insert(Tel.Pointer.Empty, earl))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover\nearl Kent\n")

      test(m"Insert into the group of a compound whose child ends the document"):
        changed(ended, Tel.Mutation.Op.Insert(Tel.Pointer.Empty, compound(t"duke", t"Cornwall")))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover\nduke Cornwall\n")

      test(m"Insert after a compound whose grandchild ends the document"):
        val source = t"court\n  king Lear\n    seat Dover\n"
        changed(source, Tel.Mutation.Op.Insert(Tel.Pointer.of(t"court"), earl))
      . assert(_ == t"court\n  king Lear\n    seat Dover\n  earl Kent\n")

      test(m"Insert keeps the blank lines at the end of a document at its end"):
        val source = t"king Lear\nduke Albany\n  seat Dover\n\n"
        changed(source, Tel.Mutation.Op.Insert(Tel.Pointer.Empty, earl))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover\nearl Kent\n\n")

      test(m"InsertAfter a compound whose child ends the document keeps the ending"):
        changed(ended, Tel.Mutation.Op.InsertAfter(duke, earl))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover\nearl Kent\n")

      test(m"InsertIntoBlock after a compound whose child ends the document"):
        changed(ended, Tel.Mutation.Op.InsertIntoBlock(Tel.Pointer.Empty, 0, earl))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover\nearl Kent\n")

      test(m"Delete of a compound whose child ends the document keeps the ending"):
        changed(ended, Tel.Mutation.Op.Delete(duke))
      . assert(_ == t"king Lear\n")

      test(m"Delete of the only compound, whose child ends the document, leaves nothing"):
        changed(t"duke Albany\n  seat Dover\n", Tel.Mutation.Op.Delete(duke))
      . assert(_ == t"")

      test(m"Replace of a compound whose child ends the document keeps the ending"):
        changed(ended, Tel.Mutation.Op.Replace(duke, compound(t"duke", t"Cornwall")))
      . assert(_ == t"king Lear\nduke Cornwall\n")

      test(m"SetFlag as a child of the last compound keeps the document's ending"):
        changed(ended, Tel.Mutation.Op.SetFlag(duke, t"absent"))
      . assert(_ == t"king Lear\nduke Albany\n  seat Dover\n  absent\n")

    suite(m"Mutation primitives"):
      def doc(source: String): Tel = source.tt.read[Tel]

      test(m"UpdateAtom rewrites the targeted inline atom"):
        val tel    = doc("name Percy\n")
        val ptr    = Tel.Pointer.of(t"name")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, t"Hal"))
        result.show
      . assert(_ == t"name Hal\n")

      test(m"AttachRemark adds a remark to the targeted compound"):
        val tel    = doc("name Percy\n")
        val ptr    = Tel.Pointer.of(t"name")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.AttachRemark(ptr, t"primary contact"))
        result.show
      . assert(_ == t"name Percy  # primary contact\n")

      test(m"RemoveRemark drops a previously attached remark"):
        val tel    = doc("name Percy  # noted\n")
        val ptr    = Tel.Pointer.of(t"name")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.RemoveRemark(ptr))
        result.show
      . assert(_ == t"name Percy\n")

      test(m"Insert appends a child compound to the parent"):
        val tel    = doc("contact\n  name Percy\n")
        val newCompound = Tel.Compound
                          (t"email",
                           Array(Tel.Atom.Inline(t"percy@example.com", 1)),
                           Unset, Array.empty)
        val ptr    = Tel.Pointer.of(t"contact")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Insert(ptr, newCompound))
        result.show
      . assert(_ == t"contact\n  name Percy\n  email percy@example.com\n")

      test(m"Delete removes the addressed compound"):
        val tel    = doc("name Percy\nemail percy@example.com\n")
        val ptr    = Tel.Pointer.of(t"email")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Delete(ptr))
        result.show
      . assert(_ == t"name Percy\n")

      test(m"InsertBefore places a new sibling before the target"):
        val tel    = doc("b two\n")
        val a      = Tel.Compound
                      (t"a", Array(Tel.Atom.Inline(t"one", 1)), Unset, Array.empty)
        val ptr    = Tel.Pointer.of(t"b")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.InsertBefore(ptr, a))
        result.show
      . assert(_ == t"a one\nb two\n")

      test(m"InsertAfter places a new sibling after the target"):
        val tel    = doc("a one\n")
        val b      = Tel.Compound
                      (t"b", Array(Tel.Atom.Inline(t"two", 1)), Unset, Array.empty)
        val ptr    = Tel.Pointer.of(t"a")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.InsertAfter(ptr, b))
        result.show
      . assert(_ == t"a one\nb two\n")

      test(m"Replace swaps a compound for a new one"):
        val tel    = doc("name Percy\n")
        val replacement = Tel.Compound
                           (t"name", Array(Tel.Atom.Inline(t"Hotspur", 1)),
                            Unset, Array.empty)
        val ptr    = Tel.Pointer.of(t"name")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Replace(ptr, replacement))
        result.show
      . assert(_ == t"name Hotspur\n")

      test(m"SetFlag places an inline atom on a childless compound (§22.2)"):
        val tel    = doc("opt\n")
        val ptr    = Tel.Pointer.of(t"opt")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.SetFlag(ptr, t"enabled"))
        result.show
      . assert(_ == t"opt enabled\n")

      test(m"SetFlag extends an existing inline-atom line"):
        val tel    = doc("opts fast\n")
        val ptr    = Tel.Pointer.of(t"opts")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.SetFlag(ptr, t"safe"))
        result.show
      . assert(_ == t"opts fast safe\n")

      test(m"SetFlag places a compound child when compound children exist"):
        val tel    = doc("opt\n  sub x\n")
        val ptr    = Tel.Pointer.of(t"opt")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.SetFlag(ptr, t"enabled"))
        result.show
      . assert(_ == t"opt\n  sub x\n  enabled\n")

      test(m"SetFlag rejects a flag already present as an inline atom"):
        val tel = doc("opts fast\n")
        val ptr = Tel.Pointer.of(t"opts")
        capture[Tel.Mutation.Error](Tel.Mutation(tel, Tel.Mutation.Op.SetFlag(ptr, t"fast"))).reason
      . assert(_ == Tel.Mutation.Error.Reason.FlagAlreadySet)

      test(m"UnsetFlag removes a previously set flag"):
        val tel    = doc("opt\n  enabled\n")
        val ptr    = Tel.Pointer.of(t"opt")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UnsetFlag(ptr, t"enabled"))
        result.show
      . assert(_ == t"opt\n")

      test(m"UnsetFlag removes an inline-atom flag, preserving other atoms"):
        val tel    = doc("opts fast safe\n")
        val ptr    = Tel.Pointer.of(t"opts")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UnsetFlag(ptr, t"safe"))
        result.show
      . assert(_ == t"opts fast\n")

      test(m"UnsetFlag ignores a same-keyword compound that is not flag-shaped"):
        val tel    = doc("opt\n  enabled x\n")
        val ptr    = Tel.Pointer.of(t"opt")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UnsetFlag(ptr, t"enabled"))
        result.show
      . assert(_ == t"opt\n  enabled x\n")

      test(m"UnsetFlag of an absent flag is the identity (§22.2)"):
        val tel    = doc("opt\n")
        val ptr    = Tel.Pointer.of(t"opt")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UnsetFlag(ptr, t"missing"))
        result.show
      . assert(_ == t"opt\n")

      test(m"sequenced ops apply in order"):
        val tel    = doc("name Percy\n")
        val ptr    = Tel.Pointer.of(t"name")
        val ops    = List
                      ( Tel.Mutation.Op.UpdateAtom(ptr, 0, t"Hal"),
                        Tel.Mutation.Op.AttachRemark(ptr, t"note") )
        val result = Tel.Mutation(tel, ops)
        result.show
      . assert(_ == t"name Hal  # note\n")

      test(m"pointer with no match raises PointerNotFound"):
        val tel = doc("name Percy\n")
        val ptr = Tel.Pointer.of(t"missing")
        capture[Tel.Mutation.Error](Tel.Mutation(tel, Tel.Mutation.Op.Delete(ptr))).reason
      . assert(_ == Tel.Mutation.Error.Reason.PointerNotFound)

      test(m"ReorderWithinGroup moves a same-keyword sibling"):
        val tel = doc("item a\nitem b\nitem c\n")
        val op  = Tel.Mutation.Op.ReorderWithinGroup(Tel.Pointer.Empty, t"item", 0, 2)
        Tel.Mutation(tel, op).show
      . assert(_ == t"item b\nitem c\nitem a\n")

      test(m"ReorderWithinGroup with same old and new is a no-op"):
        val tel = doc("item a\nitem b\n")
        val op  = Tel.Mutation.Op.ReorderWithinGroup(Tel.Pointer.Empty, t"item", 1, 1)
        Tel.Mutation(tel, op).show
      . assert(_ == t"item a\nitem b\n")

      test(m"ReorderWithinGroup with out-of-range index raises"):
        val tel = doc("item a\nitem b\n")
        val op  = Tel.Mutation.Op.ReorderWithinGroup(Tel.Pointer.Empty, t"item", 0, 5)
        capture[Tel.Mutation.Error](Tel.Mutation(tel, op)).reason
      . assert(_ == Tel.Mutation.Error.Reason.PointerNotFound)

      test(m"ReorderGroups moves a group after another within a shared block"):
        val tel = doc("name Percy\nname Hal\nage 30\nage 31\n")
        val op  = Tel.Mutation.Op.ReorderGroups
                    (Tel.Pointer.Empty, t"name", t"age", Tel.Mutation.Placement.After)
        Tel.Mutation(tel, op).show
      . assert(_ == t"age 30\nage 31\nname Percy\nname Hal\n")

      test(m"ReorderGroups before the current position is the identity (§22.2)"):
        val tel = doc("name Percy\nage 30\n")
        val op  = Tel.Mutation.Op.ReorderGroups
                    (Tel.Pointer.Empty, t"name", t"age", Tel.Mutation.Placement.Before)
        Tel.Mutation(tel, op).show
      . assert(_ == t"name Percy\nage 30\n")

      test(m"ReorderGroups raises when a group is missing"):
        val tel = doc("name Percy\n")
        val op  = Tel.Mutation.Op.ReorderGroups(Tel.Pointer.Empty, t"name", t"age")
        capture[Tel.Mutation.Error](Tel.Mutation(tel, op)).reason
      . assert(_ == Tel.Mutation.Error.Reason.PointerNotFound)

      test(m"Construct picks inline atoms for simple values"):
        val c = Tel.Mutation.construct(t"name", t"Percy")
        c.atoms.head match
          case Tel.Atom.Inline(text, _) => text
          case _                        => t""
      . assert(_ == t"Percy")

      test(m"Construct picks a source atom for multi-line values"):
        val c = Tel.Mutation.construct(t"note", t"first line\nsecond line")
        c.atoms.head match
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Inline  => "inline"
          case _: Tel.Atom.Literal => "literal"
          case _                   => "absent"
      . assert(_ == "source")

      test(m"Construct falls back to literal for blank-line payloads"):
        val c = Tel.Mutation.construct(t"note", t"first\n\nsecond\n")
        c.atoms.head match
          case _: Tel.Atom.Literal => "literal"
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Inline  => "inline"
          case _                   => "absent"
      . assert(_ == "literal")

      test(m"Construct's inline atom uses one preceding space"):
        val c = Tel.Mutation.construct(t"name", t"Percy")
        c.atoms.head match
          case Tel.Atom.Inline(_, sp) => sp
          case _                       => -1
      . assert(_ == 1)

      test(m"Construct escalates a trailing-LF value to a literal atom (§22.2)"):
        // A trailing LF is unrepresentable as a source atom (Convention A,
        // §14), so the value must be carried by a literal atom.
        val c = Tel.Mutation.construct(t"note", t"single line\n")
        c.atoms.head match
          case _: Tel.Atom.Literal => "literal"
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Inline  => "inline"
          case _                   => "absent"
      . assert(_ == "literal")

      test(m"Construct's inline atom uses two preceding spaces for a spaced value"):
        // §22.3: a value containing a space is emitted with a hard-space
        // separator so its soft spaces survive as content (§10.3).
        val c = Tel.Mutation.construct(t"name", t"Jon Pretty")
        c.atoms.head match
          case Tel.Atom.Inline(_, sp) => sp
          case _                       => -1
      . assert(_ == 2)

      test(m"Construct keeps an internal space-then-sigil value inline (§22.2)"):
        // The remark risk (§11.2) is only a *leading* sigil-then-space; an
        // internal `<space><sigil>` is content in hard-space mode.
        val c = Tel.Mutation.construct(t"note", t"see #3")
        c.atoms.head match
          case _: Tel.Atom.Inline  => "inline"
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Literal => "literal"
          case _                   => "absent"
      . assert(_ == "inline")

      test(m"Construct escalates a leading sigil-then-space value off inline (§22.2)"):
        val c = Tel.Mutation.construct(t"note", t"# heading")
        c.atoms.head match
          case _: Tel.Atom.Inline  => "inline"
          case _                    => "escalated"
      . assert(_ == "escalated")

      test(m"Construct emits no atom for an empty value (§22.3)"):
        Tel.Mutation.construct(t"flag", t"").atoms.length
      . assert(_ == 0)

      test(m"UpdateAtom escalates an inline atom to a literal for a trailing-LF value"):
        val tel    = doc("note text\n")
        val ptr    = Tel.Pointer.of(t"note")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, t"line\n"))
        result.childCompounds.head.let(_.atoms.head) match
          case _: Tel.Atom.Literal => "literal"
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Inline  => "inline"
          case _                   => "absent"
      . assert(_ == "literal")

      test(m"UpdateAtom escalates an inline atom to a source atom for a multi-line value"):
        val tel    = doc("note text\n")
        val ptr    = Tel.Pointer.of(t"note")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, t"line one\nline two"))
        result.childCompounds.head.let(_.atoms.head) match
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Inline  => "inline"
          case _: Tel.Atom.Literal => "literal"
          case _                   => "absent"
      . assert(_ == "source")

      test(m"UpdateAtom never downgrades a literal atom to inline (§22.3)"):
        // A literal atom updated to an inline-safe value stays literal.
        val tel    = doc("note\n      ===\nnow literal\n      ===\n")
        val ptr    = Tel.Pointer.of(t"note")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, t"now simple"))
        result.childCompounds.head.let(_.atoms.head) match
          case _: Tel.Atom.Literal => "literal"
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Inline  => "inline"
          case _                   => "absent"
      . assert(_ == "literal")

      // A top-level literal atom's delimiter line is six spaces plus the
      // delimiter (§15), and the parser strips a trailing CR before matching
      // it, so `      ---\r` in the payload must count as a §22.2 collision.
      val crCollision = t"before\n      ---\r\nafter\n"

      test(m"A CR-terminated delimiter line in the payload extends the delimiter"):
        val tel    = doc("note x\n")
        val ptr    = Tel.Pointer.of(t"note")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, crCollision))
        result.childCompounds.head.let(_.atoms.head) match
          case Tel.Atom.Literal(delimiter, _) => delimiter
          case _                              => t""
      . assert(_ == t"----")

      test(m"A payload line of delimiter-then-CR survives a round-trip"):
        val tel    = doc("note x\n")
        val ptr    = Tel.Pointer.of(t"note")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, crCollision))
        result.show.read[Tel].childCompounds.head.let(_.atoms.head) match
          case Tel.Atom.Literal(_, text) => text
          case _                         => t""
      . assert(_ == crCollision)

      test(m"RemoveRemark of an absent remark is the identity (§22.2)"):
        val tel    = doc("a 1\n")
        val ptr    = Tel.Pointer.of(t"a")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.RemoveRemark(ptr))
        result.show
      . assert(_ == t"a 1\n")

      test(m"Replace retains the original compound's remark (§22.2)"):
        val tel    = doc("email a@x  # personal\n")
        val replacement = Tel.Compound
                           (t"email", Array(Tel.Atom.Inline(t"b@x", 1)), Unset, Array.empty)
        val ptr    = Tel.Pointer.of(t"email")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Replace(ptr, replacement))
        result.show
      . assert(_ == t"email b@x  # personal\n")

      test(m"Delete removes an emptied block with its attached comments (§22.2)"):
        val tel    = doc("# note\na 1\n\nb 2\n")
        val ptr    = Tel.Pointer.of(t"a")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Delete(ptr))
        result.show
      . assert(_ == t"b 2\n")

      test(m"Insert takes the natural position after the last same-member compound"):
        val tel    = doc("a 1\na 2\n\nb 3\n")
        val nine   = Tel.Compound(t"a", Array(Tel.Atom.Inline(t"9", 1)), Unset, Array.empty)
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Insert(Tel.Pointer.Empty, nine))
        result.show
      . assert(_ == t"a 1\na 2\na 9\n\nb 3\n")

      test(m"UpdateAtom preserves tabulation padding (§22.2 identity rule)"):
        val tel    = doc("# Name  # Age\nPercy   30\n")
        val ptr    = Tel.Pointer.of(t"Percy")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, t"31"))
        result.show
      . assert(_ == t"# Name  # Age\nPercy   31\n")

      test(m"UpdateAtom escalates a tab-before-LF value past source form (§22.2)"):
        val tel    = doc("note text\n")
        val ptr    = Tel.Pointer.of(t"note")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.UpdateAtom(ptr, 0, t"line1\t\nline2"))
        result.childCompounds.head.let(_.atoms.head) match
          case _: Tel.Atom.Literal => "literal"
          case _: Tel.Atom.Source  => "source"
          case _: Tel.Atom.Inline  => "inline"
          case _                   => "absent"
      . assert(_ == "literal")

      test(m"InsertAfter a tabulated row opens a new block after the table (§22.2)"):
        val tel    = doc("# Name  # Age\nPercy   30\n")
        val note   = Tel.Compound(t"note", Array(Tel.Atom.Inline(t"x", 1)), Unset, Array.empty)
        val result = Tel.Mutation(tel, Tel.Mutation.Op.InsertAfter(Tel.Pointer.of(t"Percy"), note))
        result.show
      . assert(_ == t"# Name  # Age\nPercy   30\n\nnote x\n")

      test(m"InsertBefore a tabulated row opens a new block before the table (§22.2)"):
        val tel    = doc("# Name  # Age\nPercy   30\n")
        val note   = Tel.Compound(t"note", Array(Tel.Atom.Inline(t"x", 1)), Unset, Array.empty)
        val result = Tel.Mutation(tel, Tel.Mutation.Op.InsertBefore(Tel.Pointer.of(t"Percy"), note))
        result.show
      . assert(_ == t"note x\n\n# Name  # Age\nPercy   30\n")

      test(m"InsertIntoBlock appends a re-padded row to a tabulated block"):
        val tel    = doc("# Name  # Age\nPercy   30\nHal     25\n")
        val row    = Tel.Revision.compound(t"Poins", t"40")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.InsertIntoBlock(Tel.Pointer.Empty, 0, row))
        result.show
      . assert(_ == t"# Name  # Age\nPercy   30\nHal     25\nPoins   40\n")

      test(m"InsertIntoBlock rejects a row exceeding column capacity"):
        val tel = doc("# Name  # Age\nPercy   30\n")
        val row = Tel.Revision.compound(t"Bolingbroke", t"40")
        capture[Tel.Mutation.Error]
          (Tel.Mutation(tel, Tel.Mutation.Op.InsertIntoBlock(Tel.Pointer.Empty, 0, row))).reason
      . assert(_ == Tel.Mutation.Error.Reason.TabulationOverflow)

      test(m"ResizeTabulation shrinks offsets to the normative minimum (§22.2)"):
        val tel    = doc("# Name    # Age\nNym       30\n")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.ResizeTabulation(Tel.Pointer.Empty, 0))
        result.show
      . assert(_ == t"# Name  # Age\nNym     30\n")

      test(m"ResizeTabulation of a nested block starts at twice the indent"):
        val tel    = doc("person\n  # Name    # Age\n  Nym       30\n")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.ResizeTabulation(Tel.Pointer.of(t"person"), 0))
        result.show
      . assert(_ == t"person\n  # Name  # Age\n  Nym     30\n")

      test(m"ResizeTabulation accommodates planned rows, then InsertIntoBlock fits"):
        val tel = doc("# Name  # Age\nNym     30\n")
        val row = Tel.Revision.compound(t"Bolingbroke", t"40")

        val result = Tel.Mutation
                      ( tel,
                        List
                         ( Tel.Mutation.Op.ResizeTabulation(Tel.Pointer.Empty, 0, Array(row)),
                           Tel.Mutation.Op.InsertIntoBlock(Tel.Pointer.Empty, 0, row) ) )

        result.show
      . assert(_ == t"# Name       # Age\nNym          30\nBolingbroke  40\n")

      test(m"ResizeTabulation of a block without a tabulation is rejected"):
        val tel = doc("a 1\n")
        capture[Tel.Mutation.Error]
          (Tel.Mutation(tel, Tel.Mutation.Op.ResizeTabulation(Tel.Pointer.Empty, 0))).reason
      . assert(_ == Tel.Mutation.Error.Reason.PointerNotFound)

      test(m"ReorderGroups moves whole blocks with their comments (§22.2)"):
        val tel = doc("# emails\ne 1\n\n# phones\np 2\n")
        val op  = Tel.Mutation.Op.ReorderGroups
                    (Tel.Pointer.Empty, t"p", t"e", Tel.Mutation.Placement.Before)
        Tel.Mutation(tel, op).show
      . assert(_ == t"# phones\np 2\n\n# emails\ne 1\n")

      test(m"Construct over members: inline run, flags, and child fallback (§22.3)"):
        val c = Tel.Mutation.construct
                 ( t"person",
                   List
                    ( Tel.Mutation.Member.Value(t"name", List(t"Harry Percy")),
                      Tel.Mutation.Member.Flag(t"active"),
                      Tel.Mutation.Member.Value(t"bio", List(t"line1\nline2")) ) )

        val tel    = doc("")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Insert(Tel.Pointer.Empty, c))
        result.show
      . assert(_ == t"person  Harry Percy  active\n  bio\n      line1\n      line2\n")

      test(m"Construct over members: repeatable occurrences stay together (§22.3)"):
        val c = Tel.Mutation.construct
                 ( t"opts",
                   List
                    ( Tel.Mutation.Member.Value(t"tag", List(t"a", t"b")),
                      Tel.Mutation.Member.Value(t"note", List(t"x")) ) )

        val tel    = doc("")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Insert(Tel.Pointer.Empty, c))
        result.show
      . assert(_ == t"opts a b\n  note x\n")

      test(m"Construct over members: an empty value becomes a bare-keyword child"):
        val c = Tel.Mutation.construct
                 (t"entry", List(Tel.Mutation.Member.Value(t"note", List(t""))))

        val tel    = doc("")
        val result = Tel.Mutation(tel, Tel.Mutation.Op.Insert(Tel.Pointer.Empty, c))
        result.show
      . assert(_ == t"entry\n  note\n")

    suite(m"Tel.fields repeated-keyword accessor"):
      test(m"fields returns all matching children in order"):
        val tel = t"item 1\nitem 2\nitem 3\n".read[Tel]
        tel.fields(t"item").map(_.primaryAtom).to[List]
      . assert(_ == List(t"1", t"2", t"3"))

      test(m"fields returns empty array when none match"):
        val tel = t"other 1\n".read[Tel]
        tel.fields(t"item").length
      . assert(_ == 0)

    suite(m".read[Tel] from Text"):
      test(m"reading a Text value gives a Tel"):
        val tel = t"name Percy\n".read[Tel]
        tel.childCompounds.head.let(_.keyword).or(t"")
      . assert(_ == t"name")

    suite(m".load[Tel] returns Document[Tel] with metadata"):
      test(m"prologue-free document has empty metadata"):
        val doc = t"name Percy\n".load[Tel]
        (doc.metadata.interpreterDirective.absent, doc.metadata.pragma.absent)
      . assert(_ == (true, true))

      test(m"pragma is captured in Document metadata"):
        val doc = t"tel 1.0\nname Percy\n".load[Tel]
        doc.metadata.pragma.let(_.version).or((0, 0))
      . assert(_ == (1, 0))

      test(m"Document[Tel].root parses the content"):
        val doc = t"name Percy\n".load[Tel]
        doc.root.childCompounds.head.let(_.keyword).or(t"")
      . assert(_ == t"name")

      test(m"bytes load as a document, with the pragma"):
        val bytes: Data = Array.unsafeFrozen("tel 1.0\nname Percy\n".getBytes("UTF-8").nn)
        val doc = bytes.load[Tel]
        ( doc.metadata.pragma.let(_.version).or((0, 0)),
          doc.root.childCompounds.head.let(_.keyword).or(t"") )
      . assert(_ == ((1, 0), t"name"))

      test(m"a document ending at end of input has no continuation"):
        t"name Percy\n".load[Tel].metadata.continuation
      . assert(_ == Unset)

      test(m"the continuation is the line after the document separator"):
        t"name Percy\n##\nbody text\n".load[Tel].metadata.continuation
      . assert(_ == 3)

      test(m"the content after the separator is not parsed as TEL"):
        t"name Percy\n##\n  not: tel ((\n".load[Tel].root.childCompounds.length
      . assert(_ == 1)

      test(m"an interpreter directive and pragma precede a continued document"):
        val doc = t"#!/usr/bin/env tool\ntel 1.0\n\nname Percy\n\n##\nbody\n".load[Tel]
        (doc.metadata.interpreterDirective, doc.metadata.continuation)
      . assert(_ == (t"/usr/bin/env tool", 7))

    suite(m"LIRA-based pragma grammar (§8)"):
      def pragmaOf(source: Text): Optional[Tel.Pragma] = source.load[Tel].metadata.pragma

      test(m"a sigil-only pragma parses"):
        pragmaOf(t"tel 1.0 %\nname Percy\n").let(_.sigil).or(' ')
      . assert(_ == '%')

      test(m"a versioned reference parses structurally"):
        pragmaOf(t"tel 1.0 propensive.dev/build:2.1.0\nname Percy\n").let(_.reference)
      . assert(_ == Tel.Pragma.Reference(t"propensive.dev", t"build",
          Tel.Pragma.Reference.Selector.Version(2, 1, 0)))

      test(m"a tagged reference parses structurally"):
        pragmaOf(t"tel 1.0 specification.tel/jdk:jdk-19\nname Percy\n")
        . let(_.reference).let(_.selector)
      . assert(_ == Tel.Pragma.Reference.Selector.Tag(t"jdk-19"))

      test(m"a bare reference has no selector"):
        pragmaOf(t"tel 1.0 propensive.dev/build\nname Percy\n")
        . let(_.reference).let(_.selector.absent)
      . assert(_ == true)

      test(m"layer selections are captured in order"):
        pragmaOf(t"tel 1.0 propensive.dev/build +publishing +maven\nname Percy\n").let(_.layers)
      . assert(_ == List(t"publishing", t"maven"))

      test(m"the pinned tels coordinate is recognised"):
        pragmaOf(t"tel 1.0 specification.tel/tels:2.1.0\nname Percy\n")
        . let(_.reference).let(_.isTels)
      . assert(_ == true)

      test(m"the earlier pinned tels coordinate is recognised"):
        pragmaOf(t"tel 1.0 specification.tel/tels:2.0.0\nname Percy\n")
        . let(_.reference).let(_.isTels)
      . assert(_ == true)

      test(m"the deleted URL identifier form is E121"):
        capture[Tel.Error](t"tel 1.0 https://example.com/schema\nname Percy\n".read[Tel]).reason
      . assert(_ == Tel.Error.Reason.BadPragmaPhrase)

      test(m"a second reference is E122"):
        capture[Tel.Error](t"tel 1.0 example.com/a example.com/b\nname Percy\n".read[Tel])
        . reason
      . assert(_ == Tel.Error.Reason.MisplacedPragmaPhrase)

      test(m"a two-part version selector fails the reference grammar"):
        Tel.Pragma.Reference.parse(t"example.com/b:1.0").absent
      . assert(_ == true)

      test(m"a leading-zero version selector fails the reference grammar"):
        Tel.Pragma.Reference.parse(t"example.com/b:01.0.0").absent
      . assert(_ == true)

      test(m"a non-kebab module name fails the reference grammar"):
        Tel.Pragma.Reference.parse(t"example.com/Bad_Name").absent
      . assert(_ == true)

      test(m"the serializer emits reference, layers and sigil"):
        t"tel 1.0 propensive.dev/build +publishing +maven %\nname Percy\n"
        . read[Tel].show.cut(t"\n").head
      . assert(_ == t"tel 1.0 propensive.dev/build +publishing +maven %")

    suite(m"Integration: parse → mutate → print → reparse"):
      def doc(source: String): Tel = source.tt.read[Tel]

      test(m"editing through the lens preserves surrounding formatting"):
        import dynamicAccess.dynamicTel
        val original = doc("# header\nname Percy\nemail a@example.com\n")
        val lens = summon["email" is Lens from Tel onto Tel]
        val updated = lens.modify(original)(_ => Tel.scalar(t"b@example.com"))
        updated.show
      . assert(_ == t"# header\nname Percy\nemail b@example.com\n")

      test(m"a multi-step Revision log round-trips through the printer"):
        val original = doc("name Percy\n")
        val edited =
          original.edited
            ( Tel.Revision.at(Tel.Pointer.of(t"name")).update(t"Hal")
           ++ Tel.Revision.at(Tel.Pointer.Empty)
                  .insert(Tel.Revision.compound(t"email", t"b@example.com")) )

        val printed   = edited.show
        val reparsed  = printed.s.tt.read[Tel]
        reparsed.show
      . assert(_ == t"name Hal\nemail b@example.com\n")

    suite(m"Tel.modify and Lens given"):
      import dynamicAccess.dynamicTel
      def doc(source: String): Tel = source.tt.read[Tel]

      test(m"modify replaces an existing field's compound"):
        val tel = doc("name Percy\n")
        val updated = tel.modify(t"name", Tel.scalar(t"Hal"))
        updated.selectDynamic("name").primaryAtom
      . assert(_ == t"Hal")

      test(m"modify appends when the field is absent"):
        val tel = doc("name Percy\n")
        val updated = tel.modify(t"email", Tel.scalar(t"a@b.c"))
        updated.selectDynamic("email").primaryAtom
      . assert(_ == t"a@b.c")

      test(m"Lens by field name reads the current value"):
        val tel = doc("name Percy\n")
        val lens = summon["name" is Lens from Tel onto Tel]
        lens(tel).primaryAtom
      . assert(_ == t"Percy")

      test(m"Lens.modify updates the field through the transform"):
        val tel = doc("name Percy\n")
        val lens = summon["name" is Lens from Tel onto Tel]
        val updated = lens.modify(tel)(_ => Tel.scalar(t"Poins"))
        updated.selectDynamic("name").primaryAtom
      . assert(_ == t"Poins")

    suite(m"Optics: positional child traversal"):
      import dynamicAccess.dynamicTel
      def doc(source: String): Tel = source.tt.read[Tel]
      def contacts: Tel = doc("contacts\n  contact percy\n  contact hal\n")

      test(m"ordinal optic replaces the n-th child compound"):
        contacts.lens(_.contacts(Sec) = Tel.scalar(t"poins")).contacts(1).primaryAtom
      . assert(_ == t"poins")

      test(m"ordinal optic leaves siblings unchanged"):
        contacts.lens(_.contacts(Sec) = Tel.scalar(t"poins")).contacts(0).primaryAtom
      . assert(_ == t"percy")

      test(m"ordinal optic preserves the child's keyword"):
        contacts.lens(_.contacts(Sec) = Tel.scalar(t"poins")).applyDynamic("contacts")(1).keyword
      . assert(_ == t"contact")

      test(m"each optic transforms every child compound"):
        val updated = contacts.lens(_.contacts(Each) = Tel.scalar(t"x"))
        (updated.contacts(0).primaryAtom, updated.contacts(1).primaryAtom)
      . assert(_ == (t"x", t"x"))

      test(m"an out-of-range ordinal is a no-op"):
        contacts.lens(_.contacts(Quat) = Tel.scalar(t"none")).contacts(1).primaryAtom
      . assert(_ == t"hal")

      test(m"editing through an ordinal optic preserves surrounding formatting"):
        val original = doc("# header\ncontacts\n  contact percy\n  contact hal\n")
        val updated = original.lens(_.contacts(Sec) = Tel.scalar(t"poins"))
        updated.show
      . assert(_ == t"# header\ncontacts\n  contact percy\n  contact poins\n")

    suite(m"Revision DSL"):
      def doc(source: String): Tel = source.tt.read[Tel]

      test(m"single-op edit changes one atom"):
        val tel  = doc("name Percy\n")
        val edit = Tel.Revision.at(Tel.Pointer.of(t"name")).update(t"Hal")
        tel.edited(edit).show
      . assert(_ == t"name Hal\n")

      test(m"chained edits apply in order"):
        val tel = doc("name Percy\n")
        val edit = Tel.Revision.at(Tel.Pointer.of(t"name")).update(t"Hal")
                ++ Tel.Revision.at(Tel.Pointer.of(t"name")).attachRemark(t"note")

        tel.edited(edit).show
      . assert(_ == t"name Hal  # note\n")

      test(m"Revision.compound helper builds an inline-atom compound"):
        val c = Tel.Revision.compound(t"email", t"a@b.c")
        c.keyword
      . assert(_ == t"email")

      test(m"inserting via Revision composes with deletion"):
        val tel  = doc("a 1\nb 2\n")
        val edit = Tel.Revision.at(Tel.Pointer.of(t"b")).delete
                ++ Tel.Revision.at(Tel.Pointer.of(t"a")).insertAfter(Tel.Revision.compound(t"c", t"3"))

        tel.edited(edit).show
      . assert(_ == t"a 1\nc 3\n")

      test(m"noop edit returns the document unchanged"):
        val tel = doc("name Percy\n")
        tel.edited(Tel.Revision.noop).show
      . assert(_ == t"name Percy\n")

    suite(m"Opening documents"):
      def cell(source: String): Cell = new Cell(source.tt)

      test(m"A Text source opens read-only by default"):
        t"name Percy\n".open[Tel]() { handle ?=> handle.current.show }
      . assert(_ == t"name Percy\n")

      test(m"Metadata reports the line endings under the Read grant"):
        t"name Percy\r\n".open[Tel]() { handle ?=> handle.metadata.let(_.lineEndings) }
      . assert(_ == Tel.LineEndings.Crlf)

      test(m"Mutating through a writable handle writes back on close"):
        val source = cell("name Percy\n")

        source.open[Tel](Read & Write): handle ?=>
          handle.update(Tel.Pointer.of(t"name"), t"Hal")

        source.content
      . assert(_ == t"name Hal\n")

      test(m"A composed revision applies through the handle"):
        val source = cell("name Percy\n")

        source.open[Tel](Read & Write): handle ?=>
          handle.revise
            ( Tel.Revision.at(Tel.Pointer.of(t"name")).update(t"Hal")
             ++ Tel.Revision.at(Tel.Pointer.Empty).insert(Tel.Revision.compound(t"email", t"b@x")) )

        source.content
      . assert(_ == t"name Hal\nemail b@x\n")

      test(m"Presentation details survive open, mutate, and write-back"):
        val source = cell("# comment\nname Percy  # remark\n\n# Name  # Age\nNym     30\n")

        source.open[Tel](Read & Write): handle ?=>
          handle.update(Tel.Pointer.of(t"name"), t"Hal")

        source.content
      . assert(_ == t"# comment\nname Hal  # remark\n\n# Name  # Age\nNym     30\n")

      test(m"A rejected operation aborts at its call site"):
        val source = cell("name Percy\n")

        source.open[Tel](Read & Write): handle ?=>
          capture[Tel.Mutation.Error](handle.remove(Tel.Pointer.of(t"missing"))).reason
      . assert(_ == Tel.Mutation.Error.Reason.PointerNotFound)

      test(m"A rejected operation leaves the document intact for further edits"):
        val source = cell("name Percy\n")

        source.open[Tel](Read & Write): handle ?=>
          capture[Tel.Mutation.Error](handle.remove(Tel.Pointer.of(t"missing")))
          handle.update(Tel.Pointer.of(t"name"), t"Hal")

        source.content
      . assert(_ == t"name Hal\n")

      test(m"An unmutated document is not rewritten"):
        val source = cell("name Percy\n")
        source.open[Tel](Read & Write) { handle ?=> () }
        source.writes
      . assert(_ == 0)

      test(m"The Force flag rewrites an unmutated document"):
        val source = cell("name Percy\n")
        source.open[Tel](Read & Write, Tel.Flag.Force) { handle ?=> () }
        (source.writes, source.content)
      . assert(_ == (1, t"name Percy\n"))

      test(m"An exception escaping the block writes nothing back"):
        val source = cell("name Percy\n")

        try
          source.open[Tel](Read & Write): handle ?=>
            handle.update(Tel.Pointer.of(t"name"), t"Hal")
            throw jl.RuntimeException("boom")
        catch case _: jl.RuntimeException => ()

        (source.content, source.writes)
      . assert(_ == (t"name Percy\n", 0))

      test(m"Write mode on an unwritable source is refused"):
        capture[Tel.Mutation.Error](t"name Percy\n".open[Tel](Write) { () }).reason
      . assert(_ == Tel.Mutation.Error.Reason.WriteUnsupported)

      test(m"Mutation without the Write grant does not compile"):
        demilitarize:
          val source = new Cell(t"name Percy\n")
          source.open[Tel]() { handle ?=> handle.update(Tel.Pointer.of(t"name"), t"Hal") }
        . map(_.message)
      . assert(!_.nil)

      test(m"Reading without the Read grant does not compile"):
        demilitarize:
          val source = new Cell(t"name Percy\n")
          source.open[Tel](Write) { handle ?=> handle.current.show }
        . map(_.message)
      . assert(!_.nil)

    suite(m"Opening file paths"):
      import galilei.*
      import serpentine.*
      import galilei.filesystemBackends.javaBaseFilesystem
      import ambience.temporaryDirectory
      import ambience.systems.javaBaseSystem
      import ambience.temporaryDirectories.systemTemporaryDirectory

      test(m"A file path opened Read & Write writes the mutation back"):
        temporaryDirectory[Path on Local].open[Scratch](Read & Write): scratch ?=>
          val dest: Path on Local = scratch.stem / "percy.tel"
          dest.write(t"name Percy\n")

          dest.open[Tel](Read & Write): handle ?=>
            handle.update(Tel.Pointer.of(t"name"), t"Hal")

          // The decoder is scoped to the read alone: an ambient `Charset`
          // alongside the file-level `Codepage` would make turbulence's
          // codec adapters compete with galilei's direct `pathWritable` when
          // the `open` above resolves its write-back instance.
          locally:
            import charsets.utf8Charset
            import textSanitizers.skipSanitizer
            dest.read[Text]
      . assert(_ == t"name Hal\n")

    suite(m"Negative corpus (E1xx parsing)"):
      CorpusLoader.negative.each: testcase =>
        val codes = CorpusLoader.expectedCodes(testcase)
        // Phase 1 covers E1xx parsing errors only. E2xx (schema validity)
        // and E3xx (validation) require the schema component shipped in
        // phase 3. We use the .check file's reported error codes when
        // present; the captured error must be one of them, since fixture
        // filenames sometimes describe a scenario while the reference
        // parser surfaces a different code first (e.g. e118 → E117).
        if !codes.nil && codes.all(_ < 200) then
          test(m"raises an expected E1xx error on ${testcase.stem}"):
            codes.has(capture[Tel.Error](testcase.source.read[Tel]).reason.number)
          . assert(_ == true)

    suite(m"Compile-time error positioning"):
      test(m"an odd-indentation error's focus lands inside the literal"):
        demilitarize:
          tel"""parent
  child value
   misindented value"""
        . map(_.focus)
      . assert(_.head.lay(false) { focus => focus.length < 8 && focus.forall(_ == ' ') })
