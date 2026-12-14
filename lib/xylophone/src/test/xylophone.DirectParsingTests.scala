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
package xylophone

import soundness.*


import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import proscenium.dysasymptotics.linearSize
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

// Fixtures for the direct-parsing suite: a flat product, a nested product,
// `@attribute` fields (plain and `@name`-renamed), `@name`-renamed elements,
// a declared default, a sum dispatched by element label, and a type with
// only a custom decoder (read through the AST bridge).
case class PPerson(name: Text, age: Int) derives Discernible
case class PPlay(title: Text, hero: PPerson) derives Discernible

// Wide enough that a generated parser finds its fields by a perfect hash of their names rather
// than by comparing with each in turn.
case class PCensus
  ( acts: Int, scenes: Int, lines: Int, songs: Int, deaths: Int, duels: Int, ghosts: Int, fools: Int )
derives Discernible
case class PBook(title: Text, @attribute isbn: Text) derives Discernible
case class PTagged(@name[Xml](t"ISBN") @attribute isbn: Text, title: Text) derives Discernible
case class PLabelled(@name[Xml](t"Title") title: Text, pages: Int) derives Discernible
case class PDefaulted(name: Text, age: Int = 18) derives Discernible

enum PShape derives Discernible:
  case Circle(radius: Int)
  case Square(side: Int)

case class PTemperature(celsius: Int) derives Discernible
case class PBoxed[value](value: value) derives Discernible
case class PReading(temp: PTemperature, station: Text) derives Discernible

// Collection fixtures: a `List` field decodes from *all* same-label children,
// in document order — one with a leaf-element list, one with a nested-record
// list.
case class PPlaylist(name: Text, songs: List[Text]) derives Discernible
case class PTree(value: Text, children: List[PTree]) derives Discernible
case class PTroupe(name: Text, players: List[PPerson]) derives Discernible

// For the codec modes: a record that generates its codec once with `derives`, a pair of
// mutually recursive records, optional and map fields, and records with no children to write.
case class XDeclared(id: Int, name: Text) derives Xml.Direct, Discernible
case class XPing(n: Int, pongs: List[XPong]) derives Discernible
case class XPong(n: Int, pings: List[XPing]) derives Discernible
case class XOpt(name: Text, nick: Optional[Text], heir: Optional[PPerson]) derives Discernible
case class XNick(nick: Optional[Text]) derives Discernible
case class XHolder(label: Text, inner: XNick, empty: XEmpty) derives Discernible
case class XEmpty() derives Discernible
case class XMapped(name: Text, counts: Map[Text, Int]) derives Discernible
case class XMixed(ok: Boolean, ratio: Double, big: Long, text: Text) derives Discernible

case class PIssues(items: List[(Text, Xml.Error)] = Nil)(using Diagnostics)
extends Error(m"${items.size} XML decoding issues"):
  def +(focus: Text, error: Xml.Error): PIssues = PIssues(items :+ (focus, error))

// Wrapped in an object so the `given Default[PPerson]` is in lexical scope at
// the conjunction call site, as in `DecoderTests.DefaultPersonScope` — here
// checking that the direct path's absent handling honors it identically.
object DirectDefaultScope:
  given XmlSchema = XmlSchema.Freeform
  given Default[PPerson] = () => PPerson(t"", 0)
  given PPerson is Xml.Parsable = Xml.Parsable.derived
  given PPlay is Xml.Parsable = Xml.Parsable.derived

  def run(): Set[String] =
    val input = t"<root><title>Hamlet</title></root>"
    validate[Xml.Focus](PIssues()):
      case error: Xml.Error => accrual + (prior.let(_.path.encode).or(t"#"), error)
    . protect(input.read[PPlay in Xml]).items.map(_(0).s).to[Set]

object DirectParsingTests extends Suite("xml-direct", m"Xylophone direct parsing tests"):

  // Inline, with a directly-constructed `Validate`, exactly as
  // `DecoderTests.validateXml` — a `raises … tracks …` function value cannot
  // be typed under capture checking, so the decode expression must
  // beta-reduce into `protect`'s inline position.
  private inline def issues[result]
    (inline decode: => result raises Xml.Error tracks Xml.Focus)
  :   Set[String] =
    Validate[PIssues, [r] =>> r raises Xml.Error, Xml.Focus]
      ( PIssues(),
        { case error: Xml.Error => accrual + (prior.let(_.path.encode).or(t"#"), error) } )
    . protect(decode).items.map(_(0).s).to[Set]

  def run(): Unit =
    given XmlSchema = XmlSchema.Freeform

    given PPerson is Xml.Parsable = Xml.Parsable.derived
    given PPlay is Xml.Parsable = Xml.Parsable.derived
    given PBook is Xml.Parsable = Xml.Parsable.derived
    given PTagged is Xml.Parsable = Xml.Parsable.derived
    given PLabelled is Xml.Parsable = Xml.Parsable.derived
    given PDefaulted is Xml.Parsable = Xml.Parsable.derived
    given PShape is Xml.Parsable = Xml.Parsable.derived

    given PTemperature is Decodable in Xml = xml => PTemperature(xml.as[Int])
    given PTemperature is Xml.Parsable =
      Xml.Parsable.fromDecodable(summon[PTemperature is Decodable in Xml])
    given PReading is Xml.Parsable = Xml.Parsable.derived
    given PPlaylist is Xml.Parsable = Xml.Parsable.derived
    given PTroupe is Xml.Parsable = Xml.Parsable.derived
    given PTree is Xml.Parsable = Inlinable.parsable[PTree]

    // The acceptance criterion: the direct read must equal the AST-path
    // read (parse to an `Xml` tree, then decode), for the same input.
    inline def parity[value: Discernible](input: Text)
      ( using value is Xml.Parsable, value is Decodable in Xml )
    :   Boolean =
      input.read[value in Xml] == input.read[Xml].as[value]

    suite(m"Products"):
      test(m"Derive a direct product parser"):
        t"<root><name>Percy</name><age>30</age></root>".read[PPerson in Xml]
      . assert(_ == PPerson(t"Percy", 30))

      // A stream of `size`-byte (or `size`-char) chunks, so the readers' `accept` is the path
      // taken and every token straddles a chunk boundary somewhere.
      def dribble(text: Text, size: Int): Stream[Data] over Credit =
        val bytes: Data = codepages.utf8Codepage.encoded(text)

        Iterator.range(0, bytes.length, size)
        . map: start =>
            bytes.segment(start.z till (start + size).min(bytes.length).z)
        . stream

      def dribbleText(text: Text, size: Int): Stream[Text] over Credit =
        Iterator.from(text.s.grouped(size).nn.map(_.tt)).stream

      val troupe = t"<root><name>Rome</name><players><name>Cæsar</name><age>55</age></players>"+
        t"<players><name>Brutus</name><age>40</age></players></root>"

      test(m"Parse directly from a one-byte-chunk stream"):
        summon[(PTroupe in Xml) is Aggregable by Data].accept(dribble(troupe, 1))
      . assert(_ == PTroupe(t"Rome", List(PPerson(t"Cæsar", 55), PPerson(t"Brutus", 40))))

      test(m"Parse directly from a one-char-chunk text stream"):
        summon[(PTroupe in Xml) is Aggregable by Text].accept(dribbleText(troupe, 1))
      . assert(_ == PTroupe(t"Rome", List(PPerson(t"Cæsar", 55), PPerson(t"Brutus", 40))))

      test(m"`in[Text over Xml]` writes what `read[T in Xml]` reads"):
        PPerson(t"Percy", 30).in[Text over Xml].read[PPerson in Xml]
      . assert(_ == PPerson(t"Percy", 30))

      test(m"`in[Data over Xml]` writes what `read[T in Xml]` reads"):
        import codepages.utf8Codepage
        PPerson(t"Cæsar", 55).in[Data over Xml].read[PPerson in Xml]
      . assert(_ == PPerson(t"Cæsar", 55))

      test(m"Parse directly from bytes"):
        val bytes: Data =
          Array.unsafeFrozen(t"<root><name>Cæsar</name><age>55</age></root>".s.getBytes("UTF-8").nn)

        bytes.read[PPerson in Xml]
      . assert(_ == PPerson(t"Cæsar", 55))

      test(m"Field order doesn't matter, equally on both paths"):
        parity[PPerson](t"<root><age>21</age><name>Nym</name></root>")
      . assert(identity)

      test(m"Nested products parse directly"):
        val input = t"""<root>
                          <title>Hamlet</title>
                          <hero><name>Hamlet</name><age>30</age></hero>
                        </root>"""
        (input.read[PPlay in Xml], parity[PPlay](input))
      . assert(_ == (PPlay(t"Hamlet", PPerson(t"Hamlet", 30)), true))

      test(m"Unknown children are skipped, including nested subtrees"):
        t"""<root><name>Hal</name>
              <extra a="1"><deep><x/>text</deep><more/></extra>
              <age>50</age></root>""".read[PPerson in Xml]
      . assert(_ == PPerson(t"Hal", 50))

      test(m"A duplicate child keeps the first occurrence, as on the AST path"):
        val input = t"<root><name>Hal</name><name>Nym</name><age>3</age></root>"
        (input.read[PPerson in Xml], parity[PPerson](input))
      . assert(_ == (PPerson(t"Hal", 3), true))

      test(m"A missing field takes the declared default"):
        t"<root><name>Kid</name></root>".read[PDefaulted in Xml]
      . assert(_ == PDefaulted(t"Kid", 18))

      test(m"A missing required field raises Xml.Error"):
        capture[Xml.Error](t"<root><age>30</age></root>".read[PPerson in Xml])
        true
      . assert(identity)

      test(m"A generic product parses directly"):
        // (Also exercises `Xml.Parsable.derived` at an applied-generic root,
        // the `derivedOne` requirement.)
        given PBoxed[Int] is Xml.Parsable = Xml.Parsable.derived
        t"<root><value>42</value></root>".read[PBoxed[Int] in Xml]
      . assert(_ == PBoxed(42))

    suite(m"Content shapes"):
      test(m"Mixed content between children is ignored, equally on both paths"):
        val input = t"<root>hello<name>A</name><!--c--><?pi data?> <age>4</age>bye</root>"
        (input.read[PPerson in Xml], parity[PPerson](input))
      . assert(_ == (PPerson(t"A", 4), true))

      test(m"Entities in leaf text expand, equally on both paths"):
        val input = t"<root><name>a&amp;b&#33;</name><age>1</age></root>"
        (input.read[PPerson in Xml], parity[PPerson](input))
      . assert(_ == (PPerson(t"a&b!", 1), true))

      test(m"A self-closing leaf reads as empty text"):
        val input = t"<root><name/><age>1</age></root>"
        (input.read[PPerson in Xml], parity[PPerson](input))
      . assert(_ == (PPerson(t"", 1), true))

      test(m"An empty start/end leaf reads as empty text"):
        val input = t"<root><name></name><age>1</age></root>"
        (input.read[PPerson in Xml], parity[PPerson](input))
      . assert(_ == (PPerson(t"", 1), true))

      test(m"CDATA in a leaf is wrong-shape on both paths"):
        // `textOf` accepts only a single `Xml.Text` child, so a CDATA leaf
        // raises (and continues with the empty sentinel) on the AST path;
        // the direct path must accrue the same focus.
        val input = t"<root><name><![CDATA[A]]></name><age>1</age></root>"
        ( issues(input.read[PPerson in Xml]),
          issues(input.read[Xml].as[PPerson]) )
      . assert { (direct, ast) => direct == ast && direct == Set("/name[1]") }

      test(m"A primitive root element parses directly"):
        val input = t"<message>1</message>"
        (input.read[Int in Xml], parity[Int](input))
      . assert(_ == (1, true))

      test(m"A bad primitive root raises Xml.Error on both paths"):
        capture[Xml.Error](t"<message>ABC</message>".read[Int in Xml])
        true
      . assert(identity)

    suite(m"Attributes and renames"):
      test(m"An @attribute field reads from the attribute"):
        val input = t"""<PBook isbn="1603160316"><title>Hamlet</title></PBook>"""
        (input.read[PBook in Xml], parity[PBook](input))
      . assert(_ == (PBook(t"Hamlet", t"1603160316"), true))

      test(m"An @name-renamed @attribute field reads from the renamed attribute"):
        val input = t"""<x ISBN="99"><title>T</title></x>"""
        (input.read[PTagged in Xml], parity[PTagged](input))
      . assert(_ == (PTagged(t"99", t"T"), true))

      test(m"A child element sharing an @attribute field's name is skipped"):
        val input = t"""<x isbn="1"><isbn>2</isbn><title>T</title></x>"""
        (input.read[PBook in Xml], parity[PBook](input))
      . assert(_ == (PBook(t"T", t"1"), true))

      test(m"@name[Xml] renames an element field, equally on both paths"):
        val input = t"<x><Title>Hamlet</Title><pages>412</pages></x>"
        (input.read[PLabelled in Xml], parity[PLabelled](input))
      . assert(_ == (PLabelled(t"Hamlet", 412), true))

    suite(m"Sums by element label"):
      test(m"Decode the Circle variant directly"):
        val input = t"<Circle><radius>5</radius></Circle>"
        (input.read[PShape in Xml], parity[PShape](input))
      . assert(_ == (PShape.Circle(5), true))

      test(m"Decode the Square variant directly"):
        val input = t"<Square><side>4</side></Square>"
        (input.read[PShape in Xml], parity[PShape](input))
      . assert(_ == (PShape.Square(4), true))

      test(m"An unknown variant aborts on both paths"):
        capture[Xml.Error](t"<Triangle><hal>1</hal></Triangle>".read[PShape in Xml])
        true
      . assert(identity)

    suite(m"Recursion"):
      test(m"an inlined recursive type ties through its own nominal Parsable"):
        val tree = PTree(t"root", List(PTree(t"a", Nil), PTree(t"b", List(PTree(t"c", Nil)))))
        tree.in[Xml].show.read[PTree in Xml]
      . assert(_ == PTree(t"root", List(PTree(t"a", Nil), PTree(t"b", List(PTree(t"c", Nil))))))

    suite(m"Collections"):
      test(m"Contiguous repeated elements gather in order, equally on both paths"):
        val input = t"<root><name>Mix</name><songs>A</songs><songs>B</songs><songs>C</songs></root>"
        (input.read[PPlaylist in Xml], parity[PPlaylist](input))
      . assert(_ == (PPlaylist(t"Mix", List(t"A", t"B", t"C")), true))

      test(m"Non-contiguous repeated elements still gather in document order"):
        val input = t"<root><songs>A</songs><name>Mix</name><songs>B</songs></root>"
        (input.read[PPlaylist in Xml], parity[PPlaylist](input))
      . assert(_ == (PPlaylist(t"Mix", List(t"A", t"B")), true))

      test(m"No matching children decode as the empty list on both paths"):
        val input = t"<root><name>Mix</name></root>"
        (input.read[PPlaylist in Xml], parity[PPlaylist](input))
      . assert(_ == (PPlaylist(t"Mix", Nil), true))

      test(m"Nested record elements in lists decode equally on both paths"):
        val input = t"""<root>
                          <name>Eastcheap</name>
                          <players><name>Hal</name><age>1</age></players>
                          <extra>skipme</extra>
                          <players><name>Nym</name><age>2</age></players>
                        </root>"""
        (input.read[PTroupe in Xml], parity[PTroupe](input))
      . assert(_ == (PTroupe(t"Eastcheap", List(PPerson(t"Hal", 1), PPerson(t"Nym", 2))), true))

      test(m"A list round-trips through the encoder, equally on both paths"):
        val troupe = PTroupe(t"Athens", List(PPerson(t"Snug", 3), PPerson(t"Snout", 4)))
        val input = troupe.in[Xml].show
        (input.read[PTroupe in Xml], parity[PTroupe](input))
      . assert(_ == (PTroupe(t"Athens", List(PPerson(t"Snug", 3), PPerson(t"Snout", 4))), true))

      test(m"An empty list encodes to no children and round-trips"):
        val input = PPlaylist(t"Quiet", Nil).in[Xml].show
        (input.read[PPlaylist in Xml], parity[PPlaylist](input))
      . assert(_ == (PPlaylist(t"Quiet", Nil), true))

    suite(m"Custom-Decodable bridge"):
      test(m"A type with only a custom Decodable reads through the bridge"):
        t"<t>21</t>".read[PTemperature in Xml]
      . assert(_ == PTemperature(21))

      test(m"A bridged field materializes just its own element"):
        val input = t"<r><temp>21</temp><station>Kew</station></r>"
        (input.read[PReading in Xml], parity[PReading](input))
      . assert(_ == (PReading(PTemperature(21), t"Kew"), true))

    suite(m"Accrual parity"):
      test(m"A fully-valid input accrues zero errors"):
        issues(t"<root><name>A</name><age>1</age></root>".read[PPerson in Xml])
      . assert(_.nil)

      test(m"A missing field accrues the same focus on both paths"):
        val input = t"<root><name>Percy</name></root>"
        ( issues(input.read[PPerson in Xml]),
          issues(input.read[Xml].as[PPerson]) )
      . assert { (direct, ast) => direct == ast && direct == Set("/age[1]") }

      test(m"A wrong-type primitive accrues the same focus on both paths"):
        val input = t"<root><name>Percy</name><age>old</age></root>"
        ( issues(input.read[PPerson in Xml]),
          issues(input.read[Xml].as[PPerson]) )
      . assert { (direct, ast) => direct == ast && direct == Set("/age[1]") }

      test(m"A missing nested product expands per sub-field on both paths"):
        val input = t"<root><title>Hamlet</title></root>"
        ( issues(input.read[PPlay in Xml]),
          issues(input.read[Xml].as[PPlay]) )
      . assert: (direct, ast) =>
          direct == ast &&
            direct == Set("/hero[1]", "/hero[1]/name[1]", "/hero[1]/age[1]")

      test(m"An empty root element accrues every field on both paths"):
        val input = t"<root/>"
        ( issues(input.read[PPerson in Xml]),
          issues(input.read[Xml].as[PPerson]) )
      . assert { (direct, ast) => direct == ast && direct == Set("/name[1]", "/age[1]") }

      test(m"Default[PPerson] collapses a missing nested value into one error"):
        DirectDefaultScope.run()
      . assert(_ == Set("/hero[1]"))

    suite(m"Malformed input"):
      test(m"A mismatched close tag is a Parse.Error on the direct path too"):
        capture[Parse.Error](t"<root><name>A</name><age>1</b></root>".read[PPerson in Xml])
        . issue
      . assert: issue =>
          issue match
            case Xml.Issue.MismatchedTag(t"age", t"b") => true
            case _                                     => false

      test(m"A mismatched close tag inside a skipped element is still checked"):
        capture[Parse.Error](t"<root><junk><a></b></junk></root>".read[PPerson in Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.MismatchedTag(t"a", t"b") => true
            case _                                   => false

      test(m"An unclosed element is Incomplete on the direct path too"):
        capture[Parse.Error](t"<root><name>A</name>".read[PPerson in Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.Incomplete(t"root") => true
            case _                             => false

    suite(m"Staged direct parsing"):
      given PPerson is Xml.Parsable = Xml.Parsable.staged
      given PPlay is Xml.Parsable = Xml.Parsable.staged
      given PBook is Xml.Parsable = Xml.Parsable.staged
      given PTagged is Xml.Parsable = Xml.Parsable.staged
      given PLabelled is Xml.Parsable = Xml.Parsable.staged
      given PDefaulted is Xml.Parsable = Xml.Parsable.staged
      given PReading is Xml.Parsable = Xml.Parsable.staged
      given PPlaylist is Xml.Parsable = Xml.Parsable.staged
      given PTroupe is Xml.Parsable = Xml.Parsable.staged

      test(m"A staged parser reads a simple record"):
        t"<root><name>Percy</name><age>30</age></root>".read[PPerson in Xml]
      . assert(_ == PPerson(t"Percy", 30))

      test(m"A staged parser accepts reordered fields, equally on both paths"):
        parity[PPerson](t"<root><age>21</age><name>Nym</name></root>")
      . assert(identity)

      test(m"A staged parser reads a wide record, skipping children nearly its fields"):
        given PCensus is Xml.Parsable = Xml.Parsable.staged

        val input =
          t"<root><fools>8</fools><fool>0</fool><ghosts>7</ghosts><duels>6</duels>" +
          t"<deaths>5</deaths><songs>4</songs><Lines>0</Lines><lines>3</lines>" +
          t"<scenes>2</scenes><actss>0</actss><acts>1</acts></root>"

        input.read[PCensus in Xml]
      . assert(_ == PCensus(1, 2, 3, 4, 5, 6, 7, 8))

      test(m"An inlined parser reads a wide record, skipping children nearly its fields"):
        given PCensus is Xml.Parsable = Inlinable.parsable[PCensus]

        val input =
          t"<root><fools>8</fools><fool>0</fool><ghosts>7</ghosts><duels>6</duels>" +
          t"<deaths>5</deaths><songs>4</songs><Lines>0</Lines><lines>3</lines>" +
          t"<scenes>2</scenes><actss>0</actss><acts>1</acts></root>"

        input.read[PCensus in Xml]
      . assert(_ == PCensus(1, 2, 3, 4, 5, 6, 7, 8))

      test(m"Nested records parse through sibling staged instances"):
        val input =
          t"<root><title>Hamlet</title><hero><name>Hamlet</name><age>30</age></hero></root>"
        (input.read[PPlay in Xml], parity[PPlay](input))
      . assert(_ == (PPlay(t"Hamlet", PPerson(t"Hamlet", 30)), true))

      test(m"A staged parser skips unknown children with their subtrees"):
        t"""<root><name>Hal</name>
              <extra a="1"><deep><x/>text</deep><more/></extra>
              <age>50</age></root>""".read[PPerson in Xml]
      . assert(_ == PPerson(t"Hal", 50))

      test(m"A staged parser keeps the first occurrence of a duplicate child"):
        val input = t"<root><name>Hal</name><name>Nym</name><age>3</age></root>"
        (input.read[PPerson in Xml], parity[PPerson](input))
      . assert(_ == (PPerson(t"Hal", 3), true))

      test(m"A staged parser takes declared defaults"):
        t"<root><name>Kid</name></root>".read[PDefaulted in Xml]
      . assert(_ == PDefaulted(t"Kid", 18))

      test(m"An @attribute field reads from the attribute in a staged parser"):
        val input = t"""<PBook isbn="1603160316"><title>Hamlet</title></PBook>"""
        (input.read[PBook in Xml], parity[PBook](input))
      . assert(_ == (PBook(t"Hamlet", t"1603160316"), true))

      test(m"A staged @name-renamed @attribute field reads from the renamed attribute"):
        val input = t"""<x ISBN="99"><title>T</title></x>"""
        (input.read[PTagged in Xml], parity[PTagged](input))
      . assert(_ == (PTagged(t"99", t"T"), true))

      test(m"A staged child sharing an @attribute field's name is skipped"):
        val input = t"""<x isbn="1"><isbn>2</isbn><title>T</title></x>"""
        (input.read[PBook in Xml], parity[PBook](input))
      . assert(_ == (PBook(t"T", t"1"), true))

      test(m"@name[Xml] renames an element field in a staged parser"):
        val input = t"<x><Title>Hamlet</Title><pages>412</pages></x>"
        (input.read[PLabelled in Xml], parity[PLabelled](input))
      . assert(_ == (PLabelled(t"Hamlet", 412), true))

      test(m"Repeated elements gather in document order in a staged parser"):
        val input = t"<root><songs>A</songs><name>Mix</name><songs>B</songs></root>"
        (input.read[PPlaylist in Xml], parity[PPlaylist](input))
      . assert(_ == (PPlaylist(t"Mix", List(t"A", t"B")), true))

      test(m"No matching children decode as the empty list in a staged parser"):
        val input = t"<root><name>Mix</name></root>"
        (input.read[PPlaylist in Xml], parity[PPlaylist](input))
      . assert(_ == (PPlaylist(t"Mix", Nil), true))

      test(m"Record elements in lists parse through staged element instances"):
        val input = t"""<root><name>A</name>
              <players><name>X</name><age>1</age></players>
              <players><name>Y</name><age>2</age></players></root>"""
        (input.read[PTroupe in Xml], parity[PTroupe](input))
      . assert(_ == (PTroupe(t"A", List(PPerson(t"X", 1), PPerson(t"Y", 2))), true))

      test(m"A bridged custom-Decodable field parses in a staged parser"):
        val input = t"<r><temp>21</temp><station>Kew</station></r>"
        (input.read[PReading in Xml], parity[PReading](input))
      . assert(_ == (PReading(PTemperature(21), t"Kew"), true))

      test(m"A staged missing field accrues the same focus as the AST path"):
        val input = t"<root><name>Percy</name></root>"
        ( issues(input.read[PPerson in Xml]),
          issues(input.read[Xml].as[PPerson]) )
      . assert { (staged, ast) => staged == ast && staged == Set("/age[1]") }

      test(m"A staged wrong-type primitive accrues the same focus as the AST path"):
        val input = t"<root><name>Percy</name><age>old</age></root>"
        ( issues(input.read[PPerson in Xml]),
          issues(input.read[Xml].as[PPerson]) )
      . assert { (staged, ast) => staged == ast && staged == Set("/age[1]") }

      test(m"A staged missing nested product expands per sub-field, as on the AST path"):
        val input = t"<root><title>Hamlet</title></root>"
        ( issues(input.read[PPlay in Xml]),
          issues(input.read[Xml].as[PPlay]) )
      . assert: (staged, ast) =>
          staged == ast &&
            staged == Set("/hero[1]", "/hero[1]/name[1]", "/hero[1]/age[1]")

      test(m"An empty root element accrues every staged field, as on the AST path"):
        val input = t"<root/>"
        ( issues(input.read[PPerson in Xml]),
          issues(input.read[Xml].as[PPerson]) )
      . assert { (staged, ast) => staged == ast && staged == Set("/name[1]", "/age[1]") }
