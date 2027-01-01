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
import threads.virtualThreads
import probates.cancelProbate

case class Person(name: Text, age: Int) derives Discernible
case class Play(title: Text, hero: Person) derives Discernible

case class Book(title: Text, @attribute isbn: Text) derives Discernible
case class Bibliography(author: Text, book: Book) derives Discernible

enum ColorVal:
  case Rgb(red: Int, green: Int, blue: Int)
  case Cmyk(cyan: Int, magenta: Int, yellow: Int, key: Int)

case class Pixel(x: Int, y: Int, color: ColorVal)

object Tests extends Suite("xml", m"Xylophone tests"):

  // The document element of a parse result
  def root(xml: Xml): Xml.Element = xml match
    case element: Xml.Element             => element
    case Xml.Fragment(element: Xml.Element)   => element
    case _                            => elem("none")

  def elem(label: Text, children: Xml.Node*): Xml.Element =
    Xml.Element(label, Attributes.empty, children.to[Array])

  def elem(label: Text, attrs: Map[Text, Text], children: Xml.Node*): Xml.Element =
    Xml.Element(label, Attributes.from(attrs), children.to[Array])

  def run(): Unit =
    given XmlSchema = XmlSchema.Freeform

    // A missing `Inspectable` is never a compile error, so coverage is held in place by
    // asserting on the renderings: `fallbacks` returns those which used a marked fallback.
    suite(m"Native-rendering coverage"):
      test(m"an element inspects as escaped, single-line XML source"):
        x"<message>hello</message>".inspect
      . assert(_ == "xml\"<message>hello</message>\"")

      test(m"attributes inspect as an element's start-tag text"):
        Attributes("id" -> "x", "class" -> "y").inspect
      . assert(_ == "xml{id=\"x\", class=\"y\"}")

      test(m"xylophone's types inspect natively"):
        Inspectable.fallbacks
         ( x"<message>hello</message>".inspect,
           elem("item", Map("id" -> "1"), Xml.Text("hi")).inspect,
           Xml.Text("hi").inspect,
           Xml.Comment("hi").inspect,
           Xml.Cdata("hi").inspect,
           Xml.Doctype("html").inspect,
           Xml.ProcessingInstruction("hal", "nym").inspect,
           Attributes("id" -> "x").inspect )
      . assert(_ == Nil)

    suite(m"Equality"):
      test(m"Elements are the same with their attributes in another order"):
        val first = """<play title="Hamlet" acts="5"><act/></play>""".read[Xml]
        val second = """<play acts="5" title="Hamlet"><act/></play>""".read[Xml]
        val third = """<play acts="4" title="Hamlet"><act/></play>""".read[Xml]
        val discernible = summon[Xml is Discernible]

        (first == second, discernible.hash(first) == discernible.hash(second), first == third)
      . assert(_ == (true, true, false))

      test(m"The order of an element's attributes can be made significant"):
        import equalities.representationalXmlEquality
        val first = """<play title="Hamlet" acts="5"/>""".read[Xml]

        ( first == """<play acts="5" title="Hamlet"/>""".read[Xml],
          first == """<play title="Hamlet" acts="5"/>""".read[Xml] )
      . assert(_ == (false, true))

    suite(m"Interpolator tests"):
      test(m"Simple interpolator"):
        x"<message>1</message>"
      . assert(_ == "<message>1</message>".read[Xml])

      test(m"Processing instruction"):
        x"<?hal nym sly?>"
      . assert(_ == "<?hal nym sly?>".read[Xml])

      test(m"Serialize content"):
        x"<message>hello world</message>".show
      . assert(_ == "<message>hello world</message>")

      test(m"Serialize document"):
        supervise:
          unsafely("""<?xml  version="1.0"?><message>hello world</message>""".load[Xml].read[Text])
      . assert(_ == """<?xml version="1.0"?><message>hello world</message>""")

    suite(m"`in Xml` decoder shorthand"):
      test(m"`read[T in Xml]` resolves a value directly from text"):
        "<Person><name>Percy</name><age>30</age></Person>".read[Person in Xml]
      . assert(_ == Person("Percy", 30))

      test(m"`read[T in Xml]` works for nested case classes"):
        "<Play><title>Hamlet</title><hero><name>Hamlet</name><age>30</age></hero></Play>"
          . read[Play in Xml]
      . assert(_ == Play("Hamlet", Person("Hamlet", 30)))

      test(m"`read[T in Xml]` drops a leading XML declaration"):
        """<?xml version="1.0"?><Person><name>Percy</name><age>30</age></Person>"""
          . read[Person in Xml]
      . assert(_ == Person("Percy", 30))

    test(m"extract integer"):
      x"""<message>1</message>""".as[Int]
    . assert(_ == 1)

    test(m"fail to extract bad integer"):
      // The explicit `Int is Decodable in Xml` raises `Xml.Error` (not
      // `Number.Error`) so multi-error accrual can register and continue
      // through every bad field of a case class; outside `validate`,
      // `raise` still throws via the ambient `Tactic`.
      capture[Xml.Error](x"""<message>ABC</message>""".as[Int])
      true
    . assert(identity)

    test(m"extract email address"):
      x"""<email>test@example.com</email>""".as[EmailAddress]
    . assert(_ == "test@example.com".as[EmailAddress])

    suite(m"Element parsing"):
      test(m"Empty self-closing element"):
        "<a/>".read[Xml]
      . assert(_ == elem("a"))

      test(m"Empty start/end element"):
        "<a></a>".read[Xml]
      . assert(_ == elem("a"))

      test(m"Element with text"):
        "<a>hello</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("hello")))

      test(m"Nested element"):
        "<a><b/></a>".read[Xml]
      . assert(_ == elem("a", elem("b")))

      test(m"Deeply nested elements"):
        "<a><b><c><d/></c></b></a>".read[Xml]
      . assert(_ == elem("a", elem("b", elem("c", elem("d")))))

      test(m"Mixed content (text and elements)"):
        "<a>text<b/>more</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("text"), elem("b"), Xml.Text("more")))

      test(m"Self-closing element with whitespace before slash"):
        "<a />".read[Xml]
      . assert(_ == elem("a"))

      test(m"Element name is case-sensitive"):
        "<Lear/>".read[Xml]
      . assert(_ == elem("Lear"))

      test(m"Element name with mixed case is preserved"):
        "<KingLear/>".read[Xml]
      . assert(_ == elem("KingLear"))

      test(m"Element name with underscore"):
        "<a_b/>".read[Xml]
      . assert(_ == elem("a_b"))

      test(m"Element name starting with underscore"):
        "<_a/>".read[Xml]
      . assert(_ == elem("_a"))

      test(m"Element name with hyphen"):
        "<a-b/>".read[Xml]
      . assert(_ == elem("a-b"))

      test(m"Element name with period"):
        "<a.b/>".read[Xml]
      . assert(_ == elem("a.b"))

      test(m"Element name with digit (not first)"):
        "<a1/>".read[Xml]
      . assert(_ == elem("a1"))

      test(m"Whitespace between elements is preserved"):
        "<a> <b/> </a>".read[Xml]
      . assert(_ == elem("a", Xml.Text(" "), elem("b"), Xml.Text(" ")))

      test(m"Multiple sibling elements"):
        "<a><b/><c/><d/></a>".read[Xml]
      . assert(_ == elem("a", elem("b"), elem("c"), elem("d")))


    suite(m"Element name validation"):
      test(m"Element name cannot start with digit"):
        capture[Parse.Error]("<1a/>".read[Xml]).issue
      . assert: issue =>
          issue match
            case _: Xml.Issue.InvalidTagStart => true
            case _: Xml.Issue.Unexpected     => true
            case _                           => false

      test(m"Element name cannot start with hyphen"):
        capture[Parse.Error]("<-a/>".read[Xml]).issue
      . assert: issue =>
          issue match
            case _: Xml.Issue.Unexpected => true
            case _                       => false

      test(m"Element name cannot start with period"):
        capture[Parse.Error]("<.a/>".read[Xml]).issue
      . assert: issue =>
          issue match
            case _: Xml.Issue.Unexpected => true
            case _                       => false

    // A name which has been read before is recognized from the words it begins, without its
    // bytes being examined; these are the cases in which that must give what examining them
    // would.
    suite(m"Repeated names"):
      test(m"A name of every length from 1 to 18 is read again and again"):
        var failures = 0
        var length = 1

        while length <= 18 do
          val name = Primitive.substring("rosencrantzguildenstern", 0, length)
          val element = "<"+name+">x</"+name+">"
          val document = "<play>"+element+element+element+element+"</play>"
          if document.read[Xml].show != document then failures += 1
          length += 1

        failures
      . assert(_ == 0)

      test(m"A name which begins or extends one read before is its own name"):
        val document =
          "<play><lear>a</lear><lea>b</lea><lears>c</lears><lear>d</lear><lea>e</lea>"
          + "<lears>f</lears><lear>g</lear></play>"

        document.read[Xml].show
      . assert: shown =>
          shown == "<play><lear>a</lear><lea>b</lea><lears>c</lears><lear>d</lear><lea>e</lea>"
          + "<lears>f</lears><lear>g</lear></play>"

      test(m"A repeated name is ended by whitespace, a slash or a closing bracket"):
        "<play><lear\n>a</lear\t><lear >b</lear ><lear/><lear\r\n/><lear /></play>"
        . read[Xml].show
      . assert(_ == "<play><lear>a</lear><lear>b</lear><lear/><lear/><lear/></play>")

      test(m"A repeated attribute name is ended by an equals sign or by whitespace"):
        """<play><lear act="1"/><lear act ="2"/><lear act="3" acts="5"/></play>""".read[Xml].show
      . assert(_ == """<play><lear act="1"/><lear act="2"/><lear act="3" acts="5"/></play>""")

      test(m"Names which differ only after a point, a hyphen or a colon are distinct"):
        val document =
          "<play><lear/><lear.i/><lear-i/><lear_i/><lear/><lear.i/><lear-i/><lear_i/></play>"

        document.read[Xml].show == document
      . assert(_ == true)

      test(m"A name with an accent is read among repeated names without one"):
        "<play><lear/><léar/><lear/><léar/><lear/><léar>x</léar></play>".read[Xml].show
      . assert(_ == "<play><lear/><léar/><lear/><léar/><lear/><léar>x</léar></play>")

      test(m"A character no name may hold is refused after a repeated name"):
        capture[Parse.Error]("<play><lear/><lear/><lear!/><lear/></play>".read[Xml]).issue
      . assert: issue =>
          issue match
            case _: Xml.Issue.Unexpected => true
            case _                       => false

      test(m"A repeated closing name which does not match its opening one is refused"):
        capture[Parse.Error]("<play><lear>a</lear><lear>b</lea><lear>c</lear></play>".read[Xml])
        . issue
      . assert: issue =>
          issue match
            case _: Xml.Issue.MismatchedTag => true
            case _                          => false

    suite(m"Attribute parsing"):
      test(m"Single attribute with double quotes"):
        """<a x="1"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1")))

      test(m"Single attribute with single quotes"):
        "<a x='1'/>".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1")))

      test(m"Multiple attributes"):
        """<a x="1" y="2"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1", "y" -> "2")))

      test(m"Empty attribute value"):
        """<a x=""/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "")))

      test(m"Whitespace around equals sign"):
        """<a x = "1"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1")))

      test(m"Whitespace before equals sign"):
        """<a x ="1"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1")))

      test(m"Whitespace after equals sign"):
        """<a x= "1"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1")))

      test(m"Attribute name with hyphen"):
        """<a a-b="c"/>""".read[Xml]
      . assert(_ == elem("a", Map("a-b" -> "c")))

      test(m"Attribute name with underscore"):
        """<a a_b="c"/>""".read[Xml]
      . assert(_ == elem("a", Map("a_b" -> "c")))

      test(m"Attribute name with period"):
        """<a a.b="c"/>""".read[Xml]
      . assert(_ == elem("a", Map("a.b" -> "c")))

      test(m"Attribute name with digit"):
        """<a a1="c"/>""".read[Xml]
      . assert(_ == elem("a", Map("a1" -> "c")))

      test(m"Attribute name starting with underscore"):
        """<a _x="c"/>""".read[Xml]
      . assert(_ == elem("a", Map("_x" -> "c")))

      test(m"Duplicate attribute is rejected"):
        capture[Parse.Error]("""<a x="1" x="2"/>""".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.DuplicateAttribute("x") => true
            case _                                  => false

      // A tag's names are checked through a word of bits while they are few, and through a
      // table from the thirty-third: tags on both sides of that, with a name repeated early,
      // in the middle and last.
      test(m"A tag of any number of distinct attributes is read"):
        (1 to 120).count: count =>
          val names = (0 until count).map { index => "n"+index+"=\"\"" }.mkString(" ")
          try ("<a "+names+"/>").read[Xml] yet false catch case error: Parse.Error => true
      . assert(_ == 0)

      test(m"A repeated attribute is rejected wherever it is in a tag of any length"):
        (2 to 120).count: count =>
          List(0, (count - 1)/2, count - 2).exists: repeated =>
            val names =
              (0 until count).map: index =>
                "n"+(if index == count - 1 then repeated else index)+"=\"\""
              . mkString(" ")

            try ("<a "+names+"/>").read[Xml] yet true catch case error: Parse.Error =>
              error.issue match
                case Xml.Issue.DuplicateAttribute(name) => name != ("n"+repeated)
                case _                                  => true
      . assert(_ == 0)

      test(m"Unquoted attribute is rejected"):
        capture[Parse.Error]("<a x=1/>".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.UnquotedAttribute => true
            case _                           => false

      test(m"Attribute value with entity reference"):
        """<a x="&amp;"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "&")))

      test(m"Attribute value with character reference"):
        """<a x="&#65;"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "A")))

      test(m"Attribute value with hex character reference"):
        """<a x="&#x41;"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "A")))

      test(m"Single-quoted attribute may contain double quote"):
        """<a x='one "two" three'/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> """one "two" three""")))

      test(m"Double-quoted attribute may contain single quote"):
        """<a x="one 'two' three"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "one 'two' three")))


    suite(m"Comments"):
      test(m"Simple comment inside element"):
        "<a><!-- hello --></a>".read[Xml]
      . assert(_ == elem("a", Xml.Comment(" hello ")))

      test(m"Empty comment"):
        "<a><!----></a>".read[Xml]
      . assert(_ == elem("a", Xml.Comment("")))

      test(m"Comment with single hyphen"):
        "<a><!-- a-b --></a>".read[Xml]
      . assert(_ == elem("a", Xml.Comment(" a-b ")))

      test(m"Comment containing entity-like text"):
        "<a><!-- &amp; --></a>".read[Xml]
      . assert(_ == elem("a", Xml.Comment(" &amp; ")))

      test(m"Comment containing tag-like text"):
        "<a><!-- <hal/> --></a>".read[Xml]
      . assert(_ == elem("a", Xml.Comment(" <hal/> ")))

      test(m"Comment with double-hyphen is rejected"):
        capture[Parse.Error]("<a><!-- a -- b --></a>".read[Xml])
      . assert(_.issue.isInstanceOf[Xml.Issue.Unexpected])


    suite(m"CDATA sections"):
      test(m"Simple CDATA section"):
        "<a><![CDATA[hello]]></a>".read[Xml]
      . assert(_ == elem("a", Xml.Cdata("hello")))

      test(m"Empty CDATA section"):
        "<a><![CDATA[]]></a>".read[Xml]
      . assert(_ == elem("a", Xml.Cdata("")))

      test(m"CDATA containing tag-like text"):
        "<a><![CDATA[<not a tag>]]></a>".read[Xml]
      . assert(_ == elem("a", Xml.Cdata("<not a tag>")))

      test(m"CDATA containing entity-like text"):
        "<a><![CDATA[&not;]]></a>".read[Xml]
      . assert(_ == elem("a", Xml.Cdata("&not;")))

      test(m"CDATA with single closing bracket"):
        "<a><![CDATA[a]b]]></a>".read[Xml]
      . assert(_ == elem("a", Xml.Cdata("a]b")))


    suite(m"Processing instructions"):
      test(m"Simple processing instruction"):
        "<a><?target data?></a>".read[Xml]
      . assert(_ == elem("a", Xml.ProcessingInstruction("target", "data")))

      test(m"Processing instruction with no data"):
        "<a><?target?></a>".read[Xml]
      . assert(_ == elem("a", Xml.ProcessingInstruction("target", "")))

      test(m"Processing instruction with multi-word data"):
        "<a><?target one two three?></a>".read[Xml]
      . assert(_ == elem("a", Xml.ProcessingInstruction("target", "one two three")))

      test(m"Processing instruction at root level"):
        "<?xml-stylesheet href='style.xsl'?><a/>".read[Xml]
      . assert: result =>
          result == Xml.Fragment(
            Xml.ProcessingInstruction("xml-stylesheet", "href='style.xsl'"),
            elem("a"))

      test(m"Processing instruction target cannot be xml"):
        capture[Parse.Error]("<a><?xml hal?></a>".read[Xml])
      . assert(_.issue.isInstanceOf[Xml.Issue.InvalidTag])

      test(m"A leading XML declaration is dropped from a fragment read"):
        """<?xml version="1.0"?><a/>""".read[Xml]
      . assert(_ == elem("a"))

      test(m"A declaration with encoding and standalone, then a comment, is dropped"):
        """<?xml version="1.0" encoding="UTF-8" standalone="no"?><!--c--><a/>""".read[Xml]
      . assert(_ == Xml.Fragment(Xml.Comment("c"), elem("a")))

      test(m"An XML declaration after the root element is rejected"):
        capture[Parse.Error]("""<a/><?xml version="1.0"?>""".read[Xml])
      . assert(_.issue.isInstanceOf[Xml.Issue.InvalidTag])

      test(m"An XML declaration after a processing instruction is rejected"):
        capture[Parse.Error]("""<?xml-stylesheet href='s'?><?xml version="1.0"?><a/>""".read[Xml])
      . assert(_.issue.isInstanceOf[Xml.Issue.InvalidTag])

      test(m"Processing instruction target cannot be XML"):
        capture[Parse.Error]("<a><?XML hal?></a>".read[Xml])
      . assert(_.issue.isInstanceOf[Xml.Issue.InvalidTag])


    suite(m"Character and entity references"):
      test(m"Built-in entity &amp;"):
        "<a>&amp;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("&")))

      test(m"Built-in entity &lt;"):
        "<a>&lt;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("<")))

      test(m"Built-in entity &gt;"):
        "<a>&gt;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text(">")))

      test(m"Built-in entity &quot;"):
        """<a>&quot;</a>""".read[Xml]
      . assert(_ == elem("a", Xml.Text("\"")))

      test(m"Built-in entity &apos;"):
        "<a>&apos;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("'")))

      test(m"Decimal character reference"):
        "<a>&#65;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("A")))

      test(m"Hex character reference (lowercase)"):
        "<a>&#x41;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("A")))

      test(m"Hex character reference (uppercase X)"):
        "<a>&#X41;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("A")))

      test(m"Mixed text and entities"):
        "<a>hal &amp; nym</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("hal & nym")))

      test(m"Multiple entities in sequence"):
        "<a>&lt;&gt;&amp;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("<>&")))

      test(m"Hex char ref for emoji"):
        "<a>&#x1f600;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("😀")))


    suite(m"Whitespace handling"):
      test(m"Leading whitespace inside element"):
        "<a>  hello</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("  hello")))

      test(m"Trailing whitespace inside element"):
        "<a>hello  </a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("hello  ")))

      test(m"Internal whitespace preserved"):
        "<a>one  two</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("one  two")))

      test(m"Newlines preserved"):
        "<a>one\ntwo</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("one\ntwo")))

      test(m"Tab preserved"):
        "<a>one\ttwo</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("one\ttwo")))


    suite(m"XML declarations"):
      test(m"Simple XML declaration"):
        supervise:
          """<?xml version="1.0"?><a/>""".load[Xml]
      . assert(_ == Document(elem("a"), Xml.Header("1.0", Unset, Unset)))

      test(m"XML declaration with encoding"):
        supervise:
          """<?xml version="1.0" encoding="UTF-8"?><a/>""".load[Xml]
      . assert(_ == Document(elem("a"), Xml.Header("1.0", "UTF-8", Unset)))

      test(m"XML declaration with standalone yes"):
        supervise:
          """<?xml version="1.0" standalone="yes"?><a/>""".load[Xml]
      . assert(_ == Document(elem("a"), Xml.Header("1.0", Unset, true)))

      test(m"XML declaration with standalone no"):
        supervise:
          """<?xml version="1.0" standalone="no"?><a/>""".load[Xml]
      . assert(_ == Document(elem("a"), Xml.Header("1.0", Unset, false)))

      test(m"XML declaration with encoding and standalone"):
        supervise:
          """<?xml version="1.0" encoding="UTF-8" standalone="yes"?><a/>""".load[Xml]
      . assert(_ == Document(elem("a"), Xml.Header("1.0", "UTF-8", true)))

      test(m"XML declaration with single-quoted version"):
        supervise:
          """<?xml version='1.0'?><a/>""".load[Xml]
      . assert(_ == Document(elem("a"), Xml.Header("1.0", Unset, Unset)))


    suite(m"Document errors"):
      test(m"Mismatched closing tag"):
        capture[Parse.Error]("<a></b>".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.MismatchedTag("a", "b") => true
            case _                                   => false

      test(m"Unopened closing tag"):
        capture[Parse.Error]("</a>".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.UnopenedTag("a") => true
            case _                           => false

      test(m"Unclosed element"):
        capture[Parse.Error]("<a>".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.Incomplete("a") => true
            case _                          => false

      test(m"Unclosed nested element"):
        capture[Parse.Error]("<a><b></a>".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.MismatchedTag("b", "a") => true
            case _                                   => false

      test(m"Unknown entity reference"):
        capture[Parse.Error]("<a>&unknown;</a>".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.UnknownEntity("unknown") => true
            case _                                   => false

      test(m"Literal ]]> in text is rejected"):
        capture[Parse.Error]("<a>hal]]>nym</a>".read[Xml])
      . assert(_.issue.isInstanceOf[Xml.Issue.Unexpected])


    suite(m"Position ranges"):
      def focus(input: Text): Text =
        val error = capture[Parse.Error](input.read[Xml])
        val pos = Universal.cast[Xml.Position](error.position)
        val start = pos.offset.or(0)
        val length = pos.length.or(0)
        Primitive.substring(input, start, (start + length).min(input.length))

      test(m"Mismatched closing tag focus contains close-tag name"):
        focus("<a></b>")
      . assert(_.contains("b"))

      test(m"Unopened closing tag focus contains close-tag name"):
        focus("</a>")
      . assert(_.contains("a"))

      test(m"Unknown entity focus contains entity name"):
        focus("<a>&unknown;</a>")
      . assert(_.contains("unknown"))

      test(m"Duplicate attribute focus contains second attribute name"):
        focus("""<a x="1" x="2"/>""")
      . assert(_.contains("x"))

      test(m"Position ranges are non-empty for parse errors"):
        Universal.cast[Xml.Position]:
          capture[Parse.Error]("<a></b>".read[Xml])
          . position
        . length
      . assert(_ != Unset)


    suite(m"Compile-time hole-position errors"):
      test(m"unencodable splice in element body is highlighted at the splice"):
        case class NotEncodable()
        val bad: NotEncodable = NotEncodable()
        demilitarize:
          x"<hal>$bad</hal>"
        . map(_.focus)
      . assert(_ == List("bad"))

      test(m"unrenderable splice in node hole is highlighted at the splice"):
        case class NotShowable()
        val whatever: NotShowable = NotShowable()
        demilitarize:
          x"<hal>$whatever</hal>"
        . map(_.focus)
      . assert(_ == List("whatever"))

    suite(m"Compile-time parse-error sub-positioning"):
      test(m"mismatched close tag in literal lands inside the literal"):
        val errors = demilitarize:
          x"<hal></nym>"
        // Focus should be inside the literal text, NOT cover the whole `x"..."`.
        // The whole literal is 14 chars; a precise focus is shorter.
        errors.map(_.focus.length < 14)
      . assert(_ == List(true))

      test(m"mismatched close tag focus contains close-tag name"):
        demilitarize:
          x"<hal></nym>"
        . map(_.focus)
      . assert(_.head.lay(false)(_.contains("nym")))

      test(m"focus is identity-mapped through literal \\n (interpolators don't decode it)"):
        // In an interpolator, `\n` is passed through verbatim — both source
        // and value have 2 chars for `\n` — so the mapping is the identity.
        demilitarize:
          x"<hal>\n</nym>"
        . map(_.focus)
      . assert(_.head.lay(false)(_.contains("nym")))

      test(m"focus respects literal é in source (single value char)"):
        // A non-ASCII char in source is one char in value too; identity.
        demilitarize:
          x"<hal>é</nym>"
        . map(_.focus)
      . assert(_.head.lay(false)(_.contains("nym")))

      test(m"focus respects \\u#### lexer escape"):
        // The fixture has the literal 6 chars \\u00e9 in source. Whether the
        // subcompiler decodes \\u#### or preserves it raw, the byte-by-byte
        // walker in buildMapping picks the right step.
        demilitarize:
          x"<hal>\u00e9</nym>"
        . map(_.focus)
      . assert(_ == List("nym>"))

      test(m"focus is exact in triple-quoted literal"):
        // Triple-quoted strings don't process escapes, so source ≡ value.
        demilitarize:
          x"""<hal></nym>"""
        . map(_.focus)
      . assert(_.head.lay(false)(_.contains("nym")))

      test(m"focus on bad name is exactly the offending span (with escape)"):
        // After `\n` (1 value char, 2 source chars), the `</nym>` close span
        // should still resolve precisely. Parser reports closeStart at the
        // `n` and length 4 (consumes `>`); we expect the substring `nym>`.
        demilitarize:
          x"<hal>\n</nym>"
        . map(_.focus)
      . assert(_ == List("nym>"))

      test(m"focus respects $$$$ escape in literal"):
        // $$ in source decodes to a single $ in the value (2 source chars,
        // 1 value char). The bad close tag after it should still focus
        // precisely on `nym>`.
        demilitarize:
          x"<hal>$$</nym>"
        . map(_.focus)
      . assert(_ == List("nym>"))

      test(m"focus in a part after a substitution lands on the right part"):
        // The Origins tuple is reversed like Transport; a decode that re-reversed it
        // mapped errors in later parts through the wrong part's source range.
        val greeting = "hello"
        demilitarize:
          x"<hal>$greeting</hal></nym>"
        . map(_.focus)
      . assert(_.head.lay(false)(_.contains("nym")))


    suite(m"Extractor tests"):
      test(m"Extract a text node from an element"):
        val scrutinee: Xml = x"<message>hello</message>"
        scrutinee.absolve match
          case x"<message>$text</message>" => text
      . assert(_ == Xml.Text("hello"))

      test(m"Capture a whole child element"):
        val scrutinee: Xml = x"<a><b>1</b></a>"
        scrutinee.absolve match
          case x"<a>$child</a>" => child
      . assert(_ == x"<b>1</b>")

      test(m"Non-matching tag falls through to the wildcard"):
        val scrutinee: Xml = x"<a>hello</a>"
        scrutinee match
          case x"<b>$text</b>" => true
          case _               => false
      . assert(!_)

      test(m"Zero-hole literal match returns a Boolean result"):
        val scrutinee: Xml = x"<a>hello</a>"
        scrutinee match
          case x"<a>hello</a>" => 1
          case _               => 2
      . assert(_ == 1)

      test(m"Zero-hole literal mismatch falls through"):
        val scrutinee: Xml = x"<a>hello</a>"
        scrutinee match
          case x"<a>goodbye</a>" => 1
          case _                 => 2
      . assert(_ == 2)

      test(m"Capture a child element via a tag hole"):
        val scrutinee: Xml = x"<a><b>1</b></a>"
        scrutinee.absolve match
          case x"<a><$element></a>" => element
      . assert(_ == x"<b>1</b>")

      test(m"Extract an attribute value and a child as a tuple"):
        val scrutinee: Xml = x"""<a id="5"><b>1</b></a>"""
        scrutinee.absolve match
          case x"<a id=$value>$child</a>" => (value, child)
      . assert(_ == ("5", x"<b>1</b>"))

      test(m"A literal attribute does not match an element without it"):
        val scrutinee: Xml = x"<a>hello</a>"
        scrutinee match
          case x"""<a id="5">$child</a>""" => "matched"
          case _                           => "fell through"
      . assert(_ == "fell through")

      test(m"A literal attribute does not match another value of it"):
        val scrutinee: Xml = x"""<a id="6">hello</a>"""
        scrutinee match
          case x"""<a id="5">$child</a>""" => "matched"
          case _                           => "fell through"
      . assert(_ == "fell through")

      test(m"An attribute to extract does not match an element without it"):
        val scrutinee: Xml = x"<a>hello</a>"
        scrutinee match
          case x"<a id=$value>$child</a>" => "matched"
          case _                          => "fell through"
      . assert(_ == "fell through")

      test(m"Extract comment content alongside an attribute"):
        val scrutinee: Xml = x"""<a id="1"><!--note--></a>"""
        scrutinee.absolve match
          case x"<a id=$value><!--$text--></a>" => (value, text)
      . assert(_ == ("1", "note"))

      test(m"Extract CDATA content alongside an attribute"):
        val scrutinee: Xml = x"""<a id="1"><![CDATA[data]]></a>"""
        scrutinee.absolve match
          case x"<a id=$value><![CDATA[$text]]></a>" => (value, text)
      . assert(_ == ("1", "data"))

      test(m"Extract from a nested element"):
        val scrutinee: Xml = x"""<a><b id="9">deep</b></a>"""
        scrutinee.absolve match
          case x"<a><b id=$value>$child</b></a>" => (value, child)
      . assert(_ == ("9", Xml.Text("deep")))

      test(m"A child-count mismatch falls through"):
        val scrutinee: Xml = x"<a><b/><c/></a>"
        scrutinee match
          case x"<a>$only</a>" => true
          case _               => false
      . assert(!_)

      test(m"Match a literal processing instruction"):
        val scrutinee: Xml = x"<a><?hal nym?>hi</a>"
        scrutinee.absolve match
          case x"<a><?hal nym?>$node</a>" => node
      . assert(_ == Xml.Text("hi"))

      test(m"Capture the remaining attributes as a map"):
        val scrutinee: Xml = x"""<a x="1" y="2">t</a>"""
        scrutinee.absolve match
          case x"<a $attrs>$body</a>" => (attrs, body)
      . assert(_ == (Map("x" -> "1", "y" -> "2"), Xml.Text("t")))

      test(m"A literal attribute value that differs falls through"):
        val scrutinee: Xml = x"""<a id="5">x</a>"""
        scrutinee match
          case x"""<a id="6">$body</a>""" => true
          case _                          => false
      . assert(!_)


    suite(m"Compile-time extractor errors"):
      test(m"A single text value cannot be captured on its own"):
        demilitarize:
          (x"""<a id="5">x</a>""": Xml).absolve match
            case x"<a id=$value>x</a>" => value
        . map(_.message)
      . assert(_.exists(_.contains("single text value")))

      test(m"A hole inside comment text is rejected"):
        demilitarize:
          (x"<a/>": Xml).absolve match
            case x"<a><!--pre$middle-->post</a>" => middle
        . map(_.message)
      . assert(_.exists(_.contains("entire comment text")))

      test(m"A hole inside CDATA content is rejected"):
        demilitarize:
          (x"<a/>": Xml).absolve match
            case x"<a><![CDATA[pre$middle]]></a>" => middle
        . map(_.message)
      . assert(_.exists(_.contains("entire CDATA content")))

      test(m"A DOCTYPE pattern is rejected"):
        demilitarize:
          (x"<a/>": Xml) match
            case x"<!DOCTYPE html>" => 1
            case _                  => 2
        . map(_.message)
      . assert(_.exists(_.contains("DOCTYPE")))

      test(m"A hole in processing-instruction position is rejected"):
        demilitarize:
          (x"<a/>": Xml).absolve match
            case x"<a><?$pi?></a>" => pi
      . assert(!_.nil)


    suite(m"Namespaces"):
      test(m"Element with default namespace declaration"):
        """<a xmlns="http://example.com"/>""".read[Xml]
      . assert(_ == elem("a", Map("xmlns" -> "http://example.com")))

      test(m"Element with prefixed namespace declaration"):
        """<a xmlns:p="http://example.com"/>""".read[Xml]
      . assert(_ == elem("a", Map("xmlns:p" -> "http://example.com")))

      test(m"Prefixed element name is an error when the prefix is unbound"):
        capture[Parse.Error]("<p:a/>".read[Xml]).issue.describe
      . assert(_ == Xml.Issue.UnboundPrefix("p").describe)

      test(m"Prefixed attribute name is an error when the prefix is unbound"):
        capture[Parse.Error]("""<a p:b="c"/>""".read[Xml]).issue.describe
      . assert(_ == Xml.Issue.UnboundPrefix("p").describe)

      test(m"Prefixed element name"):
        import namespaceOptions.lenientNamespaces
        "<p:a/>".read[Xml]
      . assert(_ == elem("p:a"))

      test(m"Prefixed element with prefixed close"):
        import namespaceOptions.lenientNamespaces
        "<p:a></p:a>".read[Xml]
      . assert(_ == elem("p:a"))

      test(m"Prefixed attribute name"):
        import namespaceOptions.lenientNamespaces
        """<a p:b="c"/>""".read[Xml]
      . assert(_ == elem("a", Map("p:b" -> "c")))

      test(m"A prefix bound by a Scope given needs no declaration"):
        given Xml.Scope = Xml.Scope("p" -> "http://example.com")
        "<p:a/>".read[Xml]
      . assert(_ == elem("p:a"))

      test(m"A prefix bound by a Scope given resolves in the element's scope"):
        given Xml.Scope = Xml.Scope("p" -> "http://example.com")
        root("<p:a/>".read[Xml]).scope.resolve("p")
      . assert(_ == "http://example.com")

      test(m"A declared prefix resolves in a child's scope"):
        root("""<a xmlns:p="http://example.com"><p:b/></a>""".read[Xml]) match
          case Xml.Element(_, _, Array(child: Xml.Element)) => child.scope.resolve("p")
          case _                                    => Unset
      . assert(_ == "http://example.com")

      test(m"The default namespace is in a child's scope"):
        root("""<a xmlns="http://example.com"><b/></a>""".read[Xml]) match
          case Xml.Element(_, _, Array(child: Xml.Element)) => child.scope.resolve(Unset)
          case _                                    => "none"
      . assert(_ == "http://example.com")

      test(m"An empty declaration undeclares the default namespace"):
        root("""<a xmlns="http://example.com"><b xmlns=""/></a>""".read[Xml]) match
          case Xml.Element(_, _, Array(child: Xml.Element)) => child.scope.resolve(Unset)
          case _                                    => "none"
      . assert(_ == Unset)

      test(m"The reserved xml prefix is bound in every scope"):
        root("<a/>".read[Xml]).scope.resolve("xml")
      . assert(_ == "http://www.w3.org/XML/1998/namespace")

      test(m"The scope takes no part in equality"):
        """<a xmlns:p="http://example.com"><p:b/></a>""".read[Xml]
      . assert(_ == elem("a", Map("xmlns:p" -> "http://example.com"), elem("p:b")))

      test(m"Element with namespace declaration and prefixed attribute"):
        """<a xmlns:p="http://example.com" p:b="c"/>""".read[Xml]
      . assert(_ == elem("a", Map("xmlns:p" -> "http://example.com", "p:b" -> "c")))

      test(m"Nested prefixed elements"):
        """<root xmlns:h="http://example.com"><h:table><h:tr><h:td>cell</h:td></h:tr></h:table></root>"""
        . read[Xml]
      . assert: result =>
          result == elem("root", Map("xmlns:h" -> "http://example.com"),
            elem("h:table",
              elem("h:tr",
                elem("h:td", Xml.Text("cell")))))


    suite(m"DOCTYPE"):
      test(m"Simple DOCTYPE is preserved as a node"):
        """<!DOCTYPE root><root/>""".read[Xml]
      . assert(_ == Xml.Fragment(Xml.Doctype("root"), elem("root")))

      test(m"DOCTYPE roundtrip"):
        Xml.Doctype("root").show
      . assert(_ == "<!DOCTYPE root>")


    suite(m"Roundtrip serialization"):
      test(m"Empty element"):
        "<a/>".read[Xml].show
      . assert(_ == "<a/>")

      test(m"Element with text"):
        "<a>hello</a>".read[Xml].show
      . assert(_ == "<a>hello</a>")

      test(m"Element with attribute"):
        """<a x="1"/>""".read[Xml].show
      . assert(_ == """<a x="1"/>""")

      test(m"Element escapes special characters in text"):
        elem("a", Xml.Text("<&>")).show
      . assert(_ == "<a>&lt;&amp;&gt;</a>")

      test(m"Element escapes special characters in attribute"):
        elem("a", Map("x" -> "\"&'<")).show
      . assert(_ == """<a x="&quot;&amp;'&lt;"/>""")

      test(m"Comment roundtrip"):
        elem("a", Xml.Comment(" hello ")).show
      . assert(_ == "<a><!-- hello --></a>")

      test(m"CDATA roundtrip"):
        elem("a", Xml.Cdata("raw <data>")).show
      . assert(_ == "<a><![CDATA[raw <data>]]></a>")

      test(m"Processing instruction roundtrip"):
        elem("a", Xml.ProcessingInstruction("target", "data")).show
      . assert(_ == "<a><?target data?></a>")

      test(m"Empty PI roundtrip"):
        elem("a", Xml.ProcessingInstruction("target", "")).show
      . assert(_ == "<a><?target?></a>")

      test(m"Header without encoding or standalone roundtrips"):
        Xml.Header("1.0", Unset, Unset).show
      . assert(_ == """<?xml version="1.0"?>""")

      test(m"Header with encoding roundtrips"):
        Xml.Header("1.0", "UTF-8", Unset).show
      . assert(_ == """<?xml version="1.0" encoding="UTF-8"?>""")

      test(m"Header with standalone roundtrips"):
        Xml.Header("1.0", Unset, true).show
      . assert(_ == """<?xml version="1.0" standalone="yes"?>""")

    suite(m"Serializer formatting"):
      test(m"Compact is the default (no indentation, no trailing newline)"):
        elem("a", elem("b"), elem("c")).show
      . assert(_ == "<a><b/><c/></a>")

      test(m"Indented formatting lays out element children one per line"):
        import formatting.indentedXmlFormatting
        elem("a", elem("b"), elem("c")).show
      . assert(_ == "<a>\n  <b/>\n  <c/>\n</a>\n")

      test(m"Indented formatting nests deeper levels"):
        import formatting.indentedXmlFormatting
        elem("a", elem("b", elem("c"))).show
      . assert(_ == "<a>\n  <b>\n    <c/>\n  </b>\n</a>\n")

      test(m"Indented formatting keeps character data inline"):
        import formatting.indentedXmlFormatting
        elem("a", Xml.Text("hello")).show
      . assert(_ == "<a>hello</a>\n")

      test(m"emit indents a document and adds the header and trailing newlines"):
        import formatting.indentedXmlFormatting
        val document = Document[Xml](elem("a", elem("b")), Xml.Header("1.0", Unset, Unset))
        supervise(Xml.emit(document).to[List].join)
      . assert(_ == "<?xml version=\"1.0\"?>\n<a>\n  <b/>\n</a>\n")

    // The fiber form of `emit` is the reference: the push and borrowing forms must write the
    // same document, the byte forms as its UTF-8 encoding.
    suite(m"Streaming serialization"):
      def reference(document: Document[Xml])(using Xml.Formatting): Text =
        supervise(Xml.emit(document).to[List].join)

      def pushed(document: Document[Xml])(using Xml.Formatting): Text =
        val builder = new java.lang.StringBuilder()
        Xml.emit[Text](document, chunk => builder.append(chunk))
        Universal.toString(builder)

      def lent(document: Document[Xml])(using Xml.Formatting): scala.Array[Byte] =
        val out = new java.io.ByteArrayOutputStream()

        Xml.lend(document): region =>
          interval =>
            val extent: Interval = interval
            val raw = unsafely(region.unsafeRaw)
            out.write(raw, extent.start.n0, extent.size)

        out.toByteArray.nn

      def encoded(document: Document[Xml])(using Xml.Formatting): scala.Array[Byte] =
        val out = new java.io.ByteArrayOutputStream()
        Xml.emit[Data](document, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        out.toByteArray.nn

      def utf8(text: Text): scala.Array[Byte] = Primitive.getBytes(text, "UTF-8")

      val soap: Text =
        """<?xml version="1.0" encoding="UTF-8"?><soap:Envelope xmlns:soap="http://""" +
          """www.w3.org/2003/05/soap-envelope" xmlns:ord="urn:orders"><soap:Body>""" +
          """<ord:Item ord:code="A&amp;B" note="&lt;tab&#x9;line&#xA;cr&#xD;&quot;">""" +
          """Cæsar ☃ 😀 &amp; &lt;b&gt; cr&#xD;</ord:Item><!-- a comment --><![CDATA[""" +
          """<raw & text>]]><?target data?></soap:Body></soap:Envelope>"""

      val document = unsafely(soap.load[Xml])

      test(m"the push form of emit writes exactly what the fiber form writes"):
        import formatting.compactXmlFormatting
        pushed(document)
      . assert(_ == reference(document))

      test(m"lend writes the UTF-8 encoding of what the fiber form writes"):
        import formatting.compactXmlFormatting
        java.util.Arrays.equals(lent(document), utf8(reference(document)))
      . assert(identity)

      test(m"emit as UTF-8 bytes writes the encoding of what the fiber form writes"):
        import formatting.compactXmlFormatting
        java.util.Arrays.equals(encoded(document), utf8(reference(document)))
      . assert(identity)

      test(m"lend indents exactly as the fiber form does"):
        import formatting.indentedXmlFormatting
        java.util.Arrays.equals(lent(document), utf8(reference(document)))
      . assert(identity)

      // The item, cut from its envelope, carries a scope binding prefixes that nothing above it
      // declares, so the writer must declare them itself.
      val item: Xml.Element = root(document.root) match
        case Xml.Element(_, _, Array(Xml.Element(_, _, Array(item: Xml.Element, _*)))) => item
        case _                                                            => elem("none")

      val cut = Document[Xml](item, Xml.Header("1.0", Unset, Unset))

      test(m"lend declares the namespaces a subtree cut from a document needs"):
        import formatting.compactXmlFormatting
        String(lent(cut), "UTF-8")
      . assert(_ == reference(cut))

      test(m"a subtree cut from a document declares its namespaces"):
        import formatting.compactXmlFormatting
        reference(cut)
      . assert(_.contains("xmlns:ord=\"urn:orders\""))

      // Longer than a block, and with its text node longer than the writer's scratch, so that
      // surrogate pairs and entities straddle both boundaries.
      test(m"lend writes a document spanning many blocks exactly"):
        import formatting.compactXmlFormatting
        val text = "a😀&<é"*40000
        val large = Document[Xml](elem("big", Xml.Text(text)), Xml.Header("1.0", Unset, Unset))
        java.util.Arrays.equals(lent(large), utf8(reference(large)))
      . assert(identity)


    suite(m"Documents with prologs"):
      test(m"Document with comment in prolog"):
        supervise:
          """<?xml version="1.0"?><!--prolog comment--><a/>""".load[Xml]
      . assert: doc =>
          doc == Document(
            Xml.Fragment(Xml.Comment("prolog comment"), elem("a")),
            Xml.Header("1.0", Unset, Unset))

      test(m"Document with PI in prolog"):
        supervise:
          """<?xml version="1.0"?><?stylesheet href="x"?><a/>""".load[Xml]
      . assert: doc =>
          doc == Document(
            Xml.Fragment(Xml.ProcessingInstruction("stylesheet", """href="x""""), elem("a")),
            Xml.Header("1.0", Unset, Unset))

      test(m"Document with whitespace in prolog"):
        supervise:
          t"""<?xml version="1.0"?>\n<a/>""".load[Xml]
      . assert: doc =>
          doc == Document(elem("a"), Xml.Header("1.0", Unset, Unset))


    suite(m"Headerless documents"):
      test(m"Single root element without XML declaration"):
        supervise:
          "<a/>".load[Xml]
      . assert(_ == Document(elem("a"), Xml.header))

      test(m"Root element with content but no XML declaration"):
        supervise:
          "<a>hello</a>".load[Xml]
      . assert(_ == Document(elem("a", Xml.Text("hello")), Xml.header))

      test(m"Nested elements without XML declaration"):
        supervise:
          "<a><b/></a>".load[Xml]
      . assert(_ == Document(elem("a", elem("b")), Xml.header))

      test(m"Headerless document with prolog comment"):
        supervise:
          "<!--prolog comment--><a/>".load[Xml]
      . assert: doc =>
          doc == Document(
            Xml.Fragment(Xml.Comment("prolog comment"), elem("a")),
            Xml.header)

      test(m"Headerless document with prolog PI"):
        supervise:
          """<?stylesheet href="x"?><a/>""".load[Xml]
      . assert: doc =>
          doc == Document(
            Xml.Fragment(Xml.ProcessingInstruction("stylesheet", """href="x""""), elem("a")),
            Xml.header)

      test(m"Headerless document with DOCTYPE"):
        supervise:
          "<!DOCTYPE a><a/>".load[Xml]
      . assert: doc =>
          doc == Document(
            Xml.Fragment(Xml.Doctype("a"), elem("a")),
            Xml.header)

      test(m"Lone XML declaration is rejected"):
        supervise:
          capture[Parse.Error]("""<?xml version="1.0"?>""".load[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.BadDocument => true
            case _                     => false


    suite(m"Additional element tests"):
      test(m"Element with multiple attributes preserves order"):
        """<a x="1" y="2" z="3"/>""".read[Xml].absolve match
          case Xml.Element(_, attributes, _) => attributes.to[List].map(_(0))
      . assert(_ == List("x", "y", "z"))

      test(m"Tab and newline allowed in attribute value (normalized)"):
        """<a x="line one"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "line one")))

      test(m"Empty element with attribute"):
        """<a x="1"></a>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1")))

      test(m"Multiple comments inside element"):
        "<a><!--c1--><!--c2--></a>".read[Xml]
      . assert(_ == elem("a", Xml.Comment("c1"), Xml.Comment("c2")))

      test(m"Comment inside nested element"):
        "<a><b><!--c--></b></a>".read[Xml]
      . assert(_ == elem("a", elem("b", Xml.Comment("c"))))


    suite(m"Additional attribute tests"):
      test(m"Multiple attributes with mixed quoting"):
        """<a x='1' y="2"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "1", "y" -> "2")))

      test(m"Attribute value with multiple entities"):
        """<a x="&lt;&amp;&gt;"/>""".read[Xml]
      . assert(_ == elem("a", Map("x" -> "<&>")))

      test(m"Attribute value containing literal < is rejected"):
        capture[Parse.Error]("""<a x="<"/>""".read[Xml])
      . assert(_.issue.isInstanceOf[Xml.Issue.Unexpected])


    suite(m"Additional CDATA tests"):
      test(m"Multiple CDATA sections"):
        "<a><![CDATA[one]]><![CDATA[two]]></a>".read[Xml]
      . assert(_ == elem("a", Xml.Cdata("one"), Xml.Cdata("two")))

      test(m"CDATA next to text"):
        "<a>before<![CDATA[mid]]>after</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("before"), Xml.Cdata("mid"), Xml.Text("after")))


    suite(m"Additional entity tests"):
      test(m"Decimal char ref for newline"):
        "<a>&#10;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("\n")))

      test(m"Hex char ref for tab"):
        "<a>&#x9;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("\t")))

      test(m"Entity at start of text"):
        "<a>&amp;rest</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("&rest")))

      test(m"Entity at end of text"):
        "<a>start&amp;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("start&")))

      test(m"Only an entity in text"):
        "<a>&amp;</a>".read[Xml]
      . assert(_ == elem("a", Xml.Text("&")))

      test(m"Entity in nested element"):
        "<a><b>&lt;</b></a>".read[Xml]
      . assert(_ == elem("a", elem("b", Xml.Text("<"))))


    suite(m"Additional namespace tests"):
      test(m"Multiple namespace declarations on one element"):
        """<a xmlns:p="uri-p" xmlns:q="uri-q"/>""".read[Xml]
      . assert(_ == elem("a", Map("xmlns:p" -> "uri-p", "xmlns:q" -> "uri-q")))

      test(m"Default and prefixed namespace together"):
        """<a xmlns="uri-default" xmlns:p="uri-p"/>""".read[Xml]
      . assert(_ == elem("a", Map("xmlns" -> "uri-default", "xmlns:p" -> "uri-p")))

      test(m"xml:lang attribute is preserved"):
        """<a xml:lang="en"/>""".read[Xml]
      . assert(_ == elem("a", Map("xml:lang" -> "en")))

      test(m"xml:space attribute is preserved"):
        """<a xml:space="preserve"/>""".read[Xml]
      . assert(_ == elem("a", Map("xml:space" -> "preserve")))

      test(m"Element with prefixed name preserves case"):
        import namespaceOptions.lenientNamespaces
        "<P:Tag/>".read[Xml]
      . assert(_ == elem("P:Tag"))

      test(m"Mismatched prefixed close tag"):
        import namespaceOptions.lenientNamespaces
        capture[Parse.Error]("<p:a></q:a>".read[Xml]).issue
      . assert: issue =>
          issue match
            case Xml.Issue.MismatchedTag("p:a", "q:a") => true
            case _                                       => false


    suite(m"Additional DOCTYPE tests"):
      test(m"DOCTYPE with system identifier"):
        """<!DOCTYPE root SYSTEM "url"><root/>""".read[Xml]
      . assert(_ == Xml.Fragment(Xml.Doctype("""root SYSTEM "url""""), elem("root")))

      test(m"DOCTYPE before XML declaration not present"):
        supervise:
          """<?xml version="1.0"?><!DOCTYPE root><root/>""".load[Xml]
      . assert: doc =>
          doc == Document(
            Xml.Fragment(Xml.Doctype("root"), elem("root")),
            Xml.Header("1.0", Unset, Unset))


    suite(m"Byte input"):
      def utf8(text: Text): Data = Array.unsafeFrozen(Primitive.getBytes(text, "UTF-8"))

      // The bytes as two chunks, cut at `at` — inside a multi-byte sequence, for the
      // refill-boundary tests.
      def split(bytes: Data, at: Int): Chain[Data] =
        val raw = Universal.cast[scala.Array[Byte]](bytes)
        Chain
          ( Array.unsafeFrozen(java.util.Arrays.copyOfRange(raw, 0, at).nn),
            Array.unsafeFrozen(java.util.Arrays.copyOfRange(raw, at, raw.length).nn) )

      test(m"ASCII bytes parse as the text does"):
        root(utf8("""<a x="1">hello<b/></a>""").read[Xml])
      . assert(_ == root("""<a x="1">hello<b/></a>""".read[Xml]))

      test(m"Non-ASCII character data is decoded"):
        root(utf8("<a>héllo wörld</a>").read[Xml])
      . assert(_ == elem("a", Xml.Text("héllo wörld")))

      test(m"Astral character data becomes a surrogate pair"):
        root(utf8("<a>😀</a>").read[Xml])
      . assert(_ == elem("a", Xml.Text("😀")))

      test(m"Non-ASCII element and attribute names"):
        root(utf8("""<résumé lang="fr" ñ="1"/>""").read[Xml])
      . assert(_ == elem("résumé", Map("lang" -> "fr", "ñ" -> "1")))

      test(m"Astral letter in a name"):
        root(utf8("<a𝔸/>").read[Xml])
      . assert(_ == elem("a𝔸"))

      test(m"Non-ASCII attribute values"):
        root(utf8("""<a x="ça va"/>""").read[Xml])
      . assert(_ == elem("a", Map("x" -> "ça va")))

      test(m"Entities among non-ASCII text"):
        root(utf8("<a>é&amp;ü&#233;</a>").read[Xml])
      . assert(_ == elem("a", Xml.Text("é&üé")))

      test(m"Non-ASCII comment, CDATA and processing instruction"):
        root(utf8("<a><!-- café --><![CDATA[naïve]]><?pi über?></a>").read[Xml])
      . assert(_ == elem("a", Xml.Comment(" café "), Xml.Cdata("naïve"), Xml.ProcessingInstruction("pi", "über")))

      test(m"Malformed UTF-8 in text is a parse error"):
        val bytes: Data =
          Array[Byte]('<', 'a', '>', 0xc3.toByte, '(', '<', '/', 'a', '>')

        capture[Parse.Error](bytes.read[Xml]).issue.describe
      . assert(_ == Xml.Issue.BadEncoding.describe)

      test(m"An overlong encoding is a parse error"):
        val bytes: Data =
          Array.unsafeFrozen
            ( scala.Array[Byte]('<', 'a', '>', 0xc0.toByte, 0xaf.toByte, '<', '/', 'a', '>') )

        capture[Parse.Error](bytes.read[Xml]).issue.describe
      . assert(_ == Xml.Issue.BadEncoding.describe)

      test(m"A multi-byte sequence split across chunks in a name"):
        root(split(utf8("<résumé>x</résumé>"), 3).read[Xml])
      . assert(_ == elem("résumé", Xml.Text("x")))

      test(m"A multi-byte sequence split across chunks in text"):
        root(split(utf8("<a>é😀</a>"), 4).read[Xml])
      . assert(_ == elem("a", Xml.Text("é😀")))

      test(m"An astral sequence split across chunks in text"):
        root(split(utf8("<a>é😀</a>"), 7).read[Xml])
      . assert(_ == elem("a", Xml.Text("é😀")))

      test(m"Text-source error offsets are char offsets"):
        val input = "<a>é😀</b>"
        val error = capture[Parse.Error](input.read[Xml])
        val pos = Universal.cast[Xml.Position](error.position)
        val start = pos.offset.or(0)
        Primitive.substring(input, start, (start + pos.length.or(0)).min(input.length))
      . assert(_.contains("b"))

      test(m"Byte-source error offsets are byte offsets"):
        val error = capture[Parse.Error](utf8("<a>é😀</b>").read[Xml])
        Universal.cast[Xml.Position](error.position).offset
      . assert(_ == 11)

    suite(m"Document load tests"):
      test(m"Document with single root element"):
        supervise:
          """<?xml version="1.0"?><root>content</root>""".load[Xml]
      . assert: doc =>
          doc == Document(
            elem("root", Xml.Text("content")),
            Xml.Header("1.0", Unset, Unset))

      test(m"Document with nested root"):
        supervise:
          """<?xml version="1.0"?><root><child/></root>""".load[Xml]
      . assert: doc =>
          doc == Document(
            elem("root", elem("child")),
            Xml.Header("1.0", Unset, Unset))

      // The byte routes of `load`: a byte source feeds the byte parser directly, with no
      // `Charset` in scope; a text source with a `Codepage` in scope streams as bytes too.
      def bytesOf(text: Text): Data = Array.unsafeFrozen(Primitive.getBytes(text, "UTF-8"))

      test(m"Bytes load as a document"):
        bytesOf("""<?xml version="1.0"?><root>é</root>""").load[Xml]
      . assert(_ == Document(elem("root", Xml.Text("é")), Xml.Header("1.0", Unset, Unset)))

      test(m"Chunked bytes load as a document"):
        val chunks: Chain[Data] =
          Chain(bytesOf("""<?xml version="1.0"?><ro"""), bytesOf("""ot>é</root>"""))

        chunks.load[Xml]
      . assert(_ == Document(elem("root", Xml.Text("é")), Xml.Header("1.0", Unset, Unset)))

      test(m"Text loads as bytes when a codepage is in scope"):
        import codepages.utf8Codepage
        """<?xml version="1.0"?><root>é</root>""".load[Xml]
      . assert(_ == Document(elem("root", Xml.Text("é")), Xml.Header("1.0", Unset, Unset)))

      test(m"Bytes load a header-less document"):
        bytesOf("<root/>").load[Xml]
      . assert(_ == Document(elem("root"), Xml.header))

    suite(m"xp\"...\" interpolator"):
      test(m"an absolute path with ordinals parses"):
        xp"/root[1]/child[2]".encode
      . assert(_ == "/root[1]/child[2]")

      test(m"an attribute step parses"):
        xp"/root[1]/@id".encode
      . assert(_ == "/root[1]/@id")

      test(m"a step without an ordinal keeps its abbreviated form"):
        xp"/root/child".encode
      . assert(_ == "/root/child")

      test(m"the root path parses"):
        xp"/".encode
      . assert(_ == "/")

      test(m"a relative path parses"):
        xp"root/child".encode
      . assert(_ == "root/child")

      test(m"a descendant-or-self step parses"):
        xp"/root//child".encode
      . assert(_ == "/root//child")

      test(m"an attribute predicate parses"):
        xp"//*[@data-test='submit']".encode
      . assert(_ == "//*[@data-test='submit']")

      test(m"a text predicate parses"):
        xp"//button[text()='Submit']".encode
      . assert(_ == "//button[text()='Submit']")

      test(m"a Text insertion becomes a string literal"):
        val id = "target"
        xp"//div[@id=$id]".encode
      . assert(_ == "//div[@id='target']")

      test(m"an Int insertion becomes a number"):
        val n = 3
        xp"//li[position()=$n]".encode
      . assert(_ == "//li[position()=3]")

      test(m"an XPath insertion splices its expression in parentheses"):
        val base = xp"/html/body"
        xp"$base//div".encode
      . assert(_ == "(/html/body)//div")

      test(m"an insertion containing both quote kinds renders via concat"):
        val value = "it's a \"test\""
        xp"//a[@title=$value]".encode
      . assert(_ == """//a[@title=concat('it',"'",'s a "test"')]""")

      test(m"an insertion of an unsupported type is rejected"):
        demilitarize:
          val flag = true
          xp"//div[@id=$flag]"
      . assert(!_.nil)

      test(m"an insertion cannot appear as an axis name"):
        demilitarize:
          val axis = "child"
          xp"//$axis::div"
      . assert(!_.nil)

      test(m"an unclosed predicate is rejected"):
        demilitarize:
          xp"/root["
        . map(value => !Primitive.isEmpty(value.focus))
      . assert(_ == List(true))

      test(m"an unknown axis is rejected at its first character"):
        demilitarize:
          xp"/hal::nym"
        . map(_.focus)
      . assert(_ == List("h"))

    suite(m"XPath combinators"):
      test(m"an absolute path builds with /"):
        (XPath / "html" / "body").encode
      . assert(_ == "/html/body")

      test(m"deep builds a descendant-or-self step"):
        XPath.deep("div").encode
      . assert(_ == "//div")

      test(m"where adds a contains predicate over an attribute"):
        XPath.deep("div").where(XPath.attribute("class").contains("button")).encode
      . assert(_ == "//div[contains(@class,'button')]")

      test(m"predicates compose with and"):
        XPath.deep("div")
        . where(XPath.attribute("class").contains("button") and XPath.textual === "Submit")
        . encode
      . assert(_ == "//div[contains(@class,'button') and text()='Submit']")

      test(m"an ordinal predicate applies to the last step"):
        (XPath / "ul" / "li")(2).encode
      . assert(_ == "/ul/li[2]")

      test(m"position and last compose"):
        (XPath / "li").where(XPath.position === XPath.last).encode
      . assert(_ == "/li[position()=last()]")

      test(m"a parent step re-sugars to double-dot"):
        XPath.deep("span").on(XPath.Axis.Parent, XPath.NodeTest.Node).encode
      . assert(_ == "//span/..")

      test(m"an attribute-presence predicate encodes bare"):
        XPath.deep("a").where(XPath.attribute("href")).encode
      . assert(_ == "//a[@href]")

      test(m"a variable comparison encodes with a dollar"):
        XPath.relative("item").where(XPath.attribute("id") === XPath.variable("target"))
        . encode
      . assert(_ == "item[@id=$target]")

      test(m"a combinator path round-trips through the parser"):
        val path = XPath.deep("button").where(XPath.textual === "Submit")
        unsafely(path.encode.as[XPath])
      . assert(_ == XPath.deep("button").where(XPath.textual === "Submit"))

    suite(m"HTTP content-type integration"):
      import codepages.utf8Codepage

      test(m"serialises with an application/xml media type"):
        x"<doc/>".generic(0)
      . assert(_.starts("application/xml"))

      test(m"request body parses back via Instantiable"):
        val instantiable = summon[Xml is Instantiable across HttpRequests from Text]
        instantiable("<doc><a>1</a></doc>").show
      . assert(_ == "<doc><a>1</a></doc>".read[Xml].show)

    suite(m"Dynamic access"):
      test(m"Dynamic dereference selects a child element's text"):
        import dynamicAccess.dynamicXml
        "<root><hal>nym</hal></root>".read[Xml].hal().as[Text]
      . assert(_ == "nym")

      test(m"Chained dynamic dereference navigates nested elements"):
        import dynamicAccess.dynamicXml
        "<a><b><c>42</c></b></a>".read[Xml].b().c().as[Int]
      . assert(_ == 42)

      test(m"Dynamic dereference flattens non-unique tags into a Fragment"):
        import dynamicAccess.dynamicXml
        "<r><x>1</x><x>2</x></r>".read[Xml].x.nodes.length
      . assert(_ == 2)

      test(m"Empty-parens dereference is the same as `(Prim)`"):
        import dynamicAccess.dynamicXml
        val xml = "<r><x>1</x><x>2</x></r>".read[Xml]
        xml.x() == xml.x(Prim)
      . assert(_ == true)

      test(m"An ordinal selects the nth matching element"):
        import dynamicAccess.dynamicXml
        "<r><x>1</x><x>2</x></r>".read[Xml].x(Sec).as[Int]
      . assert(_ == 2)

      test(m"Dynamic dereference flattens across multiple parents"):
        import dynamicAccess.dynamicXml
        "<r><a><b>1</b><b>2</b></a><a><b>3</b></a></r>".read[Xml].a.b.nodes.length
      . assert(_ == 3)

      test(m"A missing tag yields an empty Fragment"):
        import dynamicAccess.dynamicXml
        "<r><x>1</x></r>".read[Xml].nope.nodes.isEmpty
      . assert(_ == true)

      test(m"An out-of-range ordinal yields an empty Fragment"):
        import dynamicAccess.dynamicXml
        "<r><x>1</x></r>".read[Xml].x(Sec).nodes.isEmpty
      . assert(_ == true)

      test(m"Dynamic access does not compile without the enabler import"):
        demilitarize:
          "<r><x>1</x></r>".read[Xml].x()
        . nil
      . assert(_ == false)

    suite(m"Reading from a stream as it arrives"):
      // A stream of `size`-byte (or `size`-char) chunks, so the readers' `accept` is the path
      // taken and every token straddles a chunk boundary somewhere.
      def dribble(text: Text, size: Int): Stream[Data] over Credit =
        val bytes: Data = codepages.utf8Codepage.encoded(text)

        Iterator.range(0, bytes.length, size)
        . map: start =>
            bytes.segment(start.z till (start + size).min(bytes.length).z)
        . stream

      def dribbleText(text: Text, size: Int): Stream[Text] over Credit =
        Iterator(text.slices(size)*).stream

      val bibliography = Bibliography("Cæsar & Co", Book("Sonnets", "978-0"))
      val rendered = bibliography.in[Xml].show

      test(m"a tree parses from a one-byte-chunk stream"):
        summon[Xml is Aggregable by Data].accept(dribble(rendered, 1)).show
      . assert(_ == rendered.read[Xml].show)

      test(m"a tree parses from a one-char-chunk text stream"):
        summon[Xml is Aggregable by Text].accept(dribbleText(rendered, 1)).show
      . assert(_ == rendered.read[Xml].show)

      test(m"a value decodes from a one-byte-chunk stream"):
        summon[(Bibliography in Xml) is Aggregable by Data].accept(dribble(rendered, 1))
      . assert(_ == bibliography)

      test(m"a value decodes from a one-char-chunk text stream"):
        summon[(Bibliography in Xml) is Aggregable by Text].accept(dribbleText(rendered, 1))
      . assert(_ == bibliography)

    suite(m"Optics without permission"):
      def speech: Xml = "<speech><line>Words</line></speech>".read[Xml]

      test(m"a lens on XML with no permission names the import which grants it"):
        demilitarize(speech.lens(_.line = x"<line>Words, words</line>")).map(_.message)
      . assert(_.exists(_.contains("import dynamicAccess.dynamicXml")))

      test(m"a lens updates an XML literal, whose type is narrower than Xml"):
        import dynamicAccess.dynamicXml
        val literal = x"<speech><line>Words</line></speech>"
        literal.lens(_.line = x"<line>Words, words</line>").show
      . assert(_ == "<speech><line>Words, words</line></speech>")

      test(m"a lens updates every child of an XML literal"):
        val literal = x"<speech><line>Words</line><line>More</line></speech>"
        literal.lens(_(Each) = x"<line>-</line>").show
      . assert(_ == "<speech><line>-</line><line>-</line></speech>")

      test(m"a lens on an XML literal gives a value of the literal's type"):
        val literal = x"<speech><line>Words</line></speech>"
        demilitarize:
          val updated: Int = literal.lens(_.line = x"<line>Words, words</line>")
        . map(_.message)
      . assert(_.exists(_.contains("Found")))

    suite(m"Optics"):
      import dynamicAccess.dynamicXml
      def doc: Xml = "<doc><x>1</x><x>2</x><x>3</x></doc>".read[Xml]

      test(m"lens replaces the first matching child element"):
        doc.lens(_.x = x"<x>9</x>").show
      . assert(_ == "<doc><x>9</x><x>2</x><x>3</x></doc>")

      test(m"lens appends when no matching child exists"):
        doc.lens(_.y = x"<y>5</y>").show
      . assert(_ == "<doc><x>1</x><x>2</x><x>3</x><y>5</y></doc>")

      test(m"lens navigates and updates a nested element"):
        "<doc><item><name>a</name></item></doc>".read[Xml]
         .lens(_.item.name = x"<name>b</name>").show
      . assert(_ == "<doc><item><name>b</name></item></doc>")

      test(m"ordinal optic replaces the n-th child element"):
        doc.lens(_(Sec) = x"<x>9</x>").show
      . assert(_ == "<doc><x>1</x><x>9</x><x>3</x></doc>")

      test(m"each optic replaces every child element"):
        doc.lens(_(Each) = x"<x>0</x>").show
      . assert(_ == "<doc><x>0</x><x>0</x><x>0</x></doc>")

      test(m"an out-of-range ordinal is a no-op"):
        doc.lens(_(Sen) = x"<x>9</x>").show
      . assert(_ == "<doc><x>1</x><x>2</x><x>3</x></doc>")

      // No import is needed: `Xml.xmlConversion`, in the companion, is what panopticon's
      // `Coercible` finds for an `Encodable in Xml` value (#1384).
      test(m"a bare encodable case class is coerced in a lens assignment"):
        "<doc><Person><name>x</name><age>1</age></Person></doc>".read[Xml]
         .lens(_.Person = Person("Percy", 30)).show
      . assert(_ == "<doc><Person><name>Percy</name><age>30</age></Person></doc>")

      test(m"a bare encodable leaf is coerced through an each optic"):
        doc.lens(_(Each) = 0).show
      . assert(_ == "<doc>000</doc>")

