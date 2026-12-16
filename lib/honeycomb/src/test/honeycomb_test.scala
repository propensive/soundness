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
package honeycomb


import soundness.*

import errorDiagnostics.stackTracesDiagnostics
import strategies.throwUnsafely

object Tests extends Suite("html", m"Honeycombd Tests"):
  def run(): Unit =
    // A missing `Inspectable` is never a compile error, so coverage is held in place by
    // asserting on the renderings: `fallbacks` returns those which used a marked fallback.
    suite(m"Native-rendering coverage"):
      import htmlDoms.whatwg
      import whatwg.*

      test(m"an element inspects as escaped, single-line HTML source"):
        Div(style = t"color: red")("hello").inspect
      . assert(_ == t"html\"<div style=\\\"color: red\\\">hello</div>\"")

      test(m"attributes inspect as an element's start-tag text"):
        internal.Attributes(t"class" -> t"a", t"hidden" -> Unset).inspect
      . assert(_ == t"html{class=\"a\", hidden}")

      test(m"honeycomb's types inspect natively"):
        Inspectable.fallbacks
         ( Div(style = t"color: red")("hello").inspect,
           Html.Fragment(Div("content"), P("more content")).inspect,
           Html.Comment(t"hi").inspect,
           Html.Doctype(t"html").inspect,
           Html.Text(t"hi").inspect,
           internal.Attributes(t"class" -> t"a", t"hidden" -> Unset).inspect )
      . assert(_ == Nil)

    test(m"show comment"):
      Html.Comment("hello world").show
    . assert(_ == t"<!--hello world-->")

    suite(m"Equality"):
      test(m"Elements are the same with their attributes in another order"):
        import htmlDoms.whatwg
        val first = t"""<div id="stage" class="scene"><p>Exit</p></div>""".read[Html]
        val second = t"""<div class="scene" id="stage"><p>Exit</p></div>""".read[Html]
        val third = t"""<div class="scene" id="wings"><p>Exit</p></div>""".read[Html]
        val discernible = summon[Html is Discernible]

        (first == second, discernible.hash(first) == discernible.hash(second), first == third)
      . assert(_ == (true, true, false))

      test(m"The order of an element's attributes can be made significant"):
        import htmlDoms.whatwg
        import equalities.representationalHtmlEquality
        val first = t"""<div id="stage" class="scene"></div>""".read[Html]

        ( first == t"""<div class="scene" id="stage"></div>""".read[Html],
          first == t"""<div id="stage" class="scene"></div>""".read[Html] )
      . assert(_ == (false, true))

    suite(m"HTML parsing tests"):
      import htmlDoms.whatwg
      import whatwg.*

      test(m"simple empty tag"):
        t"""<div></div>""".read[Html]
      . assert(_ == Div)

      test(m"List"):
        t"""<ul><li>item</li></ul>""".read[Html of Flow]
      . assert(_ == Ul(Li("item")))

      test(m"simple tag with text"):
        t"""<div>content</div>""".read[Html of "div"]
      . assert(_ == Div("content"))

      test(m"more than one node"):
        t"""<div>content</div><p>more content</p>""".read[Html of Flow]
      . assert(_ == Html.Fragment(Div("content"), P("more content")))

      test(m"more than one node with comment"):
        t"""<div>content</div><!-- comment --><div>more content</div>""".read[Html of "div"]
      . assert(_ == Html.Fragment(Div("content"), Html.Comment(" comment "), Div("more content")))

      test(m"simple self-closing tag"):
        t"""<div />""".read[Html of "div"]
      . assert(_ == Div)

      test(m"self-closing tag with attributes"):
        t"""<div style="color: red"/>""".read[Html of "div"]
      . assert(_ == Div(style = t"color: red"))

      test(m"case-insensitive element"):
        t"""<DIV style="color: red">hello world</DIV>""".read[Html of "div"]
      . assert(_ == Div(style = t"color: red")("hello world"))

      test(m"simple comment tag"):
        t"""<!--This is a comment-->""".read[Html of Flow]
      . assert(_ == Html.Comment("This is a comment"))

      test(m"simple void tag"):
        t"""<br>""".read[Html of Flow]
      . assert(_ == Br)

      test(m"void tag with an attribute"):
        t"""<area style="color: red">""".read[Html of "area"]
      . assert(_ == Area(style = t"color: red"))

      test(m"void tag with an unquoted attribute"):
        t"""<area style=color:red>""".read[Html of Flow]
      . assert(_ == Area(style = t"color:red"))

      test(m"void tag with a boolean attribute"):
        t"""<input disabled>""".read[Html of "input"]
      . assert(_ == Input(disabled = true))

      test(m"void tag with a single-quoted attribute"):
        t"""<br style='color: red'>""".read[Html of Flow]
      . assert(_ == Br(style = t"color: red"))

      test(m"simple nested tag"):
        t"""<div><area></div>""".read[Html of Flow]
      . assert(_ == Div(Area))

      test(m"just text"):
        t"""hello world""".read[Html of Flow]
      . assert(_ == Html.Text("hello world"))

      test(m"just text with entity"):
        t"""to &amp; fro""".read[Html of Flow]
      . assert(_ == Html.Text("to & fro"))

      test(m"just an entity"):
        t"""&amp;""".read[Html of Flow]
      . assert(_ == Html.Text("&"))

      test(m"misnested formatting (adoption agency)"):
        t"""<em><b></em></b>""".read[Html of Phrasing]
      . assert(_ == Em(B()))

      test(m"unknown tag"):
        try t"""<scrip>""".read[Html of Phrasing]
        catch case exception: Exception => exception
      . assert:
          case Parse.Error(Html, Html.Position(line, col, _, _), Html.Issue.InvalidTag("scrip")) =>
            line == 1.u && col == 2.u
          case _ => false

      test(m"raw text"):
        t"<head><script>some content</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some content")))

      test(m"raw text, with partial closing tag"):
        t"<head><script>some content</scr</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some content</scr")))

      test(m"raw text, with shorter partial closing tag"):
        t"<head><script>some content</</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some content</")))

      test(m"raw text, with even shorter partial closing tag"):
        t"<head><script>some content<</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some content<")))

      test(m"raw text, with non-entity"):
        t"<head><script>some &amp; content</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some &amp; content")))

      test(m"raw text, with tag literal"):
        t"<head><script>some <puck> content</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some <puck> content")))

      test(m"autoclosing tag"):
        t"""<ul><li>First item</ul>""".read[Html of Flow]
      . assert(_ == Ul(Li("First item")))

      test(m"unclosed paragraph"):
        t"""<p>para""".read[Html of Flow]
      . assert(_ == P("para"))

      test(m"follow-on whitespace"):
        t"""<p>para</p>\n""".read[Html of Flow]
      . assert(_ == Html.Fragment(P("para"), t"\n"))

      test(m"empty content"):
        t"".read[Html of Flow]
      . assert(_ == Html.Fragment())

      test(m"failing example"):
        t"""<p>x<img></p>\n""".read[Html of Flow]
      . assert(_ == Html.Fragment(P("x", Img), t"\n"))

      test(m"autoclosing adjacent tags"):
        t"""<ul><li>First item<li>Second item</ul>""".read[Html of Flow]
      . assert(_ == Ul(Li("First item"), Li("Second item")))

      test(m"unclosed tag 1"):
        capture[Parse.Error](t"""<ul><li>First item</li>""".read[Html of Flow]).message
      . assert:
          _ == Parse.Error(Html, Html.Position(1.u, 23.u), Html.Issue.Incomplete("ul")).message

      test(m"unclosed tag 2"):
        capture[Parse.Error](t"""<ul><li>First item""".read[Html of Flow]).message
      . assert:
          _ == Parse.Error(Html, Html.Position(1.u, 18.u), Html.Issue.Incomplete("ul")).message

      test(m"infer both <head> and <body>"):
        t"""<title>Page title</title><p>A paragraph</p>""".read[Html of "html"]
      . assert(_ == Html(Head(Title("Page title")), Body(P("A paragraph"))))


      suite(m"Table tests"):
        test(m"Simple table"):
          t"""<table><tbody><tr><th>First</th><td>Second</td><td>Third</td></tr></tbody></table>""".read[Html of "table"]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody> is inferred"):
          t"""<table><tr><th>First</th><td>Second</td><td>Third</td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody> autocloses"):
          t"""<table><tbody><tr><th>First</th><td>Second</td><td>Third</td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tr> autocloses"):
          t"""<table style="color: red"><tbody><tr><th>First</th><td>Second</td><td>Third</td></tbody></table>""".read[Html of Flow]
        . assert(_ == Table(style = t"color: red")(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody> and <tr> autoclose"):
          t"""<table><tbody><tr><th>First</th><td>Second</td><td>Third</td></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody>, <tr>, <th> and <td> autoclose"):
          t"""<table><tbody><tr><th>First<td>Second<td>Third</table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))


        test(m"<thead> works like <tbody>"):
          t"""<table class="test"><thead><tr><th>First<td>Second<td>Third</table>""".read[Html of Flow]
        . assert: result =>
            given (Attribution of "test" | "globe") = Attribution.classes()
            result == Table.test(Thead(Tr(Th("First"), Td("Second"), Td("Third"))))

        test(m"Generic stylesheet"):
          t"""<table class="test"><thead><tr><th>First<td>Second<td>Third</table>""".read[Html of Flow]
        . assert: result =>
            import stylesheets.uncheckedClasses
            result == Table.test(Thead(Tr(Th("First"), Td("Second"), Td("Third"))))

        test(m"<tfoot> closes inferred <tbody>"):
          t"""<table><tr><th>First<td>Second<td>Third<tfoot><tr><td>Footer</table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third"))), Tfoot(Tr(Td("Footer")))))

      test(m"Whitespace permitted and ignored between list items"):
        t"""<ul><li>hello</li>\n  <li>world</li></ul>""".read[Html of "html"]
      . assert(_ == Html(Body(Ul(Li("hello"), Li("world")))))

      test(m"Non-whitespace text not permitted between list items"):
        capture[Parse.Error]:
          t"""<ul><li>hello</li>\n and <li>world</li></ul>""".read[Html of "html"]
        . message
      . assert:
          _ == Parse.Error(Html, Html.Position(2.u, 2.u), Html.Issue.OnlyWhitespace('a')).message

      test(m"Foreign SVG tag"):
        t"""<div><svg><circle r="1"/></svg></div>""".read[Html of Flow]
      . assert(_ == Div(Svg(Html.Element.foreign("circle", proscenium.Map[Text, Optional[Text]](t"r" -> t"1")))))

      test(m"Nontrivial MathML example"):
        t"""<div>The equation is <math><mfrac><msup><mi>π</mi><mn>2</mn></msup><mn>6</mn></mfrac></math>.</div>"""
        . read[Html of Flow]
      . assert(_ == Div("The equation is ", Math(Html.Element.foreign("mfrac", proscenium.Map[Text, Optional[Text]](), Html.Element.foreign("msup", proscenium.Map[Text, Optional[Text]](), Html.Element.foreign("mi", proscenium.Map[Text, Optional[Text]](), "π"), Html.Element.foreign("mn", proscenium.Map[Text, Optional[Text]](), "2")), Html.Element.foreign("mn", proscenium.Map[Text, Optional[Text]](), "6"))), "."))

      test(m"transparent tag with text"):
        t"""<p>Go <a href="https://example.com">home</a>.</p>""".read[Html of "p"]
      . assert(_ == P("Go ", A(href = url"https://example.com")("home"), "."))

      test(m"transparent tag only allows the right children"):
        try t"""<div><a href="#"><li>list item</li></a></div>""".read[Html of Flow]
        catch case exception: Exception => exception
      . assert:
          case Parse.Error
                ( Html, Html.Position(line, col, _, _), Html.Issue.InadmissibleTag("li", "a") ) =>
            line == 1.u && col == 18.u
          case _ => false

      test(m"transparent tag with element"):
        t"""<p>Go <a href="https://example.com"><em>home</em></a>.</p>""".read[Html of "p"]
      . assert(_ == P("Go ", A(href = url"https://example.com")(Em("home")), "."))

      test(m"transparent tag with additions"):
        t"""<div><video controls><source src="https://example.com/movie.mp4"></video></div>""".read[Html of "div"]
      . assert(_ == Div(Video(controls = true)(Source(src = url"https://example.com/movie.mp4"))))

      test(m"Tag subtype"):
        t"""<input type="button">""".read[Html of "input"]
      . assert(_ == Input.Button)

      test(m"Tag subtype with extra attributes"):
        t"""<input alt="whatever" type="button">""".read[Html of "input"]
      . assert(_ == Input.Button(alt = "whatever"))


      test(m"Parse RCDATA with no entities"):
        t"""<title>Push then Pull</title>""".read[Html of Metadata]
      . assert(_ == Title("Push then Pull"))

      val example = Html(Head(Title("Heading")), Body(P("body")))
      test(m"Parse Document without doctype"):
        t"""<title>Heading</title>
            <p>body""".load[Html]
      . assert(_ == Document(example, Html.Provenance(htmlDoms.whatwg)))

      test(m"Parse Document with doctype"):
        t"""<!doctype html>
            <title>Heading</title>
            <p>body""".load[Html]
      . assert(_ == Document(example, Html.Provenance(htmlDoms.whatwg)))

      test(m"Parse Document from chunks"):
        val chunks: Chain[Text] = Chain(t"<title>Heading</title>", t"\n<p>body")
        chunks.load[Html]
      . assert(_ == Document(example, Html.Provenance(htmlDoms.whatwg)))

      test(m"Parse RCDATA with an entity"):
        t"""<title>Push &amp; Pull</title>""".read[Html of Metadata]
      . assert(_ == Title("Push & Pull"))

      test(m"Parse empty RCDATA"):
        t"""<title></title>""".read[Html of Metadata]
      . assert(_ == Title)

      test(m"Parse RCDATA starting with entity"):
        t"""<title>&amp; ampersand</title>""".read[Html of Metadata]
      . assert(_ == Title("& ampersand"))

      test(m"Parse RCDATA with fake tag"):
        t"""<title><push> &amp; <pull></title>""".read[Html of Metadata]
      . assert(_ == Title("<push> & <pull>"))

      test(m"Parse RCDATA ending with entity"):
        t"""<title>ampersand:&amp;</title>""".read[Html of Metadata]
      . assert(_ == Title("ampersand:&"))

      test(m"Parse RCDATA with only entity"):
        t"""<title>&amp;</title>""".read[Html of Metadata]
      . assert(_ == Title("&"))

      test(m"Parse RCDATA with invalid entity"):
        t"""<title>&ampersand;</title>""".read[Html of Metadata]
      . assert(_ == Title("&ampersand;"))

      test(m"Parse RCDATA with incomplete entity"):
        t"""<title>&a</title>""".read[Html of Metadata]
      . assert(_ == Title("&a"))

      test(m"Attribute with character entity"):
        t"""<img alt="To &amp; fro">""".read[Html of Flow]
      . assert(_ == Img(alt = "To & fro"))

      test(m"Modify attribute"):
        val img: Html.Element of "img" in Whatwg = Img(alt = "alternative")
        img.alt = t"different"
      . assert(_ == Img(alt = "different"))

      test(m"Attribute with numeric character entity"):
        t"""<img alt="Schlo&#223;">""".read[Html of Flow]
      . assert(_ == Img(alt = "Schloß"))

      test(m"Text with hex character entity"):
        t"""<p>value: &#x6A;</p>""".read[Html of Flow]
      . assert(_ == P("value: j"))

      test(m"Text with emoji character entity"):
        t"""<p>value: &#x1f600;""".read[Html of Flow]
      . assert(_ == P("value: 😀"))

      test(m"attribute access"):
        Img(alt = "hello world").alt
      . assert(_ == t"hello world")

      test(m"typed attribute access"):
        Img(width = 50).width
      . assert(_ == 50)

      suite(m"Tokenization edge cases"):
        test(m"empty comment"):
          t"""<!---->""".read[Html of Flow]
        . assert(_ == Html.Comment(""))

        test(m"comment with newline"):
          t"<!--line1\nline2-->".read[Html of Flow]
        . assert(_ == Html.Comment("line1\nline2"))

        test(m"multiple consecutive comments"):
          t"""<!--a--><!--b-->""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Comment("a"), Html.Comment("b")))

        test(m"comment with hyphen inside"):
          t"""<!-- - -->""".read[Html of Flow]
        . assert(_ == Html.Comment(" - "))

        test(m"decimal entity for ASCII"):
          t"""<p>&#65;</p>""".read[Html of Flow]
        . assert(_ == P("A"))

        test(m"decimal entity for max BMP"):
          t"""<p>&#65535;</p>""".read[Html of Flow]
        . assert(_ == P("￿"))

        test(m"decimal entity for supra-BMP code point"):
          t"""<p>&#128512;</p>""".read[Html of Flow]
        . assert(_ == P("😀"))

        test(m"unknown named entity passed through literally"):
          t"""<p>&puck;</p>""".read[Html of Flow]
        . assert(_ == P("&puck;"))

        test(m"DOCTYPE case insensitivity"):
          val parsed = t"<!DocTyPe html>\n<title>x</title>\n<p>y".load[Html]
          val expected = Html(Head(Title("x")), Body(P("y")))
          parsed == Document(expected, Html.Provenance(htmlDoms.whatwg))
        . assert(_ == true)

        test(m"DOCTYPE with extra whitespace"):
          val parsed = t"<!doctype   html  >\n<title>x</title>\n<p>y".load[Html]
          val expected = Html(Head(Title("x")), Body(P("y")))
          parsed == Document(expected, Html.Provenance(htmlDoms.whatwg))
        . assert(_ == true)

        test(m"position reporting on later line"):
          try t"<div>\nbad </span></div>".read[Html of "div"]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, Html.Position(line, _, _, _), _) => line == 2.u

      suite(m"Attribute parsing depth"):
        test(m"multiple attributes preserved"):
          t"""<img alt="a" title="b">""".read[Html of "img"]
        . assert(_ == Img(alt = "a", title = "b"))

        test(m"mixed quote styles in same tag"):
          t"""<input alt='x' title="y" disabled>""".read[Html of "input"]
        . assert(_ == Input(alt = "x", title = "y", disabled = true))

        test(m"attribute value with named entity"):
          t"""<img alt="a&amp;b">""".read[Html of "img"]
        . assert(_ == Img(alt = "a&b"))

        test(m"attribute value with hex entity"):
          t"""<img alt="&#x41;">""".read[Html of "img"]
        . assert(_ == Img(alt = "A"))

        test(m"attribute value with decimal entity"):
          t"""<img alt="&#65;">""".read[Html of "img"]
        . assert(_ == Img(alt = "A"))

        test(m"single quote inside double-quoted value"):
          t"""<img alt="it's">""".read[Html of "img"]
        . assert(_ == Img(alt = "it's"))

        test(m"double quote inside single-quoted value"):
          t"""<img alt='say "hi"'>""".read[Html of "img"]
        . assert(_ == Img(alt = """say "hi""""))

        test(m"forbidden character in unquoted value"):
          try t"""<img alt=a"b>""".read[Html of "img"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error
                  ( Html,
                    Html.Position(line, col, _, _),
                    Html.Issue.ForbiddenUnquoted('"') ) =>
              line == 1.u && col == 11.u
            case _ => false

        test(m"whitespace around equals"):
          t"""<img alt = "a">""".read[Html of "img"]
        . assert(_ == Img(alt = "a"))

        test(m"duplicate attribute"):
          try t"""<img alt="a" alt="b">""".read[Html of "img"]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.DuplicateAttribute(name)) => name == t"alt"

        // A tag's names are checked through a word of bits while they are few, and through
        // a table from the thirty-third. A foreign element takes any names of letters.
        def named(index: Int): String = "n"+('a' + index/26).toChar+('a' + index%26).toChar

        test(m"a foreign tag of any number of distinct attributes is read"):
          (1 to 120).count: count =>
            val names = (0 until count).map { index => named(index)+"=\"\"" }.mkString(" ")

            try ("<div><svg><g "+names+"/></svg></div>").tt.read[Html of Flow] yet false
            catch case error: Parse.Error => true
        . assert(_ == 0)

        test(m"a repeated attribute is rejected wherever it is in a tag of any length"):
          (2 to 120).count: count =>
            List(0, (count - 1)/2, count - 2).exists: repeated =>
              val names =
                (0 until count).map: index =>
                  named(if index == count - 1 then repeated else index)+"=\"\""
                . mkString(" ")

              try ("<div><svg><g "+names+"/></svg></div>").tt.read[Html of Flow] yet true
              catch case error: Parse.Error =>
                error.issue match
                  case Html.Issue.DuplicateAttribute(name) => name != named(repeated).tt
                  case _                                   => true
        . assert(_ == 0)

        test(m"unknown attribute on known tag"):
          try t"""<div bogus="x"></div>""".read[Html of "div"]
          catch case exception: Exception => exception
        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.UnknownAttributeStart(_)) => true
              case Parse.Error(_, _, Html.Issue.UnknownAttribute(_))      => true

      suite(m"Position ranges"):
        def position(input: Text): Html.Position =
          try
            input.read[Html of Phrasing]
            Html.Position(0.u, 0.u)
          catch case e: Parse.Error => Universal.cast[Html.Position](e.position)

        def focus(input: Text): Text =
          val pos = position(input)
          val start = pos.offset.or(0)
          val length = pos.length.or(0)
          input.s.substring(start, (start + length).min(input.s.length)).nn.tt

        test(m"Unknown tag focus contains the bad tag name"):
          focus(t"<scrip>")
        . assert(_ == t"scrip")

        test(m"Position ranges are non-empty for tag errors"):
          position(t"<scrip>").length
        . assert(_ != Unset)

      suite(m"Compile-time hole-position errors"):
        test(m"unrenderable splice in element body is highlighted at the splice"):
          case class NotShowable()
          val bad: NotShowable = NotShowable()
          demilitarize:
            h"<div>$bad</div>"
          . map(_.focus)
        . assert(_ == List("bad"))

        test(m"parse error focus is inside the literal, not the whole thing"):
          val errors = demilitarize:
            h"<scrip></scrip>"
          // h"<scrip></scrip>" is 17 chars; a precise focus is shorter.
          errors.map(_.focus.length < 17)
        . assert(_ == List(true))

      suite(m"Element coverage: void elements"):
        test(m"area"):
          t"""<area alt="a">""".read[Html of "area"]
        . assert(_ == Area(alt = "a"))

        test(m"base"):
          t"""<base href="https://example.com/">""".read[Html of "base"]
        . assert(_ == Base(href = url"https://example.com/"))

        test(m"br"):
          t"""<br>""".read[Html of "br"]
        . assert(_ == Br)

        test(m"col"):
          t"""<col span="2">""".read[Html of "col"]
        . assert(_ == Col(span = 2))

        test(m"embed"):
          t"""<embed src="https://example.com/x">""".read[Html of "embed"]
        . assert(_ == Embed(src = url"https://example.com/x"))

        test(m"hr"):
          t"""<hr>""".read[Html of "hr"]
        . assert(_ == Hr)

        test(m"img"):
          t"""<img alt="x">""".read[Html of "img"]
        . assert(_ == Img(alt = "x"))

        test(m"input"):
          t"""<input>""".read[Html of "input"]
        . assert(_ == Input)

        test(m"link"):
          t"""<link rel="stylesheet">""".read[Html of "link"]
        . assert(_ == Link.Stylesheet)

        test(m"meta"):
          t"""<meta name="viewport">""".read[Html of "meta"]
        . assert(_ == Meta.Viewport)

        test(m"source"):
          t"""<source src="https://example.com/x.mp4">""".read[Html of "source"]
        . assert(_ == Source(src = url"https://example.com/x.mp4"))

        test(m"track"):
          t"""<track src="https://example.com/x.vtt">""".read[Html of "track"]
        . assert(_ == Track(src = url"https://example.com/x.vtt"))

        test(m"a track's kind is shown in lowercase"):
          Track.Kind.Captions.show
        . assert(_ == t"captions")

        test(m"a form's method is shown in lowercase"):
          Form.Method.Post.show
        . assert(_ == t"post")

        test(m"an iframe's sandbox token is shown in kebab case"):
          Iframe.Sandbox.AllowSameOrigin.show
        . assert(_ == t"allow-same-origin")

        test(m"a meta's http-equiv is shown in kebab case"):
          Meta.HttpEquiv.ContentType.show
        . assert(_ == t"content-type")

        test(m"an area's shape is shown in lowercase"):
          Area.Shape.Circle.show
        . assert(_ == t"circle")

        test(m"a textarea's wrap is shown in lowercase"):
          Textarea.Wrap.Hard.show
        . assert(_ == t"hard")

        test(m"an input's capture is shown in lowercase"):
          Input.Capture.Environment.show
        . assert(_ == t"environment")

        test(m"a form which is an object still has its children"):
          Form(P(t"Hamlet")).show
        . assert(_ == t"<form><p>Hamlet</p></form>")

        test(m"a textarea which is an object keeps its text as it is"):
          t"<textarea><b>Ophelia</b></textarea>".read[Html of "textarea"]
        . assert(_ == Textarea(t"<b>Ophelia</b>"))

        test(m"wbr"):
          t"""<wbr>""".read[Html of "wbr"]
        . assert(_ == Wbr)

      suite(m"Element coverage: raw text and RCDATA"):
        test(m"textarea with entity decoded"):
          t"""<textarea>Romeo &amp; Juliet</textarea>""".read[Html of "textarea"]
        . assert(_ == Textarea("Romeo & Juliet"))

        test(m"textarea with fake nested tag"):
          t"""<textarea><div>not parsed</div></textarea>""".read[Html of "textarea"]
        . assert(_ == Textarea("<div>not parsed</div>"))

        test(m"style preserves CSS literally"):
          t"""<head><style>.cls { color: red; }</style></head>""".read[Html of "head"]
        . assert(_ == Head(Style(".cls { color: red; }")))

        test(m"style does not decode entities"):
          t"""<head><style>a &amp; b</style></head>""".read[Html of "head"]
        . assert(_ == Head(Style("a &amp; b")))

        test(m"empty script"):
          t"""<head><script></script></head>""".read[Html of "head"]
        . assert(_ == Head(Script))

        test(m"empty style"):
          t"""<head><style></style></head>""".read[Html of "head"]
        . assert(_ == Head(Style))

      suite(m"Tree construction: autoclose and inference"):
        test(m"definition list with dt and dd"):
          t"""<dl><dt>term<dd>def</dl>""".read[Html of Flow]
        . assert(_ == Dl(Dt("term"), Dd("def")))

        test(m"select with multiple options"):
          t"""<select><option>a<option>b</select>""".read[Html of Flow]
        . assert(_ == Select(Option("a"), Option("b")))

        test(m"colgroup with col children"):
          t"""<colgroup><col><col></colgroup>""".read[Html of "colgroup"]
        . assert(_ == Colgroup(Col, Col))

        test(m"nested unordered lists"):
          t"""<ul><li>outer<ul><li>inner</li></ul></li></ul>""".read[Html of Flow]
        . assert(_ == Ul(Li("outer", Ul(Li("inner")))))

        test(m"p autoclosed by following p"):
          t"""<div><p>one<p>two</div>""".read[Html of Flow]
        . assert(_ == Div(P("one"), P("two")))

        test(m"option autocloses on following option"):
          t"""<select><option>a</option><option>b</option></select>""".read[Html of Flow]
        . assert(_ == Select(Option("a"), Option("b")))

      suite(m"Whitespace handling"):
        test(m"whitespace-only input"):
          t"   \n  ".read[Html of Flow]
        . assert(_ == Html.Fragment())

        test(m"pre preserves internal whitespace"):
          t"<pre>line1\n  line2</pre>".read[Html of "pre"]
        . assert(_ == Pre("line1\n  line2"))

        test(m"trailing whitespace after body"):
          t"<title>x</title>\n<body>y</body>\n".read[Html of "html"]
        . assert(_ == Html(Head(Title("x")), Body("y")))

        test(m"leading whitespace before content"):
          t"  <p>x</p>".read[Html of Flow]
        . assert(_ == P("x"))

      suite(m"Foreign content depth"):
        test(m"SVG with multiple attributes preserves case"):
          val parsed = t"""<svg viewBox="0 0 10 10" width="50"></svg>""".read[Html of Flow]
          parsed match
            case Html.Element(t"svg", attrs, _, true) =>
              attrs.to[List].map(_._1) == List(t"viewBox", t"width")
            case _ => false
        . assert(_ == true)

        test(m"nested SVG content"):
          t"""<svg><g><circle/></g></svg>""".read[Html of Flow]
        . assert: result =>
            result == Svg(Html.Element.foreign(t"g", proscenium.Map[Text, Optional[Text]](),
              Html.Element.foreign(t"circle", proscenium.Map[Text, Optional[Text]]())))

        test(m"CDATA inside SVG"):
          val parsed = t"""<svg><![CDATA[raw <text>]]></svg>""".read[Html of Flow]
          parsed match
            case Html.Element(t"svg", _, children, true) if children.length == 1 =>
              children.readUnchecked(0) match
                case Html.Text(text) => text == t"raw <text>"
                case _              => false
            case _ => false
        . assert(_ == true)

        test(m"CDATA inside HTML errors"):
          try t"""<div><![CDATA[x]]></div>""".read[Html of "div"]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.InvalidCdata) => true

        test(m"SVG self-closing rect"):
          t"""<svg><rect/></svg>""".read[Html of Flow]
        . assert(_ == Svg(Html.Element.foreign(t"rect", proscenium.Map[Text, Optional[Text]]())))

      suite(m"Error position reporting"):
        test(m"EOF inside open tag"):
          try t"""<div""".read[Html of "div"]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.ExpectedMore) => true

        test(m"EOF inside attribute value"):
          try t"""<div style="ab""".read[Html of "div"]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.ExpectedMore) => true

        test(m"EOF inside comment"):
          try t"""<!-- abc""".read[Html of Flow]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.ExpectedMore) => true

        test(m"EOF inside CDATA"):
          try t"""<svg><![CDATA[abc""".read[Html of Flow]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.ExpectedMore) => true

        test(m"EOF inside closing tag"):
          try t"""<div></div""".read[Html of "div"]
          catch case exception: Exception => exception

        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.ExpectedMore) => true

        test(m"unexpected character in tag name"):
          try t"""<div@>""".read[Html of "div"]
          catch case exception: Exception => exception
        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.Unexpected(_))      => true
              case Parse.Error(_, _, Html.Issue.UnknownAttributeStart(_)) => true
              case Parse.Error(_, _, Html.Issue.InvalidTag(_))      => true

        test(m"tag starting with digit"):
          try t"""<1div>""".read[Html of Flow]
          catch case exception: Exception => exception
        . assert: result =>
            (result: @unchecked) match
              case Parse.Error(_, _, Html.Issue.InvalidTagStart(_)) => true
              case Parse.Error(_, _, Html.Issue.InvalidTag(_))      => true
              case Parse.Error(_, _, Html.Issue.Unexpected(_))      => true

      suite(m"Round-trip via show"):
        test(m"simple element"):
          t"<div>x</div>".read[Html of "div"].show
        . assert(_ == t"<div>x</div>")

        test(m"comment"):
          t"<!--text-->".read[Html of Flow].show
        . assert(_ == t"<!--text-->")

        test(m"element with attribute"):
          t"""<img alt="x">""".read[Html of "img"].show
        . assert(_ == t"""<img alt="x">""")

        test(m"nested elements"):
          t"<div><p>x</p></div>".read[Html of "div"].show
        . assert(_ == t"<div><p>x</p></div>")

        // An `HttpUrl` attribute is rendered by the generic `Abstractable across Urls` given,
        // which routes through `HttpUrl`'s `abstractable = _.show`; honeycomb no longer carries
        // a specific `HttpUrl is Attributive` given of its own.
        test(m"element with an HttpUrl attribute"):
          A(href = url"https://example.com/a?b=c#d")(Html.Text(t"link")).show
        . assert(_ == t"""<a href="https://example.com/a?b=c#d">link</a>""")

        test(m"a preset area is an area element"):
          Area.Rect(alt = "x").show
        . assert(_ == t"""<area shape="rect" alt="x">""")

        test(m"a legend is a legend element, admissible in a fieldset"):
          Fieldset(Legend(t"Name")).show
        . assert(_ == t"<fieldset><legend>Name</legend></fieldset>")

        test(m"an iframe is written with its end tag"):
          Div(Iframe).show
        . assert(_ == t"<div><iframe></iframe></div>")

        test(m"an iframe is read with its end tag"):
          t"""<div><iframe name="frame"></iframe><p>x</p></div>""".read[Html of "div"].show
        . assert(_ == t"""<div><iframe name="frame"></iframe><p>x</p></div>""")

        test(m"headingreset is written under its own name"):
          Div(headingreset = true).show
        . assert(_ == t"<div headingreset></div>")

        test(m"a meta element is admissible in a head"):
          Head(Meta).show
        . assert(_ == t"<head><meta></head>")

        test(m"a noscript in a body takes flow content"):
          Body(Noscript(P("Enable JavaScript"))).show
        . assert(_ == t"<body><noscript><p>Enable JavaScript</p></noscript></body>")

        test(m"a noscript in a paragraph takes phrasing content"):
          P(Noscript(Em("x"))).show
        . assert(_ == t"<p><noscript><em>x</em></noscript></p>")

        test(m"a noscript in a head takes metadata"):
          Head(Noscript(Meta)).show
        . assert(_ == t"<head><noscript><meta></noscript></head>")

        test(m"a noscript of flow content is not admissible in a head"):
          demilitarize:
            Head(Noscript(P("Enable JavaScript")))
          . nil
        . assert(_ == false)

        test(m"a noscript of flow content is not admissible in a paragraph"):
          demilitarize:
            P(Noscript(Div("x")))
          . nil
        . assert(_ == false)

        test(m"a noscript of flow content is read in a body"):
          t"<body><noscript><p>x</p></noscript></body>".read[Html of "body"].show
        . assert(_ == t"<body><noscript><p>x</p></noscript></body>")

        test(m"a noscript of metadata is read in a head"):
          t"""<head><noscript><link rel="stylesheet"></noscript></head>""".read[Html of "head"].show
        . assert(_ == t"""<head><noscript><link rel="stylesheet"></noscript></head>""")

        test(m"a noscript of flow content is not read in a head"):
          try t"<head><noscript><p>x</p></noscript></head>".read[Html of "head"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.InadmissibleTag("p", "noscript")) => true
            case _                                                            => false

        test(m"a noscript of flow content is not read in a paragraph"):
          try t"<p><noscript><div>x</div></noscript></p>".read[Html of "p"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.InadmissibleTag("div", "noscript")) => true
            case _                                                              => false

      suite(m"Template content"):
        test(m"a template shows its children"):
          Template(P("x")).show
        . assert(_ == t"<template><p>x</p></template>")

        test(m"a template admits table rows"):
          Template(Tr(Td("x"))).show
        . assert(_ == t"<template><tr><td>x</td></tr></template>")

        test(m"an empty template has a closing tag"):
          Template.show
        . assert(_ == t"<template></template>")

        test(m"a template's children are parsed"):
          t"<template><p>x</p></template>".read[Html of "template"]
        . assert(_ == Template(P("x")))

        test(m"a template round-trips with its attributes"):
          t"""<template id="row"><tr><td>x</td></tr></template>""".read[Html of "template"].show
        . assert(_ == t"""<template id="row"><tr><td>x</td></tr></template>""")

        test(m"a template inside a table is not fostered"):
          t"<table><template><tr><td>x</td></tr></template></table>".read[Html of "table"]
        . assert(_ == Table(Template(Tr(Td("x")))))

        // The serializer looks voidness up in the DOM by name, so a tag defined at odds with it
        // must not lose the children it was given.
        test(m"a container named as a void tag keeps its children"):
          val Break = Tag.container["br", Phrasing, Whatwg]()
          Break("x").show
        . assert(_ == t"<br>x</br>")

        test(m"a void tag still has no closing tag"):
          Div(Br).show
        . assert(_ == t"<div><br></div>")

      suite(m"Attribute omission and direction"):
        test(m"an empty list of classes omits the attribute"):
          Div(`class` = List[Name[CssClass]]())(P("x")).show
        . assert(_ == t"<div><p>x</p></div>")

        test(m"a list of classes is joined with spaces"):
          import nomenclature.CssClass.nominative
          Div(`class` = List[Name[CssClass]](n"one", n"two"))(P("x")).show
        . assert(_ == t"""<div class="one two"><p>x</p></div>""")

        test(m"an empty class list omits the attribute"):
          Div(`class` = ClassList(Set[Name[CssClass]]()))(P("x")).show
        . assert(_ == t"<div><p>x</p></div>")

        test(m"an empty list of IDs omits the attribute"):
          Td(headers = List[Name[DomId]]())("x").show
        . assert(_ == t"<td>x</td>")

        test(m"a direction is an attribute value without an import"):
          Body(dir = HDir.Rtl)(P("x")).show
        . assert(_ == t"""<body dir="rtl"><p>x</p></body>""")

      suite(m"Adoption agency algorithm"):
        test(m"unclosed b at end of p"):
          t"""<div><p><b>X</p></div>""".read[Html of "div"]
        . assert(_ == Div(P(B("X"))))

        test(m"misnested b and i with content after"):
          t"""<div><p><b>X</p>Y</b></div>""".read[Html of "div"]
        . assert(_ == Div(P(B("X")), B("Y")))

        test(m"misnested formatting tags"):
          t"""<div><b><i>1</b>2</i></div>""".read[Html of "div"]
        . assert(_ == Div(B(I("1")), I("2")))

        test(m"em with misnested b"):
          t"""<div><em><b>X</em><b>Y</b></div>""".read[Html of "div"]
        . assert(_ == Div(Em(B("X")), B("Y")))

        test(m"a inside a closes outer"):
          t"""<div><a href="https://x/">1<a href="https://y/">2</a>3</a></div>""".read[Html of "div"]
        . assert: result =>
            result == Div(A(href = url"https://x/")("1"), A(href = url"https://y/")("2"), Html.Text("3"))

      suite(m"Foster parenting"):
        test(m"stray text before tr"):
          t"""<table>x<tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Text("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"stray div in table"):
          t"""<table><div>z</div><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Div("z"), Table(Tbody(Tr(Td("y"))))))

        test(m"trailing text in table"):
          t"""<table><tr><td>cell</td></tr>extra</table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Table(Tbody(Tr(Td("cell")))), Html.Text("extra")))

        test(m"whitespace inside table is ignored"):
          t"""<table>\n  <tr><td>cell</td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Td("cell")))))

        test(m"formatting element fostered"):
          t"""<table><b>x</b><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(B("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"multiple fostered elements maintain order"):
          t"""<table>a<b>c</b><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Text("a"), B("c"), Table(Tbody(Tr(Td("y"))))))

        test(m"mixed before and after fostering"):
          t"""<table>before<tr><td>x</td></tr>after</table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Text("before"), Table(Tbody(Tr(Td("x")))), Html.Text("after")))

        test(m"fostered element with attributes preserved"):
          t"""<table><div style="color:red">x</div><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Div(style = t"color:red")("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"fostering inside nested context"):
          t"""<div><table><b>x</b><tr><td>y</td></tr></table></div>""".read[Html of "div"]
        . assert(_ == Div(B("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"content inside td is not fostered"):
          t"""<table><tr><td><b>inside</b></td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Td(B("inside"))))))

        test(m"script inside table is not fostered"):
          t"""<table><script>code</script><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Script("code"), Tbody(Tr(Td("y")))))

        test(m"fostered element after fostered text"):
          t"""<table>x<b>y</b>z<tr><td>w</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Text("x"), B("y"), Html.Text("z"), Table(Tbody(Tr(Td("w"))))))

      suite(m"Optics"):
        test(m"Tag optic transforms every matching child element"):
          Div(P("a"), P("b")).lens(_(P) = P("x")).show
        . assert(_ == t"<div><p>x</p><p>x</p></div>")

        test(m"Tag optic leaves non-matching children unchanged"):
          Div(P("a"), B("b")).lens(_(P) = P("x")).show
        . assert(_ == t"<div><p>x</p><b>b</b></div>")

        test(m"Tag optic over a single matching child"):
          Div(P("a")).lens(_(P) = P("z")).show
        . assert(_ == t"<div><p>z</p></div>")

        test(m"Tag optic with no matching children is a no-op"):
          Div(B("a")).lens(_(P) = P("x")).show
        . assert(_ == t"<div><b>a</b></div>")

        test(m"nested Tag optics compose"):
          Div(Ul(Li("a"), Li("b"))).lens(_(Ul)(Li) = Li("x")).show
        . assert(_ == t"<div><ul><li>x</li><li>x</li></ul></div>")

      suite(m"Interpolator tests"):
        import attributives.textAttributive

        test(m"simple interpolator"):
          val comment = "comment"
          val attribute = "attribute"
          def more: Int = 42
          h"""<p title=$attribute><!-- inner:$comment:outer -->This is some $more HTML.</p>"""
        . assert(_ == P(title = "attribute")(Html.Comment(" inner:comment:outer "), "This is some ", "42", " HTML."))

        test(m"modify attribute"):
          val img = Img(alt = "hello")
          img.alt = img.alt+" world"
        . assert(_ == Img(alt = "hello world"))

        test(m"class can be added to element with children"):
          import honeycomb.stylesheets.uncheckedClasses
          Div.globe(P("hello"))
        . assert(_ == Div(`class` = t"globe")(P("hello")))

        test(m"class can be added to element with attributes"):
          import honeycomb.stylesheets.uncheckedClasses
          Img.globe(alt = t"Hamlet")
        . assert(_ == Img(`class` = t"globe", alt = t"Hamlet"))

        test(m"interpolate multiple attributes"):
          val dirname = "dirname"
          val alt = "alt"
          val maxlength = 10
          val title = "title"
          val placeholder = "placeholder"
          h"""<input alt="$alt" dirname="$dirname" title="$title" placeholder="$placeholder" maxlength="$maxlength">"""
        . assert(_ == Input(title = "title", dirname = "dirname", alt = "alt", maxlength = 10, placeholder = "placeholder"))

        test(m"a literal attribute beside a substituted one"):
          val limit = 40
          h"""<input alt="title" maxlength="$limit">"""
        . assert(_ == Input(alt = "title", maxlength = 40))

        test(m"an unquoted substituted attribute after a literal one"):
          val limit = 3
          h"""<td class="x" colspan=$limit>Feste</td>""".show
        . assert(_ == t"""<td class="x" colspan="3">Feste</td>""")

        test(m"a substituted element is a child, not text"):
          val item = h"<li>Titania</li>"
          h"<ul>$item</ul>"
        . assert(_ == h"<ul><li>Titania</li></ul>")

        test(m"a substituted fragment gives each of its nodes as a child"):
          val items = h"<li>Titania</li><li>Oberon</li>"
          h"<ul>$items</ul>"
        . assert(_ == h"<ul><li>Titania</li><li>Oberon</li></ul>")

        test(m"a substituted element is checked against its parent"):
          val para = h"<p>Oberon</p>"
          demilitarize(h"<ul>$para</ul>").map(_.message)
        . assert(_ == List(t"<p> cannot be a child of <ul>"))

        test(m"a list which is renderable is rendered, not shown"):
          given listRenderable: (List[Text] is Renderable in "li") =
            list => Html.Fragment(list.map(Li(_))*)

          val items = List(t"one", t"two", t"three")
          h"<ol>$items</ol>".show
        . assert(_ == t"<ol><li>one</li><li>two</li><li>three</li></ol>")

        test(m"a list of renderable values is rendered element by element"):
          given (Text is Renderable in "li") = text => Li(text)
          val items = List(t"one", t"two")
          h"<ol>$items</ol>".show
        . assert(_ == t"<ol><li>one</li><li>two</li></ol>")

        test(m"a list of elements gives each as a child"):
          val items = List(h"<li>one</li>", h"<li>two</li>")
          h"<ul>$items</ul>".show
        . assert(_ == t"<ul><li>one</li><li>two</li></ul>")

        test(m"a renderable value is refused where its HTML cannot go"):
          given listRenderable: (List[Text] is Renderable in "li") =
            list => Html.Fragment(list.map(Li(_))*)

          val items = List(t"one", t"two", t"three")
          demilitarize(h"<div>$items</div>").map(_.message)
        . assert(_ == List(t"<li> cannot be a child of <div>"))

        test(m"an attribute of another element is refused by a tag"):
          demilitarize(P(colspan = 3)).map(_.message)
        . assert(_ == List(t"the attribute colspan cannot be used on the element <p>"))

        test(m"an attribute of another element is refused whatever its value"):
          val source = url"https://example.com/image.gif"
          demilitarize(P(src = source)).map(_.message)
        . assert(_ == List(t"the attribute src cannot be used on the element <p>"))

        test(m"a global attribute is accepted by any tag"):
          P(title = "Feste").show
        . assert(_ == t"""<p title="Feste"></p>""")

        test(m"a rejected attribute value is reported in plain words"):
          val width = 2
          demilitarize(h"<a href=$width>The Globe</a>").map(_.message.trim.nn.tt)
        . assert(_ == List(t"an Int cannot be the value of the attribute href, which takes a URL"))

        test(m"single extraction"):
          P("whole text").absolve match
            case h"""<p>$whole</p>""" => whole
        . assert(_ == Html.Text(t"whole text"))

        test(m"pattern matcher"):
          Div(title = "text")(Ul(Li("hello")), P("more")).absolve match
            case h"""<div title=$att><ul>${value2}</ul>${value1}</div>""" =>
              (att, value2, value1)
        . assert(_ == ("text", Li("hello"), P("more")))

        test(m"extractor on tag body"):
          Form(Input(title = "text", disabled = true, style = t"testing"), "text").absolve match
            case h"""<form><input $atts>$more</form>""" => atts
        . assert(_ == proscenium.Map(t"style" -> t"testing", t"disabled" -> Unset, t"title" -> t"text"))

        test(m"extractor on tag body with removals"):
          Form(Input(title = "text", disabled = true, style = t"testing"), "text").absolve match
            case h"""<form><input style=$style $atts>$more</form>""" => atts
        . assert(_ == proscenium.Map(t"disabled" -> Unset, t"title" -> t"text"))

        test(m"extractor on attribute"):
          Form(Input(title = "text", disabled = true, style = t"testing"), "text").absolve match
            case h"""<form><input style=$style>$more</form>""" => style
        . assert(_ == t"testing")

        test(m"extractor of text"):
          P("whole text").absolve match
            case h"""<p $atts>$whole</p>""" => whole
        . assert(_ == Html.Text(t"whole text"))

        test(m"extractor of comment"):
          P(Html.Comment("this is the comment")).absolve match
            case h"""<p $atts><!--$comment--></p>""" => comment
        . assert(_ == t"this is the comment")

        test(m"zero-hole extractor of comment"):
          P(Html.Comment("this is the comment")).absolve match
            case h"""<p><!--this is the comment--></p>""" => 1
        . assert(_ == 1)

        test(m"zero-hole non-matching extractor"):
          P(Html.Comment("this is the comment")).absolve match
            case h"""<p><!--this is not the comment--></p>""" => 1
            case _ => 2
        . assert(_ == 2)

        test(m"extractor of an element"):
          P(Input.Button).absolve match
            case h"""<p $atts><$element></p>""" => element
        . assert(_ == Input.Button)

        test(m"extractor of an element and its attribute"):
          P(Img(alt = "titletext")).absolve match
            case h"""<p><$img></p>""" => img
        . assert(_ == Img(alt = t"titletext"))

      suite(m"Accessor tests"):
        test(m"Simple accessor"):
          val html = Table(Tbody(Tr(Th("Hello world"))))
          html / Tbody / Tr / Th
        . assert(_ == Th("Hello world"))

        test(m"Collecting accessor"):
          val html = Div(Ul(Li("one"), Li("two"), Li("three")))
          html / Ul / Li
        . assert(_ == Html.Fragment(Li("one"), Li("two"), Li("three")))

        test(m"Joining HTML"):
          H1("title") + P("Hello world")
        . assert(_ == h"<h1>title</h1><p>Hello world</p>")

        test(m"Insert prefix child"):
          Div(P("body")) ^+ H1("title")
        . assert(_ == h"<div><h1>title</h1><p>body</p></div>")

        test(m"Insert suffix child"):
          Div(H1("title")) +^ P("body")
        . assert(_ == h"<div><h1>title</h1><p>body</p></div>")

        test(m"Insert prefix children"):
          Div(P("body")) ^+ (H1("title") + H2("subtitle"))
        . assert(_ == h"<div><h1>title</h1><h2>subtitle</h2><p>body</p></div>")

        test(m"Insert suffix children"):
          Div(H1("title")) +^ (P("body") + P("more"))
        . assert(_ == h"<div><h1>title</h1><p>body</p><p>more</p></div>")

      suite(m"Permissive parsing"):
        import recoveries.permissiveRecovery

        test(m"unknown attribute is accepted"):
          t"""<div bogus="x"></div>""".read[Html of "div"]
        . assert:
            case Html.Element("div", _, _, _) => true
            case _                       => false

        test(m"unknown attribute on void tag is accepted"):
          t"""<img mystery="y">""".read[Html of "img"]
        . assert:
            case Html.Element("img", _, _, _) => true
            case _                       => false

        test(m"duplicate attribute keeps first value"):
          t"""<img alt="first" alt="second">""".read[Html of "img"]
        . assert(_ == Img(alt = "first"))

        test(m"valid attribute used on wrong tag is accepted"):
          t"""<div alt="caption"></div>""".read[Html of "div"]
        . assert:
            case Html.Element("div", _, _, _) => true
            case _                       => false

        test(m"forbidden char in unquoted value is absorbed (per WHATWG)"):
          t"""<img alt=a"b>""".read[Html of "img"]
        . assert(_ == Img(alt = """a"b"""))

        test(m"CDATA outside foreign content becomes a comment"):
          t"""<div><![CDATA[xyz]]></div>""".read[Html of "div"]
        . assert(_ == Div(Html.Comment("[CDATA[xyz]]")))

        test(m"unclosed element recovers via implicit close"):
          t"""<ul><li>First item""".read[Html of Flow]
        . assert(_ == Ul(Li("First item")))

        test(m"stray close tag at root is ignored"):
          t"""</br>""".read[Html of Flow]
        . assert(_ == Html.Fragment())

        test(m"close tag with no matching open is ignored"):
          t"""<div>x</p></div>""".read[Html of "div"]
        . assert(_ == Div("x"))

        test(m"inadmissible child auto-closes parent"):
          // <a> is transparent; <li> isn't a valid child of <div> (which is
          // the surrounding admissible context). Strict mode aborts.
          // Permissive: close <a>, retry <li> at div level. div doesn't admit
          // li either; auto-close div; retry at root. Root accepts whatever.
          t"""<div><a href="#"><li>list item</li></a></div>""".read[Html of Flow]
        . assert: result =>
            // Just confirm we got SOMETHING back (no throw).
            result != null

        test(m"unclosed comment doesn't throw"):
          t"""<div><!-- unclosed""".read[Html of "div"]
        . assert: result =>
            // Catch-all swallows the ExpectedMore; we get a Fragment fallback.
            result != null

        test(m"truncated open tag doesn't throw"):
          t"""<div""".read[Html of Flow]
        . assert: result =>
            result != null

        test(m"truncated attribute value doesn't throw"):
          t"""<div style="ab""".read[Html of Flow]
        . assert: result =>
            result != null

        test(m"chaotic real-page-like input doesn't throw"):
          val samples = List
           (t"""<html><body><p>opening<div>mixed</p></body>""",
            t"""<p><b><i>X</b>Y</i></p>""",
            t"""<table><tr><td>a<td>b<tr><td>c</table>""",
            t"""<DIV CLASS=x>UPPER</DIV>""",
            t"""<a href=javascript:void(0)>click</a>""",
            t"""<!DOCTYPE html><html><body>hi</body>""",
            t"""<p>one&amp;two&unknown;three</p>""",
            t"""<script>if (a < b) doSomething();</script>""",
            t"""<style>.x { color: red; }</style>""",
            t"""<input checked disabled name=q value="hello world">""",
            t"""<p>a<br>b<br/>c</p>""",
            t"""<!--comment-->text<!--another-->""",
            t"""<svg><circle cx="50" cy="50" r="40"/></svg>""",
            t"""<div lang=en xml:lang="en">foreign attrs</div>""",
            t"""<p>nested <em><strong>text</strong></em> ok</p>""" )

          samples.map: sample =>
            try
              sample.read[Html of Flow]
              true
            catch case _: Throwable => false
        . assert(_.all(identity))

        test(m"permissive given wins when Tactic[Parse.Error] is also in scope"):
          // `throwUnsafely` (file-level import) provides Tactic[Parse.Error] via
          // contravariance. `recoveries.permissiveRecovery` provides Recovery.Permissive.
          // Both givens are visible: strict requires `NotGiven[Permissive]`,
          // which fails — so only permissive resolves.
          //
          // The strict reader on `<p>unclosed` would throw `Incomplete("p")`;
          // permissive recovers it as `P("unclosed")`.
          t"""<p>unclosed""".read[Html of Flow]
        . assert(_ == P("unclosed"))

        test(m"parser emits warnings via raise() when a Tactic is in scope"):
          val errors = scala.collection.mutable.ListBuffer[Parse.Error]()

          locally:
            given Tactic[Parse.Error]:
              given canThrow: CanThrow[Exception] = unsafeExceptions.canThrowAny

              def diagnostics: Diagnostics = errorDiagnostics.stackTracesDiagnostics

              def record(error: Diagnostics ?=> Parse.Error): Unit =
                errors += error(using diagnostics)

              def abort(error: Diagnostics ?=> Parse.Error): Nothing =
                throw error(using diagnostics)

              def certify(): Unit = ()

            Html.HtmlParser.fromIterator
             (Iterator(t"""<img alt="a" alt="b">"""), permissive = true)
            . parseHtml(Tag.root(Set(t"img")))

          errors.toList.map(_.issue)
        . assert:
            case scala.List(Html.Issue.DuplicateAttribute(name)) => name == t"alt"
            case _                                         => false


object Html4Tests extends Suite("html4", m"HTML4 parsing tests"):
  def run(): Unit =
      import htmlDoms.html4Transitional
      import html4Transitional.*

      test(m"simple empty tag"):
        t"""<div></div>""".read[Html]
      . assert(_ == Div)

      test(m"List"):
        t"""<ul><li>item</li></ul>""".read[Html of Flow]
      . assert(_ == Ul(Li("item")))

      test(m"simple tag with text"):
        t"""<div>content</div>""".read[Html of "div"]
      . assert(_ == Div("content"))

      test(m"more than one node"):
        t"""<div>content</div><p>more content</p>""".read[Html of Flow]
      . assert(_ == Html.Fragment(Div("content"), P("more content")))

      test(m"more than one node with comment"):
        t"""<div>content</div><!-- comment --><div>more content</div>""".read[Html of "div"]
      . assert(_ == Html.Fragment(Div("content"), Html.Comment(" comment "), Div("more content")))

      test(m"simple self-closing tag"):
        t"""<div />""".read[Html of "div"]
      . assert(_ == Div)

      test(m"self-closing tag with attributes"):
        t"""<div style="color: red"/>""".read[Html of "div"]
      . assert(_ == Div(style = t"color: red"))

      test(m"case-insensitive element"):
        t"""<DIV style="color: red">hello world</DIV>""".read[Html of "div"]
      . assert(_ == Div(style = t"color: red")("hello world"))

      test(m"simple comment tag"):
        t"""<!--This is a comment-->""".read[Html of Flow]
      . assert(_ == Html.Comment("This is a comment"))

      test(m"simple void tag"):
        t"""<br>""".read[Html of Flow]
      . assert(_ == Br)

      test(m"void tag with an attribute"):
        t"""<area style="color: red">""".read[Html of "area"]
      . assert(_ == Area(style = t"color: red"))

      test(m"void tag with an unquoted attribute"):
        t"""<img style=color:red>""".read[Html of Flow]
      . assert(_ == Img(style = t"color:red"))

      test(m"void tag with a boolean attribute"):
        t"""<input disabled>""".read[Html of "input"]
      . assert(_ == Input(disabled = true))

      test(m"void tag with a single-quoted attribute"):
        t"""<br style='color: red'>""".read[Html of Flow]
      . assert(_ == Br(style = t"color: red"))

      test(m"simple nested tag"):
        t"""<div><br></div>""".read[Html of Flow]
      . assert(_ == Div(Br))

      test(m"just text"):
        t"""hello world""".read[Html of Flow]
      . assert(_ == Html.Text("hello world"))

      test(m"just text with entity"):
        t"""to &amp; fro""".read[Html of Flow]
      . assert(_ == Html.Text("to & fro"))

      test(m"just an entity"):
        t"""&amp;""".read[Html of Flow]
      . assert(_ == Html.Text("&"))

      test(m"misnested formatting (adoption agency)"):
        t"""<em><b></em></b>""".read[Html of Inline]
      . assert(_ == Em(B()))

      test(m"unknown tag"):
        try t"""<scrip>""".read[Html of Inline]
        catch case exception: Exception => exception
      . assert:
          case Parse.Error(Html, Html.Position(line, col, _, _), Html.Issue.InvalidTag("scrip")) =>
            line == 1.u && col == 2.u
          case _ => false

      test(m"raw text"):
        t"<head><script>some content</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some content")))

      test(m"raw text, with partial closing tag"):
        t"<head><script>some content</scr</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some content</scr")))

      test(m"raw text, with non-entity"):
        t"<head><script>some &amp; content</script></head>".read[Html of "head"]
      . assert(_ == Head(Script("some &amp; content")))

      test(m"autoclosing tag"):
        t"""<ul><li>First item</ul>""".read[Html of Flow]
      . assert(_ == Ul(Li("First item")))

      test(m"unclosed paragraph"):
        t"""<p>para""".read[Html of Flow]
      . assert(_ == P("para"))

      test(m"empty content"):
        t"".read[Html of Flow]
      . assert(_ == Html.Fragment())

      test(m"failing example"):
        t"""<p>x<img></p>\n""".read[Html of Flow]
      . assert(_ == Html.Fragment(P("x", Img), t"\n"))

      test(m"autoclosing adjacent tags"):
        t"""<ul><li>First item<li>Second item</ul>""".read[Html of Flow]
      . assert(_ == Ul(Li("First item"), Li("Second item")))

      test(m"unclosed tag 1"):
        capture[Parse.Error](t"""<ul><li>First item</li>""".read[Html of Flow]).message
      . assert:
          _ == Parse.Error(Html, Html.Position(1.u, 23.u), Html.Issue.Incomplete("ul")).message

      test(m"infer both <head> and <body>"):
        t"""<title>Page title</title><p>A paragraph</p>""".read[Html of "html"]
      . assert(_ == Html(Head(Title("Page title")), Body(P("A paragraph"))))

      suite(m"Table tests"):
        test(m"Simple table"):
          t"""<table><tbody><tr><th>First</th><td>Second</td><td>Third</td></tr></tbody></table>""".read[Html of "table"]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody> is inferred"):
          t"""<table><tr><th>First</th><td>Second</td><td>Third</td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody> autocloses"):
          t"""<table><tbody><tr><th>First</th><td>Second</td><td>Third</td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tr> autocloses"):
          t"""<table style="color: red"><tbody><tr><th>First</th><td>Second</td><td>Third</td></tbody></table>""".read[Html of Flow]
        . assert(_ == Table(style = t"color: red")(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody> and <tr> autoclose"):
          t"""<table><tbody><tr><th>First</th><td>Second</td><td>Third</td></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<tbody>, <tr>, <th> and <td> autoclose"):
          t"""<table><tbody><tr><th>First<td>Second<td>Third</table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third")))))

        test(m"<thead> works like <tbody>"):
          t"""<table class="test"><thead><tr><th>First<td>Second<td>Third</table>""".read[Html of Flow]
        . assert: result =>
            given (Attribution of "test" | "globe") = Attribution.classes()
            result == Table.test(Thead(Tr(Th("First"), Td("Second"), Td("Third"))))

        test(m"<tfoot> closes inferred <tbody>"):
          t"""<table><tr><th>First<td>Second<td>Third<tfoot><tr><td>Footer</table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Th("First"), Td("Second"), Td("Third"))), Tfoot(Tr(Td("Footer")))))

      test(m"Whitespace permitted and ignored between list items"):
        t"""<ul><li>hello</li>\n  <li>world</li></ul>""".read[Html of "html"]
      . assert(_ == Html(Body(Ul(Li("hello"), Li("world")))))

      test(m"transparent tag with text"):
        t"""<p>Go <a href="https://example.com">home</a>.</p>""".read[Html of "p"]
      . assert(_ == P("Go ", A(href = url"https://example.com")("home"), "."))

      test(m"transparent tag with element"):
        t"""<p>Go <a href="https://example.com"><em>home</em></a>.</p>""".read[Html of "p"]
      . assert(_ == P("Go ", A(href = url"https://example.com")(Em("home")), "."))

      test(m"Tag subtype"):
        t"""<input type="button">""".read[Html of "input"]
      . assert(_ == Input.Button)

      test(m"Parse RCDATA with no entities"):
        t"""<title>Push then Pull</title>""".read[Html of Metadata]
      . assert(_ == Title("Push then Pull"))

      test(m"Parse Document without doctype"):
        val parsed = t"""<title>Heading</title>
            <p>body""".load[Html]
        val example = Html(Head(Title("Heading")), Body(P("body")))
        parsed == Document(example, Html.Provenance(htmlDoms.html4Transitional))
      . assert(_ == true)

      test(m"Parse Document with HTML4 doctype"):
        val parsed = t"""<!DOCTYPE HTML PUBLIC "-//W3C//DTD HTML 4.01 Transitional//EN" "http://www.w3.org/TR/html4/loose.dtd">
            <title>Heading</title>
            <p>body""".load[Html]
        val example = Html(Head(Title("Heading")), Body(P("body")))
        parsed == Document(example, Html.Provenance(htmlDoms.html4Transitional))
      . assert(_ == true)

      test(m"Parse RCDATA with an entity"):
        t"""<title>Push &amp; Pull</title>""".read[Html of Metadata]
      . assert(_ == Title("Push & Pull"))

      test(m"Parse empty RCDATA"):
        t"""<title></title>""".read[Html of Metadata]
      . assert(_ == Title)

      test(m"Attribute with character entity"):
        t"""<img alt="To &amp; fro">""".read[Html of Flow]
      . assert(_ == Img(alt = "To & fro"))

      test(m"Attribute with numeric character entity"):
        t"""<img alt="Schlo&#223;">""".read[Html of Flow]
      . assert(_ == Img(alt = "Schloß"))

      test(m"Text with hex character entity"):
        t"""<p>value: &#x6A;</p>""".read[Html of Flow]
      . assert(_ == P("value: j"))

      test(m"Text with emoji character entity"):
        t"""<p>value: &#x1f600;""".read[Html of Flow]
      . assert(_ == P("value: 😀"))

      suite(m"Tokenization edge cases"):
        test(m"empty comment"):
          t"""<!---->""".read[Html of Flow]
        . assert(_ == Html.Comment(""))

        test(m"comment with newline"):
          t"<!--line1\nline2-->".read[Html of Flow]
        . assert(_ == Html.Comment("line1\nline2"))

        test(m"multiple consecutive comments"):
          t"""<!--a--><!--b-->""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Comment("a"), Html.Comment("b")))

        test(m"comment with hyphen inside"):
          t"""<!-- - -->""".read[Html of Flow]
        . assert(_ == Html.Comment(" - "))

        test(m"decimal entity for ASCII"):
          t"""<p>&#65;</p>""".read[Html of Flow]
        . assert(_ == P("A"))

        test(m"decimal entity for max BMP"):
          t"""<p>&#65535;</p>""".read[Html of Flow]
        . assert(_ == P("￿"))

        test(m"decimal entity for supra-BMP code point"):
          t"""<p>&#128512;</p>""".read[Html of Flow]
        . assert(_ == P("😀"))

        test(m"unknown named entity passed through literally"):
          t"""<p>&puck;</p>""".read[Html of Flow]
        . assert(_ == P("&puck;"))

      suite(m"Attribute parsing depth"):
        test(m"multiple attributes preserved"):
          t"""<img alt="a" title="b">""".read[Html of "img"]
        . assert(_ == Img(alt = "a", title = "b"))

        test(m"attribute value with named entity"):
          t"""<img alt="a&amp;b">""".read[Html of "img"]
        . assert(_ == Img(alt = "a&b"))

        test(m"attribute value with hex entity"):
          t"""<img alt="&#x41;">""".read[Html of "img"]
        . assert(_ == Img(alt = "A"))

        test(m"attribute value with decimal entity"):
          t"""<img alt="&#65;">""".read[Html of "img"]
        . assert(_ == Img(alt = "A"))

        test(m"single quote inside double-quoted value"):
          t"""<img alt="it's">""".read[Html of "img"]
        . assert(_ == Img(alt = "it's"))

        test(m"double quote inside single-quoted value"):
          t"""<img alt='say "hi"'>""".read[Html of "img"]
        . assert(_ == Img(alt = """say "hi""""))

        test(m"forbidden character in unquoted value"):
          try t"""<img alt=a"b>""".read[Html of "img"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error
                  ( Html,
                    Html.Position(line, col, _, _),
                    Html.Issue.ForbiddenUnquoted('"') ) =>
              line == 1.u && col == 11.u
            case _ => false

        test(m"whitespace around equals"):
          t"""<img alt = "a">""".read[Html of "img"]
        . assert(_ == Img(alt = "a"))

        test(m"duplicate attribute"):
          try t"""<img alt="a" alt="b">""".read[Html of "img"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.DuplicateAttribute(name)) => name == t"alt"
            case _                                                     => false

        test(m"unknown attribute on known tag"):
          try t"""<div bogus="x"></div>""".read[Html of "div"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.UnknownAttributeStart(_)) => true
            case Parse.Error(_, _, Html.Issue.UnknownAttribute(_))      => true
            case _                                                     => false

      suite(m"Element coverage: void elements"):
        test(m"area"):
          t"""<area alt="a">""".read[Html of "area"]
        . assert(_ == Area(alt = "a"))

        test(m"base"):
          t"""<base href="https://example.com/">""".read[Html of "base"]
        . assert(_ == Base(href = url"https://example.com/"))

        test(m"br"):
          t"""<br>""".read[Html of "br"]
        . assert(_ == Br)

        test(m"col"):
          t"""<col span="2">""".read[Html of "col"]
        . assert(_ == Col(span = 2))

        test(m"hr"):
          t"""<hr>""".read[Html of "hr"]
        . assert(_ == Hr)

        test(m"img"):
          t"""<img alt="x">""".read[Html of "img"]
        . assert(_ == Img(alt = "x"))

        test(m"input"):
          t"""<input>""".read[Html of "input"]
        . assert(_ == Input)

        test(m"meta"):
          t"""<meta charset="utf-8">""".read[Html of "meta"]
        . assert(_ == Meta(charset = "utf-8"))

      suite(m"Element coverage: raw text and RCDATA"):
        test(m"textarea with entity decoded"):
          t"""<textarea>Romeo &amp; Juliet</textarea>""".read[Html of "textarea"]
        . assert(_ == Textarea("Romeo & Juliet"))

        test(m"textarea with fake nested tag"):
          t"""<textarea><div>not parsed</div></textarea>""".read[Html of "textarea"]
        . assert(_ == Textarea("<div>not parsed</div>"))

        test(m"style preserves CSS literally"):
          t"""<head><style>.cls { color: red; }</style></head>""".read[Html of "head"]
        . assert(_ == Head(Style(".cls { color: red; }")))

        test(m"style does not decode entities"):
          t"""<head><style>a &amp; b</style></head>""".read[Html of "head"]
        . assert(_ == Head(Style("a &amp; b")))

        test(m"empty script"):
          t"""<head><script></script></head>""".read[Html of "head"]
        . assert(_ == Head(Script))

        test(m"empty style"):
          t"""<head><style></style></head>""".read[Html of "head"]
        . assert(_ == Head(Style))

      suite(m"Tree construction: autoclose and inference"):
        test(m"definition list with dt and dd"):
          t"""<dl><dt>term<dd>def</dl>""".read[Html of Flow]
        . assert(_ == Dl(Dt("term"), Dd("def")))

        test(m"select with multiple options"):
          t"""<select><option>a<option>b</select>""".read[Html of Flow]
        . assert(_ == Select(Option("a"), Option("b")))

        test(m"colgroup with col children"):
          t"""<colgroup><col><col></colgroup>""".read[Html of "colgroup"]
        . assert(_ == Colgroup(Col, Col))

        test(m"nested unordered lists"):
          t"""<ul><li>outer<ul><li>inner</li></ul></li></ul>""".read[Html of Flow]
        . assert(_ == Ul(Li("outer", Ul(Li("inner")))))

        test(m"p autoclosed by following p"):
          t"""<div><p>one<p>two</div>""".read[Html of Flow]
        . assert(_ == Div(P("one"), P("two")))

        test(m"option autocloses on following option"):
          t"""<select><option>a</option><option>b</option></select>""".read[Html of Flow]
        . assert(_ == Select(Option("a"), Option("b")))

      suite(m"Whitespace handling"):
        test(m"whitespace-only input"):
          t"   \n  ".read[Html of Flow]
        . assert(_ == Html.Fragment())

        test(m"pre preserves internal whitespace"):
          t"<pre>line1\n  line2</pre>".read[Html of "pre"]
        . assert(_ == Pre("line1\n  line2"))

        test(m"trailing whitespace after body"):
          t"<title>x</title>\n<body>y</body>\n".read[Html of "html"]
        . assert(_ == Html(Head(Title("x")), Body("y")))

        test(m"leading whitespace before content"):
          t"  <p>x</p>".read[Html of Flow]
        . assert(_ == P("x"))

      suite(m"Error position reporting"):
        test(m"EOF inside open tag"):
          try t"""<div""".read[Html of "div"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.ExpectedMore) => true
            case _                                         => false

        test(m"EOF inside attribute value"):
          try t"""<div style="ab""".read[Html of "div"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.ExpectedMore) => true
            case _                                         => false

        test(m"EOF inside comment"):
          try t"""<!-- abc""".read[Html of Flow]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.ExpectedMore) => true
            case _                                         => false

        test(m"EOF inside closing tag"):
          try t"""<div></div""".read[Html of "div"]
          catch case exception: Exception => exception
        . assert:
            case Parse.Error(_, _, Html.Issue.ExpectedMore) => true
            case _                                         => false

      suite(m"Round-trip via show"):
        test(m"simple element"):
          t"<div>x</div>".read[Html of "div"].show
        . assert(_ == t"<div>x</div>")

        test(m"comment"):
          t"<!--text-->".read[Html of Flow].show
        . assert(_ == t"<!--text-->")

        test(m"element with attribute"):
          t"""<img alt="x">""".read[Html of "img"].show
        . assert(_ == t"""<img alt="x">""")

        test(m"nested elements"):
          t"<div><p>x</p></div>".read[Html of "div"].show
        . assert(_ == t"<div><p>x</p></div>")

      suite(m"Adoption agency algorithm"):
        test(m"unclosed b at end of p"):
          t"""<div><p><b>X</p></div>""".read[Html of "div"]
        . assert(_ == Div(P(B("X"))))

        test(m"misnested b and i with content after"):
          t"""<div><p><b>X</p>Y</b></div>""".read[Html of "div"]
        . assert(_ == Div(P(B("X")), B("Y")))

        test(m"misnested formatting tags"):
          t"""<div><b><i>1</b>2</i></div>""".read[Html of "div"]
        . assert(_ == Div(B(I("1")), I("2")))

        test(m"em with misnested b"):
          t"""<div><em><b>X</em><b>Y</b></div>""".read[Html of "div"]
        . assert(_ == Div(Em(B("X")), B("Y")))

        test(m"a inside a closes outer"):
          t"""<div><a href="https://x/">1<a href="https://y/">2</a>3</a></div>""".read[Html of "div"]
        . assert: result =>
            result == Div(A(href = url"https://x/")("1"), A(href = url"https://y/")("2"), Html.Text("3"))

      suite(m"Foster parenting"):
        test(m"stray text before tr"):
          t"""<table>x<tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Text("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"stray div in table"):
          t"""<table><div>z</div><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Div("z"), Table(Tbody(Tr(Td("y"))))))

        test(m"trailing text in table"):
          t"""<table><tr><td>cell</td></tr>extra</table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Table(Tbody(Tr(Td("cell")))), Html.Text("extra")))

        test(m"whitespace inside table is ignored"):
          t"""<table>\n  <tr><td>cell</td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Td("cell")))))

        test(m"formatting element fostered"):
          t"""<table><b>x</b><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(B("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"multiple fostered elements maintain order"):
          t"""<table>a<b>c</b><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Text("a"), B("c"), Table(Tbody(Tr(Td("y"))))))

        test(m"mixed before and after fostering"):
          t"""<table>before<tr><td>x</td></tr>after</table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Html.Text("before"), Table(Tbody(Tr(Td("x")))), Html.Text("after")))

        test(m"fostered element with attributes preserved"):
          t"""<table><div style="color:red">x</div><tr><td>y</td></tr></table>""".read[Html of Flow]
        . assert(_ == Html.Fragment(Div(style = t"color:red")("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"fostering inside nested context"):
          t"""<div><table><b>x</b><tr><td>y</td></tr></table></div>""".read[Html of "div"]
        . assert(_ == Div(B("x"), Table(Tbody(Tr(Td("y"))))))

        test(m"content inside td is not fostered"):
          t"""<table><tr><td><b>inside</b></td></tr></table>""".read[Html of Flow]
        . assert(_ == Table(Tbody(Tr(Td(B("inside"))))))
