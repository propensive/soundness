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
package cataclysm

import soundness.*



import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics

import cataclysm.Css.Syntax
import Css.Node.*
import proscenium.dysasymptotics.linearSize
import cataclysm.Selector
  . { AttributeMatcher, AttributeTest, Combinator, Compound, Prefix, PseudoArgument, Simple }
import cataclysm.Css.Outcome

object Tests extends Suite("css", m"Cataclysm Tests"):
  // ── CSS-structure helpers ───────────────────────────────────────────────
  def decl(key: Text, value: Text): Css.Node = Declaration(key, value)
  def at(name: Text, prelude: Text, body: Css.Node*): Css.Node =
    At(name, prelude, body)

  def rule(selector: Text, body: Css.Node*): Css.Node =
    Rule(SelectorParser.parse(selector), body)

  // ── selector helpers ────────────────────────────────────────────────────
  def parse(text: Text): SelectorList = SelectorParser.parse(text)
  def sl(parts: Selector*): SelectorList = SelectorList(parts)
  def cx(head: Compound, rest: (Combinator, Compound)*): Selector = Selector(Unset, head, rest)
  def rel(lead: Combinator, head: Compound): Selector = Selector(lead, head, Nil)
  def cpd(parts: Simple*): Compound = Compound(parts)
  def typ(name: Text): Simple = Simple.Type(Unset, name)
  def cls(name: Text): Simple = Simple.Class(Name[CssClass](name))
  def hid(name: Text): Simple = Simple.Id(Name[DomId](name))
  def uni: Simple = Simple.Universal(Unset)
  def pc(name: Text): Simple = Simple.PseudoClass(name, Unset)

  val desc: Combinator = Combinator.Descendant
  val child: Combinator = Combinator.Child
  val next: Combinator = Combinator.NextSibling
  val subseq: Combinator = Combinator.SubsequentSibling
  val col: Combinator = Combinator.Column

  // ── value-definition-syntax helpers ──────────────────────────────────────
  def vp(text: Text): Css.Syntax = SyntaxParser.parse(text)
  def kw(name: Text): Css.Syntax = Css.Syntax.Keyword(name)
  def ty(name: Text): Css.Syntax = Css.Syntax.Type(name, Unset)

  // ── value-tokenizer helpers ──────────────────────────────────────────────
  def vt(text: Text): List[ValueToken] = ValueTokenizer.tokens(text)
  val ws: ValueToken = ValueToken.Whitespace
  def num(n: Int): ValueToken = ValueToken.Number(n, true, n.show)
  def dim(n: Int, unit: Text): ValueToken =
    ValueToken.Dimension(n, unit, (n.tt.s+unit.s).tt)

  // ── value-matcher helpers ────────────────────────────────────────────────
  def vm(property: Text, value: Text): Optional[Outcome] =
    Css.Property.of(property).let(Css.Syntax.Matcher.check(_, value))

  def vmatch(grammar: Css.Syntax, value: Text): Outcome = Css.Syntax.Matcher.check(grammar, value)

  def run(): Unit =
    suite(m"CSS parsing"):
      test(m"a single flat rule with one declaration"):
        t"a { color: red; }".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"color", t"red"))))

      test(m"multiple declarations in one rule"):
        t"p { margin: 0; padding: 1px; }".read[Css].rules
      . assert(_ == List(rule(t"p", decl(t"margin", t"0"), decl(t"padding", t"1px"))))

      test(m"a final declaration without a trailing semicolon"):
        t"a { color: red }".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"color", t"red"))))

      test(m"nested rules are supported"):
        t"a { color: red; & b { color: blue } }".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"color", t"red"), rule(t"& b", decl(t"color", t"blue")))))

      val media = at(t"media", t"screen and (min-width: 700px)", rule(t"a", decl(t"color", t"red")))

      test(m"an at-rule block keeps its full prelude"):
        t"@media screen and (min-width: 700px) { a { color: red } }".read[Css].rules
      . assert(_ == List(media))

      test(m"an at-rule statement has no body"):
        t"""@import url("x.css");""".read[Css].rules
      . assert(_ == List(At(t"import", t"""url("x.css")""", Unset)))

      test(m"comments are stripped from selectors and values"):
        t"a /* x */ { color: /* y */ red }".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"color", t"red"))))

      test(m"a colon inside parentheses does not split a declaration"):
        t"a { background-image: url(http://e.com/i.png) }".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"background-image", t"url(http://e.com/i.png)"))))

      test(m"a semicolon inside a string does not terminate the value"):
        t"""a { content: "a;b" }""".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"content", t"\"a;b\""))))

    suite(m"Simple selectors"):
      test(m"a type selector"):
        parse(t"div")
      . assert(_ == sl(cx(cpd(typ(t"div")))))

      test(m"a class selector"):
        parse(t".header")
      . assert(_ == sl(cx(cpd(cls(t"header")))))

      test(m"an id selector"):
        parse(t"#main")
      . assert(_ == sl(cx(cpd(hid(t"main")))))

      test(m"a universal selector"):
        parse(t"*")
      . assert(_ == sl(cx(cpd(uni))))

      test(m"the nesting selector"):
        parse(t"&")
      . assert(_ == sl(cx(cpd(Simple.Nesting))))

      test(m"a compound of type, class and id"):
        parse(t"a.button#go")
      . assert(_ == sl(cx(cpd(typ(t"a"), cls(t"button"), hid(t"go")))))

      test(m"the nesting selector with a class"):
        parse(t"&.active")
      . assert(_ == sl(cx(cpd(Simple.Nesting, cls(t"active")))))

    suite(m"Combinators"):
      test(m"a descendant combinator"):
        parse(t"a b")
      . assert(_ == sl(cx(cpd(typ(t"a")), (desc, cpd(typ(t"b"))))))

      test(m"a child combinator with spaces"):
        parse(t"a > b")
      . assert(_ == sl(cx(cpd(typ(t"a")), (child, cpd(typ(t"b"))))))

      test(m"a child combinator without spaces"):
        parse(t"a>b")
      . assert(_ == sl(cx(cpd(typ(t"a")), (child, cpd(typ(t"b"))))))

      test(m"a next-sibling combinator"):
        parse(t"a + b")
      . assert(_ == sl(cx(cpd(typ(t"a")), (next, cpd(typ(t"b"))))))

      test(m"a subsequent-sibling combinator"):
        parse(t"a ~ b")
      . assert(_ == sl(cx(cpd(typ(t"a")), (subseq, cpd(typ(t"b"))))))

      test(m"a column combinator"):
        parse(t"col || td")
      . assert(_ == sl(cx(cpd(typ(t"col")), (col, cpd(typ(t"td"))))))

      val complex3 =
        sl(cx(cpd(typ(t"ul"), cls(t"nav")), (child, cpd(typ(t"li"))), (desc, cpd(typ(t"a")))))

      test(m"a three-compound complex selector"):
        parse(t"ul.nav > li a")
      . assert(_ == complex3)

      test(m"a comma-separated selector list"):
        parse(t"a, .b")
      . assert(_ == sl(cx(cpd(typ(t"a"))), cx(cpd(cls(t"b")))))

    suite(m"Attribute selectors"):
      val exactTest = AttributeTest(AttributeMatcher.Exact, t"\"text\"", Unset)
      val prefixTest = AttributeTest(AttributeMatcher.Prefix, t"\"https\"", Unset)
      val substringTest = AttributeTest(AttributeMatcher.Substring, t"puck", Unset)
      val modifierTest = AttributeTest(AttributeMatcher.Exact, t"\"x\"", 'i')

      test(m"attribute presence"):
        parse(t"[disabled]")
      . assert(_ == sl(cx(cpd(Simple.Attribute(Unset, t"disabled", Unset)))))

      test(m"an exact attribute match with a quoted value"):
        parse(t"""[type="text"]""")
      . assert(_ == sl(cx(cpd(Simple.Attribute(Unset, t"type", exactTest)))))

      test(m"a prefix attribute match"):
        parse(t"""[href^="https"]""")
      . assert(_ == sl(cx(cpd(Simple.Attribute(Unset, t"href", prefixTest)))))

      test(m"a substring attribute match with an unquoted value"):
        parse(t"[data*=puck]")
      . assert(_ == sl(cx(cpd(Simple.Attribute(Unset, t"data", substringTest)))))

      test(m"an attribute match with a case-insensitive modifier"):
        parse(t"""[lang="x" i]""")
      . assert(_ == sl(cx(cpd(Simple.Attribute(Unset, t"lang", modifierTest)))))

    suite(m"Namespaces"):
      test(m"a namespaced type selector"):
        parse(t"svg|rect")
      . assert(_ == sl(cx(cpd(Simple.Type(Prefix.Named(t"svg"), t"rect")))))

      test(m"an any-namespace type selector"):
        parse(t"*|a")
      . assert(_ == sl(cx(cpd(Simple.Type(Prefix.Any, t"a")))))

      test(m"a default-namespace type selector"):
        parse(t"|a")
      . assert(_ == sl(cx(cpd(Simple.Type(Prefix.Default, t"a")))))

    suite(m"Pseudo-classes and pseudo-elements"):
      val notArg = PseudoArgument.Selectors(sl(cx(cpd(cls(t"a"))), cx(cpd(cls(t"b")))))
      val hasArg = PseudoArgument.Selectors(sl(rel(child, cpd(typ(t"img")))))

      test(m"a simple pseudo-class"):
        parse(t"a:hover")
      . assert(_ == sl(cx(cpd(typ(t"a"), pc(t"hover")))))

      test(m"a pseudo-element"):
        parse(t"p::before")
      . assert(_ == sl(cx(cpd(typ(t"p"), Simple.PseudoElement(t"before", Unset)))))

      test(m":not() takes a selector list"):
        parse(t":not(.a, .b)")
      . assert(_ == sl(cx(cpd(Simple.PseudoClass(t"not", notArg)))))

      test(m":has() takes a relative selector list"):
        parse(t":has(> img)")
      . assert(_ == sl(cx(cpd(Simple.PseudoClass(t"has", hasArg)))))

      test(m":lang() keeps its argument as raw text"):
        parse(t":lang(en)")
      . assert(_ == sl(cx(cpd(Simple.PseudoClass(t"lang", PseudoArgument.Raw(t"en"))))))

    suite(m"An+B"):
      def nth(text: Text): PseudoArgument =
        // `Optional[Optional[T]]` collapses to `Optional[T]` (the union absorbs), so the
        // chained `prim`s need no flattening, and `Unset` falls to the default arm. The
        // middle `head` is `Selector`'s field, not a list operation.
        parse(text).selectors.head.let(_.head.parts.head) match
          case Simple.PseudoClass(_, argument: PseudoArgument) => argument
          case _                                               => PseudoArgument.Raw(t"")

      val ofList = sl(cx(cpd(cls(t"x"))))

      test(m"odd keyword"):
        nth(t":nth-child(odd)")
      . assert(_ == PseudoArgument.Nth(2, 1, Unset))

      test(m"even keyword"):
        nth(t":nth-child(even)")
      . assert(_ == PseudoArgument.Nth(2, 0, Unset))

      test(m"a bare integer"):
        nth(t":nth-child(5)")
      . assert(_ == PseudoArgument.Nth(0, 5, Unset))

      test(m"an an+b expression"):
        nth(t":nth-child(2n+1)")
      . assert(_ == PseudoArgument.Nth(2, 1, Unset))

      test(m"an an+b expression with spaces"):
        nth(t":nth-child(2n + 1)")
      . assert(_ == PseudoArgument.Nth(2, 1, Unset))

      test(m"a negative coefficient"):
        nth(t":nth-child(-n+3)")
      . assert(_ == PseudoArgument.Nth(-1, 3, Unset))

      test(m"an of-clause"):
        nth(t":nth-child(2n of .x)")
      . assert(_ == PseudoArgument.Nth(2, 0, ofList))

    suite(m"Selector errors"):
      test(m"an empty selector is rejected"):
        capture[Css.Error](parse(t"")).reason
      . assert(_ == Css.Error.Reason.EmptySelector)

      test(m"unexpected trailing input is rejected"):
        capture[Css.Error](parse(t"a!")).reason
      . assert(_ == Css.Error.Reason.UnexpectedChar('!'))

    suite(m"Fonts"):
      import formatting.compactCssFormatting

      case class Link(text: Text)
      given Link is Abstractable across Urls to Text = _.text
      val inter = Typeface["Inter"]

      test(m"A face's declarations name its family, weight and style"):
        inter.bold.italic.style.text
      . assert(_ == t"font-family: \"Inter\"; font-weight: 700; font-style: italic")

      test(m"A generic family is not quoted"):
        Typeface.SansSerif.face.style.text
      . assert(_ == t"font-family: sans-serif; font-weight: 400")

      test(m"Variations and features are low-level settings"):
        inter.face.varying(Face.Variation.Axis.OpticalSize, 14.0).disabling(Face.Feature.Ligatures)
        . style.text
      . assert(_ == t"font-family: \"Inter\"; font-weight: 400; font-variation-settings: "+
            t"\"opsz\" 14.0; font-feature-settings: \"liga\" 0")

      test(m"A linked provision is a @font-face with its declared coverage"):
        given (Typeface of "Inter") is Typesettable in Web =
          Web.linked
            ( Link(t"https://x/inter.woff2"),
              Font.Coverage(weights = Face.Weight.Thin to Face.Weight.Black, italic = true),
              Typesettable.Source.Format.Woff2 )

        Css.fontFace(Web.font(inter.bold)).show
      . assert(_ == t"""@font-face{font-family:"Inter";src:url("https://x/inter.woff2") format("woff2");font-weight:100 900;}""")

      test(m"A stylesheet provision is imported"):
        given (Typeface of "Roboto") is Typesettable in Web =
          Web.imported(Link(t"https://fonts/css"), Font.Coverage.Unknown)

        Css.fontFace(Web.font(Typeface["Roboto"].face)).show
      . assert(_ == t"""@import url("https://fonts/css");""")

      test(m"A local provision names the installed font"):
        given (Typeface of "Menlo") is Typesettable in Web = Web.local()
        Css.fontFace(Web.font(Typeface["Menlo"].face)).show
      . assert(_ == t"""@font-face{font-family:"Menlo";src:local("Menlo");}""")

      test(m"An embedded font is a data URI"):
        given (Typeface of "Emb") is Typesettable in Medium =
          Typesettable.embedded(Sfnt(Array.fill[Byte](12)(0)))

        Css.fontFace(Web.font(Typeface["Emb"].face)).show
      . assert(_ == t"""@font-face{font-family:"Emb";src:url(data:font/ttf;base64,AAAAAAAAAAAAAAAA) format("truetype");}""")

      test(m"A generic family needs no rule"):
        Css.fontFace(Web.sansSerifFont).show
      . assert(_ == t"")

      test(m"Each typeface's rules appear once"):
        given (Typeface of "Menlo") is Typesettable in Web = Web.local()
        val menlo = Typeface["Menlo"]
        Css.fontFaces(Web.font(menlo.face), Web.font(menlo.bold)).show
      . assert(_ == t"""@font-face{font-family:"Menlo";src:local("Menlo");}""")

      test(m"A typeface without a provision cannot be a web font"):
        demilitarize:
          Web.font(Typeface["Nope"].face)
        . exists(_.error)
      . assert(_ == true)

    suite(m"Property validation"):
      test(m"a known property is accepted"):
        t"a { color: red }".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"color", t"red"))))

      test(m"an unknown property is rejected"):
        capture[Css.Errors](t"a { colour: red }".read[Css]).errors.head.let(_.reason)
      . assert(_ == Css.Error.Reason.UnknownProperty(t"colour"))

      test(m"errors from several declarations accumulate"):
        capture[Css.Errors](t"a { colour: red; bogus: 1px }".read[Css]).errors.size
      . assert(_ == 2)

      test(m"an invalid value is reported"):
        capture[Css.Errors](t"a { width: notalength }".read[Css]).errors.size
      . assert(_ == 1)

      test(m"a var() value passes validation"):
        t"a { width: var(--w) }".read[Css].rules.size
      . assert(_ == 1)

      test(m"a custom property is accepted"):
        t"a { --my-color: red }".read[Css].rules
      . assert(_ == List(rule(t"a", decl(t"--my-color", t"red"))))

      test(m"a known property's value grammar is loaded"):
        Css.Property.of(t"color").let(_.syntax)
      . assert(_ == t"<color>")

      test(m"an unknown property has no definition"):
        Css.Property.of(t"colour").absent
      . assert(_ == true)

    suite(m"Value Definition Css.Syntax"):
      test(m"a primitive type"):
        vp(t"<color>")
      . assert(_ == ty(t"color"))

      test(m"a keyword"):
        vp(t"auto")
      . assert(_ == kw(t"auto"))

      test(m"alternatives with the bar combinator"):
        vp(t"<length> | auto")
      . assert(_ == Css.Syntax.OneOf(List(ty(t"length"), kw(t"auto"))))

      test(m"the any-order double-bar combinator"):
        vp(t"<line-width> || <line-style> || <color>")
      . assert(_ == Css.Syntax.AnyOf(List(ty(t"line-width"), ty(t"line-style"), ty(t"color"))))

      test(m"the all-of double-ampersand combinator"):
        vp(t"<a> && <b>")
      . assert(_ == Css.Syntax.AllOf(List(ty(t"a"), ty(t"b"))))

      test(m"juxtaposition is a sequence"):
        vp(t"<a> <b>")
      . assert(_ == Css.Syntax.Sequence(List(ty(t"a"), ty(t"b"))))

      test(m"the optional multiplier"):
        vp(t"<a>?")
      . assert(_ == Css.Syntax.Repeated(ty(t"a"), 0, 1, false))

      test(m"the star multiplier"):
        vp(t"<a>*")
      . assert(_ == Css.Syntax.Repeated(ty(t"a"), 0, Unset, false))

      test(m"the plus multiplier"):
        vp(t"<a>+")
      . assert(_ == Css.Syntax.Repeated(ty(t"a"), 1, Unset, false))

      test(m"a range multiplier"):
        vp(t"<a>{1,4}")
      . assert(_ == Css.Syntax.Repeated(ty(t"a"), 1, 4, false))

      test(m"the comma-separated-list multiplier"):
        vp(t"<a>#")
      . assert(_ == Css.Syntax.Repeated(ty(t"a"), 1, Unset, true))

      test(m"a bounded comma-separated list"):
        vp(t"<a>#{1,4}")
      . assert(_ == Css.Syntax.Repeated(ty(t"a"), 1, 4, true))

      test(m"a bracketed group with a multiplier"):
        vp(t"[ <a> | <b> ]?")
      . assert(_ == Css.Syntax.Repeated(Css.Syntax.OneOf(List(ty(t"a"), ty(t"b"))), 0, 1, false))

      test(m"functional notation"):
        vp(t"rgb( <number>#{3} )")
      . assert(_ == Css.Syntax.Function(t"rgb", Css.Syntax.Repeated(ty(t"number"), 3, 3, true)))

      test(m"a property reference"):
        vp(t"<'border-width'>")
      . assert(_ == Css.Syntax.Property(t"border-width"))

      test(m"a bounded type keeps its range as raw text"):
        vp(t"<integer [1,4]>")
      . assert(_ == Css.Syntax.Type(t"integer", t"1,4"))

      test(m"a literal slash in a sequence"):
        vp(t"<a> / <b>")
      . assert(_ == Css.Syntax.Sequence(List(ty(t"a"), Css.Syntax.Literal(t"/"), ty(t"b"))))

      test(m"the bar combinator is looser than juxtaposition"):
        vp(t"<a> <b> | <c>")
      . assert(_ == Css.Syntax.OneOf(List(Css.Syntax.Sequence(List(ty(t"a"), ty(t"b"))), ty(t"c"))))

      test(m"every property's value grammar parses"):
        Css.Property.list.map(_.grammar).size
      . assert(_ == 663)

    suite(m"Value tokenizer"):
      // Written out rather than concatenated: `List` here is the test module's stdlib
      // alias, and a concatenation would mix it with the opaque prelude `List`.
      val rgbTokens: List[ValueToken] =
        List( ValueToken.Function(t"rgb"), num(1), ValueToken.Comma, ws, num(2), ValueToken.Comma,
              ws, num(3), ValueToken.Close )

      val calcTokens: List[ValueToken] =
        List( ValueToken.Function(t"calc"), dim(1, t"px"), ws, ValueToken.Delim('+'), ws,
              dim(2, t"px"), ValueToken.Close )

      test(m"an identifier"):
        vt(t"auto")
      . assert(_ == List(ValueToken.Ident(t"auto")))

      test(m"a dimension"):
        vt(t"10px")
      . assert(_ == List(dim(10, t"px")))

      test(m"a percentage"):
        vt(t"50%")
      . assert(_ == List(ValueToken.Percentage(50, t"50%")))

      test(m"a signed integer"):
        vt(t"-3")
      . assert(_ == List(ValueToken.Number(-3, true, t"-3")))

      test(m"a fractional number"):
        vt(t"1.5")
      . assert(_ == List(ValueToken.Number(1.5, false, t"1.5")))

      test(m"a hash"):
        vt(t"#ff0000")
      . assert(_ == List(ValueToken.Hash(t"ff0000")))

      test(m"a quoted string"):
        vt(t""""hello"""")
      . assert(_ == List(ValueToken.Quoted(t"hello")))

      test(m"a space-separated sequence"):
        vt(t"1px solid red")
      . assert(_ == List(dim(1, t"px"), ws, ValueToken.Ident(t"solid"), ws, ValueToken.Ident(t"red")))

      test(m"functional notation"):
        vt(t"rgb(1, 2, 3)")
      . assert(_ == rgbTokens)

      test(m"em is a unit, not an exponent"):
        vt(t"1em")
      . assert(_ == List(dim(1, t"em")))

      test(m"scientific notation is one number"):
        vt(t"1e3")
      . assert(_ == List(ValueToken.Number(1000, false, t"1e3")))

      test(m"a slash is a delimiter"):
        vt(t"12px/1.5")
      . assert(_ == List(dim(12, t"px"), ValueToken.Delim('/'), ValueToken.Number(1.5, false, t"1.5")))

      test(m"an unquoted url"):
        vt(t"url(http://e.com/i.png)")
      . assert(_ == List(ValueToken.Url(t"http://e.com/i.png")))

      test(m"a quoted url is a function"):
        vt(t"""url("x.png")""")
      . assert(_ == List(ValueToken.Function(t"url"), ValueToken.Quoted(t"x.png"), ValueToken.Close))

      test(m"a custom-property reference inside var()"):
        vt(t"var(--my-color)")
      . assert(_ == List(ValueToken.Function(t"var"), ValueToken.Ident(t"--my-color"), ValueToken.Close))

      test(m"calc with spaced operators"):
        vt(t"calc(1px + 2px)")
      . assert(_ == calcTokens)

    suite(m"Value matching"):
      val numbers = Css.Syntax.OneOf(List(kw(t"auto"), ty(t"length")))

      test(m"a keyword value is valid"):
        vm(t"color", t"red")
      . assert(_ == Outcome.Valid)

      test(m"a length value is valid"):
        vm(t"width", t"10px")
      . assert(_ == Outcome.Valid)

      test(m"a unitless zero is a valid length"):
        vm(t"margin", t"0")
      . assert(_ == Outcome.Valid)

      test(m"a var() value is always valid"):
        vm(t"width", t"var(--w)")
      . assert(_ == Outcome.Valid)

      test(m"a calc() value is accepted where a length is expected"):
        vm(t"width", t"calc(100% - 10px)")
      . assert(_ == Outcome.Valid)

      test(m"a matching keyword in a hand-built grammar"):
        vmatch(numbers, t"auto")
      . assert(_ == Outcome.Valid)

      test(m"a non-matching value is invalid"):
        vmatch(numbers, t"red")
      . assert(_ == Outcome.Invalid)

      test(m"an unimplemented type is unsupported"):
        vmatch(Css.Syntax.Type(t"frobnicate", Unset), t"anything")
      . assert(_ == Outcome.Unsupported(List(t"frobnicate")))

      test(m"a sequence of lengths"):
        vmatch(Css.Syntax.Sequence(List(ty(t"length"), ty(t"length"))), t"1px 2px")
      . assert(_ == Outcome.Valid)

      test(m"any-order matching with the double-ampersand"):
        vmatch(Css.Syntax.AnyOf(List(kw(t"a"), kw(t"b"))), t"b a")
      . assert(_ == Outcome.Valid)

      test(m"a comma-separated repeat"):
        vmatch(Css.Syntax.Repeated(ty(t"length"), 1, Unset, true), t"1px, 2px, 3px")
      . assert(_ == Outcome.Valid)

      test(m"the global keyword inherit is valid for any property"):
        vm(t"color", t"inherit")
      . assert(_ == Outcome.Valid)

      test(m"the global keyword unset is valid for any property"):
        vm(t"width", t"unset")
      . assert(_ == Outcome.Valid)

      test(m"a flex value is valid"):
        vmatch(ty(t"flex"), t"1fr")
      . assert(_ == Outcome.Valid)

      test(m"a ratio value is valid"):
        vmatch(ty(t"ratio"), t"16/9")
      . assert(_ == Outcome.Valid)

      test(m"a single-number ratio is valid"):
        vmatch(ty(t"ratio"), t"1")
      . assert(_ == Outcome.Valid)

    suite(m"Selector names"):
      val css = t".a #b { color: red } @media screen { .c:not(.d) e#f { color: blue } }".read[Css]

      test(m"class names are collected, including nested and inside :not()"):
        css.classes.map(name => name: Text).to[Set]
      . assert(_ == Set(t"a", t"c", t"d"))

      test(m"id names are collected, including nested"):
        css.ids.map(name => name: Text).to[Set]
      . assert(_ == Set(t"b", t"f"))

    suite(m"CSS-checked attributions"):
      given (Styles at "/cataclysm/test.css") = Styles(cp"/cataclysm/test.css")
      import cssBindings.checkedBinding

      test(m"a class name resolves to the class attribute"):
        summon[Attribution of "button"].attribute
      . assert(_ == t"class")

      test(m"an id name resolves to the id attribute"):
        summon[Attribution of "main"].attribute
      . assert(_ == t"id")

      test(m"a class used only in a compound/pseudo selector is found"):
        summon[Attribution of "warning"].attribute
      . assert(_ == t"class")

      test(m"an unknown name fails to compile"):
        demilitarize:
          summon[Attribution of "absent"].attribute
        . map(_.message)
      . assert(_.exists(_.contains("not a class or id")))

      test(m"a name that is both a class and an id fails to compile"):
        demilitarize:
          summon[Attribution of "dual"].attribute
        . map(_.message)
      . assert(_.exists(_.contains("both a class and an id")))

    suite(m"CSS errors"):
      test(m"an unterminated comment is reported"):
        capture[Css.Errors](t"a { /* unterminated }".read[Css]).errors.head.let(_.reason)
      . assert(_ == Css.Error.Reason.UnterminatedComment)

      test(m"an unterminated string is reported"):
        capture[Css.Errors](t"""a { content: "x }""".read[Css]).errors.head.let(_.reason)
      . assert(_ == Css.Error.Reason.UnterminatedString)

      test(m"a missing closing brace is reported"):
        capture[Css.Errors](t"a { color: red;".read[Css]).errors.head.let(_.reason)
      . assert(_ == Css.Error.Reason.UnexpectedEnd)

    suite(m"CSS serialization"):
      val complex = t"""ul > li.item:nth-child(2n+1) a[href^="http"] { color: red }""".read[Css]

      val nestedAtText =
        t"@media screen and (min-width: 700px) { a { color: red; & b { color: blue } } }"

      val nestedAt = nestedAtText.read[Css]

      def roundTrip(css: Css): Css =
        import formatting.compactCssFormatting
        css.show.read[Css]

      test(m"compact serialization has no spaces or newlines"):
        import formatting.compactCssFormatting
        t"a { color: red }".read[Css].show
      . assert(_ == t"a{color:red;}")

      test(m"standard serialization indents declarations"):
        import formatting.indentedCssFormatting
        t"a { color: red }".read[Css].show
      . assert(_ == t"a {\n  color: red;\n}\n")

      test(m"a complex selector round-trips through serialization"):
        roundTrip(complex)
      . assert(_ == complex)

      test(m"a nested at-rule round-trips through serialization"):
        roundTrip(nestedAt)
      . assert(_ == nestedAt)

    suite(m"Typed CSS values"):
      def lengthText(value: Css.Value of "length"): Text = value.text
      def colorText(value: Css.Value of "color"): Text = value.text
      def percentageText(value: Css.Value of "percentage"): Text = value.text
      def timeText(value: Css.Value of "time"): Text = value.text
      def angleText(value: Css.Value of "angle"): Text = value.text
      def flexText(value: Css.Value of "flex"): Text = value.text

      test(m"pixels render with a px suffix"):
        lengthText(2.0*Px)
      . assert(_ == t"2px")

      test(m"a fractional em keeps its decimal"):
        lengthText(1.5*Em)
      . assert(_ == t"1.5em")

      test(m"a viewport-height value renders as vh"):
        lengthText(100.0*Vh)
      . assert(_ == t"100vh")

      test(m"a centimetre value renders in millimetres"):
        lengthText(3.0*Cm)
      . assert(_ == t"30mm")

      test(m"a metres-based length always renders in mm"):
        lengthText(2.0*Mm)
      . assert(_ == t"2mm")

      test(m"an Srgb colour renders as a hex triplet"):
        colorText(iridescence.Srgb(1.0, 0.0, 0.0))
      . assert(_ == t"#ff0000")

      test(m"a percentage renders with a percent sign"):
        percentageText(50.0*Pct)
      . assert(_ == t"50%")

      test(m"a millisecond value renders with an ms suffix"):
        timeText(200.0*Ms)
      . assert(_ == t"200ms")

      test(m"a second value renders in milliseconds"):
        timeText(1.5*S)
      . assert(_ == t"1500ms")

      test(m"a degree value renders with a deg suffix"):
        angleText(90.0*Deg)
      . assert(_ == t"90deg")

      test(m"a flex value renders with an fr suffix"):
        flexText(2.0*Fr)
      . assert(_ == t"2fr")

      test(m"adding two different relative units fails to compile"):
        !demilitarize(2.0*Em + 1.0*Vh).nil
      . assert(_ == true)

      test(m"adding a relative and an absolute length fails to compile"):
        !demilitarize(2.0*Px + 3.0*Cm).nil
      . assert(_ == true)

    suite(m"CSS output integrations"):
      test(m"a stylesheet is served with the text/css media type"):
        t"a { color: red }".read[Css].mediaType.show
      . assert(_.starts(t"text/css"))

      test(m"an inline style renders its declarations"):
        Css.Style(color = iridescence.Srgb(1.0, 0.0, 0.0), width = 4.0*Px).text
      . assert(_ == t"color: #ff0000; width: 4px")

      test(m"a camelCase property name becomes kebab-case"):
        Css.Style(borderWidth = 2.0*Px).text
      . assert(_ == t"border-width: 2px")

      test(m"a value of the wrong type fails to compile"):
        demilitarize(Css.Style(color = 4.0*Px)).exists(_.message.contains("not valid for"))
      . assert(_ == true)

      test(m"an unknown property fails to compile"):
        demilitarize(Css.Style(notARealProperty = 4.0*Px)).exists(_.message.contains("known CSS"))
      . assert(_ == true)

      test(m"a global keyword is valid for any property"):
        Css.Style(color = Css.inherit, width = Css.unset).text
      . assert(_ == t"color: inherit; width: unset")

      test(m"a transparent colour keyword renders"):
        Css.Style(color = Css.transparent).text
      . assert(_ == t"color: transparent")

      test(m"a millisecond duration renders in a style"):
        Css.Style(transitionDuration = 200.0*Ms).text
      . assert(_ == t"transition-duration: 200ms")

      test(m"an angle value for a colour property fails to compile"):
        demilitarize(Css.Style(color = 5.0*Deg)).exists(_.message.contains("not valid for"))
      . assert(_ == true)

      test(m"a Css.Style is usable as a Honeycomb style attribute"):
        summon[Css.Style is Attributive to Whatwg.Css]
      . assert(_ => true)

    suite(m"CSS interpolator"):
      val red = iridescence.Srgb(1.0, 0.0, 0.0)
      val width = 4.0*Px

      test(m"a colour substitution in value position"):
        css"a { color: $red }"
      . assert(_ == t"a { color: #ff0000 }".read[Css])

      test(m"an rgb colour literal substitution"):
        css"a { color: ${rgb"#3344ff"} }"
      . assert(_ == t"a { color: #3344ff }".read[Css])

      test(m"a length substitution in value position"):
        css"a { width: $width }"
      . assert(_ == t"a { width: 4px }".read[Css])

      test(m"multiple substitutions in one rule"):
        css"a { color: $red; width: $width }"
      . assert(_ == t"a { color: #ff0000; width: 4px }".read[Css])

      test(m"a substitution inside an at-rule body"):
        css"@media screen { a { width: $width } }"
      . assert(_ == t"@media screen { a { width: 4px } }".read[Css])

      val button = Name[CssClass](t"button")
      val main = Name[DomId](t"main")

      test(m"a CSS class substitution in selector position"):
        css"$button { color: red }"
      . assert(_ == t".button { color: red }".read[Css])

      test(m"a DOM id substitution in selector position"):
        css"$main { color: red }"
      . assert(_ == t"#main { color: red }".read[Css])

      test(m"a class substitution compounded with an element"):
        css"div$button { color: red }"
      . assert(_ == t"div.button { color: red }".read[Css])

      test(m"a selector hole and a value hole in document order"):
        css"$button { color: $red }"
      . assert(_ == t".button { color: #ff0000 }".read[Css])

      test(m"a global keyword substitution in value position"):
        css"a { color: ${Css.inherit} }"
      . assert(_ == t"a { color: inherit }".read[Css])

      test(m"a wrong-typed substitution fails to compile"):
        demilitarize(css"a { color: $width }").exists(_.message.contains("not valid for"))
      . assert(_ == true)

      test(m"a non-name substitution in selector position fails to compile"):
        !demilitarize(css"$width { color: red }").nil
      . assert(_ == true)

      test(m"a substitution mixed with literal text fails to compile"):
        !demilitarize(css"a { margin: $width 0 }").nil
      . assert(_ == true)

    suite(m"CSS interpolator validation"):
      val red = iridescence.Srgb(1.0, 0.0, 0.0)

      test(m"an unknown property in a rule fails to compile"):
        demilitarize(css"a { colour: red }").map(_.message)
      . assert(_.exists(_.contains("colour is not a recognized CSS property")))

      test(m"a bad value in a rule fails to compile"):
        demilitarize(css"a { width: wide }").map(_.message)
      . assert(_.exists(_.contains("wide is not a valid value for the width property")))

      test(m"an unknown property in an inline style fails to compile"):
        demilitarize(css"colour: red").map(_.message)
      . assert(_.exists(_.contains("colour is not a recognized CSS property")))

      test(m"a bad value in an inline style fails to compile"):
        demilitarize(css"color: red; width: wide").map(_.message)
      . assert(_.exists(_.contains("wide is not a valid value for the width property")))

      test(m"a bad value inside a media query fails to compile"):
        demilitarize(css"@media screen { a { width: wide } }").map(_.message)
      . assert(_.exists(_.contains("wide is not a valid value for the width property")))

      test(m"an unknown property is reported at its declaration"):
        demilitarize(css"a { color: red; colour: red }").map(_.focus)
      . assert(_ == List("c"))

      test(m"an unknown property with a substitution fails to compile"):
        demilitarize(css"a { colour: $red }").map(_.message)
      . assert(_.exists(_.contains("colour is not a known CSS property")))

      test(m"a valid declaration beside a substitution compiles"):
        css"a { color: $red; width: 4px }"
      . assert(_ == t"a { color: #ff0000; width: 4px }".read[Css])

      test(m"a custom property takes any value"):
        css"a { --accent: wide }"
      . assert(_ == t"a { --accent: wide }".read[Css])

      test(m"a var() reference is a valid value"):
        css"a { width: var(--gutter) }"
      . assert(_ == t"a { width: var(--gutter) }".read[Css])

      test(m"the descriptors of a font face are not checked as properties"):
        css"""@font-face { font-family: "Inter"; src: url("inter.woff2") }""".rules.size
      . assert(_ == 1)

      test(m"descriptors read at runtime are not checked as properties"):
        t"""@font-face { font-family: "Inter"; src: url("inter.woff2") }""".read[Css].rules.size
      . assert(_ == 1)

      test(m"the font face of the issue reads without error"):
        val source = t"""url("https://propensive.dev/propensity.woff2") format("woff2")"""

        t"""@font-face { font-family: "Propensity"; src: $source; font-display: swap }"""
        . read[Css].rules.size
      . assert(_ == 1)

      test(m"a font source with a keyword format and a local fallback reads"):
        t"""@font-face { src: local("Inter"), url(inter.woff2) format(woff2) tech(variations) }"""
        . read[Css].rules.size
      . assert(_ == 1)

      test(m"the descriptors of a font face which are not properties read"):
        t"@font-face { unicode-range: U+0025-00FF; size-adjust: 90%; ascent-override: normal }"
        . read[Css].rules.size
      . assert(_ == 1)

      test(m"a font face Cataclysm writes reads back"):
        val source = t"""url("https://x/inter.woff2") format("woff2")"""

        t"""@font-face{font-family:"Inter";src:$source;font-weight:100 900;}""".read[Css].rules.size
      . assert(_ == 1)

      test(m"an unknown descriptor of a font face is an error"):
        capture[Css.Errors](t"""@font-face { colour: red }""".read[Css]).errors.map(_.reason)
      . assert(_ == List(Css.Error.Reason.UnknownDescriptor(t"font-face", t"colour")))

      test(m"a property which is not a descriptor of a font face is an error"):
        capture[Css.Errors](t"""@font-face { color: red }""".read[Css]).errors.map(_.reason)
      . assert(_ == List(Css.Error.Reason.UnknownDescriptor(t"font-face", t"color")))

      test(m"a bad value of a descriptor is an error"):
        capture[Css.Errors](t"@font-face { font-display: quickly }".read[Css]).errors.map(_.reason)
      . assert(_ == List(Css.Error.Reason.BadValue(t"font-display", t"quickly")))

      test(m"a page rule takes its descriptors and properties"):
        t"@page { size: A4 landscape; margin: 2cm }".read[Css].rules.size
      . assert(_ == 1)

      test(m"an unknown declaration in a page rule is an unknown property"):
        capture[Css.Errors](t"@page { colour: red }".read[Css]).errors.map(_.reason)
      . assert(_ == List(Css.Error.Reason.UnknownProperty(t"colour")))

      test(m"the declarations of a keyframe are checked as properties"):
        val keyframes = t"@keyframes fade { from { opacity: 0 } to { opacity: clear } }"

        capture[Css.Errors](keyframes.read[Css]).errors.map(_.reason)
      . assert(_ == List(Css.Error.Reason.BadValue(t"opacity", t"clear")))

      test(m"the block of an unknown at-rule is not checked"):
        t"@font-feature-values Inter { @styleset { nice-style: 12 } }".read[Css].rules.size
      . assert(_ == 1)

      test(m"a bad descriptor in a literal fails to compile"):
        demilitarize(css"@font-face { font-display: quickly }").map(_.message)
      . assert(_.exists(_.contains("quickly is not a valid value")))

      test(m"every bundled descriptor has a grammar which parses"):
        Css.Property.descriptorList.map(_(1).grammar).size
      . assert(_ == 36)

      test(m"a rule after a descriptor block is still checked"):
        capture[Css.Errors](t"""@font-face { src: url("x") } a { colour: red }""".read[Css])
        . errors.map(_.reason)
      . assert(_ == List(Css.Error.Reason.UnknownProperty(t"colour")))

      test(m"a validation error is reported at the start of its declaration"):
        capture[Css.Errors](t"a {\n  color: red;\n  colour: red;\n}".read[Css])
        . errors.map: error => (error.line.n0, error.column.n0)
      . assert(_ == List((2, 2)))

    suite(m"CSS interpolator result type"):
      val width = 4.0*Px

      test(m"bare declarations produce an inline style set"):
        css"color: red; width: 4px".text
      . assert(_ == t"color: red; width: 4px")

      test(m"a substitution in a bare declaration is checked and rendered"):
        css"width: $width".text
      . assert(_ == t"width: 4px")

      test(m"a rule produces a stylesheet"):
        css"a { color: red }".rules
      . assert(_ == t"a { color: red }".read[Css].rules)

      test(m"a bare style set is statically a Css.Style, not a stylesheet"):
        !demilitarize(css"color: red".rules).nil
      . assert(_ == true)

      test(m"a stylesheet is statically a Css, not an inline style set"):
        !demilitarize(css"a { color: red }".text).nil
      . assert(_ == true)

    suite(m"Joining CSS with +"):
      val width = 4.0*Px

      test(m"two stylesheets join into one"):
        (css"a { color: red }" + css"b { color: blue }").rules
      . assert(_ == t"a { color: red } b { color: blue }".read[Css].rules)

      test(m"two inline style sets join into one"):
        (css"color: red" + css"width: $width").text
      . assert(_ == t"color: red; width: 4px")

    suite(m"Compile-time error positioning"):
      test(m"an unterminated string clamps onto the last character"):
        demilitarize:
          css"color: red; background': blue"
        . map(_.focus)
      . assert(_ == List("e"))

      test(m"an invalid-CSS message gives the reason"):
        demilitarize:
          css"""p { color: red /* unterminated"""
        . map(_.message)
      . assert(_.head.lay(false)(_.contains("a comment was not terminated")))

      test(m"an invalid-CSS message does not say where in words"):
        demilitarize:
          css"""p { color: red /* unterminated"""
        . map(_.message)
      . assert(_.head.lay(false)(!_.contains("line")))
