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

import scala.language.dynamics

import anticipation.*
import contextual.*
import contingency.*
import denominative.*
import proscenium.dysasymptotics.linearSize
import fulminate.*
import gesticulate.*
import gossamer.*
import parasite.*
import prepositional.*
import quantitative.*
import rudiments.*
import spectacular.*
import symbolism.*
import turbulence.*
import vacuous.*
import zephyrine.*

object Css:
  object Property:
    // Every known CSS property, from the string tables compiled from the bundled dataset at build
    // time (`CssData`); only each entry's `syntax` is kept.
    lazy val list: List[Css.Property] = table(CssData.propertyNames, CssData.propertySyntaxes)

    private def table(names: Array[String], syntaxes: Array[String]): List[Css.Property] =
      List.tabulate(names.length): index =>
        Css.Property(names.readUnchecked(index).tt, syntaxes.readUnchecked(index).tt)

    // The same properties keyed by name in a `Dictionary` for fast lookup.
    lazy val all: Dictionary[Css.Property] =
      val pairs = list.map: property => (property.name, property)

      Dictionary(pairs*)

    // The definition of the named property, or `Unset` if it is not a recognized
    // CSS property. Custom properties (names beginning with `--`) are the caller's
    // responsibility — they are valid but have no definition here.
    def of(name: Text): Optional[Css.Property] = all(name)

    // The grammar of `src` in `@font-face` in the dataset admits only the quoted form of a
    // format, `format("woff2")`. CSS Fonts 4 also has the keyword form, `format(woff2)`, and
    // `tech(…)`, which are in wide use, so that one descriptor's grammar is written here.
    private def fontSource: Text =
      val remote =
        t"<url> [ format( [ <string> | <custom-ident> ]# ) ]? [ tech( <custom-ident># ) ]?"

      t"[ $remote | local( <family-name> ) ]#"

    // Every known descriptor of an at-rule, from the bundled `css/at-rules.json`, keyed as
    // `rule/descriptor` (`font-face/src`). A descriptor is declared like a property, but
    // is valid only in the block of its at-rule, and has a grammar of its own there.
    lazy val descriptors: Dictionary[Css.Property] = Dictionary(descriptorList*)

    private[cataclysm] lazy val descriptorList: List[(Text, Css.Property)] =
      table(CssData.descriptorNames, CssData.descriptorSyntaxes).map: descriptor =>
        val name = descriptor.name.s.substring(descriptor.name.s.indexOf('/') + 1).nn.tt
        val syntax = if descriptor.name == t"font-face/src" then fontSource else descriptor.syntax

        (descriptor.name, Css.Property(name, syntax))

    // The definition of the descriptor `name` of the at-rule `rule` (its name without the
    // `@`), or `Unset` if that at-rule has no such descriptor.
    def descriptor(rule: Text, name: Text): Optional[Css.Property] = descriptors(t"$rule/$name")

    // Whether the at-rule `rule` is one whose block holds descriptors the dataset defines.
    def descriptive(rule: Text): Boolean = rule match
      case t"font-face" | t"counter-style" | t"font-palette-values" | t"page" | t"property"
      | t"view-transition" =>
        true

      case _ =>
        false

  // The definition of a single CSS property, or of a descriptor of an at-rule, taken from the
  // bundled MDN `mdn/data` dataset (`css/properties.json` and `css/at-rules.json`, CC0).
  // `syntax` is the raw value grammar (CSS Value Definition Syntax); `grammar` is its parsed
  // form, computed on demand.
  case class Property(name: Text, syntax: Text) derives Discernible:
    // The bundled dataset's grammars all parse (the test suite checks every entry).
    lazy val grammar: Css.Syntax = unsafely(SyntaxParser.parse(syntax))

  // Reading a stylesheet accumulates every `Css.Error` (unknown property, invalid
  // or unsupported value, …) instead of stopping at the first: the parse runs
  // inside a `track`, and any errors are folded into a single `Css.Errors` raised
  // at the end. A fully-valid stylesheet yields the `Css` with nothing raised. In
  // the companion, so aggregation resolves through implicit scope with no import.
  given aggregable: (Tactic[Css.Errors], Diagnostics) => Css is Aggregable by Text = source =>
    track[Text](Css.Errors(Nil)):
      case error: Css.Error => accrual + error

    . protect:
        CssParser.parse(source, validating = true)

  // Controls how a `Css` tree is serialized. `newlines` puts each rule and declaration on its own
  // indented line; `spaces` adds the cosmetic spaces (after `:` and before `{`). Bundled as
  // `formatting.indentedCssFormatting` and `formatting.compactCssFormatting`.
  object Formatting:
    def apply(newlines: Boolean, spaces: Boolean): Formatting = Basic(newlines, spaces)
    private case class Basic(newlines: Boolean, spaces: Boolean) extends Formatting

  trait Formatting extends zephyrine.Formatting:
    def newlines: Boolean
    def spaces: Boolean

  enum Node derives Discernible:
    case Rule(selector: SelectorList, body: List[Node])
    case Declaration(property: Text, value: Text)
    case At(name: Text, prelude: Text, body: Optional[List[Node]])

  given streamable: (Monitor, Probate, Formatting) => Css is Streamable by Text over Credit = css =>
    val producer = Producer[Text]()

    async:
      write(css)(producer.put(_))
      producer.finish()

    Stream(producer.iterator)

  given showable: Formatting => Css is Showable = css =>
    Producer.collect[Text](): producer => write(css)(producer.put(_))

  // Serializes a `Css` tree back to CSS text, driving `put` once per chunk. Shared by the
  // `Showable` (collect) and `Streamable` (lazy producer) instances above — they differ only in
  // how the sink is driven, so a large stylesheet never needs to be held in memory at once. The
  // output style is chosen by the contextual `Css.Formatting`.
  private def write(css: Css)(put: Text => Unit)(using formatter: Css.Formatting): Unit =
    def newline(indent: Int): Unit = if formatter.newlines then put(indentText(indent))

    def block(body: List[Css.Node], indent: Int): Unit =
      put(if formatter.spaces then t" {" else t"{")

      body.each: child =>
        newline(indent + 1)
        emitNode(child, indent + 1)

      newline(indent)
      put(t"}")

    def emitNode(node: Css.Node, indent: Int): Unit = node match
      case Css.Node.Rule(selector, body) =>
        put(selector.show)
        block(body, indent)

      case Css.Node.Declaration(property, value) =>
        put(property)
        put(if formatter.spaces then t": " else t":")
        put(value)
        put(t";")

      case Css.Node.At(name, prelude, body) =>
        put(t"@$name")
        if prelude != t"" then put(t" $prelude")

        body.lay(put(t";")): nodes => block(nodes, indent)

    var first = true

    css.rules.each: child =>
      if first then first = false else newline(0)
      emitNode(child, 0)

    if formatter.newlines then put(t"\n")

  private def indentText(indent: Int): Text = t"\n${Text.fill(2*indent)(_ => ' ')}"

  // The `css"…"` interpolator: substitutions are checked against the property they
  // sit in (see `internal.expand`). Wired through `contextual` like `x"…"`/`h"…"`.
  // The result type is decided by the content: bare declarations (`css"width: 38px"`)
  // produce a `Css.Style`, a selector-bearing or at-rule body (`css"a { … }"`) a `Css`.
  inline given interpolator: (Css | Css.Style) is Interpolable:
    transparent inline def interpolate[parts <: Tuple, origins <: Tuple]
      ( inline insertions: Any* )
    :   Css | Css.Style =

      ${cataclysm.internal.expand[parts, origins]('insertions)}

  // Stylesheets concatenate their rule lists, so `css"a { … }" + css"b { … }"` is one
  // stylesheet of both rules.
  given addable: Css is Addable by Css to Css =
    Addable: (left, right) => Css(left.rules + right.rules)

  // Serve a stylesheet as an HTTP `text/css` response body (paired with the
  // `Streamable` instance above).
  given media: Css is Media:
    extension (value: Css)
      def mediaType: MediaType = media"text/css"(charset = "UTF-8")

  // A set of declarations for an inline `style="…"` attribute, built with a typed
  // dynamic constructor: `Css.Style(borderWidth = 4.0*Px, color = rgb)`. Property
  // names are camelCase (converted to kebab-case) and each value is checked
  // against the property's grammar at compile time (see `internal.style`).
  object Style extends Dynamic:
    // The private primary constructor suppresses the synthetic constructor proxy,
    // so `Css.Style(borderWidth = …)` routes to `applyDynamicNamed` rather than
    // failing against a positional `apply`. `of` is the factory the macro emits.
    def of(properties: List[(Text, Text)]): Style = new Style(properties)
    def applyDynamic(method: "apply")(): Style = of(Nil)

    inline def applyDynamicNamed(method: "apply")(inline properties: (Label, Any)*): Style =
      ${cataclysm.internal.style('properties)}

    // Inline-style sets concatenate their property lists, so two `Css.Style`s (or two
    // bare `css"…"`s) join into one.
    given addable: Style is Addable by Style to Style =
      Addable: (left, right) => Style.of(left.properties + right.properties)

    // By its properties, in order.
    given discernible: Style is Discernible = Discernible.by[Style](_.properties)

  class Style private (val properties: List[(Text, Text)]):
    // `declaration` is a named method rather than a lambda: an interpolation inside a lambda
    // passed to a collection combinator runs its implicit search while the combinator's element
    // type is still uninstantiated, tripping dotc's `wildApprox` assertion (scala/scala3#24824).
    def text: Text =
      def declaration(name: Text, value: Text): Text = t"$name: $value"
      properties.map { (name, value) => declaration(name, value) }.join(t"; ")

  // A typed CSS value tagged with its value-definition-syntax type (e.g.
  // `Css.Value of "length"`). Native types convert in via `Css.Convertible`; the
  // type is `into`, so a colour or quantity is accepted wherever a value of the
  // matching VDS type is expected.
  object Value:
    def apply(text: Text): Value =
      val text0 = text

      new Value:
        def text: Text = text0

    given converter: [value] => (convertible: value is Css.Convertible)
    =>  Conversion[value, Value of convertible.Topic] = instance =>
      Universal.cast[Value of convertible.Topic](Value(convertible.value(instance)))

  // Render a number for CSS, dropping a redundant `.0` (so `12px`, not `12.0px`).
  // Values are rounded to six decimal places first, so unit conversions (e.g. a
  // length in metres scaled to `mm`) don't leak binary floating-point noise like
  // `30.000000000000004`.
  private[cataclysm] def number(value: Double): Text =
    if !value.isFinite then Text(value)
    else
      val rounded = Math.rint(value*1000000.0)/1000000.0
      if rounded.coincides(rounded.floor) then rounded.toLong.show else Text(rounded)

  // The CSS-wide keywords (valid for every property) and the colour keywords, as
  // typed values for `Css.Style(…)` and `css"…"`, e.g. `Css.Style(color = Css.inherit)`
  // or `css"a { color: ${Css.transparent} }"`. The lowercase accessors avoid the
  // clash a bare `Unset` would have with `vacuous.Unset`.
  enum Keyword derives Discernible:
    case Inherit, Initial, Unset, Revert, RevertLayer

  enum ColorKeyword derives Discernible:
    case Transparent, CurrentColor

  val inherit: Keyword = Keyword.Inherit
  val initial: Keyword = Keyword.Initial
  val unset: Keyword = Keyword.Unset
  val revert: Keyword = Keyword.Revert
  val revertLayer: Keyword = Keyword.RevertLayer
  val transparent: ColorKeyword = ColorKeyword.Transparent
  val currentColor: ColorKeyword = ColorKeyword.CurrentColor

  into trait Value extends Topical:
    def text: Text

  // CssError → Css.Error
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case UnterminatedComment        => m"a comment was not terminated"
        case UnterminatedString         => m"a string literal was not terminated"
        case UnexpectedEnd              => m"the input ended before a rule was closed"
        case UnexpectedChar(char)       => m"the character $char was not expected here"
        case EmptySelector              => m"a selector was expected but none was found"
        case UnknownProperty(name)      => m"$name is not a recognized CSS property"
        case BadValue(property, value)  => m"$value is not a valid value for the $property property"
        case UnsupportedValue(name, _)  => m"the value of $name uses an unsupported type"
        case InvalidName(name)          => m"$name is not a valid CSS identifier"

        case UnknownDescriptor(rule, name) =>
          m"$name is not a recognized descriptor of the @$rule rule"

    enum Reason(val number: Int) extends Clarification derives Discernible:
      case UnterminatedComment         extends Reason(1)
      case UnterminatedString          extends Reason(2)
      case UnexpectedEnd               extends Reason(3)
      case UnexpectedChar(char: Char)  extends Reason(4)
      case EmptySelector               extends Reason(5)
      case UnknownProperty(name: Text) extends Reason(6)
      case BadValue(property: Text, value: Text) extends Reason(7)
      case UnsupportedValue(property: Text, types: List[Text]) extends Reason(8)
      case InvalidName(name: Text) extends Reason(9)
      case UnknownDescriptor(rule: Text, name: Text) extends Reason(10)

  case class Error(reason: Css.Error.Reason, line: Ordinal, column: Ordinal)(using Diagnostics)
  extends fulminate.Error(90, 1, reason.number)
    ( m"invalid CSS at line ${line.n1} column ${column.n1}: $reason" )

  // CssErrors → Css.Errors
  // The aggregate of every `Css.Error` accumulated while reading a stylesheet.
  // `read[Css]` collects all errors rather than stopping at the first, raising
  // this once at the end (or returning the `Css` if there were none).
  // Counting the errors is O(n) on a `List` (hence `linearSize`, imported above), and is only
  // paid when this aggregate error's message is built.
  case class Errors(errors: List[Css.Error])(using Diagnostics)
  extends fulminate.Error(m"the CSS contained ${errors.size} errors"):
    def + (error: Css.Error): Css.Errors = Css.Errors(errors + List(error))

  // CssConvertible → Css.Convertible
  // Records that a native Scala type renders to a CSS value of the value-definition
  // type `Topic` (e.g. `"length"`, `"color"`). A single generic `Conversion` (in
  // `Css.Value`) lifts any such type into a `Css.Value of Topic`, so a new
  // convertible type costs one instance here, not one given per CSS property.
  object Convertible:
    given pixels: (Quantity[Pixels[1]] is Css.Convertible of "length") = dimension(t"px")
    given ems: (Quantity[Ems[1]] is Css.Convertible of "length") = dimension(t"em")
    given rems: (Quantity[Rems[1]] is Css.Convertible of "length") = dimension(t"rem")
    given exs: (Quantity[Exs[1]] is Css.Convertible of "length") = dimension(t"ex")
    given chs: (Quantity[Chs[1]] is Css.Convertible of "length") = dimension(t"ch")
    given vws: (Quantity[ViewportWidths[1]] is Css.Convertible of "length") = dimension(t"vw")
    given vhs: (Quantity[ViewportHeights[1]] is Css.Convertible of "length") = dimension(t"vh")
    given vmins: (Quantity[ViewportMins[1]] is Css.Convertible of "length") = dimension(t"vmin")
    given vmaxes: (Quantity[ViewportMaxes[1]] is Css.Convertible of "length") = dimension(t"vmax")

    // Any physical length (Quantitative's `Distance` dimension) renders in `mm`; CSS
    // reads `cm`/`mm`/etc. consistently, so the rendered unit need not match how the
    // value was written. The value is in metres, hence the factor of 1000.
    given metres: (Quantity[Metres[1]] is Css.Convertible of "length") = dimension(t"mm", 1000)

    given inches: (Quantity[Inches[1]] is Css.Convertible of "length") = dimension(t"in")
    given points: (Quantity[Points[1]] is Css.Convertible of "length") = dimension(t"pt")
    given picas: (Quantity[Picas[1]] is Css.Convertible of "length") = dimension(t"pc")
    given percents: (Quantity[Percents[1]] is Css.Convertible of "percentage") = dimension(t"%")

    // Any colour with a `Chromatic` instance (anticipation's own `Chroma`, and every iridescence
    // colour form through `Color.chromatic`) renders as a hex triplet. The instance is sought for
    // any supertype of the colour, not the colour's own type: iridescence provides its instances
    // for `Color in form`, of which each colour class is a subtype, and the `Css.Style` macro
    // asks for the value's exact type, where the typer could infer a supertype.
    given chromatic: [color] => (chromatic: (? >: color) is Chromatic)
    =>  ( color is Css.Convertible of "color" ) =
      color => hex(chromatic.red(color), chromatic.green(color), chromatic.blue(color))

    // Likewise any time (Quantitative's `Seconds`) renders in `ms`; the value is in seconds,
    // hence the factor of 1000.
    given seconds: (Quantity[Seconds[1]] is Css.Convertible of "time") = dimension(t"ms", 1000)

    given degrees: (Quantity[Degrees[1]] is Css.Convertible of "angle") = dimension(t"deg")
    given radians: (Quantity[Radians[1]] is Css.Convertible of "angle") = dimension(t"rad")
    given turns: (Quantity[Turns[1]] is Css.Convertible of "angle") = dimension(t"turn")
    given flexes: (Quantity[Flexes[1]] is Css.Convertible of "flex") = dimension(t"fr")

    given integer: (Int is Css.Convertible of "integer") = _.show
    given decimal: (Double is Css.Convertible of "number") = Css.number(_)

    given keyword: (Css.Keyword is Css.Convertible of "*") = _ match
      case Css.Keyword.Inherit     => t"inherit"
      case Css.Keyword.Initial     => t"initial"
      case Css.Keyword.Unset       => t"unset"
      case Css.Keyword.Revert      => t"revert"
      case Css.Keyword.RevertLayer => t"revert-layer"

    given colorKeyword: (Css.ColorKeyword is Css.Convertible of "color") = _ match
      case Css.ColorKeyword.Transparent  => t"transparent"
      case Css.ColorKeyword.CurrentColor => t"currentcolor"

    // A quantity rendered as a CSS dimension: its value, scaled, then the unit.
    private def dimension[units <: Measure, topic](unit: Text, scale: Double = 1.0)
    :   (Quantity[units] is Css.Convertible of topic) =

      quantity => t"${Css.number(quantity.value*scale)}$unit"

    private def hex(red: Int, green: Int, blue: Int): Text =
      def channel(value: Int): Text = String.format("%02x", value.max(0).min(255)).nn.tt
      t"#${channel(red)}${channel(green)}${channel(blue)}"

  trait Convertible extends Typeclass, Topical:
    def value(self: Self): Text

  object Syntax:
    // Checks a CSS property value against its `Css.Syntax` grammar. Composite `<type>`s
    // are resolved lazily from the bundled `syntaxes.json` (which expand to keywords,
    // functions and a handful of leaf primitives); leaf primitives (`<length>`,
    // `<color>` parts, …) are matched at the token level. A value containing an
    // arbitrary-substitution function (`var()`, `env()`) is always valid (it is a
    // pending-substitution value). `calc()` and friends are accepted wherever a
    // numeric primitive is expected. Any `<type>` that is neither resolvable nor an
    // implemented primitive yields `Outcome.Unsupported`.
    object Matcher extends SyntaxMatching

  // Syntax → Css.Syntax
  // The CSS Value Definition Syntax (VDS) — the grammar notation in which every
  // property's permitted values are described. A `Syntax` is the parsed form of a
  // grammar string such as `<line-width> || <line-style> || <color>`; it is what a
  // later step matches a concrete value against. Nesting it under `Css` resolves the
  // clash with stenography's `Syntax` that kept it unexported.
  enum Syntax derives Discernible:
    case Keyword(name: Text)                        // a literal identifier, e.g. `auto`
    case Literal(token: Text)                       // a literal token, e.g. `/` `,` or quoted `'+'`
    case Type(name: Text, bounds: Optional[Text])   // `<length>`, `<integer [1,4]>` (bounds raw)
    case Property(name: Text)                       // `<'border-width'>` — another property
    case Function(name: Text, body: Syntax)         // `rgb( <number>#{3} )`
    case Sequence(terms: List[Syntax])               // juxtaposition: terms in order
    case OneOf(options: List[Syntax])                // `|`  — exactly one
    case AnyOf(terms: List[Syntax])                  // `||` — one or more, in any order
    case AllOf(terms: List[Syntax])                  // `&&` — all, in any order
    // a repeat multiplier: `?` `*` `+` `{m,n}` `#`
    case Repeated(term: Syntax, min: Int, max: Optional[Int], separated: Boolean)
    case Mandatory(term: Syntax)                     // `!` — the group must produce a value

  // The result of checking a property value against its grammar. `Unsupported`
  // carries the names of the value types the matcher does not yet implement and so
  // could not verify against.
  enum Outcome derives Discernible:
    import anticipation.*

    case Valid
    case Invalid
    case Unsupported(types: List[Text])

case class Css(rules: List[Css.Node]) derives Discernible
