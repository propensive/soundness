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
package graffiti

import scala.caps

import anticipation.*
import cataclysm.*
import cataclysm.formatting.indentedCssFormatting
import gesticulate.*
import gossamer.*
import honeycomb.*
import honeycomb.htmlDoms.whatwg.*
import parasite.*
import prepositional.*
import spectacular.show
import turbulence.*
import vacuous.*
import zephyrine.Credit

object Archetype:
  // Adds a `<meta name="author">`, from the trait parameter.
  trait Author(name: Text) extends Archetype:
    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Meta.Author(content = name), super.head)

  // Adds a `<meta name="description">` to the document head, from the trait parameter.
  trait Description(text: Text) extends Archetype:
    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Meta.Description(content = text), super.head)

  // Adds a `<meta name="keywords">`, from the comma-joined trait parameters.
  trait Keywords(keywords: Text*) extends Archetype:
    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Meta.Keywords(content = keywords.join(t", ")), super.head)

  // Adds a `<link rel="canonical">` to the head, from the trait parameter (the canonical URL).
  trait Canonical(href: Text) extends Archetype:
    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Link.Canonical(href = href), super.head)

  // Adds a responsive `<meta name="viewport">`. Override `viewport` to change the directive.
  trait Viewport extends Archetype:
    def viewport: Text = t"width=device-width, initial-scale=1"

    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Meta.Viewport(content = viewport), super.head)

  // Adds a `<meta name="theme-color">`, from the trait parameter (a CSS colour string).
  trait ThemeColor(color: Text) extends Archetype:
    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Meta.ThemeColor(content = color), super.head)

  // Adds a `<link rel="icon">` favicon to the head, from the trait parameter (a URL or path).
  trait Favicon(href: Text) extends Archetype:
    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Link.Icon(href = href), super.head)

  // Aggregates the metadata most pages want: a responsive viewport and a description (from the
  // trait parameter). Mix in `StandardMetadata(t"…")` instead of wiring each `<meta>` separately;
  // add `Keywords`, `Author`, `Favicon`, `Canonical`, … alongside it as needed.
  //
  // A trait can't pass a constructor argument to a parameterized parent trait (only a class can),
  // so rather than extending `Description(description)` this reuses the param-less `Viewport` by
  // inheritance and contributes the description `<meta>` directly.
  trait StandardMetadata(description: Text) extends Viewport:
    protected override def head: Html of (? <: Metadata) =
      Html.Fragment[Metadata](Meta.Description(content = description), super.head)

  // Serve an archetype as an HTTP `text/html` response — exactly as `Document[Html]` is served — by
  // pairing the media type with a text stream of the rendered page. `Servable` is then synthesised
  // (in telekinesis) wherever a handler returns one, so graffiti needs no scintillate dependency.
  // The instances range over every `page <: Archetype`, since a page is always a concrete subtype.
  given media: [page <: Archetype] => page is Media:
    extension (value: page)
      def mediaType: MediaType = media"text/html"(charset = "UTF-8")

  // The complete single-document page, as `page.html`: the stylesheet (inline in `<style>`, or
  // linked from `stylesheetUrl`), accumulated `<head>` metadata, and `dir` set on `<body>` from
  // `direction` (the `<html>` element admits no Whatwg global attributes).
  given renderable: [page <: Archetype] => page is Renderable in ("html") = render(_)

  // Takes the page as a capability, so that a page can also render itself (`document`).
  private[graffiti] def render(page: Archetype^): Html of "html" =
    val sheet: Html of (? <: Metadata) =
      page.stylesheetUrl.lay(Style(page.stylesheet)): url => Link.Stylesheet(href = url)

    Html(Head(Title(page.pageTitle), sheet, page.head), Body(dir = page.direction)(page.frame))

  // `^{monitor}` only: `Probate` is not capture-tracked.
  given streamable: [page <: Archetype] => (monitor: Monitor, probate: Probate)
  =>  ( (page is Streamable by Text over Credit)^{monitor, caps.any} ) =
    archetype => archetype.document.source[Text]

// The base of every page archetype. Concrete pages are built by mixing in feature traits (each a
// subtype of `Archetype`); their only obligation is to provide `content`, the central matter.
//
// Three members are the seams that feature traits compose through:
//   - `frame`  — the wrapping pipeline. Layout traits override it as `decorate(super.frame)`, so a
//                set of them simply nests in linearization order; independent panels never collide.
//   - `styles` — the stylesheet accumulator. Traits override it as `super.styles + ownRules`.
//   - `head`   — the `<head>` accumulator; traits override it as `Fragment(…, super.head)`.
//   - named slots (introduced by feature traits, e.g. `verso`) — filled by the user or a trait.
//
// A page author rarely touches `frame`/`styles` (or `super`): each feature exposes its own hooks —
// content (`verso`, `menu`, …), configuration (`versoWidth`, `menuGap`, …) and a self-contained
// `…Styles` rule set — that are overridden directly, with no `super` call. The seams stay
// `protected` (feature traits chain through them); the page assembly (`html`/`css`) is `final`, so
// a page can't override it and silently lose its stylesheet or the direction. A page that links
// its stylesheet instead of embedding it overrides `stylesheetUrl`.
trait Archetype:
  // The central content of the page; supplied by the concrete template.
  def content: Html of (? <: Flow)

  // Document-level metadata.
  def pageTitle: Text = t""

  // Writing direction. `Ltr` by default; flipping it to `Rtl` swaps every logical-property layout
  // (verso ⇄ recto) with no change to the emitted CSS — the browser resolves `inline-start`/`-end`.
  def direction: HDir = HDir.Ltr

  // The composition seams. Feature traits override these, chaining with `super`; a page author
  // customises through the per-feature hooks instead and need not touch them.
  protected def frame: Html of (? <: Flow) = content
  protected def styles: Css = Css(Nil)
  protected def head: Html of (? <: Metadata) = Html.Fragment[Metadata]()

  // The stylesheet rendered to text for inline embedding in a `<style>` element.
  private[graffiti] def stylesheet: Text = styles.show

  // Where the page's stylesheet is served, if the page links it rather than embedding it: when
  // set, `html` refers to it with `<link rel="stylesheet">` in place of an inline `<style>`, and
  // the application serves `css` at that address, so that restyling it means serving another
  // sheet.
  def stylesheetUrl: Optional[Text] = Unset

  // The page stylesheet, as structured CSS, for serving at `stylesheetUrl`.
  final def css: Css = styles

  // The page as a `Document[Html]` with a leading doctype — the form that is served over HTTP.
  final def document: Document[Html] =
    Document[Html]
      ( Html.Fragment(Html.doctype, Archetype.render(this)),
        Html.Provenance(htmlDoms.whatwg) )
