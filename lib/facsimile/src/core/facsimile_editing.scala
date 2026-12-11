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
package facsimile

import anticipation.*
import aperture.*
import contingency.*
import denominative.*
import gossamer.*
import phoenicia.*
import prepositional.*
import quantitative.*
import rudiments.*
import symbolism.*
import vacuous.*

// `linearAccess`: linking outline siblings reads the neighbouring `refs` by position, exactly
// as the stdlib-indexed form it replaces did.
import denominative.dysasymptotics.{linearAccess, linearSize}

// Every operation in this file is one edit of a document which is otherwise kept: each sets or
// adds one entry of a page's or the catalog's small dictionary.
import denominative.dysasymptotics.linearEdit

// The low-level write surface. These operations are extension methods on the write-granted
// handle — `(Pdf & Granting[Grant.Write])^`, as galilei gates its `write` — so they exist
// only inside a scope opened with `Write`; reading is available in every mode on bare `Pdf`.
// The document's `apply` consults the overlay first, so a value written here is visible to
// every read view immediately; the overlay is serialised and appended when the scope closes.
extension (pdf: (Pdf & Granting[Grant.Write])^)
  // Replaces (or defines) an object by reference. (Not overloaded — an overloaded extension
  // method fails to reduce aperture's abstract `Result`/`Grants` at the use site — and named
  // `set` rather than `update`, whose assignment sugar collides with other `update`s.)
  def set(ref: Cos.Ref, value: Cos): Unit = pdf.put(ref.number, value)

  // Adds a new object, returning a reference to it.
  def allocate(value: Cos): Cos.Ref = pdf.allocate(value)

  // A new stream object carrying the given bytes (uncompressed), to be `allocate`d or
  // referenced. Its `/Length` is set automatically.
  def newStream(data: Data, entries: Map[Text, Cos] = Map()): Cos.Body = pdf.newBody(entries, data)

  // Deletes an object: in PDF terms, its number becomes a free cross-reference entry. (Named
  // `free` rather than `delete` to avoid colliding with galilei's `delete` in `soundness`.)
  def free(ref: Cos.Ref): Unit = pdf.remove(ref.number)

  // Replaces a page's content with the given operators: they are serialised to a fresh
  // content stream, and the page's `/Contents` is pointed at it.
  def setContents(page: Page^, operators: List[Pdf.Operator])(using Tactic[Pdf.Error]): Unit =
    val stream = pdf.allocate(pdf.newBody(Map(), ContentWriter.write(operators)))

    // The edit reads and rewrites the same single-owner document.
    // [by-name-receiver] editPage lambda reads same document passed as argument
    scala.caps.unsafe.unsafeAssumeSeparate:
      editPage(pdf, page): entries => entries.define(t"Contents", stream)

  // Sets a page's rotation.
  def setRotation(page: Page^, rotation: Page.Rotation)(using Tactic[Pdf.Error]): Unit =
    val degrees = rotation match
      case Page.Rotation.None          => 0L
      case Page.Rotation.Quarter       => 90L
      case Page.Rotation.Half          => 180L
      case Page.Rotation.ThreeQuarters => 270L

    editPage(pdf, page)(_.define(t"Rotate", Cos.Integral(degrees)))

  // Sets a page box (`/MediaBox`, `/CropBox`, …) to a rectangle in points.
  def setBox(page: Page^, box: Text, rect: Pdf.Rect)(using Tactic[Pdf.Error]): Unit =
    val array =
      Cos.Sequence:
        List(rect.left, rect.bottom, rect.right, rect.top).map(_.value).map(number(_))

    editPage(pdf, page)(_.define(box, array))

  // Sets an arbitrary entry in a page's dictionary.
  def setPageEntry(page: Page^, key: Text, value: Cos)(using Tactic[Pdf.Error]): Unit =
    editPage(pdf, page)(_.define(key, value))

  // Replaces the document information dictionary. The existing `/Info` object is edited if
  // there is one, else a fresh object is created and linked from the trailer.
  def setInfo(info: Pdf.Info)(using Tactic[Pdf.Error]): Unit =
    val dict = Cos.Dictionary(Pdf.Info.dictionary(info))

    pdf.trailer(t"Info") match
      case ref: Cos.Ref =>
        pdf.put(ref.number, dict)

      case _ =>
        val ref = pdf.allocate(dict)
        pdf.trailerOverrides(_(t"Info") = ref)

  // Embeds a font program as a simple WinAnsi TrueType font, returning a reference to the
  // `/Font` dictionary. The name defaults to the font's own PostScript name; with `subset`,
  // only the glyphs the given text needs are embedded, under a tagged name per the PDF
  // convention.
  def embedFont(font: Sfnt, name: Optional[Text] = Unset, subset: Optional[Text] = Unset)
  ( using Tactic[Pdf.Error] )
  :   Cos.Ref =

    FontEmbedder.embed(pdf, font, name, subset)

  // Makes a font available to a page's content under a resource name, the name `Tf` then
  // refers to. A `Font in Print` exists only for a typeface with a provision for print, so the
  // face is either embedded from the provision's file — the one whose coverage admits the face,
  // subset to `subset` if given — or declared by name as one of the standard fourteen fonts (or
  // as the reader's own, for another local provision), so the document never names a font its
  // reader cannot show.
  def useFont(page: Page^, name: Text, font: Font in Print, subset: Optional[Text] = Unset)
  ( using Tactic[Pdf.Error] )
  :   Unit =

    val ref = Print.embedded(font) match
      case sfnt: Sfnt =>
        embedFont(sfnt, subset = subset)

      case _ =>
        val standard = Print.standard(font)
        val baseFont = standard.lay(font.typeface.name)(_.baseFont)

        // Symbol and ZapfDingbats have built-in encodings; the text fonts take WinAnsi.
        val symbolic = standard match
          case Pdf.Font.Standard.Symbol | Pdf.Font.Standard.ZapfDingbats  => true
          case _                                                          => false

        val entries: Map[Text, Cos] =
          Map
            ( t"Type"     -> Cos.Name(t"Font"),
              t"Subtype"  -> Cos.Name(t"Type1"),
              t"BaseFont" -> Cos.Name(baseFont) )

        val encoded =
          if symbolic then entries else entries.define(t"Encoding", Cos.Name(t"WinAnsiEncoding"))

        pdf.allocate(Cos.Dictionary(encoded))

    addResource(page, t"Font", name, ref)

  // Registers a resource (a font, XObject, …) in a page's `/Resources` under a category and
  // name — the name content operators refer to, e.g. `/F1` for a font used by `Tf`.
  def addResource(page: Page^, category: Text, name: Text, resource: Cos.Ref)
  ( using Tactic[Pdf.Error] )
  :   Unit =

    // The edit reads and rewrites the same single-owner document.
    // [by-name-receiver] editPage lambda reads same document passed as argument
    scala.caps.unsafe.unsafeAssumeSeparate:
      editPage(pdf, page): entries =>
        val resources = pdf.resolved(entries(t"Resources").or(Cos.Nil)).dictionary
          . or(Map[Text, Cos]())

        val existing = pdf.resolved(resources(category).or(Cos.Nil)).dictionary
          . or(Map[Text, Cos]())

        val category0 = Cos.Dictionary(existing.define(name, resource))
        entries.define(t"Resources", Cos.Dictionary(resources.define(category, category0)))

  // Sets a page's annotations from raw annotation dictionaries: each becomes an indirect
  // object, and the page's `/Annots` is set to the array of references.
  def setAnnotations(page: Page^, annotations: List[Cos])(using Tactic[Pdf.Error]): Unit =
    val refs = annotations.map(pdf.allocate(_))
    editPage(pdf, page)(_.define(t"Annots", Cos.Sequence(refs)))

  // Adds a link annotation over a rectangle, targeting either a URI or an in-document
  // destination, appending it to the page's existing annotations.
  def addLink
    ( page: Page^, rect: Pdf.Rect, uri: Optional[Text] = Unset,
      destination: Optional[Pdf.Destination] = Unset )
  (using Tactic[Pdf.Error])
  :   Unit =

    val box =
      Cos.Sequence:
        List(rect.left, rect.bottom, rect.right, rect.top).map(_.value).map(number(_))

    val target: Optional[Cos] = destination.let(destinationArray(pdf, _))

    val dict: Map[Text, Cos] = Map.build[Text, Cos]: dict =>
      dict(t"Type") = Cos.Name(t"Annot")
      dict(t"Subtype") = Cos.Name(t"Link")
      dict(t"Rect") = box

      uri.let: target =>
        val action =
          Map[Text, Cos](t"S" -> Cos.Name(t"URI"), t"URI" -> Cos.Chars(Cos.encodeText(target)))

        dict(t"A") = Cos.Dictionary(action)

      target.let(dict(t"Dest") = _)

    val ref = pdf.allocate(Cos.Dictionary(dict))

    // The edit reads and rewrites the same single-owner document.
    // [by-name-receiver] editPage lambda reads same document passed as argument
    scala.caps.unsafe.unsafeAssumeSeparate:
      editPage(pdf, page): entries =>
        val existing = entries(t"Annots").let(pdf.resolved(_).elements).or(Nil)
        entries.define(t"Annots", Cos.Sequence(existing :+ ref))

  // Replaces the document outline (bookmarks). The tree is rebuilt as fresh objects with the
  // full `/First`/`/Last`/`/Next`/`/Prev`/`/Parent`/`/Count` linkage, and the catalog's
  // `/Outlines` is pointed at the new root.
  def setBookmarks(bookmarks: List[Bookmark])(using Tactic[Pdf.Error]): Unit =
    val rootRef = pdf.allocate(Cos.Nil)
    val (first, last, total) = buildOutline(pdf, bookmarks, rootRef)

    val root: Map[Text, Cos] = Map.build[Text, Cos]: root =>
      root(t"Type") = Cos.Name(t"Outlines")
      root(t"Count") = Cos.Integral(total.toLong)
      first.let(root(t"First") = _)
      last.let(root(t"Last") = _)

    pdf.put(rootRef.number, Cos.Dictionary(root))

    pdf.editCatalog(_.define(t"Outlines", rootRef))

  // Appends a new page of the given size to the end of the page tree, with optional content,
  // returning a reference to it. The page tree's single-level `/Kids` grows and `/Count`
  // increments; deeper trees are handled by appending to the root's kids.
  def appendPage
    ( mediaBox: Pdf.Rect, operators: List[Pdf.Operator] = Nil,
      resources: Optional[Cos] = Unset )
  (using Tactic[Pdf.Error])
  :   Cos.Ref =

    val root = pdf.catalog(t"Pages").or(abort(Pdf.Error(Pdf.Error.Reason.MissingEntry(t"Pages"))))

    val rootRef = root match
      case ref: Cos.Ref => ref
      case _            => abort(Pdf.Error(Pdf.Error.Reason.TypeMismatch(t"Pages", t"a reference")))

    val box =
      Cos.Sequence:
        List(mediaBox.left, mediaBox.bottom, mediaBox.right, mediaBox.top).map(_.value)
        . map(number(_))

    val contents: Optional[Cos] =
      if operators.nil then Unset
      else pdf.allocate(pdf.newBody(Map(), ContentWriter.write(operators)))

    val entries: Map[Text, Cos] = Map.build[Text, Cos]: entries =>
      entries(t"Type") = Cos.Name(t"Page")
      entries(t"Parent") = rootRef
      entries(t"MediaBox") = box
      resources.let(entries(t"Resources") = _)
      contents.let(entries(t"Contents") = _)

    val pageRef = pdf.allocate(Cos.Dictionary(entries))

    // The edit reads and rewrites the same single-owner document.
    // [by-name-receiver] editDictionary lambda reads the receiver document
    scala.caps.unsafe.unsafeAssumeSeparate:
      pdf.editDictionary(rootRef.number): tree =>
        val kids = tree(t"Kids").let(pdf.resolved(_).elements).or(Nil)
        val count = tree(t"Count").let(_.long).or(kids.size.toLong)

        tree.define(t"Kids", Cos.Sequence(kids :+ pageRef))
          . define(t"Count", Cos.Integral(count + 1))

    pageRef

  // Removes a page: unlinked from its parent's `/Kids`, `/Count` decremented, and its object
  // freed. Only single-level page trees are handled (the common case); a page nested deeper
  // is left in place.
  def removePage(page: Page^)(using Tactic[Pdf.Error]): Unit =
    page.number.let: pageNumber =>
      val parent = page.entries(t"Parent")

      parent.let: parentRef =>
        parentRef match
          case ref: Cos.Ref =>
            // The edit reads and rewrites the same single-owner document.
            // [by-name-receiver] editDictionary lambda reads the receiver document
            scala.caps.unsafe.unsafeAssumeSeparate:
              pdf.editDictionary(ref.number): tree =>
                val kids = tree(t"Kids").let(pdf.resolved(_).elements).or(Nil)

                val remaining = kids.filter:
                  case Cos.Ref(number, _) => number != pageNumber
                  case _                  => true

                tree.define(t"Kids", Cos.Sequence(remaining))
                  . define(t"Count", Cos.Integral(remaining.size.toLong))

            pdf.remove(pageNumber)

          case _ =>
            ()

private def editPage
  ( pdf: (Pdf & Granting[Grant.Write])^, page: Page^ )
  ( transform: Map[Text, Cos] => Map[Text, Cos] )
(using Tactic[Pdf.Error])
:   Unit =

  page.number.let(pdf.editDictionary(_)(transform))

private def number(value: Double): Cos =
  if value.coincides(value.toLong.toDouble) then Cos.Integral(value.toLong) else Cos.Real(value)

// Encodes text for a simple WinAnsi font, for a `ShowText` operand:
// `ShowText(winAnsi(t"Hello"))`.
def winAnsi(text: Text): Data = PdfEncoding.winAnsiEncode(text)

// Builds one level of the outline tree — allocating an object per bookmark, linking siblings,
// recursing into children — and returns the first and last child references and the total
// descendant count (used for `/Count`).
private def buildOutline
  ( pdf: (Pdf & Granting[Grant.Write])^, items: List[Bookmark], parent: Cos.Ref )
(using Tactic[Pdf.Error])
:   (Optional[Cos.Ref], Optional[Cos.Ref], Int) =

  if items.nil then (Unset, Unset, 0) else
    val refs = items.map { _ => pdf.allocate(Cos.Nil) }
    var total = items.size

    items.zip(refs).indexed.each: (pair, ordinal) =>
      val (bookmark, ref) = pair
      val (childFirst, childLast, childCount) = buildOutline(pdf, bookmark.children, ref)
      total += childCount

      val target: Optional[Cos] = bookmark.destination.let(destinationArray(pdf, _))

      val dict: Map[Text, Cos] = Map.build[Text, Cos]: dict =>
        dict(t"Title") = Cos.Chars(Cos.encodeText(bookmark.title))
        dict(t"Parent") = parent

        // `at` is total: a sibling off either end of the list is simply `Unset`, so no bounds
        // guard is needed. (`(ordinal.n0 - 1).z` rather than `previous`, which clamps at
        // `Prim`.)
        refs.at(ordinal - 1).let(dict(t"Prev") = _)
        refs.at(ordinal.next).let(dict(t"Next") = _)
        childFirst.let(dict(t"First") = _)
        childLast.let(dict(t"Last") = _)
        if childCount > 0 then dict(t"Count") = Cos.Integral(childCount.toLong)
        target.let(dict(t"Dest") = _)

      pdf.put(ref.number, Cos.Dictionary(dict))

    (refs.head, refs.last, total)

// A destination as its explicit `[page /Mode …]` array.
private def destinationArray(pdf: (Pdf & Granting[Grant.Write])^, dest: Pdf.Destination)
( using Tactic[Pdf.Error] )
:   Cos =

  val page: Cos = pdf.pageReference(dest.page).or(Cos.Nil)
  def opt(value: Optional[Double]): Cos = value.lay(Cos.Nil)(number(_))

  dest match
    case Pdf.Destination.Fit(_)             => Cos.Sequence(List(page, Cos.Name(t"Fit")))
    case Pdf.Destination.FitBox(_)          => Cos.Sequence(List(page, Cos.Name(t"FitB")))
    case Pdf.Destination.FitWidth(_, t)     => Cos.Sequence(List(page, Cos.Name(t"FitH"), opt(t)))
    case Pdf.Destination.FitHeight(_, l)    => Cos.Sequence(List(page, Cos.Name(t"FitV"), opt(l)))
    case Pdf.Destination.FitBoxWidth(_, t)  => Cos.Sequence(List(page, Cos.Name(t"FitBH"), opt(t)))
    case Pdf.Destination.FitBoxHeight(_, l) => Cos.Sequence(List(page, Cos.Name(t"FitBV"), opt(l)))

    case Pdf.Destination.Xyz(_, l, t, z) =>
      Cos.Sequence(List(page, Cos.Name(t"XYZ"), opt(l), opt(t), opt(z)))

    case Pdf.Destination.FitRect(_, rect) =>
      Cos.Sequence(List(page, Cos.Name(t"FitR"), number(rect.left.value), number(rect.bottom.value),
          number(rect.right.value), number(rect.top.value)))
