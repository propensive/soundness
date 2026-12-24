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

import scala.caps

// By name: `contingency.*` would otherwise shadow this package's own `Guard` (the PDF
// standard-security handler) with contingency's skip-scope capability of the same name.
import facsimile.Guard

import anticipation.*
import aviation.*
import contingency.*
import denominative.*
import enigmatic.*
import fulminate.*
import gossamer.*
import hypotenuse.maximum
import hieroglyph.*
import iridescence.*
import mosquito.*
import phoenicia.*
import prepositional.*
import quantitative.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import zephyrine.*
import murmuration.to
import proscenium.dysasymptotics.linearSize

object Pdf:
  object Page:
    enum Rotation derives Discernible:
      case None, Quarter, Half, ThreeQuarters

    // The inheritable page-tree attributes (ISO 32000-2 §7.7.3.4): a child's own entry always
    // wins over anything accumulated from its ancestors.
    private[facsimile] case class Inherited
      ( resources: Optional[Cos] = Unset,
        mediaBox:  Optional[Cos] = Unset,
        cropBox:   Optional[Cos] = Unset,
        rotate:    Optional[Cos] = Unset ):

      def update(node: Map[Text, Cos]): Inherited =
        Inherited
          ( node(t"Resources").or(resources),
            node(t"MediaBox").or(mediaBox),
            node(t"CropBox").or(cropBox),
            node(t"Rotate").or(rotate) )

  // A leaf of the page tree, with its inherited attributes applied. A `Page` resolves lazily
  // through the document, so it captures the `Pdf` and cannot outlive the `open` scope;
  // everything extracted from it — boxes, rotation, text — is pure and portable.
  class Page private[facsimile]
    ( private[facsimile] val pdf: Pdf,
      val index: Ordinal,
      private[facsimile] val number: Optional[Int],
      private[facsimile] val entries: Map[Text, Cos],
      private[facsimile] val inherited: Page.Inherited ):

    def dictionary: Map[Text, Cos] = entries

    // 1 default user-space unit is `userUnit`/72 inch; `/UserUnit` is not inheritable.
    def userUnit(using Tactic[Pdf.Error]): Double =
      entries(t"UserUnit").let(pdf.resolved(_).double).or(1.0)

    def mediaBox(using Tactic[Pdf.Error]): Pdf.Rect =
      box(entries(t"MediaBox").or(inherited.mediaBox))
      . or(abort(Pdf.Error(Pdf.Error.Reason.MissingEntry(t"MediaBox"))))

    def cropBox(using Tactic[Pdf.Error]): Pdf.Rect =
      box(entries(t"CropBox").or(inherited.cropBox)).or(mediaBox)

    // The bleed, trim and art boxes are not inheritable and default to the crop box.
    def bleedBox(using Tactic[Pdf.Error]): Pdf.Rect = box(entries(t"BleedBox")).or(cropBox)
    def trimBox(using Tactic[Pdf.Error]): Pdf.Rect = box(entries(t"TrimBox")).or(cropBox)
    def artBox(using Tactic[Pdf.Error]): Pdf.Rect = box(entries(t"ArtBox")).or(cropBox)

    def rotation(using Tactic[Pdf.Error]): Page.Rotation =
      val degrees = entries(t"Rotate").or(inherited.rotate).let(pdf.resolved(_).long).or(0L)

      ((degrees%360 + 360)%360) match
        case 90L  => Page.Rotation.Quarter
        case 180L => Page.Rotation.Half
        case 270L => Page.Rotation.ThreeQuarters
        case _    => Page.Rotation.None

    // The page's displayed size: the crop box, with its axes exchanged when the page is
    // rotated a quarter-turn either way.
    def width(using Tactic[Pdf.Error]): Quantity[Points[1]] = rotation match
      case Page.Rotation.Quarter | Page.Rotation.ThreeQuarters => cropBox.height
      case _                                                   => cropBox.width

    def height(using Tactic[Pdf.Error]): Quantity[Points[1]] = rotation match
      case Page.Rotation.Quarter | Page.Rotation.ThreeQuarters => cropBox.width
      case _                                                   => cropBox.height

    // The page's fonts, keyed by resource name — the names `Tf` refers to.
    def fonts(using Tactic[Pdf.Error]): Map[Text, Pdf.Font] =
      val resources = pdf.resolved(entries(t"Resources").or(inherited.resources).or(Cos.Nil))
        . dictionary.or(Map[Text, Cos]())

      pdf.resolved(resources(t"Font").or(Cos.Nil)).dictionary.or(Map[Text, Cos]())
      . to[List].bind: (name, value) =>
          Pdf.Font.read(pdf.resolved(value))(using pdf).lay(List[(Text, Pdf.Font)]()): font =>
            List(name -> font)

      . to[Map]

    // The page's content: its `/Contents` streams decoded and concatenated, which the
    // specification requires to be treated as a single stream, with whitespace between.
    def content(using Tactic[Pdf.Error]): Data =
      val streams = pdf.resolved(entries(t"Contents").or(Cos.Nil)) match
        case body: Cos.Body =>
          List(body)

        case Cos.Sequence(elements) =>
          elements.flatMap: element =>
            pdf.resolved(element) match
              case body: Cos.Body => List(body)
              case _              => List()

        case _ =>
          List()

      // Taken apart as a head and a tail: a sequence pattern, `List(single)`, binds an array as
      // one which may yet be written to, where this one is frozen.
      streams.map(pdf.payload(_)) match
        case Nil           => Array.empty[Byte]
        case single :: Nil => single

        case many =>
          // `occupied` restores the non-emptiness proof `reduce` needs; the pattern above has
          // already established that this branch holds two or more payloads.
          many.map(_.stdlib).occupied.lay(Array.empty[Byte]): payloads =>
            Array.from(payloads.reduce(_ ++ Data(0x0a.toByte).stdlib ++ _))

    def operators(using Tactic[Pdf.Error]): List[Pdf.Operator] =
      ContentTokens.read(content).map(Pdf.Operator.read(_))

    // Every show-text operation, decoded and positioned in points.
    def runs(using Tactic[Pdf.Error]): List[TextRun] =
      TextExtractor.extract(operators, fonts, userUnit)(0)

    // The page's plain text, in content order: spaces bridge gaps on a baseline, newlines mark
    // baseline movement — the fidelity of `pdftotext -raw`; layout-aware ordering can come
    // later as an additive option.
    def text(using Tactic[Pdf.Error]): Text =
      TextExtractor.extract(operators, fonts, userUnit)(1)

    def annotations(using Tactic[Pdf.Error]): List[Annotation] =
      val pages = pdf.pageNumbers
      val named = pdf.rawDestinations
      val scale = userUnit

      pdf.resolved(entries(t"Annots").or(Cos.Nil)).elements.lay(List()): items =>
        items.flatMap: item =>
          Annotation.read(item, pages, named(_), scale)(using pdf).lay(List())(List(_))

    private def box(value: Optional[Cos])(using Tactic[Pdf.Error]): Optional[Pdf.Rect] =
      value.let(Pdf.Rect.read(_, userUnit)(using pdf))

  // One entry of the document outline (ISO 32000-2 §12.3.3), fully materialized as a pure
  // tree: PDF's "outlines" are what every viewer presents as bookmarks.
  case class Bookmark
    ( title:       Text,
      destination: Optional[Pdf.Destination],
      children:    List[Bookmark] )

  object Annotation:
    extension (annotation: Annotation)
      def rect: Pdf.Rect = annotation match
        case Link(rect, _, _, _)  => rect
        case Note(rect, _, _, _)  => rect
        case Widget(rect, _, _)   => rect
        case Other(_, rect, _)    => rect

      def dictionary: Map[Text, Cos] = annotation match
        case Link(_, _, _, dictionary)  => dictionary
        case Note(_, _, _, dictionary)  => dictionary
        case Widget(_, _, dictionary)   => dictionary
        case Other(_, _, dictionary)    => dictionary

    private[facsimile] def read
      ( value: Cos, pages: Map[Int, Ordinal], named: Text => Optional[Cos], scale: Double )
      ( using pdf: Pdf )
      ( using Tactic[Pdf.Error] )
    :   Optional[Annotation] =

      pdf.resolved(value) match
        case Cos.Dictionary(entries) =>
          Pdf.Rect.read(entries(t"Rect").or(Cos.Nil), scale).let: rect =>
            val action = pdf.resolved(entries(t"A").or(Cos.Nil))
            val kind = action(t"S").let(_.name).or(t"")

            entries(t"Subtype").let(pdf.resolved(_).name).or(t"") match
              case t"Link" =>
                val target = entries(t"Dest")
                  . or(if kind == t"GoTo" then action(t"D") else Unset)

                val uri =
                  if kind == t"URI" then action(t"URI").let(pdf.resolved(_).text) else Unset

                Link(rect, target.let(Pdf.Destination.read(_, pages, named)), uri, entries)

              case t"Text" =>
                Note
                  ( rect,
                    entries(t"Contents").let(pdf.resolved(_).text),
                    entries(t"Open").let(pdf.resolved(_).truth).or(false),
                    entries )

              case t"Widget" =>
                Widget(rect, entries(t"T").let(pdf.resolved(_).text), entries)

              case subtype =>
                Other(subtype, rect, entries)

        case _ =>
          Unset

  // A page annotation (ISO 32000-2 §12.5): links, sticky notes and form widgets as typed
  // cases, and the remaining twenty-odd subtypes as `Other`, always with the raw dictionary
  // as an escape hatch.
  enum Annotation:
    case Link
      ( rect:        Pdf.Rect,
        destination: Optional[Pdf.Destination],
        uri:         Optional[Text],
        dictionary:  Map[Text, Cos] )

    case Note
      ( rect:       Pdf.Rect,
        contents:   Optional[Text],
        open:       Boolean,
        dictionary: Map[Text, Cos] )

    case Widget(rect: Pdf.Rect, fieldName: Optional[Text], dictionary: Map[Text, Cos])
    case Other(subtype: Text, rect: Pdf.Rect, dictionary: Map[Text, Cos])

  // A fresh, empty document: a catalog and an empty page tree, over which a creation scope's
  // edits accumulate before a full write. Built in memory so the write extensions — which
  // resolve through a `Pdf` — work identically to editing an existing file.
  private[facsimile] def blank()(using Tactic[Pdf.Error]): Pdf =
    val catalog = t"1 0 obj\n<< /Type /Catalog /Pages 2 0 R >>\nendobj\n"
    val pages = t"2 0 obj\n<< /Type /Pages /Kids [] /Count 0 >>\nendobj\n"
    val body = t"%PDF-1.7\n$catalog$pages"

    val offset1 = body.s.indexOf("1 0 obj")
    val offset2 = body.s.indexOf("2 0 obj")
    val xrefOffset = body.length

    def pad(value: Int): Text =
      val digits = value.tt.s
      ("0".repeat(10 - digits.length).nn + digits).tt

    val table =
      t"xref\n0 3\n0000000000 65535 f \n${pad(offset1)} 00000 n \n${pad(offset2)} 00000 n \n"

    val trailer = t"trailer\n<< /Size 3 /Root 1 0 R >>\nstartxref\n$xrefOffset\n%%EOF"
    val bytes = codepages.iso88591Codepage.encoded(t"$body$table$trailer")
    val source = DataSource(bytes)
    Pdf(source, Xref.load(source), Version(1, 7))

  case class Version(major: Int, minor: Int) derives Discernible

  // An embedded file from the `/EmbeddedFiles` name tree. Its metadata is materialized, but
  // `data` still reads through the document, so an `Attachment` is confined to the scope;
  // call `data` inside and keep the result.
  class Attachment private[facsimile]
    ( pdf:             Pdf,
      val name:        Text,
      val filename:    Optional[Text],
      val description: Optional[Text],
      val mediaType:   Optional[Text],
      body:            Optional[Cos.Body] ):

    def data(using Tactic[Pdf.Error]): Data =
      body.let(pdf.payload(_)).or(abort(Pdf.Error(Pdf.Error.Reason.MissingEntry(t"EF"))))

  // Builds the security handler, if the file is encrypted, and installs it on the document.
  // The `/Encrypt` dictionary and the trailer `/ID` are read before the guard exists — and
  // so are never themselves decrypted — and a wrong password fails here, at open, rather
  // than at first string or stream access. The password's cleartext is read only within
  // `uncloak`, so it is confined to this call; the empty password covers unprotected files.
  private[facsimile] def unlock(pdf: Pdf^, password: Optional[Password])
  ( using Tactic[Pdf.Error] )
  :   Unit =

    pdf.trailer(t"Encrypt").let: encryptRef =>
      val encrypt = pdf.resolved(encryptRef).dictionary
        . or(abort(Pdf.Error(Pdf.Error.Reason.UnsupportedEncryption(0))))

      val id = pdf.trailer(t"ID") match
        case Cos.Sequence(first :: _) => first.chars.or(Array.empty[Byte])
        case _                        => Array.empty[Byte]

      pdf.guard() =
        password.lay(Guard(encrypt, id, scala.Array.empty[Char])(using pdf)): password =>
          // `Guard` derives its keys from the chars and keeps no reference to them.
          password.uncloak(Guard(encrypt, id, cleartext.unsafeChars(using Unsafe))(using pdf))

  // The header comment is nominally at offset 0, but tolerated anywhere in the first 1KiB,
  // matching widespread reader behaviour for files with prepended junk.
  private[facsimile] def readVersion(source: ByteSource)(using Tactic[Pdf.Error]): Version =
    val window = source.read(0L, source.size.min(1024L).toInt)
    val marker = t"%PDF-"

    def digit(byte: Int): Boolean = byte >= '0' && byte <= '9'

    var found: Optional[Version] = Unset

    window.survey: surveyor =>
      while found.absent && surveyor.glimpse(8).present do
        if surveyor.matches(marker) { (byte, char) => (byte & 0xff) == char.toInt } then
          surveyor.glimpse(8).let: eight =>
            val start = (eight: Interval).start.n0
            val major = window.at(Ordinal.zerary(start + 5)).lay(-1)(_ & 0xff)
            val dot = window.at(Ordinal.zerary(start + 6)).lay(-1)(_ & 0xff)
            val minor = window.at(Ordinal.zerary(start + 7)).lay(-1)(_ & 0xff)

            if digit(major) && dot == '.' && digit(minor)
            then found = Version(major - '0', minor - '0')

        if found.absent then surveyor.advance()

    found.or(abort(Pdf.Error(Pdf.Error.Reason.NotPdf)))

  // PdfError → Pdf.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case NotPdf                                       extends Reason(1)
      case Truncated                                    extends Reason(2)
      case MissingStartxref                             extends Reason(3)
      case MalformedXref(offset: Long)                  extends Reason(4)
      case Unparseable(offset: Long, expected: Text)    extends Reason(5)
      case MissingObject(objectNumber: Int, generation: Int)  extends Reason(6)
      case CircularReference(objectNumber: Int)                extends Reason(7)
      case MissingEntry(key: Text)                      extends Reason(8)
      case TypeMismatch(key: Text, expected: Text)      extends Reason(9)
      case UnknownFilter(name: Text)                    extends Reason(10)
      case CorruptStream(filter: Text)                  extends Reason(11)
      case MalformedOperator(operator: Text)            extends Reason(12)
      case UnsupportedEncryption(version: Int)          extends Reason(13)
      case BadPassword                                  extends Reason(14)
      case CircularPageTree                             extends Reason(15)
      case Io(detail: Text)                             extends Reason(16)
      case WriteUnsupported                             extends Reason(17)
      case MissingPage(page: Int)                       extends Reason(18)

    given communicable: Reason is Communicable =
      case Reason.NotPdf =>
        m"the file does not begin with a PDF header"

      case Reason.Truncated =>
        m"the PDF file ended unexpectedly"

      case Reason.MissingStartxref =>
        m"no startxref keyword could be found at the end of the file"

      case Reason.MalformedXref(offset) =>
        m"the cross-reference section at offset $offset could not be interpreted"

      case Reason.Unparseable(offset, expected) =>
        m"$expected was expected at offset $offset"

      case Reason.MissingObject(objectNumber, generation) =>
        m"the object $objectNumber $generation was missing or invalid"

      case Reason.CircularReference(objectNumber) =>
        m"resolving the object $objectNumber returned to itself"

      case Reason.MissingEntry(key) =>
        m"the required dictionary entry $key was absent"

      case Reason.TypeMismatch(key, expected) =>
        m"the dictionary entry $key was not $expected"

      case Reason.UnknownFilter(name) =>
        m"the stream filter $name is not recognized"

      case Reason.CorruptStream(filter) =>
        m"a stream could not be decoded with the $filter filter"

      case Reason.MalformedOperator(operator) =>
        m"the content operator $operator had malformed operands"

      case Reason.UnsupportedEncryption(version) =>
        m"the encryption scheme (version $version) is not supported"

      case Reason.BadPassword =>
        m"the password was incorrect"

      case Reason.CircularPageTree =>
        m"the page tree contains a cycle"

      case Reason.Io(detail) =>
        m"an I/O operation failed: $detail"

      case Reason.WriteUnsupported =>
        m"this document cannot be written (only an unencrypted, on-disk file with a valid " +
          m"cross-reference table can be edited in place)"

      case Reason.MissingPage(page) =>
        m"the document has no page $page"

  case class Error(reason: Pdf.Error.Reason)(using Diagnostics)
  extends fulminate.Error(110, 1, reason.number)(m"the PDF could not be read because $reason")

  // PdfFont → Pdf.Font
  object Font:
    // The standard fourteen, each with the PostScript name a `/BaseFont` entry gives it.
    enum Standard(val baseFont: Text) derives Discernible:
      case Helvetica            extends Standard(t"Helvetica")
      case HelveticaBold        extends Standard(t"Helvetica-Bold")
      case HelveticaOblique     extends Standard(t"Helvetica-Oblique")
      case HelveticaBoldOblique extends Standard(t"Helvetica-BoldOblique")
      case TimesRoman           extends Standard(t"Times-Roman")
      case TimesBold            extends Standard(t"Times-Bold")
      case TimesItalic          extends Standard(t"Times-Italic")
      case TimesBoldItalic      extends Standard(t"Times-BoldItalic")
      case Courier              extends Standard(t"Courier")
      case CourierBold          extends Standard(t"Courier-Bold")
      case CourierOblique       extends Standard(t"Courier-Oblique")
      case CourierBoldOblique   extends Standard(t"Courier-BoldOblique")
      case Symbol               extends Standard(t"Symbol")
      case ZapfDingbats         extends Standard(t"ZapfDingbats")

    // Everything the variants share, materialized at load time so a `Font` is a pure value
    // that outlives the `open` scope.
    private[facsimile] case class Common
      ( baseFont:     Text,
        standard:     Optional[Standard],
        firstChar:    Int,
        widths:       Array[Double]^{},
        cidWidths:    Map[Int, Double],
        defaultWidth: Double,
        encoding:     Optional[Array[Char]^{}],
        differences:  Map[Int, Text],
        toUnicode:    Optional[CharMap],
        embedded:     Optional[Sfnt],
        twoByte:      Boolean,
        descriptor:   Map[Text, Cos] )

    // Builds a font from its dictionary; anything unrecognizable is `Unset` rather than an
    // error, since fonts are consulted opportunistically during extraction.
    private[facsimile] def read(value: Cos)(using pdf: Pdf)(using Tactic[Error]): Optional[Font] =
      value.dictionary.let: entries =>
        val subtype = entries(t"Subtype").let(pdf.resolved(_).name).or(t"")
        val baseFont = entries(t"BaseFont").let(pdf.resolved(_).name).or(t"")
        val standard = StandardFonts.recognize(baseFont)

        val descriptor = pdf.resolved(entries(t"FontDescriptor").or(Cos.Nil))
          . dictionary.or(Map[Text, Cos]())

        val defaultWidth = descriptor(t"MissingWidth").let(pdf.resolved(_).double).or(0.0)
        val firstChar = entries(t"FirstChar").let(pdf.resolved(_).long).or(0L).toInt

        val widths: Array[Double]^{} =
          pdf.resolved(entries(t"Widths").or(Cos.Nil)).elements.lay(Array.empty[Double]):
            elements => elements.map(pdf.resolved(_).double.or(0.0)).to[Array]

        val embedded: Optional[Sfnt] =
          val program = descriptor(t"FontFile2").or:
            descriptor(t"FontFile3").let: value =>
              val body = pdf.resolved(value)
              val subtype = body.dictionary.or(Map[Text, Cos]())(t"Subtype").let(_.name)
              if subtype == t"OpenType" then value else Unset

          program.let(pdf.resolved(_)).let:
            case body: Cos.Body => safely(Sfnt(pdf.payload(body)))
            case _              => Unset

        val toUnicode: Optional[CharMap] =
          pdf.resolved(entries(t"ToUnicode").or(Cos.Nil)) match
            case body: Cos.Body => safely(CharMap.parse(pdf.payload(body)))
            case _              => Unset

        // The `/Encoding` entry: a base name, or a dictionary of a base name plus differences.
        // A `match`, not `.let`: the frozen member of the `Optional` union freshens under
        // `let`'s type-variable instantiation.
        def encodingTable(name: Optional[Text]): Optional[Array[Char]^{}] =
          Universal.cast[Matchable](name) match
            case t"WinAnsiEncoding"  => PdfEncoding.winAnsi: Array[Char]^{}
            case t"MacRomanEncoding" => PdfEncoding.macRoman: Array[Char]^{}
            case t"StandardEncoding" => PdfEncoding.standard: Array[Char]^{}
            case _                   => Unset

        val encodingValue = pdf.resolved(entries(t"Encoding").or(Cos.Nil))

        val encoding: Optional[Array[Char]^{}] = encodingValue match
          case Cos.Name(name)             => encodingTable(name)
          case dictionary: Cos.Dictionary => encodingTable(dictionary(t"BaseEncoding").let(_.name))
          case _                          => Unset

        val differences: Map[Int, Text] = encodingValue match
          case dictionary: Cos.Dictionary =>
            pdf.resolved(dictionary(t"Differences").or(Cos.Nil)).elements.lay(Map[Int, Text]()):
              elements =>
                Map.build[Int, Text]: entries =>
                  var code = 0

                  elements.each:
                    case Cos.Integral(value) =>
                      code = value.toInt

                    case Cos.Name(name) =>
                      entries(code) = PdfEncoding.glyph(name).lay(t"�")(_.show)
                      code += 1

                    case _ =>
                      ()

          case _ =>
            Map()

        def common(twoByte: Boolean, cidWidths: Map[Int, Double], default: Double) =
          Common
            ( baseFont, standard, firstChar, widths, cidWidths, default, encoding, differences,
              toUnicode, embedded, twoByte, descriptor )

        subtype.s match
          case "Type1"    => Type1(common(false, Map(), defaultWidth))
          case "MMType1"  => MmType1(common(false, Map(), defaultWidth))
          case "TrueType" => TrueType(common(false, Map(), defaultWidth))

          case "Type3" =>
            val matrix = pdf.resolved(entries(t"FontMatrix").or(Cos.Nil)).elements
              . lay(Matrix(0.001, 0, 0, 0.001, 0, 0)): elements =>
                  elements.map(pdf.resolved(_).double.or(0.0)) match
                    case List(a, b, c, d, e, f) => Matrix(a, b, c, d, e, f)
                    case _                      => Matrix(0.001, 0, 0, 0.001, 0, 0)

            // Type 3 widths are in glyph space; normalize them to thousandths of an em.
            val scaled = widths.map(_*matrix.a*1000)
            Type3(matrix, common(false, Map(), defaultWidth).copy(widths = scaled))

          case "Type0" =>
            val descendant = pdf.resolved(entries(t"DescendantFonts").or(Cos.Nil)).elements
              . lay(Map[Text, Cos]()): elements =>
                  elements match
                    case List(first) => pdf.resolved(first).dictionary.or(Map[Text, Cos]())
                    case _           => Map[Text, Cos]()

            val cidDescriptor = pdf.resolved(descendant(t"FontDescriptor").or(Cos.Nil))
              . dictionary.or(Map[Text, Cos]())

            val cidEmbedded: Optional[Sfnt] =
              cidDescriptor(t"FontFile2").or(cidDescriptor(t"FontFile3"))
              . let(pdf.resolved(_)).let:
                  case body: Cos.Body => safely(Sfnt(pdf.payload(body)))
                  case _              => Unset

            val defaultCid = descendant(t"DW").let(pdf.resolved(_).double).or(1000.0)
            val cidWidths = cidWidthArray(descendant(t"W"))

            Type0:
              Common
                ( baseFont, standard, 0, Array.empty[Double], cidWidths, defaultCid, encoding,
                  differences, toUnicode, cidEmbedded, twoByte = true, cidDescriptor )

          case _ =>
            Unset

    // `/W` (ISO 32000-2 §9.7.4.3): `start [w w ...]` lists consecutive widths; `start end w`
    // spans a range.
    private def cidWidthArray(value: Optional[Cos])(using pdf: Pdf)
    ( using Tactic[Error] )
    :   Map[Int, Double] =

      pdf.resolved(value.or(Cos.Nil)).elements.lay(Map[Int, Double]()): elements =>
        Map.build[Int, Double]: entries =>
          def recur(elements: List[Cos]): Unit = elements match
            case Cos.Integral(start) :: Cos.Sequence(widths) :: rest =>
              widths.each: width =>
                pdf.resolved(width).double.let: value => entries(start.toInt + ordinal.n0) = value

              recur(rest)

            case Cos.Integral(start) :: Cos.Integral(end) :: width :: rest =>
              pdf.resolved(width).double.let: value =>
                var cid = start.toInt

                while cid <= end.toInt do
                  entries(cid) = value
                  cid += 1

              recur(rest)

            case _ =>
              ()

          recur(elements.map(pdf.resolved(_)))

  // A font as a page's resources declare it (ISO 32000-2 §9): a pure, fully-materialized
  // value. An embedded font program surfaces as the phoenicia `Sfnt` its tables say it is —
  // `Truetype` for quadratic outlines, `Opentype` for CFF; `decode`
  // maps show-text operands to Unicode as well as the file allows, preferring the font's own
  // `/ToUnicode` map, then its declared encoding and differences.
  enum Font:
    case Type1(common: Font.Common)
    case MmType1(common: Font.Common)
    case TrueType(common: Font.Common)
    case Type3(matrix: Matrix, common: Font.Common)
    case Type0(common: Font.Common)

    private def common: Font.Common = this match
      case Type1(common)    => common
      case MmType1(common)  => common
      case TrueType(common) => common
      case Type3(_, common) => common
      case Type0(common)    => common

    def baseFont: Text = common.baseFont
    def standard: Optional[Font.Standard] = common.standard
    def embedded: Optional[Sfnt] = common.embedded
    def descriptor: Map[Text, Cos] = common.descriptor

    // The advance of a code, in thousandths of an em.
    def width(code: Int): Double = this match
      case Type0(common) =>
        common.cidWidths(code).or(common.defaultWidth)

      case _ =>
        val index = code - common.firstChar

        if index >= 0 && index < common.widths.length && common.widths.readUnchecked(index) > 0
        then common.widths.readUnchecked(index)
        else common.standard.lay(or(code)): standard => StandardFonts.width(standard, code)

    private def or(code: Int): Double = if common.defaultWidth > 0 then common.defaultWidth else 500

    // Word spacing applies only to the single-byte code 32 (ISO 32000-2 §9.3.3).
    private[facsimile] def wordBoundary(code: Int): Boolean = !common.twoByte && code == 32

    // The byte codes of a show-text operand: single bytes, or big-endian pairs for composite
    // fonts (Identity ordering, the overwhelming norm).
    def codes(string: Data): List[Int] =
      if common.twoByte then
        List.range(0, string.length/2).map: index =>
          ((string.readUnchecked(index*2) & 0xff) << 8) | (string.readUnchecked(index*2 + 1) & 0xff)
      else
        string.to[List].map(_.toInt & 0xff)

    def decode(string: Data): Text =
      val builder = TextBuilder()

      codes(string).each: code =>
        val mapped: Optional[Text] = common.toUnicode.let(_(code)).or:
          common.differences(code).or:
            common.encoding.let: table =>
              if code >= 0 && code < table.length then table.readUnchecked(code).show else Unset

        val fallback: Text =
          if !common.twoByte && code >= 32 && code <= 126 then code.toChar.show else t"�"

        builder.append(mapped.or(fallback))

      builder()

  // PdfInfo → Pdf.Info
  object Info:
    // Serialises document information back to an `/Info` dictionary: text fields as PDF text
    // strings, dates in the `D:` form. Absent fields are omitted.
    private[facsimile] def dictionary(info: Info): Map[Text, Cos] =
      Map.build[Text, Cos]: entries =>
        def string(key: Text, value: Optional[Text]): Unit =
          value.let: text => entries(key) = Cos.Chars(Cos.encodeText(text))

        def date(key: Text, value: Optional[Timing]): Unit =
          value.let: timing => entries(key) = Cos.Chars(Cos.encodeText(formatDate(timing)))

        string(t"Title", info.title)
        string(t"Author", info.author)
        string(t"Subject", info.subject)
        string(t"Keywords", info.keywords)
        string(t"Creator", info.creator)
        string(t"Producer", info.producer)
        date(t"CreationDate", info.created)
        date(t"ModDate", info.modified)

    private def formatDate(timing: Timing): Text =
      import calendars.gregorianCalendar
      val ts = timing.timestamp

      def pad(n: Int, width: Int): Text =
        val digits = n.tt.s
        ("0".repeat(width - digits.length).nn + digits).tt

      val year: Int = ts.year.apply()
      val month: Int = ts.month.ordinal + 1
      val day: Int = ts.day.apply()

      val calendarDay = t"D:${pad(year, 4)}${pad(month, 2)}${pad(day, 2)}"
      val stamp = t"$calendarDay${pad(ts.hour, 2)}${pad(ts.minute, 2)}${pad(ts.second, 2)}"

      val zone = timing.offset.lay(t""): duration =>
        val seconds = duration.value.toInt

        if seconds == 0 then t"Z" else
          val minutes = (if seconds < 0 then -seconds else seconds)/60
          t"${if seconds < 0 then t"-" else t"+"}${pad(minutes/60, 2)}'${pad(minutes%60, 2)}'"

      t"$stamp$zone"
    // A PDF date (ISO 32000-2 §7.9.4): local time with an *optional* UTC offset — absence
    // means the relationship to UTC is unknown, so a zoneless `Timestamp` carries the moment
    // and the offset rides alongside only when the file stated one.
    case class Timing(timestamp: Timestamp, offset: Optional[Duration]) derives Discernible

    // `D:YYYYMMDDHHmmSS±HH'mm'`, everything after the year optional; a malformed date is
    // `Unset`, never an error, since real files abound with slightly-wrong dates.
    private[facsimile] def parseDate(value: Text): Optional[Timing] =
      val content = if value.starts(t"D:") then value.s.substring(2).nn else value.s

      def digits(start: Int, length: Int, minimum: Int, maximum: Int): Optional[Int] =
        if start + length > content.length then Unset else
          var i = start
          var number = 0
          var bad = false

          while i < start + length do
            val char = content.charAt(i)
            if char < '0' || char > '9' then bad = true else number = number*10 + (char - '0')
            i += 1

          if bad || number < minimum || number > maximum then Unset else number

      digits(0, 4, 0, 9999).let: year =>
        val month = digits(4, 2, 1, 12).or(1)
        val day = digits(6, 2, 1, 31).or(1)
        val hour = digits(8, 2, 0, 23).or(0)
        val minute = digits(10, 2, 0, 59).or(0)
        val second = digits(12, 2, 0, 59).or(0)

        val offset: Optional[Duration] =
          if content.length > 14 then content.charAt(14) match
            case 'Z' =>
              Quantity[Seconds[1]](0.0)

            case sign @ ('+' | '-') =>
              digits(15, 2, 0, 23).let: hours =>
                val minutes = digits(18, 2, 0, 59).or(0)
                val seconds = (hours*3600 + minutes*60)*(if sign == '-' then -1 else 1)
                Quantity[Seconds[1]](seconds.toDouble)

            case _ =>
              Unset
          else Unset

        import calendars.gregorianCalendar

        safely(Timestamp(Date(Year(year), Month(month), Day(day)),
            Clockface(Base24(hour), Base60(minute), Base60(second)))).let: timestamp =>
          Timing(timestamp, offset)

  // The document-information dictionary, fully materialized: a pure value that outlives the
  // `open` scope.
  case class Info
    ( title:    Optional[Text],
      author:   Optional[Text],
      subject:  Optional[Text],
      keywords: Optional[Text],
      creator:  Optional[Text],
      producer: Optional[Text],
      created:  Optional[Info.Timing],
      modified: Optional[Info.Timing] )

  // The six live entries of a PDF transformation matrix (ISO 32000-2 §8.3.4), shared with
  // SVG as mosquito's `Affine` (#1867). PDF documents the transposed, row-vector layout
  // ⎡ a b 0 / c d 0 / e f 1 ⎦, in which `this * that` transforms by `this` first: that
  // composition is `Affine`'s `andThen`, and the six numbers appear in the same spec-defined
  // order under both conventions, so the wire format is unaffected.
  type Matrix = Affine[Double]

  // PdfMatrix → Pdf.Matrix
  object Matrix:
    val Identity: Matrix = Affine.identity[Double]

    def apply(a: Double, b: Double, c: Double, d: Double, e: Double, f: Double): Matrix =
      Affine(a, b, c, d, e, f)

  // PdfOperator → Pdf.Operator
  object Operator:
    // A string in a union with a number is found no instance under capture checking, so each
    // element is read as what it is: a number, or the bytes of a string.
    given showTexts: Operator.ShowTexts is Discernible =
      Discernible.by[Operator.ShowTexts]: operator => texts(operator.elements)

    private def texts(elements: List[Data | Double]): List[(Boolean, Double, List[Byte])] =
      elements.map: element =>
        (Universal.cast[Matchable](element): @unchecked) match
          case number: Double => (true, number, List[Byte]())
          case string         => (false, 0.0, Universal.cast[Data](string).to[List])

    enum LineCap derives Discernible:
      case Butt, Round, Square

    enum LineJoin derives Discernible:
      case Miter, Round, Bevel

    enum FillRule derives Discernible:
      case NonZero, EvenOdd

    enum TextRenderMode derives Discernible:
      case Fill, Stroke, FillStroke, Invisible, FillClip, StrokeClip, FillStrokeClip, Clip

    // Interprets one lexed instruction as a typed operator. Unknown operators become
    // `Unrecognized` — required inside `BX`/`EX` compatibility sections, and kind to the
    // future — while known operators with malformed operands are errors.
    private[facsimile] def read(instruction: ContentTokens.Instruction)
    ( using Tactic[Error] )
    :   Operator =

      val operands = instruction.operands
      val operator = instruction.operator

      def malformed: Nothing = abort(Error(Error.Reason.MalformedOperator(operator)))

      def numbers(count: Int): List[Double] =
        val values = operands.bind(_.double.lay(List())(List(_)))
        if values.size != count || operands.size != count then malformed else values

      // The sole operand of a one-number operator; `numbers` has already checked the arity, so
      // the head is present and the fallback is unreachable.
      def number: Double = numbers(1).head.or(malformed)

      // No operator reads beyond the second operand position, so the first two accessors serve
      // in place of general indexing into a linked list.
      def name: Text = operands.head.lay(malformed)(_.name.or(malformed))

      def chars: Data = operands.head.lay(malformed)(_.chars.or(malformed))

      def matrix: Matrix = numbers(6) match
        case List(a, b, c, d, e, f) => Matrix(a, b, c, d, e, f)
        case _                      => malformed

      def int(limit: Int): Int =
        val value = number.toInt
        if value < 0 || value >= limit then malformed else value

      import proscenium.dysasymptotics.linearAccess // the second element: a two-cell walk
      def pair: Optional[Cos] = operands.at(Sec)

      operator.s match
        // Graphics state (ISO 32000-2 §8.4.4)
        case "q"  => Save
        case "Q"  => Restore
        case "cm" => Concat(matrix)
        case "w"  => SetLineWidth(number)
        case "J"  => SetLineCap(LineCap.fromOrdinal(int(LineCap.values.length)))
        case "j"  => SetLineJoin(LineJoin.fromOrdinal(int(LineJoin.values.length)))
        case "M"  => SetMiterLimit(number)
        case "ri" => SetIntent(name)
        case "i"  => SetFlatness(number)
        case "gs" => SetParameters(name)

        case "d" => operands match
          case List(Cos.Sequence(elements), phase) =>
            SetDashPattern(elements.map(_.double.or(malformed)), phase.double.or(malformed))

          case _ =>
            malformed

        // Path construction and painting (§8.5)
        case "m" => numbers(2) match
          case List(x, y) => Move(x, y)
          case _          => malformed

        case "l" => numbers(2) match
          case List(x, y) => Line(x, y)
          case _          => malformed

        case "c" => numbers(6) match
          case List(x1, y1, x2, y2, x3, y3) => Cubic(x1, y1, x2, y2, x3, y3)
          case _                            => malformed

        case "v" => numbers(4) match
          case List(x2, y2, x3, y3) => CubicStart(x2, y2, x3, y3)
          case _                    => malformed

        case "y" => numbers(4) match
          case List(x1, y1, x3, y3) => CubicEnd(x1, y1, x3, y3)
          case _                    => malformed

        case "re" => numbers(4) match
          case List(x, y, width, height) => Rectangle(x, y, width, height)
          case _                         => malformed

        case "h"  => Close
        case "S"  => Stroke
        case "s"  => CloseStroke
        case "f"  => Fill(FillRule.NonZero)
        case "F"  => Fill(FillRule.NonZero)
        case "f*" => Fill(FillRule.EvenOdd)
        case "B"  => FillStroke(FillRule.NonZero)
        case "B*" => FillStroke(FillRule.EvenOdd)
        case "b"  => CloseFillStroke(FillRule.NonZero)
        case "b*" => CloseFillStroke(FillRule.EvenOdd)
        case "n"  => EndPath
        case "W"  => Clip(FillRule.NonZero)
        case "W*" => Clip(FillRule.EvenOdd)

        // Text (§9.4)
        case "BT" => BeginText
        case "ET" => EndText

        case "Td" => numbers(2) match
          case List(dx, dy) => Offset(dx, dy)
          case _            => malformed

        case "TD" => numbers(2) match
          case List(dx, dy) => OffsetLeading(dx, dy)
          case _            => malformed

        case "Tm" => SetTextMatrix(matrix)
        case "T*" => NextLine
        case "Tc" => SetCharSpacing(number)
        case "Tw" => SetWordSpacing(number)
        case "Tz" => SetScaling(number)
        case "TL" => SetLeading(number)
        case "Tr" => SetRenderMode(TextRenderMode.fromOrdinal(int(TextRenderMode.values.length)))
        case "Ts" => SetRise(number)
        case "Tj" => ShowText(chars)
        case "'"  => NextLineShow(chars)

        case "Tf" => operands match
          case List(Cos.Name(font), size) => SetFont(font, size.double.or(malformed))
          case _                          => malformed

        case "TJ" => operands match
          case List(Cos.Sequence(elements)) =>
            ShowTexts:
              elements.map: element => element.chars.or(element.double.or(malformed))

          case _ =>
            malformed

        case "\"" => operands match
          case List(word, char, Cos.Chars(bytes)) =>
            NextLineShowSpaced(word.double.or(malformed), char.double.or(malformed), bytes)

          case _ =>
            malformed

        // Colour (§8.6.8)
        case "CS" => StrokeSpace(name)
        case "cs" => FillSpace(name)
        case "G"  => StrokeGray(number)
        case "g"  => FillGray(number)

        case "RG" => numbers(3) match
          case List(red, green, blue) => StrokeRgb(Srgb(red, green, blue))
          case _                      => malformed

        case "rg" => numbers(3) match
          case List(red, green, blue) => FillRgb(Srgb(red, green, blue))
          case _                      => malformed

        case "K" => numbers(4) match
          case List(cyan, magenta, yellow, key) => StrokeCmyk(Cmyk(cyan, magenta, yellow, key))
          case _                                => malformed

        case "k" => numbers(4) match
          case List(cyan, magenta, yellow, key) => FillCmyk(Cmyk(cyan, magenta, yellow, key))
          case _                                => malformed

        case "SC" | "SCN" =>
          val (values, pattern) = components(operands, malformed)
          StrokeColor(values, pattern)

        case "sc" | "scn" =>
          val (values, pattern) = components(operands, malformed)
          FillColor(values, pattern)

        // XObjects, inline images and shading (§8.8–8.10)
        case "Do" => Draw(name)
        case "sh" => Shade(name)

        case "BI" => operands match
          case List(Cos.Dictionary(entries), Cos.Chars(data))  => InlineImage(entries, data)
          case _                                               => malformed

        // Marked content (§14.6) and compatibility (§7.8.2)
        case "MP"  => MarkPoint(name, Unset)
        case "DP"  => MarkPoint(name, pair)
        case "BMC" => BeginMarked(name, Unset)
        case "BDC" => BeginMarked(name, pair)
        case "EMC" => EndMarked
        case "BX"  => BeginCompatibility
        case "EX"  => EndCompatibility

        // Type 3 glyph metrics (§9.6.4)
        case "d0" => numbers(2) match
          case List(wx, wy) => GlyphWidth(wx, wy)
          case _            => malformed

        case "d1" => numbers(6) match
          case List(wx, wy, llx, lly, urx, ury) => GlyphMetrics(wx, wy, llx, lly, urx, ury)
          case _                                => malformed

        case _ =>
          Unrecognized(operator, operands)

    private def components(operands: List[Cos], malformed: => Nothing)
    :   (List[Double], Optional[Text]) =

      operands.reverse match
        case Cos.Name(pattern) :: rest => (rest.reverse.map(_.double.or(malformed)), pattern)
        case all                       => (all.reverse.map(_.double.or(malformed)), Unset)

  // A content-stream operator with typed operands (ISO 32000-2 §8–9, §14.6). Coordinates stay
  // `Double`: they are user-space values, meaningful only under the current transformation
  // matrix. Show-text operands stay encoded `Data`: mapping them to text needs the font. The
  // AST is deliberately symmetric enough to serialize back — the seed of the future writer.
  enum Operator derives Discernible:
    // Graphics state
    case Save, Restore
    case Concat(matrix: Matrix)
    case SetLineWidth(width: Double)
    case SetLineCap(cap: Operator.LineCap)
    case SetLineJoin(join: Operator.LineJoin)
    case SetMiterLimit(limit: Double)
    case SetDashPattern(pattern: List[Double], phase: Double)
    case SetIntent(intent: Text)
    case SetFlatness(tolerance: Double)
    case SetParameters(name: Text)

    // Path construction and painting
    case Move(x: Double, y: Double)
    case Line(x: Double, y: Double)
    case Cubic(x1: Double, y1: Double, x2: Double, y2: Double, x3: Double, y3: Double)
    case CubicStart(x2: Double, y2: Double, x3: Double, y3: Double)
    case CubicEnd(x1: Double, y1: Double, x3: Double, y3: Double)
    case Close
    case Rectangle(x: Double, y: Double, width: Double, height: Double)
    case Stroke, CloseStroke
    case Fill(rule: Operator.FillRule)
    case FillStroke(rule: Operator.FillRule)
    case CloseFillStroke(rule: Operator.FillRule)
    case EndPath
    case Clip(rule: Operator.FillRule)

    // Text
    case BeginText, EndText
    case Offset(dx: Double, dy: Double)
    case OffsetLeading(dx: Double, dy: Double)
    case SetTextMatrix(matrix: Matrix)
    case NextLine
    case SetCharSpacing(space: Double)
    case SetWordSpacing(space: Double)
    case SetScaling(percent: Double)
    case SetLeading(leading: Double)
    case SetFont(font: Text, size: Double)
    case SetRenderMode(mode: Operator.TextRenderMode)
    case SetRise(rise: Double)
    case ShowText(string: Data)
    case ShowTexts(elements: List[Data | Double])
    case NextLineShow(string: Data)
    case NextLineShowSpaced(word: Double, char: Double, string: Data)

    // Colour
    case StrokeSpace(name: Text)
    case FillSpace(name: Text)
    case StrokeColor(components: List[Double], pattern: Optional[Text])
    case FillColor(components: List[Double], pattern: Optional[Text])
    case StrokeGray(gray: Double)
    case FillGray(gray: Double)
    case StrokeRgb(color: Srgb)
    case FillRgb(color: Srgb)
    case StrokeCmyk(color: Cmyk)
    case FillCmyk(color: Cmyk)

    // XObjects, inline images and shading
    case Draw(name: Text)
    case InlineImage(parameters: Map[Text, Cos], data: Data)
    case Shade(name: Text)

    // Marked content and compatibility
    case MarkPoint(tag: Text, properties: Optional[Cos])
    case BeginMarked(tag: Text, properties: Optional[Cos])
    case EndMarked
    case BeginCompatibility, EndCompatibility

    // Type 3 glyph metrics
    case GlyphWidth(wx: Double, wy: Double)
    case GlyphMetrics(wx: Double, wy: Double, llx: Double, lly: Double, urx: Double, ury: Double)

    case Unrecognized(operator: Text, operands: List[Cos])

  // PdfRect → Pdf.Rect
  object Rect:

    // A `/Rect`-shaped array: four numbers whose corners may be given in any order, normalized
    // here to lower-left and upper-right (ISO 32000-2 §7.9.5). `scale` carries `/UserUnit`,
    // converting user-space units to points.
    private[facsimile] def read(cos: Cos, scale: Double)(using pdf: Pdf)
    ( using Tactic[Error] )
    :   Optional[Rect] =

      // The four-element pattern is the arity check: anything else has no `/Rect` reading.
      pdf.resolved(cos).elements.let: elements =>
        elements.map(pdf.resolved(_).double.or(0.0)*scale) match
          case List(x0, y0, x1, y1) =>
            Rect
              ( Quantity[Points[1]](x0.min(x1)),
                Quantity[Points[1]](y0.min(y1)),
                Quantity[Points[1]](x0.max(x1)),
                Quantity[Points[1]](y0.max(y1)) )

          case _ =>
            Unset

  // A rectangle in default user space, held as typesafe lengths: one PDF point is exactly
  // 1/72 inch, which is `quantitative`'s `Points` unit.
  case class Rect
    ( left:   Quantity[Points[1]],
      bottom: Quantity[Points[1]],
      right:  Quantity[Points[1]],
      top:    Quantity[Points[1]] )
  derives Discernible:

    import symbolism.*

    def width: Quantity[Points[1]] = right - left
    def height: Quantity[Points[1]] = top - bottom

  object Destination:
    import anticipation.*
    import contingency.*
    import denominative.*
    import gossamer.*
    import rudiments.*
    import vacuous.*

    // As an extension rather than a base-class method, since every case declares a `page`
    // field of its own, which could not otherwise share the name.
    extension (destination: Destination)
      def page: Ordinal = destination match
        case Xyz(page, _, _, _)    => page
        case Fit(page)             => page
        case FitWidth(page, _)     => page
        case FitHeight(page, _)    => page
        case FitRect(page, _)      => page
        case FitBox(page)          => page
        case FitBoxWidth(page, _)  => page
        case FitBoxHeight(page, _) => page

    // An explicit destination array (ISO 32000-2 §12.3.2.3), a dictionary wrapping one at
    // `/D`, or a name/string to look up among the document's named destinations. `named` is
    // consulted at most once, so a self-referential name cannot loop.
    private[facsimile] def read
      ( value: Cos,
        pages: Map[Int, Ordinal],
        named: Text => Optional[Cos],
        following: Boolean = false )
      ( using pdf: Pdf )
    (using Tactic[Pdf.Error])
    :   Optional[Destination] =

      pdf.resolved(value) match
        case Cos.Sequence(target :: Cos.Name(kind) :: rest) =>
          val page: Optional[Ordinal] = target match
            case Cos.Ref(number, _)  => pages(number)
            case Cos.Integral(index) => index.toInt.z
            case _                   => Unset

          // `rest`'s first three elements, bound once by pattern rather than indexed: positional
          // access on a `List` is O(n), and a short array simply leaves a dimension `Unset`.
          val arguments: (Optional[Cos], Optional[Cos], Optional[Cos]) = rest match
            case one :: two :: three :: _ => (one, two, three)
            case one :: two :: _          => (one, two, Unset)
            case one :: _                 => (one, Unset, Unset)
            case _                        => (Unset, Unset, Unset)

          val (arg0, arg1, arg2) = arguments

          def dimension(argument: Optional[Cos]): Optional[Double] =
            argument.let(pdf.resolved(_).double)

          page.let: page =>
            kind.s match
              case "XYZ"   => Xyz(page, dimension(arg0), dimension(arg1), dimension(arg2))
              case "Fit"   => Fit(page)
              case "FitH"  => FitWidth(page, dimension(arg0))
              case "FitV"  => FitHeight(page, dimension(arg0))
              case "FitB"  => FitBox(page)
              case "FitBH" => FitBoxWidth(page, dimension(arg0))
              case "FitBV" => FitBoxHeight(page, dimension(arg0))

              case "FitR" =>
                Pdf.Rect.read(Cos.Sequence(rest), 1.0).let(FitRect(page, _))

              case _ =>
                Unset

        case dictionary: Cos.Dictionary =>
          dictionary(t"D").let(read(_, pages, named, following))

        case other =>
          if following then Unset else
            val key = other match
              case Cos.Name(name) => name
              case cos            => cos.text

            key.let(named(_)).let(read(_, pages, named, following = true))

  // Where a link, bookmark or navigation action lands: a page — by position in the flattened
  // page sequence — and how the viewer should fit it.
  enum Destination derives Discernible:
    import anticipation.*
    import contingency.*
    import denominative.*
    import gossamer.*
    import rudiments.*
    import vacuous.*

    case Xyz(page: Ordinal, left: Optional[Double], top: Optional[Double], zoom: Optional[Double])
    case Fit(page: Ordinal)
    case FitWidth(page: Ordinal, top: Optional[Double])
    case FitHeight(page: Ordinal, left: Optional[Double])
    case FitRect(page: Ordinal, rect: Pdf.Rect)
    case FitBox(page: Ordinal)
    case FitBoxWidth(page: Ordinal, top: Optional[Double])
    case FitBoxHeight(page: Ordinal, left: Optional[Double])

// An open PDF document: the scoped capability at the heart of the module. It owns the byte
// source and a cache of resolved objects, so anything that can still touch the file — the
// `Pdf` itself, and any lazily-resolving value that captures it — is confined to the `open`
// scope by capture checking, while decoded `Data` and parsed `Cos` values are pure and
// escape freely. No method anywhere dereferences a `Cos.Body` except through this class.
class Pdf private[facsimile]
  ( private[facsimile] val source: ByteSource,
    private[facsimile] val xref: Xref,
    val version: Pdf.Version )
extends caps.ExclusiveCapability:
  import Pdf.Destination

  private val cache: Registry.Shared[Int, Cos] = Registry.Shared()

  private val loading: Pool.Shared[Int] = Pool.Shared()

  private val containers: Registry.Shared[Int, ObjectStream] = Registry.Shared()

  // The stream at each recorded payload offset belongs to this indirect object, so its bytes
  // can be decrypted with the right per-object key. Populated as `Direct` objects load.
  private val streamOwners: Registry.Shared[Long, (Int, Int)] = Registry.Shared()

  // The security handler, installed by `Pdf.unlock` after the document exists (it must read
  // the unencrypted `/Encrypt` dictionary through this same document first).
  // An atomic cell, not a `var`: a cell is a pure value a non-`Stateful` class may hold.
  private[facsimile] val guard: Atomic.Ref[Optional[Guard]] = Atomic.Ref(Unset)

  // The write overlay: an in-memory incremental update layered over the immutable read model.
  // New and replaced objects live in `overlay`, deleted objects in `freed`; `apply` consults
  // them first, so every existing read view reflects pending edits with no change of its own.
  // Empty in a read-only session; serialised and appended to the file when the write scope
  // closes.
  private[facsimile] val overlay: Registry.Shared[Int, Cos] = Registry.Shared()

  private[facsimile] val freed: Pool.Shared[Int] = Pool.Shared()

  // The next free object number, one past the largest the original file used.
  private[facsimile] val nextNumber: Atomic.Int =
    Atomic.Int
      ((xref.entries.keys.maximum.or(0).max(trailer(t"Size").let(_.long).or(0L).toInt - 1)) + 1)

  // Payloads for streams created during the write scope. A `Cos.Body` locates its bytes by a
  // file offset; a new stream has none, so it is given a negative sentinel `start` that keys
  // its bytes here — inert to a reader, resolved to these bytes by `raw` and the writer.
  private[facsimile] val newStreams: Registry.Shared[Long, Data] = Registry.Shared()

  private val nextStreamId: Atomic.Long = Atomic.Long(-1L)

  // Trailer entries set or overridden during the write scope — e.g. a newly-created `/Info`
  // reference. Merged over the original trailer's carried-forward entries by the writer.
  private[facsimile] val trailerOverrides: Registry.Shared[Text, Cos] = Registry.Shared()

  // A new stream object carrying inline bytes, for content the write scope produces.
  private[facsimile] def newBody(entries: Map[Text, Cos], data: Data): Cos.Body =
    val id = nextStreamId()
    nextStreamId() = id - 1
    newStreams(_(id) = data)
    // one entry of a stream's small dictionary is set
    import proscenium.dysasymptotics.linearEdit
    Cos.Body(entries.define(t"Length", Cos.Integral(data.length.toLong)), id)

  private[facsimile] def dirty: Boolean =
    overlay(_.size) > 0 || freed(_.size) > 0 || trailerOverrides(_.size) > 0

  // Records a new value for an existing or new object number; un-frees it if it was deleted.
  private[facsimile] def put(number: Int, value: Cos): Unit =
    overlay(_(number) = value)
    freed(_.remove(number))

  // Allocates a fresh object number for a new value, returning a reference to it.
  private[facsimile] def allocate(value: Cos): Cos.Ref =
    val number = nextNumber()
    nextNumber() = number + 1
    overlay(_(number) = value)
    Cos.Ref(number, 0)

  // Marks an object deleted: dropped from the overlay, and — if it exists in the base file —
  // recorded as freed so the incremental update writes a free entry for it.
  private[facsimile] def remove(number: Int): Unit =
    overlay(_.remove(number))
    if xref.entries.defines(number) then freed(_.add(number))

  // An object's dictionary as it now stands (overlay-aware), for an edit which must read the
  // document to compute what it writes: such an edit reads this, and then `put`s its result.
  private[facsimile] def dictionaryOf(number: Int)(using Tactic[Pdf.Error]): Map[Text, Cos] =
    apply(number).dictionary.or(Map[Text, Cos]())

  // Rewrites an object's dictionary in place, reading its current value (overlay-aware) so
  // successive edits within a scope compose.
  private[facsimile] def editDictionary(number: Int)(transform: Map[Text, Cos] => Map[Text, Cos])
  ( using Tactic[Pdf.Error] )
  :   Unit =

    put(number, Cos.Dictionary(transform(dictionaryOf(number))))

  // Rewrites the catalog (the `/Root` object) in place.
  private[facsimile] def editCatalog(transform: Map[Text, Cos] => Map[Text, Cos])
  ( using Tactic[Pdf.Error] )
  :   Unit =

    trailer(t"Root") match
      case ref: Cos.Ref => editDictionary(ref.number)(transform)
      case _            => ()

  // A reference to the page at a position in the flattened page sequence, for destinations.
  private[facsimile] def pageReference(ordinal: Ordinal)
  ( using Tactic[Pdf.Error] )
  :   Optional[Cos.Ref] =

    val entries = pageEntries
    // The bounds check and the lookup are the same act: a confined ordinal deindexes bare.
    entries.pick(ordinal.n0.z): position => entries(position)(0).let(Cos.Ref(_, 0))

  def trailer: Map[Text, Cos] = xref.trailer

  def encrypted: Boolean = trailer.defines(t"Encrypt")

  def catalog(using Tactic[Pdf.Error]): Map[Text, Cos] =
    resolved(trailer(t"Root").or(Cos.Nil)).dictionary
    . or(abort(Pdf.Error(Pdf.Error.Reason.MissingEntry(t"Root"))))

  // The page tree flattened into reading order, with the inheritable attributes accumulated
  // along each path; the object number of each leaf is kept so that destinations can refer
  // back to a page by reference.
  private[facsimile] def pageEntries
  (using Tactic[Pdf.Error])
  :   Sequence[(Optional[Int], Map[Text, Cos], Pdf.Page.Inherited)] =

    // Each page is put after the last in one sequence, which the whole walk writes: nothing
    // is joined on the way back up the tree.
    def recur
      ( node:      Cos,
        number:    Optional[Int],
        inherited: Pdf.Page.Inherited,
        visited:   Pool[Int]^,
        pages:     Buffer[(Optional[Int], Map[Text, Cos], Pdf.Page.Inherited)]^ )
    :   Unit =

      node match
        case Cos.Ref(reference, _) =>
          if !visited.admit(reference) then abort(Pdf.Error(Pdf.Error.Reason.CircularPageTree))

          recur(resolved(node), reference, inherited, visited, pages)

        case Cos.Dictionary(entries) => entries(t"Type").let(_.name) match
          case t"Pages" =>
            val updated = inherited.update(entries)

            resolved(entries(t"Kids").or(Cos.Nil)).elements.let: kids =>
              kids.each(recur(_, Unset, updated, visited, pages))

          case _ =>
            pages.add((number, entries, inherited))

        case _ =>
          ()

    Sequence.build[(Optional[Int], Map[Text, Cos], Pdf.Page.Inherited)]: pages =>
      recur(catalog(t"Pages").or(Cos.Nil), Unset, Pdf.Page.Inherited(), Pool[Int](), pages)

  // Pages are exposed by position rather than as a collection: a `Pdf.Page` captures its
  // document, and capture-carrying elements do not yet flow through the opaque collections'
  // typeclass surface (their element positions box). Positional access is total through the
  // error channel every caller already carries.
  def page(ordinal: Ordinal)(using Tactic[Pdf.Error]): Pdf.Page^{this} =
    val entries = pageEntries

    entries(ordinal).lay(abort(Pdf.Error(Pdf.Error.Reason.MissingPage(ordinal.n1)))): entry =>
      Pdf.Page(this, ordinal, entry(0), entry(1), entry(2))

  def pageCount(using Tactic[Pdf.Error]): Int = pageEntries.size

  // Leaf object numbers mapped to positions in the flattened page sequence, for resolving
  // destinations that refer to pages by reference.
  private[facsimile] def pageNumbers(using Tactic[Pdf.Error]): Map[Int, Ordinal] =
    pageEntries.indexed.flatMap: (entry, index) =>
      entry(0).lay(Sequence()): number => Sequence(number -> index)

    . to[Map]

  // Named destinations from both homes: the old-style `/Dests` dictionary and the
  // `/Names /Dests` name tree, still as raw COS values.
  private[facsimile] def rawDestinations(using Tactic[Pdf.Error]): Map[Text, Cos] =
    val old = resolved(catalog(t"Dests").or(Cos.Nil)).dictionary.or(Map[Text, Cos]())

    val tree: Map[Text, Cos] =
      resolved(catalog(t"Names").or(Cos.Nil))(t"Dests")
      . let(Trees.names(_)(using this).to[Map]).or(Map[Text, Cos]())

    old + tree

  def destinations(using Tactic[Pdf.Error]): Map[Text, Destination] =
    val pages = pageNumbers
    val raw = rawDestinations

    raw.to[List].bind: (name, value) =>
      Destination.read(value, pages, raw(_))(using this)
      . lay(List[(Text, Destination)]()): destination => List(name -> destination)

    . to[Map]

  def bookmarks(using Tactic[Pdf.Error]): List[Pdf.Bookmark] =
    val pages = pageNumbers
    val raw = rawDestinations

    // `/Dest` directly, or the `/D` of a `/GoTo` action.
    def target(entries: Map[Text, Cos])(using Tactic[Pdf.Error]): Optional[Cos] =
      entries(t"Dest").or:
        val action = resolved(entries(t"A").or(Cos.Nil))

        if action(t"S").let(_.name).or(t"") == t"GoTo" then action(t"D") else Unset

    def item(value: Cos, visited: Pool[Int]^)(using Tactic[Pdf.Error]): List[Pdf.Bookmark] =
      value match
        case Cos.Ref(number, _) =>
          if visited.admit(number) then item(resolved(value), visited) else List()

        case Cos.Dictionary(entries) =>
          val title = entries(t"Title").let(resolved(_).text).or(t"")

          val destination =
            target(entries).let(Destination.read(_, pages, raw(_))(using this))

          val children = chain(entries(t"First"), visited)
          Pdf.Bookmark(title, destination, children) :: chain(entries(t"Next"), visited)

        case _ =>
          List()

    def chain(first: Optional[Cos], visited: Pool[Int]^)(using Tactic[Pdf.Error])
    :   List[Pdf.Bookmark] =

      first.lay(List())(item(_, visited))

    chain(resolved(catalog(t"Outlines").or(Cos.Nil))(t"First"), Pool[Int]())

  def attachments(using Tactic[Pdf.Error]): List[Pdf.Attachment^{this}] =
    resolved(catalog(t"Names").or(Cos.Nil))(t"EmbeddedFiles").lay(List()): tree =>
      Trees.names(tree)(using this).map: (name, value) =>
        val spec = resolved(value).dictionary.or(Map[Text, Cos]())
        val filename = spec(t"UF").or(spec(t"F")).let(resolved(_).text)
        val description = spec(t"Desc").let(resolved(_).text)
        val files = resolved(spec(t"EF").or(Cos.Nil))

        val body: Optional[Cos.Body] =
          resolved(files(t"UF").or(files(t"F")).or(Cos.Nil)) match
            case body: Cos.Body => body
            case _              => Unset

        val mediaType = body.let(_.entries(t"Subtype")).let(_.name)
        Pdf.Attachment(this, name, filename, description, mediaType, body)

  // The label a viewer displays for a page (ISO 32000-2 §12.4.2): styled and prefixed by
  // the `/PageLabels` number tree, or the plain one-based page number when absent.
  def pageLabel(index: Ordinal)(using Tactic[Pdf.Error]): Text =
    catalog(t"PageLabels").lay(index.n1.show): tree =>
      val ranges = Trees.numbers(tree)(using this).filter(_(0) <= index.n0)

      // `maximize` is `Unset` on an empty list, which is exactly the missing-range case.
      ranges.maximize(_(0)).lay(index.n1.show): (start, value) =>
        val entries = resolved(value).dictionary.or(Map[Text, Cos]())
        val prefix = entries(t"P").let(resolved(_).text).or(t"")
        val first = entries(t"St").let(resolved(_).long).or(1L)
        val number = first + (index.n0 - start)

        val formatted = entries(t"S").let(resolved(_).name).lay(t""):
          case t"D" => number.show
          case t"R" => roman(number)
          case t"r" => roman(number).lower
          case t"A" => alphabetic(number)
          case t"a" => alphabetic(number).lower
          case _    => t""

        t"$prefix$formatted"

  private def roman(number: Long): Text =
    val numerals =
      List
        ( 1000L -> "M", 900L -> "CM", 500L -> "D", 400L -> "CD", 100L -> "C", 90L -> "XC",
          50L -> "L", 40L -> "XL", 10L -> "X", 9L -> "IX", 5L -> "V", 4L -> "IV", 1L -> "I" )

    def recur(remaining: Long, numerals: List[(Long, String)], result: String): String =
      numerals match
        case (value, numeral) :: rest =>
          if remaining >= value then recur(remaining - value, numerals, result + numeral)
          else recur(remaining, rest, result)

        case _ =>
          result

    if number <= 0 then t"" else recur(number, numerals, "").tt

  // A, B, ..., Z, AA, BB, ..., ZZ, AAA, ... — the same letter repeated, per the spec.
  private def alphabetic(number: Long): Text =
    if number <= 0 then t"" else
      val letter = (('A' + ((number - 1)%26)).toChar).tt.s
      letter.repeat((((number - 1)/26) + 1).toInt).nn.tt

  // The document-level XMP packet, undecoded: XML parsing belongs downstream.
  def xmp(using Tactic[Pdf.Error]): Optional[Data] =
    resolved(catalog(t"Metadata").or(Cos.Nil)) match
      case body: Cos.Body => payload(body)
      case _              => Unset

  def info(using Tactic[Pdf.Error]): Pdf.Info =
    val entries = resolved(trailer(t"Info").or(Cos.Nil)).dictionary.or(Map[Text, Cos]())
    def field(key: Text): Optional[Text] = entries(key).let(resolved(_).text)

    Pdf.Info
      ( field(t"Title"), field(t"Author"), field(t"Subject"), field(t"Keywords"),
        field(t"Creator"), field(t"Producer"),
        field(t"CreationDate").let(Pdf.Info.parseDate(_)),
        field(t"ModDate").let(Pdf.Info.parseDate(_)) )

  def apply(ref: Cos.Ref)(using Tactic[Pdf.Error]): Cos = apply(ref.number, ref.generation)

  // Resolves an object by number and generation: from the write overlay, the cache, its
  // recorded file offset, or a containing object stream. A freed, missing or invalid entry,
  // or a generation mismatch, is `null` per ISO 32000-2 §7.3.10.
  def apply(number: Int, generation: Int = 0)(using Tactic[Pdf.Error]): Cos =
    if freed(_.has(number)) then Cos.Nil
    else overlay(_.at(number)).or(cache(_.at(number)).or(load(number, generation)))

  private def load(number: Int, generation: Int)(using Tactic[Pdf.Error]): Cos =
    if !loading(_.admit(number)) then abort(Pdf.Error(Pdf.Error.Reason.CircularReference(number)))

    try
      val resolution = xref.entries(number) match
        case Xref.Entry.Direct(offset, expected) =>
          if expected != generation then Cos.Nil else
            // If the recorded offset does not hold this object — a corrupt or shifted
            // cross-reference table — fall back to the offset found by a full-file scan.
            val content = atOffset(number, generation, offset).or:
              recoveredOffset(number).let(atOffset(number, generation, _)).or(Cos.Nil)

            // A top-level indirect stream: record its owner so its payload can be
            // decrypted with the right key.
            content match
              case Cos.Body(_, start) => streamOwners(_(start) = (number, generation))
              case _                  => ()

            // Strings in a directly-stored object are encrypted individually; those inside
            // an object stream travel in its already-decrypted payload, so are skipped.
            guard().lay(content)(decryptStrings(content, number, generation, _))

        case Xref.Entry.Compressed(container, index) =>
          if generation != 0 then Cos.Nil else
            containerStream(container)(number)
            . or(abort(Pdf.Error(Pdf.Error.Reason.MissingObject(number, generation))))

        case _ =>
          Cos.Nil

      cache(_(number) = resolution)
      resolution
    finally loading(_.remove(number))

  // Parses the object at an offset, returning its content only if the header matches the
  // number and generation asked for; a mismatch (a lie in the cross-reference table) is
  // `Unset`, so the caller can try a recovered offset instead.
  private def atOffset(number: Int, generation: Int, offset: Long)
  ( using Tactic[Pdf.Error] )
  :   Optional[Cos] =

    if offset < 0 || offset >= source.size then Unset else
      safely(CosParser(CosLexer(new Scan(source, offset))).indirect()).let: (found, gen, content) =>
        if found == number && gen == generation then content else Unset

  // A cross-reference table rebuilt by scanning the whole file for objects, computed once and
  // only when the recorded table is found to be lying.
  private lazy val recovered: Xref = safely(Xref.rebuild(source)).or(Xref(Map(), Map()))

  private def recoveredOffset(number: Int): Optional[Long] = recovered.entries(number).let:
    case Xref.Entry.Direct(offset, _) => offset
    case _                            => Unset

  def resolved(value: Cos)(using Tactic[Pdf.Error]): Cos = value match
    case ref: Cos.Ref => apply(ref)
    case other        => other

  // Rewrites every string in an object with its decrypted bytes. A stream body's own
  // dictionary is decrypted, but its payload is left to `raw`; nothing is done for `Ref`s,
  // which resolve to their own separately-decrypted objects.
  private def decryptStrings(value: Cos, number: Int, generation: Int, guard: Guard): Cos =
    value match
      case Cos.Chars(bytes) =>
        Cos.Chars(guard.string(bytes, number, generation))

      case Cos.Sequence(elements) =>
        Cos.Sequence(elements.map(decryptStrings(_, number, generation, guard)))

      case Cos.Dictionary(entries) =>
        Cos.Dictionary(entries.map(decryptStrings(_, number, generation, guard)))

      case Cos.Body(entries, start) =>
        Cos.Body(entries.map(decryptStrings(_, number, generation, guard)), start)

      case other =>
        other

  // The decoded content of a stream, decrypted (in a later milestone) and passed through its
  // filter chain, which stops at terminal image codecs. `/Length` may be indirect; filters in
  // a general stream may be too, so the chain inputs are resolved through this document.
  def payload(body: Cos.Body)(using Tactic[Pdf.Error]): Data =
    val chain =
      Filter.chain
        ( body.entries(t"Filter").let(deepResolved(_)),
          body.entries(t"DecodeParms").let(deepResolved(_)) )

    Filter.decode(raw(body), chain)

  // A re-materializable streaming view of the decoded payload: each `apply()` mints a fresh
  // pull endpoint reading the raw range in chunks and decoding through the filter chain, so
  // a large image or embedded file is never materialized whole. The endpoint reads through
  // this document, so — like everything that does — it cannot outlive the `open` scope.
  def spring(body: Cos.Body)(using tactic: Tactic[Pdf.Error]): Stream.Source[Data]^{this, tactic} =
    val chain =
      Filter.chain
        ( body.entries(t"Filter").let(deepResolved(_)),
          body.entries(t"DecodeParms").let(deepResolved(_)) )

    val steps = Filter.steps(chain)
    val start = body.start
    val end = payloadEnd(body)

    // An encrypted stream is decrypted whole before filtering (a cipher spans the payload),
    // so it starts the pipeline as one materialized chunk; a plain stream reads in chunks.
    val decrypted: Optional[Data] = if encryptedStream(body) then raw(body) else Unset

    new Stream.Source[Data]:
      def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
        // Both branches build the pipeline over this document's own single-owner data.
        // [by-name-receiver] lay lambda builds pipeline over same document's data
        scala.caps.unsafe.unsafeAssumeSeparate:
          // Each branch makes a stream of its own: a fresh stream is scoped, and cannot be the
          // one result type of a `lay`.
          decrypted.absolve match
            case Unset                 => pipeline(steps, Stream(ranges(start, end)))
            case data: Data @unchecked => pipeline(steps, Stream(Iterator(data)))

  // The tactic a decompressing duct retains: data which does not decompress is raised, as the
  // stream is read, as a corrupt stream of the filter which could not read it.
  private def corrupt(filter: Text)(using tactic: Tactic[Pdf.Error])
  :   Tactic[pneumatic.Compression.Error]^{tactic} =

    tactic.contramap: error =>
      Pdf.Error(Pdf.Error.Reason.CorruptStream(filter))(using error.diagnostics)

  // Interprets a streaming plan, minting each duct at its `via` call site.
  private def pipeline[plan^]
    ( steps: List[Filter.Step^{plan}], consume stream: (Stream[Data] over Credit)^ )
    ( using tactic: Tactic[Pdf.Error] )
  :   (Stream[Data] over Credit)^ =

    steps match
      case Filter.Step.Inflate :: rest =>
        given compression: (Tactic[pneumatic.Compression.Error]^{tactic}) = corrupt(t"FlateDecode")
        pipeline(rest, stream.viaDuct(pneumatic.Zlib.compression.decompressor()))

      case Filter.Step.Unlzw(earlyChange) :: rest =>
        given compression: (Tactic[pneumatic.Compression.Error]^{tactic}) = corrupt(t"LZWDecode")
        pipeline(rest, stream.viaDuct(pneumatic.Lzw.decompressor(earlyChange)))

      case Filter.Step.Gather(transform) :: rest =>
        pipeline(rest, stream.viaDuct(Gathering(transform)))

      case _ =>
        stream

  // Chunked positional reads over a raw range: the pull side of `spring`.
  private def ranges(start: Long, end: Long): Iterator[Data]^{this, caps.any} = new Iterator[Data]:
    private var position: Long = start
    private var chunk: Data = Array.empty[Byte]

    update def advance(): Boolean = position < end && {
      val length = (end - position).min(65536L).toInt
      chunk = source.read(position, length)
      position = if chunk.length == 0 then end else position + chunk.length
      true }

    def current: Data = chunk

  // The raw payload, decrypted if the document is encrypted and this stream is not exempt. A
  // stream created in this scope (negative sentinel start) yields its inline bytes directly.
  private[facsimile] def raw(body: Cos.Body)(using Tactic[Pdf.Error]): Data =
    if body.start < 0 then newStreams(_.at(body.start)).or(Array.empty[Byte]) else
      val bytes = source.read(body.start, (payloadEnd(body) - body.start).toInt)

      if !encryptedStream(body) then bytes else
        guard().lay(bytes): guard =>
          streamOwners(_.at(body.start)).lay(bytes): (number, generation) =>
            guard.stream(bytes, number, generation, Unset)

  // Whether a stream's raw bytes need decrypting: the document is encrypted and the stream is
  // not exempt — cross-reference streams (never encrypted), metadata under `/EncryptMetadata
  // false`, and streams marked with the `Identity` crypt filter.
  private def encryptedStream(body: Cos.Body)(using Tactic[Pdf.Error]): Boolean =
    guard().lay(false): guard =>
      val kind = body.entries(t"Type").let(_.name).or(t"")

      val exempt =
        kind == t"XRef" ||
          (kind == t"Metadata" && !guard.encryptMetadata) ||
          cryptMethod(body) == Guard.Method.Identity

      !exempt && streamOwners(_.defines(body.start))

  // A `/Crypt` filter in the stream's filter chain selects a crypt method by name; `Identity`
  // (the default) means the stream is stored in the clear.
  private def cryptMethod(body: Cos.Body)(using Tactic[Pdf.Error]): Optional[Guard.Method] =
    val filters = deepResolved(body.entries(t"Filter").or(Cos.Nil))

    val hasCrypt = filters match
      case Cos.Name(t"Crypt")     => true
      case Cos.Sequence(elements) => elements.exists(_.name == t"Crypt")
      case _                      => false

    if !hasCrypt then Unset else
      val parms = deepResolved(body.entries(t"DecodeParms").or(Cos.Nil))

      val name = parms match
        case Cos.Dictionary(entries) => entries(t"Name").let(_.name)

        case Cos.Sequence(elements) =>
          elements.flatMap(_.dictionary.let(_(t"Name")).let(_.name).lay(List())(List(_))).head
            . or(Unset)
        case _                       => Unset

      if name == t"Identity" || name.absent then Guard.Method.Identity else Unset

  // The exclusive end of the payload: `/Length` bytes when the declared length checks out —
  // the `endstream` keyword must follow it — and otherwise, since wrong lengths abound in
  // real files, the nearest `endstream`, less the end-of-line before it.
  private def payloadEnd(body: Cos.Body)(using Tactic[Pdf.Error]): Long =
    resolved(body.entries(t"Length").or(Cos.Nil)).long.let: length =>
      val end = body.start + length
      if length >= 0 && end <= source.size && endstreamFollows(end) then end else Unset

    . or:
        val marker = t"endstream"
        val chunkSize = 65536
        var offset = body.start
        var found: Optional[Long] = Unset

        while found.absent && offset < source.size do
          val chunk = source.read(offset, chunkSize + marker.length - 1)

          chunk.survey: surveyor =>
            while found.absent && surveyor.glimpse(marker.length).present do
              val matched = surveyor.matches(marker): (byte, char) => (byte & 0xff) == char.toInt
              if matched then found = offset + surveyor.passed else surveyor.advance()

          offset += chunkSize

        found.let: position =>
          // The end-of-line before `endstream` belongs to the syntax, not the payload.
          val windowStart = (position - 2).max(body.start)
          val window = source.read(windowStart, (position - windowStart).toInt)

          val last =
            if window.length >= 1 then window.readUnchecked(window.length - 1) & 0xff else -1

          val prior =
            if window.length >= 2 then window.readUnchecked(window.length - 2) & 0xff else -1

          if prior == 0x0d && last == 0x0a then position - 2
          else if last == 0x0a || last == 0x0d then position - 1
          else position

        . or(abort(Pdf.Error(Pdf.Error.Reason.Truncated)))

  private def endstreamFollows(position: Long): Boolean =
    val marker = t"endstream"
    val window = source.read(position, 24)

    window.survey: surveyor =>
      surveyor.pace: byte => CosLexer.whitespace(byte & 0xff)
      surveyor.matches(marker): (byte, char) => (byte & 0xff) == char.toInt

  // Resolves a value and, one level down, the elements of an array or the values of a
  // dictionary: sufficient for `/Filter` and `/DecodeParms` shapes.
  private def deepResolved(value: Cos)(using Tactic[Pdf.Error]): Cos = resolved(value) match
    case Cos.Sequence(elements)  => Cos.Sequence(elements.map(resolved(_)))
    case Cos.Dictionary(entries) => Cos.Dictionary(entries.map(resolved(_)))
    case other                   => other

  private def containerStream(container: Int)(using Tactic[Pdf.Error]): ObjectStream =
    containers(_.at(container)).or:
      val stream = apply(container) match
        case body @ Cos.Body(entries, _) =>
          val data = payload(body)

          val first = entries(t"First").let(_.long)
            . or(abort(Pdf.Error(Pdf.Error.Reason.MissingEntry(t"First")))).toInt

          val count = entries(t"N").let(_.long)
            . or(abort(Pdf.Error(Pdf.Error.Reason.MissingEntry(t"N")))).toInt

          ObjectStream(data, first, count)

        case _ =>
          abort(Pdf.Error(Pdf.Error.Reason.MissingObject(container, 0)))

      containers(_(container) = stream)
      stream
