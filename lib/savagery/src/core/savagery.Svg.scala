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
package savagery

import anticipation.*
import cardinality.*
import cataclysm.formatting.compactCssFormatting
import cataclysm.{Css, FontFace, Web}
import contingency.*
import denominative.*
import distillate.*
import fulminate.*
import geodesy.*
import gossamer.*
import hieroglyph.*
import iridescence.*
import kaleidoscope.*
import phoenicia.Font
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import turbulence.*
import vacuous.*
import xylophone.*
import zephyrine.*
import murmuration.to

object Svg:
  object Circle:
    def apply
      ( center:     Point,
        radius:     Float,
        transforms: List[Transform]     = Nil,
        style:      Optional[Css.Style] = Unset,
        id:         Optional[Svg.Id]    = Unset )
    :   Ellipse =

      Ellipse(center, radius, radius, Angle(0.0), transforms, style, id)

  object Stop:
    import decimalConverters.javaDecimalConverter

    private[savagery] def hex2(n: Int): Text =
      val hex = Integer.toHexString(n & 0xff).nn
      if hex.length == 1 then t"0${hex}" else hex

    // A `<stop>` element, as `stop.in[Xml]`, with its colour as six hexadecimal digits. Bounded
    // rather than `Stop[color]`: an instance over a bare type parameter ties with xylophone's
    // catch-all `Encodable in Xml`, while a bounded one is the more specific.
    given encodable: [color, stop <: Stop[color]] => stop is Encodable in Xml = stop =>
      val red = stop.chromatic.red(stop.color)
      val green = stop.chromatic.green(stop.color)
      val blue = stop.chromatic.blue(stop.color)
      val hex = t"#${hex2(red)}${hex2(green)}${hex2(blue)}"
      val off = stop.offset.double.show

      x"""<stop offset=$off stop-color=$hex/>"""

  case class Stop[color](offset: 0.0 ~ 1.0, color: color)(using val chromatic: color is Chromatic)

  // The `<svg>` document element, with its definitions and figures, as `svg.in[Xml]`.
  given encodable: Svg is Encodable in Xml = _.markup

  // SVG's vocabulary is fixed and validated by the figure types, so the XML beneath is parsed
  // against the free-form schema; no `XmlSchema` is asked of the caller.
  given aggregable
  :   ( parseTactic: Tactic[Parse.Error],
        xmlTactic:   Tactic[Xml.Error],
        svgTactic:   Tactic[Svg.Error] )
  =>  ( (Svg is Aggregable by Text)^{parseTactic, xmlTactic, svgTactic} ) =

    source =>
      given XmlSchema = XmlSchema.Freeform
      val xml: Xml = summon[(Xml is Aggregable by Text)^].aggregate(source)
      Svg.Parser.decodeSvg(Svg.Parser.rootElement(xml))

  given loadable
  :   ( parseTactic: Tactic[Parse.Error] )
  =>  ( xmlTactic: Tactic[Xml.Error] )
  =>  ( svgTactic: Tactic[Svg.Error] )
  =>  ( (Svg is Loadable by Text)^{parseTactic, xmlTactic, svgTactic} ) =
    source =>
      given XmlSchema = XmlSchema.Freeform
      fromXml(summon[(Xml is Loadable by Text)^].load(source))

  // The byte form: the XML is parsed from the bytes directly.
  given loadableData
  :   ( parseTactic: Tactic[Parse.Error] )
  =>  ( xmlTactic: Tactic[Xml.Error] )
  =>  ( svgTactic: Tactic[Svg.Error] )
  =>  ( buffering: Buffering )
  =>  ( (Svg is Loadable by Data)^{parseTactic, xmlTactic, svgTactic} ) =
    source =>
      given XmlSchema = XmlSchema.Freeform
      fromXml(summon[(Xml is Loadable by Data)^].load(source))

  private def fromXml(xmlDoc: Document[Xml])(using Tactic[Xml.Error], Tactic[Svg.Error])
  :   Document[Svg] =

    val svgElement = Svg.Parser.rootElement(xmlDoc.root)
    val parsedSvg: Svg = Svg.Parser.decodeSvg(svgElement)

    val encoding: Encoding = xmlDoc.metadata.encoding.let:
      case Encoding(encoding) => encoding
      case _                  => enc"UTF-8"

    . or(enc"UTF-8")

    Document[Svg](parsedSvg, encoding)

  given showable: [doc <: Document[Svg]] => doc is Showable =
    document =>
      val header = Xml.Header("1.0", document.metadata.name, Unset)

      val full: Xml = document.root.in[Xml].absolve match
        case node: Xml.Node       => Xml.Fragment(header, node)
        case Xml.Fragment(nodes*) => Xml.Fragment(header, nodes*)

      full.show

  // SvgError → Svg.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case NotAnSvg(label: Text)                   extends Reason(1)
      case MalformedPathData(data: Text)           extends Reason(2)
      case MalformedColor(color: Text)             extends Reason(3)
      case MalformedLength(length: Text)           extends Reason(4)
      case MismatchedUnits(width: Text, height: Text) extends Reason(5)
      case MalformedViewBox(viewBox: Text)         extends Reason(6)

    given communicable: Reason is Communicable =
      case Reason.NotAnSvg(label)         => m"the root element was <$label> instead of <svg>"
      case Reason.MalformedPathData(data) => m"the path data $data could not be parsed"
      case Reason.MalformedColor(color)   => m"the color $color could not be parsed"
      case Reason.MalformedLength(length) => m"the length $length is not a number with a unit"
      case Reason.MalformedViewBox(box)   => m"the viewBox $box is not four numbers"

      case Reason.MismatchedUnits(width, height) =>
        m"the width $width and height $height have different units"

  // The units an `<svg>` element's `width` and `height` may carry; a bare number is user units.
  // (`Units`, not `Unit`, which would shadow `scala.Unit` throughout this object.)
  enum Units(val suffix: Text) derives Discernible:
    case Em      extends Units("em")
    case Ex      extends Units("ex")
    case Px      extends Units("px")
    case In      extends Units("in")
    case Cm      extends Units("cm")
    case Mm      extends Units("mm")
    case Pt      extends Units("pt")
    case Pc      extends Units("pc")
    case Percent extends Units("%")

  // The `viewBox` attribute: the user-space rectangle the viewport shows.
  object ViewBox:
    given showable: ViewBox is Showable = box =>
      t"${box.x.show} ${box.y.show} ${box.width.show} ${box.height.show}"

  case class ViewBox(x: Float, y: Float, width: Float, height: Float) derives Discernible

  case class Error(reason: Svg.Error.Reason)(using Diagnostics)
  extends fulminate.Error(130, 1, reason.number)(m"the SVG could not be parsed because $reason")

  // SvgParser → Svg.Parser
  object Parser:
    def labelOf(xml: Xml): Text = xml match
      case e: Xml.Element => e.label
      case _              => "<unknown>"

    def findSvg(nodes: List[Xml.Node])(using Tactic[Svg.Error]): Xml.Element =
      nodes.reap { case e: Xml.Element if e.label == "svg" => e }.or:
        abort(Svg.Error(Svg.Error.Reason.NotAnSvg("<missing>")))

    def rootElement(xml: Xml)(using Tactic[Svg.Error]): Xml.Element = xml match
      case e: Xml.Element if e.label == "svg" => e
      case Xml.Fragment(nodes*)               => findSvg(nodes)

      case other =>
        abort(Svg.Error(Svg.Error.Reason.NotAnSvg(labelOf(other))))

    private def numAttr(elem: Xml.Element, name: Text, default: Float = 0.0f): Float =
      elem.attributes(name).let: text => safely(text.as[Double].toFloat).or(default)
      . or(default)

    // An SVG `<length>`: a number with an optional unit suffix. The suffix is matched first,
    // since `em` and `ex` would otherwise read as a malformed exponent.
    private def lengthAttr(elem: Xml.Element, name: Text)(using Tactic[Svg.Error])
    :   (Float, Optional[Units]) =

      elem.attributes(name).lay((0.0f, Unset)): text =>
        val trimmed = text.trim

        val unit: Optional[Units] =
          Units.values.find{ unit => trimmed.ends(unit.suffix) }.getOrElse(Unset)

        val number = unit.lay(trimmed): unit => trimmed.skip(unit.suffix.length, Rtl)

        safely(number.as[Double].toFloat).let((_, unit)).or:
          abort(Svg.Error(Svg.Error.Reason.MalformedLength(text)))

    // Four numbers, separated by whitespace and/or a comma.
    private def viewBoxAttr(elem: Xml.Element)(using Tactic[Svg.Error]): Optional[ViewBox] =
      elem.attributes("viewBox").let: text =>
        def number(part: Text): Float =
          safely(part.as[Double].toFloat).or:
            abort(Svg.Error(Svg.Error.Reason.MalformedViewBox(text)))

        text.trim match
          case r"$x([^\s,]+)[\s,]+$y([^\s,]+)[\s,]+$width([^\s,]+)[\s,]+$height([^\s,]+)" =>
            ViewBox(number(x), number(y), number(width), number(height))

          case _ =>
            abort(Svg.Error(Svg.Error.Reason.MalformedViewBox(text)))

    def decodeSvg(elem: Xml.Element)(using Tactic[Svg.Error]): Svg =
      val (width, widthUnit) = lengthAttr(elem, "width")
      val (height, heightUnit) = lengthAttr(elem, "height")

      // One unit serves both dimensions; a viewport that mixes them is not representable.
      val unit: Optional[Units] =
        if widthUnit == heightUnit then widthUnit
        else if elem.attributes("width").absent then heightUnit
        else if elem.attributes("height").absent then widthUnit
        else
          abort:
            Svg.Error:
              Svg.Error.Reason.MismatchedUnits
                ( elem.attributes("width").or(""), elem.attributes("height").or("") )

      val viewBox = viewBoxAttr(elem)

      val defs: Buffer[Def]^ = Buffer()
      val figures: Buffer[Figure]^ = Buffer()

      elem.children.each:
        case child: Xml.Element => child.label match
          case "defs" => child.children.each:
            case dd: Xml.Element => decodeSvgDef(dd).let: svgDef => defs.add(svgDef)
            case _               => ()

          case _ =>
            decodeFigure(child).let: figure => figures.add(figure)

        case _ =>
          ()

      Svg
        ( width,
          height,
          Sequence.freeze(defs).to[List],
          Sequence.freeze(figures).to[List],
          unit    = unit,
          viewBox = viewBox )

    private def decodeFigure(elem: Xml.Element)(using Tactic[Svg.Error]): Optional[Figure] =
      elem.label.switch:
        case "rect"     => decodeRectangle(elem)
        case "circle"   => decodeCircle(elem)
        case "ellipse"  => decodeEllipse(elem)
        case "path"     => decodePath(elem)
        case "g"        => decodeGroup(elem)
        case "polyline" => decodePolyline(elem, false)
        case "polygon"  => decodePolyline(elem, true)
        case "text"     => decodeLettering(elem)
        case _          => Unset

    // The attributes any figure may carry: read by every decoder, so that a figure's identifier,
    // transform list and inline style survive a round trip whatever its shape.
    private def idAttr(elem: Xml.Element): Optional[Id] = elem.attributes("id").let(Id(_))

    private def transformsAttr(elem: Xml.Element): List[Transform] =
      elem.attributes("transform").let(parseTransforms).or(Nil)

    // An inline `style` attribute is `name: value` declarations separated by semicolons; each is
    // split at its first colon, and a declaration without one is dropped.
    private def styleAttr(elem: Xml.Element): Optional[Css.Style] =
      elem.attributes("style").let: text =>
        val declarations: Buffer[(Text, Text)]^ = Buffer()

        text.cut(";").each: declaration =>
          declaration.offsetOf(":").let: colon =>
            if colon != Prim then
              val name = declaration.before(colon).trim
              if !name.nil then declarations.add((name, declaration.after(colon).trim))

        if declarations.size == 0 then Unset
        else Css.Style.of(Sequence.freeze(declarations).to[List])

    private def decodeRectangle(elem: Xml.Element): Rectangle =
      Rectangle
        ( Point(numAttr(elem, "x"), numAttr(elem, "y")),
          numAttr(elem, "width"),
          numAttr(elem, "height"),
          transformsAttr(elem),
          styleAttr(elem),
          idAttr(elem) )

    private def decodeCircle(elem: Xml.Element): Ellipse =
      val cx = numAttr(elem, "cx")
      val cy = numAttr(elem, "cy")
      val r = numAttr(elem, "r")
      Ellipse(Point(cx, cy), r, r, Angle(0), transformsAttr(elem), styleAttr(elem), idAttr(elem))

    private def decodeEllipse(elem: Xml.Element): Ellipse =
      val cx = numAttr(elem, "cx")
      val cy = numAttr(elem, "cy")
      val rx = numAttr(elem, "rx")
      val ry = numAttr(elem, "ry")

      Ellipse
        ( Point(cx, cy), rx, ry, Angle(0), transformsAttr(elem), styleAttr(elem), idAttr(elem) )

    private def decodePath(elem: Xml.Element)(using Tactic[Svg.Error]): Outline =
      val d = elem.attributes("d").or("")
      val ops = parsePathData(d)
      Outline(ops.reverse, styleAttr(elem), idAttr(elem), transformsAttr(elem))

    private def decodeGroup(elem: Xml.Element)(using Tactic[Svg.Error]): Group =
      val figures: Buffer[Figure]^ = Buffer()

      elem.children.each:
        case child: Xml.Element => decodeFigure(child).let: figure => figures.add(figure)
        case _                  => ()

      Group(Sequence.freeze(figures).to[List], idAttr(elem), styleAttr(elem), transformsAttr(elem))

    // A `points` attribute is pairs of numbers, separated by whitespace or commas within and
    // between pairs alike; an odd trailing number is dropped.
    private def decodePolyline(elem: Xml.Element, closed: Boolean): Polyline =
      val numbers: Buffer[Float]^ = Buffer()

      val coordinates = elem.attributes("points").or("")

      Primitive.split(coordinates, "[\\s,]+").iterator.map(_.nn).foreach: number =>
        Numerals.float(number)(Unset).let(numbers.add(_))

      val points: Buffer[Point]^ = Buffer()
      var index = 0

      while index + 1 < numbers.size do
        points.add(Point(numbers.read(index), numbers.read(index + 1)))
        index += 2

      Polyline
        ( Sequence.freeze(points).to[List],
          closed,
          idAttr(elem),
          styleAttr(elem),
          transformsAttr(elem) )

    private def decodeLettering(elem: Xml.Element): Lettering =
      val text: Text = elem.children.to[List].sweep { case Xml.Text(text) => text }
        . join

      val anchor: Lettering.Anchor = elem.attributes("text-anchor") match
        case "middle" => Lettering.Anchor.Middle
        case "end"    => Lettering.Anchor.End
        case _        => Lettering.Anchor.Start

      val baseline: Optional[Lettering.Baseline] = elem.attributes("dominant-baseline") match
        case "alphabetic" => Lettering.Baseline.Alphabetic
        case "middle"     => Lettering.Baseline.Middle
        case "hanging"    => Lettering.Baseline.Hanging
        case _            => Unset

      Lettering
        ( Point(numAttr(elem, "x"), numAttr(elem, "y")),
          text,
          anchor,
          baseline,
          idAttr(elem),
          styleAttr(elem),
          transforms = transformsAttr(elem) )


    private def decodeSvgDef(elem: Xml.Element)
      ( using Tactic[Svg.Error] )
    :   Optional[Def] =

      elem.label match
        case "linearGradient" => decodeLinearGradient(elem)
        case _                => Unset


    private def decodeLinearGradient(elem: Xml.Element)
      ( using Tactic[Svg.Error] )
    :   LinearGradient[Color in Srgb] =

      val id = elem.attributes("id").let(Id(_)).or(Id(""))

      val stops: List[Stop[Color in Srgb]] =

        elem.children.to[List].sweep:
          case e: Xml.Element if e.label == "stop" => decodeStop(e)

      LinearGradient(id, stops*)


    private def decodeStop(elem: Xml.Element)(using Tactic[Svg.Error]): Stop[Color in Srgb] =
      val rawOffset = elem.attributes("offset")
        . let: text => safely(text.as[Double]).or(0.0)
        . or(0.0)

      val clamped = rawOffset.max(0.0).min(1.0)
      val offset: 0.0 ~ 1.0 = NumericRange.apply[0.0, 1.0](clamped)
      val colorText = elem.attributes("stop-color").or("#000000")
      Stop(offset, parseColor(colorText))

    // SVG path-data tokeniser + dispatcher. Supports M/m, L/l, H/h, V/v, C/c, Q/q, Z/z.
    // Absolute H/V are converted to relative shifts (lossy — Savagery has no
    // absolute-horizontal-only stroke variant).
    private def parsePathData(d: Text)(using Tactic[Svg.Error]): List[Stroke] =
      if d.blank then return Nil

      val s = d
      var pos = 0
      val ops: Buffer[Stroke]^ = Buffer()

      def peek: Char = if pos < s.length then Primitive.charAt(s, pos) else 0.toChar

      def skipWs(): Unit =
        while pos < s.length && {
          val c = Primitive.charAt(s, pos)
          c == ' ' || c == ',' || c == '\t' || c == '\n' || c == '\r'
        }
        do pos += 1

      def isCommand(c: Char): Boolean = Primitive.indexOf("MmLlHhVvCcQqZzAaSsTt", c.toInt) >= 0

      def isNumberStart(c: Char): Boolean =
        c == '-' || c == '+' || c == '.' || (c >= '0' && c <= '9')

      def parseNum(): Float =
        skipWs()
        val start = pos

        if pos < s.length && (Primitive.charAt(s, pos) == '-' || Primitive.charAt(s, pos) == '+')
        then pos += 1

        while pos < s.length && {
          val c = Primitive.charAt(s, pos)
          val prev = if pos > 0 then Primitive.charAt(s, pos - 1) else ' '

          (c >= '0' && c <= '9') || c == '.' || c == 'e' || c == 'E' ||
            ((c == '-' || c == '+') && pos > start && (prev == 'e' || prev == 'E'))
        }
        do pos += 1

        if start == pos then abort(Svg.Error(Svg.Error.Reason.MalformedPathData(d)))
        else
          Numerals.float(Primitive.substring(s, start, pos)):
            abort(Svg.Error(Svg.Error.Reason.MalformedPathData(d)))

      var lastCmd: Char = ' '

      skipWs()

      while pos < s.length do
        val c = peek

        if isCommand(c) then
          pos += 1
          lastCmd = c
          skipWs()

        lastCmd match
          case 'M' =>
            val x = parseNum()
            val y = parseNum()
            ops.add(Stroke.MoveTo(Point(x, y)))
            lastCmd = 'L' // implicit-line-after-move

          case 'm' =>
            val dx = parseNum()
            val dy = parseNum()
            ops.add(Stroke.Move(Delta(dx, dy)))
            lastCmd = 'l'

          case 'L' =>
            val x = parseNum()
            val y = parseNum()
            ops.add(Stroke.DrawTo(Point(x, y)))

          case 'l' =>
            val dx = parseNum()
            val dy = parseNum()
            ops.add(Stroke.Draw(Delta(dx, dy)))

          case 'H' | 'h' =>
            val dx = parseNum()
            ops.add(Stroke.Draw(Delta(dx, 0.0f)))

          case 'V' | 'v' =>
            val dy = parseNum()
            ops.add(Stroke.Draw(Delta(0.0f, dy)))

          case 'C' =>
            val ax = parseNum(); val ay = parseNum()
            val bx = parseNum(); val by = parseNum()
            val px = parseNum(); val py = parseNum()
            ops.add(Stroke.CubicTo(Point(ax, ay), Point(bx, by), Point(px, py)))

          case 'c' =>
            val ax = parseNum(); val ay = parseNum()
            val bx = parseNum(); val by = parseNum()
            val px = parseNum(); val py = parseNum()
            ops.add(Stroke.Cubic(Delta(ax, ay), Delta(bx, by), Delta(px, py)))

          case 'Q' =>
            val ax = parseNum(); val ay = parseNum()
            val px = parseNum(); val py = parseNum()
            ops.add(Stroke.QuadraticTo(Point(ax, ay), Point(px, py)))

          case 'q' =>
            val ax = parseNum(); val ay = parseNum()
            val px = parseNum(); val py = parseNum()
            ops.add(Stroke.Quadratic(Delta(ax, ay), Delta(px, py)))

          case 'Z' | 'z' =>
            ops.add(Stroke.Close)
            // After Z, expect a new command. Don't continue with implicit Z.
            lastCmd = ' '

          case _ =>
            abort(Svg.Error(Svg.Error.Reason.MalformedPathData(d)))

        skipWs()

      Sequence.freeze(ops).to[List]

    // Transform list parser. Recognises translate/scale/rotate/skewX/skewY/matrix.
    // Unknown function names are silently skipped.
    private def parseTransforms(t: Text): List[Transform] =
      val s = t
      var pos = 0
      val xs: Buffer[Transform]^ = Buffer()

      def skipWs(): Unit =
        while pos < s.length && {
          val c = Primitive.charAt(s, pos)
          c == ' ' || c == ',' || c == '\t' || c == '\n' || c == '\r'
        }
        do pos += 1

      def parseNum(): Optional[Float] =
        skipWs()
        val start = pos

        if pos < s.length && (Primitive.charAt(s, pos) == '-' || Primitive.charAt(s, pos) == '+')
        then pos += 1

        while pos < s.length && {
          val c = Primitive.charAt(s, pos)
          (c >= '0' && c <= '9') || c == '.' || c == 'e' || c == 'E'
        }
        do pos += 1

        if start == pos ||
          ( pos == start + 1 &&
            (Primitive.charAt(s, start) == '-' || Primitive.charAt(s, start) == '+') )
        then Unset
        else Numerals.float(Primitive.substring(s, start, pos))(Unset)

      while pos < s.length do
        skipWs()

        if pos < s.length then
          val nameStart = pos

          while pos < s.length && {
            val c = Primitive.charAt(s, pos)
            (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
          }
          do pos += 1

          val name = Primitive.substring(s, nameStart, pos)
          skipWs()

          if pos < s.length && Primitive.charAt(s, pos) == '(' then
            pos += 1
            val args: List[Float] = List.build: args =>
              skipWs()

              while pos < s.length && Primitive.charAt(s, pos) != ')' do
                parseNum().let: num => args.add(num)
                skipWs()

            if pos < s.length then pos += 1 // skip )

            (name, args) match
              case ("translate", List(dx, dy)) => xs.add(Transform.Translate(Delta(dx, dy)))
              case ("translate", List(dx))     => xs.add(Transform.Translate(Delta(dx, 0.0f)))
              case ("scale", List(x))          => xs.add(Transform.Scale(x, Unset))
              case ("scale", List(x, y))       => xs.add(Transform.Scale(x, y))

              case ("rotate", List(angle)) =>
                xs.add(Transform.Rotate(Angle.degrees(angle)))

              case ("skewX", List(angle)) =>
                xs.add(Transform.Skew(Angle.degrees(angle), Orientation.Horizontal))

              case ("skewY", List(angle)) =>
                xs.add(Transform.Skew(Angle.degrees(angle), Orientation.Vertical))

              case ("matrix", List(a, b, c, d, e, f)) =>
                xs.add(Transform.Matrix(Affine(a, b, c, d, e, f)))

              case _ => () // ignore unknown
          else
            if pos == nameStart then pos += 1 // avoid infinite loop on stray punctuation

      Sequence.freeze(xs).to[List]

    // Color parser: handles #rgb, #rrggbb, rgb(r,g,b), and a few named colours.
    private def parseColor(c: Text)(using Tactic[Svg.Error]): Color in Srgb =
      val s = Primitive.trim(c)

      def malformed: Nothing = abort(Svg.Error(Svg.Error.Reason.MalformedColor(c)))

      def hex2(off: Int): Double =
        Numerals.int(Primitive.substring(s, off, off + 2), 16)(malformed)/255.0

      def hex1(off: Int): Double =
        val n = Numerals.int(Primitive.substring(s, off, off + 1), 16)(malformed)
        (n*16 + n)/255.0

      if Primitive.startsWith(s, "#") then
        val hex = Primitive.substring(s, 1)

        if hex.length == 3 then Srgb(hex1(1), hex1(2), hex1(3))
        else if hex.length == 6 then Srgb(hex2(1), hex2(3), hex2(5))
        else malformed
      else if Primitive.startsWith(s, "rgb(") && Primitive.endsWith(s, ")") then
        val inner = Primitive.substring(s, 4, s.length - 1)

        val parts =
          Primitive.split(inner, ",").iterator.map { value => Primitive.trim(value.nn) }.toList

        def parseChannel(part: String): Double =
          if Primitive.endsWith(part, "%")
          then Numerals.double(Primitive.substring(part, 0, part.length - 1))(malformed)/100.0
          else Numerals.double(part)(malformed)/255.0

        if parts.length == 3
        then Srgb(parseChannel(parts(0)), parseChannel(parts(1)), parseChannel(parts(2)))
        else malformed
      else
        (Primitive.toLowerCase(s): @unchecked) match
          case "red"     => Srgb(1.0, 0.0, 0.0)
          case "green"   => Srgb(0.0, 0.502, 0.0)
          case "blue"    => Srgb(0.0, 0.0, 1.0)
          case "black"   => Srgb(0.0, 0.0, 0.0)
          case "white"   => Srgb(1.0, 1.0, 1.0)
          case "yellow"  => Srgb(1.0, 1.0, 0.0)
          case "cyan"    => Srgb(0.0, 1.0, 1.0)
          case "magenta" => Srgb(1.0, 0.0, 1.0)
          case _         => abort(Svg.Error(Svg.Error.Reason.MalformedColor(c)))

  // SvgId → Svg.Id
  object Id:
    def apply(id: Text): Id = id

    extension (id: Id) def text: Text = id

    given discernible: Id is Discernible = summon[Text is Discernible]

    // An `Id` is a `Text` underneath, so a bare rendering of its text would be indistinguishable
    // from a `Text`; the constructor form names the type it belongs to.
    given inspectable: [id <: Id] => id is Inspectable = id => t"Svg.Id(${(id: Id).text.inspect})"

  opaque type Id = Text

  // SvgDef → Svg.Def, with LinearGradient, its only subtype: a sealed trait pins its
  // subtypes to its file, so they nest together or not at all.
  object Def:
    given encodable: [definition <: Def] => definition is Encodable in Xml = _.markup

    private val marked: Def is Discernible = Discernible.by[Def](_.markup)

    // By the markup a definition is written as.
    given discernible: [definition <: Def] => (definition is Discernible) =
      scala.Universal.cast[definition is Discernible](marked)

  sealed trait Def:
    private[savagery] def markup: Xml

  case class LinearGradient[color](id: Id, stops: Stop[color]*) extends Def:
    private[savagery] def markup: Xml =
      val nodes = List.from(stops.map(_.in[Xml])).nodes
      Xml.Element("linearGradient", Attributes("id" -> Id.text(id)), nodes)

  object Figure:
    import anticipation.*
    import cataclysm.{Css, Web}
    import denominative.*
    import geodesy.*
    import gossamer.*
    import phoenicia.Font
    import prepositional.*
    import rudiments.*
    import spectacular.*
    import symbolism.*
    import vacuous.*
    import xylophone.*

    private def fields(pairs: (Text, Text)*): Text =
      pairs.map { (label, value) => t"$label:$value" }.join(" ╱ ")

    private def optional[value: Inspectable](value: Optional[value]): Text =
      value.lay("○"): value => t"｢${value.inspect}｣"

    // The attributes any figure may carry besides its geometry — identifier, transform list and
    // inline style — appended in that order, and only when present, so a figure without them
    // serializes exactly as it did before they existed.
    private[savagery] def decorate
      ( attrs:      Buffer[(Text, Text)]^,
        id:         Optional[Svg.Id],
        transforms: List[Transform],
        style:      Optional[Css.Style] )
    :   Unit =

      id.let: svgId => attrs.add("id" -> svgId.text)
      if !transforms.nil then attrs.add("transform" -> transforms.map(_.encode).join(" "))
      style.let: css => attrs.add("style" -> css.text)

    // A figure's SVG element, as `figure.in[Xml]`. Bounded by `Figure`: `is` fixes `Self`
    // exactly, so an unbounded instance would not apply to a `Rectangle`.
    given encodable: [figure <: Figure] => figure is Encodable in Xml = _.markup

    // A figure's XML is its serialized form: multi-line, and (for an `Outline`) with every path
    // operation compressed into one `d` attribute. Inspection names the case and labels each field
    // instead, so the strokes and the transform list — the state a misplaced figure is debugged
    // from — stay individually legible. A `Css.Style` has no inspection of its own, so its property
    // text is rendered here rather than borrowed.
    given inspectable: [figure <: Figure] => figure is Inspectable = figure =>
      given styleInspectable: Css.Style is Inspectable = _.text.inspect

      figure.absolve match
        case Rectangle(position, width, height, transforms, style, id) =>
          val body =
            fields
              ( "position"   -> position.inspect,
                "width"      -> width.inspect,
                "height"     -> height.inspect,
                "transforms" -> transforms.inspect,
                "style"      -> optional(style),
                "id"         -> optional(id)(using Id.inspectable) )

          t"Rectangle($body)"

        case Outline(ops, style, id, transforms) =>
          val body =
            fields
              ( "ops"        -> ops.inspect,
                "style"      -> optional(style),
                "id"         -> optional(id)(using Id.inspectable),
                "transforms" -> transforms.inspect )

          t"Outline($body)"

        case Ellipse(center, xRadius, yRadius, angle, transforms, style, id) =>
          val body =
            fields
              ( "center"     -> center.inspect,
                "xRadius"    -> xRadius.inspect,
                "yRadius"    -> yRadius.inspect,
                "angle"      -> angle.inspect,
                "transforms" -> transforms.inspect,
                "style"      -> optional(style),
                "id"         -> optional(id)(using Id.inspectable) )

          t"Ellipse($body)"

        case Group(figures, id, style, transforms) =>
          val body =
            fields
              ( "figures"    -> figures.inspect,
                "id"         -> optional(id)(using Id.inspectable),
                "style"      -> optional(style),
                "transforms" -> transforms.inspect )

          t"Group($body)"

        case Polyline(points, closed, id, style, transforms) =>
          val body =
            fields
              ( "points"     -> points.inspect,
                "closed"     -> closed.inspect,
                "id"         -> optional(id)(using Id.inspectable),
                "style"      -> optional(style),
                "transforms" -> transforms.inspect )

          t"Polyline($body)"

        case Lettering(position, text, anchor, baseline, id, style, font, transforms) =>
          val body =
            fields
              ( "position"   -> position.inspect,
                "text"       -> text.inspect,
                "anchor"     -> anchor.inspect,
                "baseline"   -> optional(baseline),
                "id"         -> optional(id)(using Id.inspectable),
                "style"      -> optional(style),
                "font"       -> optional(font),
                "transforms" -> transforms.inspect )

          t"Lettering($body)"

    // The fonts a list of figures sets text in, groups included, so that an `Svg` can carry the
    // `@font-face` rules for every typeface its lettering names.
    def fonts(figures: List[Figure]): List[Font in Web] = figures match
      case head :: tail => head.fonts + fonts(tail)
      case _            => Nil

  sealed trait Figure derives Discernible:
    import cataclysm.Web
    import phoenicia.Font
    import prepositional.*
    import xylophone.*

    // The figure's SVG element; public API reaches it as `figure.in[Xml]`, through the
    // `Encodable` in the companion, while the member keeps the dispatch virtual.
    private[savagery] def markup: Xml
    def fonts: List[Font in Web] = Nil

  case class Rectangle
    ( position:   Point,
      width:      Float,
      height:     Float,
      transforms: List[Transform]     = Nil,
      style:      Optional[Css.Style] = Unset,
      id:         Optional[Svg.Id]    = Unset )
  extends Figure derives Discernible:
    import anticipation.*
    import spectacular.*
    import vacuous.*
    import xylophone.*

    private[savagery] def markup: Xml =
      val attrs: Buffer[(Text, Text)]^ = Buffer()
      attrs.add("x" -> position.x.show)
      attrs.add("y" -> position.y.show)
      attrs.add("width" -> width.show)
      attrs.add("height" -> height.show)
      Figure.decorate(attrs, id, transforms, style)

      Xml.Element("rect", Attributes(Sequence.freeze(attrs)*), Array())

  case class Outline
    ( ops:        List[Stroke]        = Nil,
      style:      Optional[Css.Style] = Unset,
      id:         Optional[Svg.Id]    = Unset,
      transforms: List[Transform]     = Nil )
  extends Figure:
    import anticipation.*
    import gossamer.*
    import rudiments.*
    import vacuous.*
    import xylophone.*

    import Stroke.*

    private[savagery] def markup: Xml =
      val d: Text = ops.reverse.map(_.encode).join(" ")
      val attrs: Buffer[(Text, Text)]^ = Buffer()
      attrs.add("d" -> d)
      Figure.decorate(attrs, id, transforms, style)

      Xml.Element("path", Attributes(Sequence.freeze(attrs)*), Array())

    def moveTo(point: Point): Outline = copy(ops = MoveTo(point) :: ops)
    def lineTo(point: Point): Outline = copy(ops = DrawTo(point) :: ops)
    def move(vector: Delta): Outline = copy(ops = Move(vector) :: ops)
    def line(vector: Delta): Outline = copy(ops = Draw(vector) :: ops)

    def curve(ctrl1: Delta, ctrl2: Delta, point: Delta): Outline =
      copy(ops = Cubic(ctrl1, ctrl2, point) :: ops)

    def curveTo(ctrl1: Point, ctrl2: Point, point: Point): Outline =
      copy(ops = CubicTo(ctrl1, ctrl2, point) :: ops)

    def curve(ctrl2: Delta, vector: Delta): Outline = copy(ops = Cubic(Unset, ctrl2, vector) :: ops)

    def curveTo(ctrl2: Point, point: Point): Outline =
      copy(ops = CubicTo(Unset, ctrl2, point) :: ops)

    def quadCurve(ctrl1: Delta, vector: Delta): Outline =
      copy(ops = Quadratic(ctrl1, vector) :: ops)

    def quadCurveTo(ctrl1: Point, point: Point): Outline =
      copy(ops = QuadraticTo(ctrl1, point) :: ops)

    def quadCurve(vector: Delta): Outline = copy(ops = Quadratic(Unset, vector) :: ops)
    def quadCurveTo(point: Point): Outline = copy(ops = QuadraticTo(Unset, point) :: ops)
    def moveUp(value: Float): Outline = copy(ops = Move(Delta(0.0, -value)) :: ops)
    def moveDown(value: Float): Outline = copy(ops = Move(Delta(0.0, value)) :: ops)
    def moveLeft(value: Float): Outline = copy(ops = Move(Delta(-value, 0.0)) :: ops)
    def moveRight(value: Float): Outline = copy(ops = Move(Delta(value, 0.0)) :: ops)
    def lineUp(value: Float): Outline = copy(ops = Draw(Delta(0.0, -value)) :: ops)
    def lineDown(value: Float): Outline = copy(ops = Draw(Delta(0.0, value)) :: ops)
    def lineLeft(value: Float): Outline = copy(ops = Draw(Delta(-value, 0.0)) :: ops)
    def lineRight(value: Float): Outline = copy(ops = Draw(Delta(value, 0.0)) :: ops)
    def closed: Outline = copy(ops = Close :: ops)

  case class Ellipse
    ( center:     Point,
      xRadius:    Float,
      yRadius:    Float,
      angle:      Angle,
      transforms: List[Transform]     = Nil,
      style:      Optional[Css.Style] = Unset,
      id:         Optional[Svg.Id]    = Unset )
  extends Figure:
    import anticipation.*
    import geodesy.*
    import spectacular.*
    import vacuous.*
    import xylophone.*

    def circle: Boolean = xRadius.coincides(yRadius)

    private[savagery] def markup: Xml =
      val attrs: Buffer[(Text, Text)]^ = Buffer()
      attrs.add("cx" -> center.x.show)
      attrs.add("cy" -> center.y.show)

      if circle then attrs.add("r" -> xRadius.show)
      else
        attrs.add("rx" -> xRadius.show)
        attrs.add("ry" -> yRadius.show)

      Figure.decorate(attrs, id, transforms, style)

      val label = if circle then "circle" else "ellipse"
      Xml.Element(label, Attributes(Sequence.freeze(attrs)*), Array())

  // A `<g>` element: figures that move, style and identify together. A chart's axes or one of its
  // series is a group, so that the whole part can be replaced by its identifier when it changes.
  case class Group
    ( figures:    List[Figure],
      id:         Optional[Svg.Id]    = Unset,
      style:      Optional[Css.Style] = Unset,
      transforms: List[Transform]     = Nil )
  extends Figure:
    import anticipation.*
    import cataclysm.Web
    import phoenicia.Font
    import prepositional.*
    import rudiments.*
    import vacuous.*
    import xylophone.*

    override def fonts: List[Font in Web] = Figure.fonts(figures)

    private[savagery] def markup: Xml =
      val attrs: Buffer[(Text, Text)]^ = Buffer()
      Figure.decorate(attrs, id, transforms, style)

      Xml.Element("g", Attributes(Sequence.freeze(attrs)*), figures.map(_.markup).nodes)

  // A `<polyline>` through absolute points, or a `<polygon>` when `closed`: the shape of a plotted
  // line, an area under it, or a bar's outline, without a path operation per vertex.
  case class Polyline
    ( points:     List[Point],
      closed:     Boolean             = false,
      id:         Optional[Svg.Id]    = Unset,
      style:      Optional[Css.Style] = Unset,
      transforms: List[Transform]     = Nil )
  extends Figure:
    import anticipation.*
    import gossamer.*
    import rudiments.*
    import vacuous.*
    import xylophone.*

    private[savagery] def markup: Xml =
      val attrs: Buffer[(Text, Text)]^ = Buffer()
      def pair(point: Point): Text = t"${Text(point.x)},${Text(point.y)}"
      attrs.add("points" -> points.map(pair).join(" "))
      Figure.decorate(attrs, id, transforms, style)
      val label = if closed then "polygon" else "polyline"

      Xml.Element(label, Attributes(Sequence.freeze(attrs)*), Array())

  object Lettering:
    import anticipation.*
    import vacuous.*

    // Where the text sits relative to its position: `text-anchor`.
    enum Anchor derives Discernible:
      case Start, Middle, End

      def text: Text = this match
        case Start  => "start"
        case Middle => "middle"
        case End    => "end"

    // Which line of the text the position lies on: `dominant-baseline`. Unset leaves it to the
    // renderer, which is the alphabetic baseline.
    enum Baseline derives Discernible:
      case Alphabetic, Middle, Hanging

      def text: Text = this match
        case Alphabetic => "alphabetic"
        case Middle     => "middle"
        case Hanging    => "hanging"

  // A `<text>` element: a run of characters set at a position, anchored at its start, middle or
  // end. Named for what it is in a drawing — lettering — since `Text` is the string type. The font
  // is a `Font in Web`, which exists only for a typeface with a provision in scope, so the SVG that
  // carries this lettering also carries the `@font-face` that makes the typeface available; its
  // declarations join the inline style.
  case class Lettering
    ( position:   Point,
      text:       Text,
      anchor:     Lettering.Anchor             = Lettering.Anchor.Start,
      baseline:   Optional[Lettering.Baseline] = Unset,
      id:         Optional[Svg.Id]             = Unset,
      style:      Optional[Css.Style]          = Unset,
      font:       Optional[Font in Web]        = Unset,
      transforms: List[Transform]              = Nil )
  extends Figure:
    import anticipation.*
    import cataclysm.{Css, Web, style}
    import phoenicia.Font
    import prepositional.*
    import spectacular.*
    import symbolism.*
    import vacuous.*
    import xylophone.*

    override def fonts: List[Font in Web] = font.lay(Nil)(List(_))

    private[savagery] def markup: Xml =
      val attrs: Buffer[(Text, Text)]^ = Buffer()
      attrs.add("x" -> position.x.show)
      attrs.add("y" -> position.y.show)
      if anchor != Lettering.Anchor.Start then attrs.add("text-anchor" -> anchor.text)
      baseline.let: baseline => attrs.add("dominant-baseline" -> baseline.text)

      val styled: Optional[Css.Style] =
        font.lay(style): font => style.lay(font.style)(font.style + _)

      Figure.decorate(attrs, id, transforms, styled)

      Xml.Element("text", Attributes(Sequence.freeze(attrs)*), List[Xml](Xml.Text(text)).nodes)

// `width` and `height` are the viewport's size in `unit`, or in user units when it is unset;
// `viewBox` is the user-space rectangle the viewport shows, which defaults to the viewport's
// own size from the origin.
case class Svg
  ( width:      Float,
    height:     Float,
    defs:       List[Svg.Def]         = Nil,
    figures:    List[Svg.Figure]          = Nil,
    transforms: List[Transform]       = Nil,
    unit:       Optional[Svg.Units]   = Unset,
    viewBox:    Optional[Svg.ViewBox] = Unset )
extends Documentary
derives Discernible:
  import Svg.Figure

  type Self = Svg
  type Metadata = Encoding

  private[savagery] def markup: Xml =
    val suffix: Text = unit.lay("")(_.suffix)

    val box: Svg.ViewBox = viewBox.or(Svg.ViewBox(0, 0, width, height))

    val attrs: Ledger[Text, Text] =
      Ledger
        ( "xmlns"   -> "http://www.w3.org/2000/svg",
          "viewBox" -> box.show,
          "width"   -> t"${width.show}$suffix",
          "height"  -> t"${height.show}$suffix" )

    // The `@font-face` rules for every typeface the lettering names, as a `<style>` among the
    // definitions, so the SVG carries the fonts it uses and renders alike wherever it is shown.
    val css: Text = FontFace.stylesheet(Figure.fonts(figures)).show

    val styleElement: List[Xml] =
      if css == "" then Nil
      else List(Xml.Element("style", Attributes.empty, List[Xml](Xml.Text(css)).nodes))

    val defsElement: List[Xml] =
      if defs.nil && styleElement.nil then Nil
      else List(Xml.Element("defs", Attributes.empty, (styleElement + defs.map(_.markup)).nodes))

    val figureNodes: List[Xml] =
      if transforms.nil then figures.map(_.markup)
      else
        val groupAttrs =
          Ledger("transform" -> transforms.map(_.encode).join(" "))

        List(Xml.Element("g", Attributes.from(groupAttrs.to[Map]), figures.map(_.markup).nodes))

    val children: Array[Xml.Node]^{} = (defsElement + figureNodes).nodes
    Xml.Element("svg", Attributes.from(attrs.to[Map]), children)
