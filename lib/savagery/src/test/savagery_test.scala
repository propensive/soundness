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

import soundness.*

import errorDiagnostics.stackTracesDiagnostics
import iridescence.WebColors.{Red, Blue, Green, Black, White}
import strategies.throwUnsafely
import proscenium.dysasymptotics.linearSize
import savagery.Svg.{Circle, Ellipse, Group, Lettering, Outline, Polyline, Rectangle, Stop}

object Tests extends Suite("svg", m"Savagery tests"):
  def run(): Unit =
    suite(m"Basic shapes"):
      test(m"Rectangle at origin"):
        Rectangle((0, 0), 10, 5).in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="10.0" height="5.0"/>""")

      test(m"Rectangle offset"):
        Rectangle((2, 3), 8, 4).in[Xml].show
      .assert(_ == t"""<rect x="2.0" y="3.0" width="8.0" height="4.0"/>""")

      test(m"Rectangle with negative position"):
        Rectangle((-1, -2), 5, 5).in[Xml].show
      .assert(_ == t"""<rect x="-1.0" y="-2.0" width="5.0" height="5.0"/>""")

      test(m"Circle at origin"):
        Circle((0, 0), 5).in[Xml].show
      .assert(_ == t"""<circle cx="0.0" cy="0.0" r="5.0"/>""")

      test(m"Circle at offset"):
        Circle((10, 20), 3).in[Xml].show
      .assert(_ == t"""<circle cx="10.0" cy="20.0" r="3.0"/>""")

      test(m"Ellipse with different radii"):
        Ellipse((1, 2), 3, 4, Angle(0)).in[Xml].show
      .assert(_ == t"""<ellipse cx="1.0" cy="2.0" rx="3.0" ry="4.0"/>""")

      test(m"Ellipse with equal radii renders as circle"):
        Ellipse((0, 0), 5, 5, Angle(0)).in[Xml].show
      .assert(_ == t"""<circle cx="0.0" cy="0.0" r="5.0"/>""")

    suite(m"Path output"):
      test(m"Empty path"):
        Outline().in[Xml].show
      .assert(_ == t"""<path d=""/>""")

      test(m"Move and close"):
        Outline().moveTo((0, 0)).closed.in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 Z"/>""")

      test(m"Move and absolute line"):
        Outline().moveTo((0, 0)).lineTo((3, 4)).in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 L 3.0 4.0"/>""")

      test(m"Move and cubic curve"):
        Outline().moveTo((0, 0)).curveTo((1, 1), (2, 1), (3, 0)).in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 C 1.0 1.0, 2.0 1.0, 3.0 0.0"/>""")

      test(m"Plus sign path"):
        Outline().moveTo((0, 0)).lineUp(2).lineLeft(2).lineUp(1).lineRight(2).lineUp(2).lineRight(1)
            .lineDown(2).lineRight(2).lineDown(1).lineLeft(2).lineDown(2).closed.in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 v -2.0 h -2.0 v -1.0 h 2.0 v -2.0 h 1.0 v 2.0 h 2.0 v 1.0 h -2.0 v 2.0 Z"/>""")

    suite(m"Transform encoding"):
      test(m"Translate"):
        (Transform.Translate(Delta(10, 20)): Transform).encode
      .assert(_ == t"translate(10.0,20.0)")

      test(m"Translate with negative offset"):
        (Transform.Translate(Delta(-5, -10)): Transform).encode
      .assert(_ == t"translate(-5.0,-10.0)")

      test(m"Scale uniform"):
        (Transform.Scale(2.0f, Unset): Transform).encode
      .assert(_ == t"scale(2.0)")

      test(m"Scale non-uniform"):
        (Transform.Scale(2.0f, 3.0f): Transform).encode
      .assert(_ == t"scale(2.0,3.0)")

      test(m"Rotate"):
        (Transform.Rotate(Angle.degrees(45)): Transform).encode
      .assert(_ == t"rotate(45.0)")

      test(m"Rotate by 90 degrees"):
        (Transform.Rotate(Angle.degrees(90)): Transform).encode
      .assert(_ == t"rotate(90.0)")

      test(m"Rotate by 30 degrees"):
        (Transform.Rotate(Angle.degrees(30)): Transform).encode
      .assert(_ == t"rotate(30.0)")

      test(m"SkewY by 30 degrees"):
        (Transform.Skew(Angle.degrees(30), Orientation.Vertical): Transform).encode
      .assert(_ == t"skewY(30.0)")

      test(m"SkewX"):
        (Transform.Skew(Angle.degrees(45)): Transform).encode
      .assert(_ == t"skewX(45.0)")

      test(m"SkewY"):
        (Transform.Skew(Angle.degrees(45), Orientation.Vertical): Transform).encode
      .assert(_ == t"skewY(45.0)")

      test(m"Matrix identity"):
        (Transform.Matrix(Affine(1.0f, 0.0f, 0.0f, 1.0f, 0.0f, 0.0f)): Transform).encode
      .assert(_ == t"matrix(1.0,0.0,0.0,1.0,0.0,0.0)")

      test(m"Matrix translation"):
        (Transform.Matrix(Affine(1.0f, 0.0f, 0.0f, 1.0f, 5.0f, 10.0f)): Transform).encode
      .assert(_ == t"matrix(1.0,0.0,0.0,1.0,5.0,10.0)")

    suite(m"Groups, polylines and lettering"):
      test(m"Group wraps its figures"):
        Group(List(Rectangle((0, 0), 1, 1), Circle((0, 0), 1)), id = Svg.Id(t"pair")).in[Xml].show
      .assert(_ == t"""<g id="pair"><rect x="0.0" y="0.0" width="1.0" height="1.0"/><circle cx="0.0" cy="0.0" r="1.0"/></g>""")

      test(m"Empty group"):
        Group(Nil).in[Xml].show
      .assert(_ == t"""<g/>""")

      test(m"Polyline lists its points"):
        Polyline(List(Point(0, 0), Point(10, 5), Point(20, 0))).in[Xml].show
      .assert(_ == t"""<polyline points="0.0,0.0 10.0,5.0 20.0,0.0"/>""")

      test(m"Closed polyline is a polygon"):
        Polyline(List(Point(0, 0), Point(10, 5), Point(20, 0)), closed = true).in[Xml].show
      .assert(_ == t"""<polygon points="0.0,0.0 10.0,5.0 20.0,0.0"/>""")

      test(m"Lettering at its start"):
        Lettering((1, 2), t"Hello").in[Xml].show
      .assert(_ == t"""<text x="1.0" y="2.0">Hello</text>""")

      test(m"Lettering anchored at its middle on the hanging baseline"):
        Lettering((1, 2), t"Hi", Lettering.Anchor.Middle, Lettering.Baseline.Hanging).in[Xml].show
      .assert(_ == t"""<text x="1.0" y="2.0" text-anchor="middle" dominant-baseline="hanging">Hi</text>""")

      test(m"Lettering escapes markup"):
        Lettering((0, 0), t"a < b").in[Xml].show
      .assert(_ == t"""<text x="0.0" y="0.0">a &lt; b</text>""")

      test(m"Rectangle with style and id"):
        Rectangle((0, 0), 1, 1, style = Css.Style(fill = Srgb(1, 0, 0)), id = Svg.Id(t"box"))
        . in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="1.0" height="1.0" id="box" style="fill: #ff0000"/>""")

      test(m"Ellipse with style"):
        Circle((0, 0), 1, style = Css.Style(stroke = Srgb(0, 0, 1))).in[Xml].show
      .assert(_ == t"""<circle cx="0.0" cy="0.0" r="1.0" style="stroke: #0000ff"/>""")

      test(m"Group translate method"):
        Group(Nil).translate(Delta(1, 2)).in[Xml].show
      .assert(_ == t"""<g transform="translate(1.0,2.0)"/>""")

    suite(m"Fonts"):
      given (Typeface of "Menlo") is Typesettable in Web = Web.local()
      val menlo = Web.font(Typeface["Menlo"].bold)

      test(m"Lettering joins its font's declarations to its style"):
        Lettering((1, 2), t"Hi", font = Web.sansSerifFont).in[Xml].show
      . assert(_ == t"""<text x="1.0" y="2.0" style="font-family: sans-serif; font-weight: 400">Hi</text>""")

      test(m"A font in an optional field is paired from the provision in scope"):
        Lettering((0, 0), t"x", font = Font(Typeface["Menlo"].bold)).font.let(_.face.weight)
      . assert(_ == Face.Weight.Bold)

      test(m"An SVG carries one @font-face per typeface its lettering names"):
        val svg =
          Svg
            ( 10, 10,
              figures = List
                ( Lettering((0, 0), t"a", font = menlo),
                  Group(List(Lettering((0, 0), t"b", font = menlo))) ) )
          . in[Xml].show.s

        (svg.contains("<defs><style>@font-face"), svg.indexOf("@font-face") == svg.lastIndexOf("@font-face"))
      . assert(_ == (true, true))

      test(m"A generic family adds no definitions"):
        Svg(10, 10, figures = List(Lettering((0, 0), t"a", font = Web.sansSerifFont)))
        . in[Xml].show.s
        . contains("<defs>")
      . assert(_ == false)

      test(m"A typeface without a provision cannot letter an SVG"):
        demilitarize:
          Lettering((0, 0), t"x", font = Font(Typeface["Nope"].face))
        . exists(_.error)
      . assert(_ == true)

    suite(m"Outline with attributes"):
      test(m"Outline with id"):
        Outline(id = Svg.Id(t"plus")).moveTo((0, 0)).closed.in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 Z" id="plus"/>""")

      test(m"Outline with single transform"):
        Outline(transforms = List(Transform.Translate(Delta(10, 20))))
            .moveTo((0, 0)).closed.in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 Z" transform="translate(10.0,20.0)"/>""")

      test(m"Outline with multiple transforms"):
        Outline
         (transforms =
            List(Transform.Translate(Delta(1, 2)), Transform.Rotate(Angle.degrees(45))))
        . moveTo((0, 0)).closed.in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 Z" transform="translate(1.0,2.0) rotate(45.0)"/>""")

      test(m"Outline with id and transform"):
        Outline
         (id         = Svg.Id(t"shape1"),
          transforms = List(Transform.Translate(Delta(5, 5))))
        . moveTo((0, 0)).closed.in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 Z" id="shape1" transform="translate(5.0,5.0)"/>""")

    suite(m"Transform methods"):
      test(m"Outline rotate method"):
        Outline().moveTo((0, 0)).closed.rotate(Angle.degrees(90)).in[Xml].show
      .assert(_ == t"""<path d="M 0.0 0.0 Z" transform="rotate(90.0)"/>""")

      test(m"Rectangle translate method"):
        Rectangle((0, 0), 10, 5).translate(Delta(3, 4)).in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="10.0" height="5.0" transform="translate(3.0,4.0)"/>""")

      test(m"Translate using unary + on tuple"):
        Rectangle((0, 0), 10, 5).translate(+(3, 4)).in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="10.0" height="5.0" transform="translate(3.0,4.0)"/>""")

      test(m"Translate using unary - on tuple"):
        Rectangle((0, 0), 10, 5).translate(-(3, 4)).in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="10.0" height="5.0" transform="translate(-3.0,-4.0)"/>""")

      test(m"Ellipse skew method"):
        Ellipse((0, 0), 5, 5, Angle(0)).skew(Angle.degrees(45)).in[Xml].show
      .assert(_ == t"""<circle cx="0.0" cy="0.0" r="5.0" transform="skewX(45.0)"/>""")

      test(m"Chained transforms compose left-to-right"):
        Rectangle((0, 0), 1, 1).translate(Delta(5, 0)).rotate(Angle.degrees(45)).in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="1.0" height="1.0" transform="translate(5.0,0.0) rotate(45.0)"/>""")

      test(m"Scale with single argument"):
        Rectangle((0, 0), 10, 10).scale(2.0f).in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="10.0" height="10.0" transform="scale(2.0)"/>""")

      test(m"Scale with two arguments"):
        Rectangle((0, 0), 10, 10).scale(2.0f, 3.0f).in[Xml].show
      .assert(_ == t"""<rect x="0.0" y="0.0" width="10.0" height="10.0" transform="scale(2.0,3.0)"/>""")

      test(m"Svg wraps figures in group when transformed"):
        Svg(100, 100, figures = List(Rectangle((0, 0), 10, 10)))
          . rotate(Angle.degrees(45)).in[Xml].show
      .assert(_ == t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 100.0 100.0" width="100.0" height="100.0"><g transform="rotate(45.0)"><rect x="0.0" y="0.0" width="10.0" height="10.0"/></g></svg>""")

    suite(m"Affine arithmetic"):
      test(m"Delta + Delta yields Delta"):
        val result: Delta = Delta(1, 2) + Delta(3, 4)
        (result.dx, result.dy)
      .assert(_ == (4.0f, 6.0f))

      test(m"Delta - Delta yields Delta"):
        val result: Delta = Delta(5, 7) - Delta(2, 3)
        (result.dx, result.dy)
      .assert(_ == (3.0f, 4.0f))

      test(m"Point + Delta yields Point"):
        val result: Point = Point(1, 2) + Delta(3, 4)
        (result.x, result.y)
      .assert(_ == (4.0f, 6.0f))

      test(m"Point - Delta yields Point"):
        val result: Point = Point(5, 7) - Delta(2, 3)
        (result.x, result.y)
      .assert(_ == (3.0f, 4.0f))

      test(m"Point - Point yields Delta"):
        val result: Delta = Point(5, 7) - Point(2, 3)
        (result.dx, result.dy)
      .assert(_ == (3.0f, 4.0f))

      test(m"Scalar * Delta sum produces Delta"):
        val result: Delta = 7*Delta.Up + 3*Delta.Right
        (result.dx, result.dy)
      .assert(_ == (3.0f, -7.0f))

      test(m"Negate Delta yields Delta"):
        val result: Delta = -Delta(3, 4)
        (result.dx, result.dy)
      .assert(_ == (-3.0f, -4.0f))

      // By name: under `import soundness.*`, same-named generic extensions (savagery's own
      // `transform`, functions' `andThen`) outrank the companion extensions.
      import mosquito.Affine.{andThen, transform}

      test(m"Affine transform applies the homogeneous formula"):
        Affine(2.0f, 0.0f, 0.0f, 3.0f, 5.0f, 7.0f).transform(1.0f, 1.0f)
      .assert(_ == (7.0f, 10.0f))

      test(m"Affine andThen applies the first transform first"):
        val translate = Affine(1.0f, 0.0f, 0.0f, 1.0f, 10.0f, 0.0f)
        val scale = Affine(2.0f, 0.0f, 0.0f, 2.0f, 0.0f, 0.0f)
        translate.andThen(scale).transform(1.0f, 1.0f)
      .assert(_ == (22.0f, 2.0f))

      test(m"Affine identity is neutral for composition"):
        val affine = Affine(2.0f, 3.0f, 4.0f, 5.0f, 6.0f, 7.0f)
        val identity = Affine.identity[Float]
        (affine.andThen(identity), identity.andThen(affine))
      .assert(_ == (Affine(2.0f, 3.0f, 4.0f, 5.0f, 6.0f, 7.0f),
          Affine(2.0f, 3.0f, 4.0f, 5.0f, 6.0f, 7.0f)))

      test(m"Affine matrices compare structurally"):
        Affine(1.0f, 2.0f, 3.0f, 4.0f, 5.0f, 6.0f)
      .assert(_ == Affine(1.0f, 2.0f, 3.0f, 4.0f, 5.0f, 6.0f))

    suite(m"Gradient stops"):
      test(m"Stop with red at offset 0"):
        Stop(0.0, Red).in[Xml].show
      .assert(_ == t"""<stop offset="0.0" stop-color="#ff0000"/>""")

      test(m"Stop with blue at offset 1"):
        Stop(1.0, Blue).in[Xml].show
      .assert(_ == t"""<stop offset="1.0" stop-color="#0000ff"/>""")

      test(m"Stop with black at offset 0.5"):
        Stop(0.5, Black).in[Xml].show
      .assert(_ == t"""<stop offset="0.5" stop-color="#000000"/>""")

      test(m"Stop with white at offset 0.25"):
        Stop(0.25, White).in[Xml].show
      .assert(_ == t"""<stop offset="0.25" stop-color="#ffffff"/>""")

    suite(m"Linear gradient"):
      test(m"Single-stop gradient"):
        Svg.LinearGradient(Svg.Id(t"grad1"), Stop(0.0, Red)).in[Xml].show
      .assert: result =>
          result == t"""<linearGradient id="grad1"><stop offset="0.0" stop-color="#ff0000"/></linearGradient>"""

      test(m"Two-stop gradient"):
        Svg.LinearGradient(Svg.Id(t"grad2"), Stop(0.0, Red), Stop(1.0, Blue)).in[Xml].show
      .assert: result =>
          result == t"""<linearGradient id="grad2"><stop offset="0.0" stop-color="#ff0000"/><stop offset="1.0" stop-color="#0000ff"/></linearGradient>"""

      test(m"Three-stop gradient"):
        Svg.LinearGradient
         (Svg.Id(t"rainbow"),
          Stop(0.0, Red),
          Stop(0.5, Green),
          Stop(1.0, Blue))
        . in[Xml].show
      .assert: result =>
          result == t"""<linearGradient id="rainbow"><stop offset="0.0" stop-color="#ff0000"/><stop offset="0.5" stop-color="#008000"/><stop offset="1.0" stop-color="#0000ff"/></linearGradient>"""

    suite(m"SVG document"):
      test(m"Empty SVG"):
        Svg(100, 100).in[Xml].show
      .assert(_ == t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 100.0 100.0" width="100.0" height="100.0"/>""")

      test(m"SVG with single rectangle"):
        Svg(50, 50, figures = List(Rectangle((0, 0), 10, 10))).in[Xml].show
      .assert: result =>
          result == t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 50.0 50.0" width="50.0" height="50.0"><rect x="0.0" y="0.0" width="10.0" height="10.0"/></svg>"""

      test(m"SVG with two figures"):
        Svg
         (100,
          100,
          figures = List(Rectangle((0, 0), 10, 10), Circle((50, 50), 5)))
        . in[Xml].show
      .assert: result =>
          result == t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 100.0 100.0" width="100.0" height="100.0"><rect x="0.0" y="0.0" width="10.0" height="10.0"/><circle cx="50.0" cy="50.0" r="5.0"/></svg>"""

      test(m"SVG with defs"):
        Svg
         (100,
          100,
          defs = List(Svg.LinearGradient(Svg.Id(t"g1"), Stop(0.0, Red), Stop(1.0, Blue))))
        . in[Xml].show
      .assert: result =>
          result == t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 100.0 100.0" width="100.0" height="100.0"><defs><linearGradient id="g1"><stop offset="0.0" stop-color="#ff0000"/><stop offset="1.0" stop-color="#0000ff"/></linearGradient></defs></svg>"""

      test(m"SVG with defs and figures"):
        Svg
         (100,
          100,
          defs    = List(Svg.LinearGradient(Svg.Id(t"g1"), Stop(0.0, Red), Stop(1.0, Blue))),
          figures = List(Rectangle((0, 0), 50, 50)))
        . in[Xml].show
      .assert: result =>
          result == t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 100.0 100.0" width="100.0" height="100.0"><defs><linearGradient id="g1"><stop offset="0.0" stop-color="#ff0000"/><stop offset="1.0" stop-color="#0000ff"/></linearGradient></defs><rect x="0.0" y="0.0" width="50.0" height="50.0"/></svg>"""

    suite(m"SVG document with header"):
      test(m"Document[Svg] with UTF-8 includes XML declaration"):
        Document(Svg(10, 10), enc"UTF-8").show
      .assert: result =>
          result == t"""<?xml version="1.0" encoding="UTF-8"?><svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 10.0 10.0" width="10.0" height="10.0"/>"""

      test(m"Document[Svg] with content"):
        Document(Svg(50, 50, figures = List(Circle((25, 25), 10))), enc"UTF-8").show
      .assert: result =>
          result == t"""<?xml version="1.0" encoding="UTF-8"?><svg xmlns="http://www.w3.org/2000/svg" viewBox="0.0 0.0 50.0 50.0" width="50.0" height="50.0"><circle cx="25.0" cy="25.0" r="10.0"/></svg>"""

    suite(m"SVG parsing"):
      test(m"Parse empty SVG"):
        val svg = t"""<svg width="100" height="100"/>""".read[Svg]
        (svg.width, svg.height, svg.figures.size, svg.defs.size)
      .assert(_ == (100.0f, 100.0f, 0, 0))

      test(m"Parse an SVG file with its XML declaration and a comment"):
        val file =
          t"""<?xml version="1.0" encoding="UTF-8" standalone="no"?>"""
          + t"""<!-- Created with Inkscape (http://www.inkscape.org/) -->"""
          + t"""<svg width="100" height="100"/>"""

        val svg = file.read[Svg]
        (svg.width, svg.height, svg.figures.size)
      .assert(_ == (100.0f, 100.0f, 0))

      test(m"Parse a width and height with a unit"):
        val svg = t"""<svg width="48.5mm" height="20.00001mm"/>""".read[Svg]
        (svg.width, svg.height, svg.unit)
      .assert(_ == (48.5f, 20.00001f, Svg.Units.Mm))

      test(m"Parse a percentage width and height"):
        val svg = t"""<svg width="100%" height="50%"/>""".read[Svg]
        (svg.width, svg.height, svg.unit)
      .assert(_ == (100.0f, 50.0f, Svg.Units.Percent))

      test(m"A unitless width and height have no unit"):
        t"""<svg width="100" height="100"/>""".read[Svg].unit
      .assert(_ == Unset)

      test(m"A width and height with different units is an error"):
        try
          t"""<svg width="100%" height="50px"/>""".read[Svg]
          Unset
        catch case error: Svg.Error => error.reason
      .assert(_ == Svg.Error.Reason.MismatchedUnits(t"100%", t"50px"))

      test(m"A malformed length is an error"):
        try
          t"""<svg width="wide" height="50"/>""".read[Svg]
          Unset
        catch case error: Svg.Error => error.reason
      .assert(_ == Svg.Error.Reason.MalformedLength(t"wide"))

      test(m"Parse the viewBox independently of the width and height"):
        t"""<svg width="48.5mm" height="20mm" viewBox="0.0 0.0 48.5 20"/>""".read[Svg].viewBox
      .assert(_ == Svg.ViewBox(0, 0, 48.5f, 20))

      test(m"A viewBox may be comma-separated"):
        t"""<svg viewBox="1,2,3,4"/>""".read[Svg].viewBox
      .assert(_ == Svg.ViewBox(1, 2, 3, 4))

      test(m"An absent viewBox is unset"):
        t"""<svg width="10" height="10"/>""".read[Svg].viewBox
      .assert(_ == Unset)

      test(m"A malformed viewBox is an error"):
        try
          t"""<svg viewBox="0 0 10"/>""".read[Svg]
          Unset
        catch case error: Svg.Error => error.reason
      .assert(_ == Svg.Error.Reason.MalformedViewBox(t"0 0 10"))

      test(m"Round-trip: stated dimensions with a unit and a viewBox"):
        val shown = t"""<svg width="48.5mm" height="20mm" viewBox="0 0 48.5 20"/>""".read[Svg]
                    . in[Xml].show

        ( shown.contains(t"""width="48.5mm""""),
          shown.contains(t"""height="20.0mm""""),
          shown.contains(t"""viewBox="0.0 0.0 48.5 20.0"""") )
      .assert(_ == (true, true, true))

      test(m"Round-trip: a viewBox offset from the origin"):
        val shown =
          t"""<svg width="30" height="40" viewBox="10 20 30 40"/>""".read[Svg].in[Xml].show

        shown.read[Svg].in[Xml].show == shown
      .assert(_ == true)

      test(m"Parse SVG with rectangle"):
        val svg =
          t"""<svg width="50" height="50"><rect x="0" y="0" width="10" height="10"/></svg>"""
        . read[Svg]

        svg.figures
      .assert(_ == List(Rectangle(Point(0, 0), 10, 10)))

      test(m"Parse SVG with circle"):
        val svg = t"""<svg width="100" height="100"><circle cx="10" cy="20" r="5"/></svg>"""
                . read[Svg]

        svg.figures
      .assert(_ == List(Ellipse(Point(10, 20), 5, 5, Angle(0))))

      test(m"Parse SVG with ellipse"):
        val svg =
          t"""<svg width="100" height="100"><ellipse cx="1" cy="2" rx="3" ry="4"/></svg>"""
        . read[Svg]

        svg.figures
      .assert(_ == List(Ellipse(Point(1, 2), 3, 4, Angle(0))))

      test(m"Parse SVG with simple path"):
        val svg = t"""<svg width="10" height="10"><path d="M 0 0 L 1 1 Z"/></svg>""".read[Svg]
        svg.figures.size
      .assert(_ == 1)

      test(m"Parse SVG with path and check ops"):
        val svg = t"""<svg width="10" height="10"><path d="M 0 0 L 1 1 Z"/></svg>""".read[Svg]
        svg.figures.head
      .assert:
          case Outline(ops, Unset, Unset, Nil) =>
            ops.reverse == List(Stroke.MoveTo(Point(0, 0)), Stroke.DrawTo(Point(1, 1)), Stroke.Close)
          case _ => false

      test(m"Parse path with relative h and v"):
        val svg = t"""<svg width="10" height="10"><path d="M 0 0 h 2 v -2 Z"/></svg>""".read[Svg]
        svg.figures.head
      .assert:
          case Outline(ops, _, _, _) =>
            ops.reverse == List
             (Stroke.MoveTo(Point(0, 0)),
              Stroke.Draw(Delta(2, 0)),
              Stroke.Draw(Delta(0, -2)),
              Stroke.Close)
          case _ => false

      test(m"Parse path with id"):
        val svg = t"""<svg width="10" height="10"><path id="x" d="M 0 0 Z"/></svg>""".read[Svg]
        svg.figures.head
      .assert:
          case Outline(_, _, id, _) => id == Svg.Id(t"x")
          case _                    => false

      test(m"Parse path with single transform"):
        val svg = t"""<svg width="10" height="10"><path d="M 0 0 Z" transform="translate(5,10)"/></svg>"""
                . read[Svg]

        svg.figures.head
      .assert:
          case Outline(_, _, _, transforms) =>
            transforms == List(Transform.Translate(Delta(5, 10)))
          case _ => false

      test(m"Parse path with multiple transforms"):
        val svg = t"""<svg width="10" height="10"><path d="M 0 0 Z" transform="translate(1,2) rotate(45)"/></svg>"""
                . read[Svg]

        svg.figures.head
      .assert:
          case Outline(_, _, _, transforms) =>
            transforms == List(Transform.Translate(Delta(1, 2)), Transform.Rotate(Angle.degrees(45)))
          case _ => false

      test(m"Parse rgb hex color #ff0000"):
        val svg =
          t"""<svg width="10" height="10"><defs><linearGradient id="g"><stop offset="0" stop-color="#ff0000"/></linearGradient></defs></svg>"""
        . read[Svg]

        svg.defs.head
      .assert:
          case lg: Svg.LinearGradient[Srgb @unchecked] =>
            lg.stops.length == 1 && lg.stops.head.color == Srgb(1.0, 0.0, 0.0)

      test(m"Parse short hex #f00"):
        val svg =
          t"""<svg width="10" height="10"><defs><linearGradient id="g"><stop offset="0" stop-color="#f00"/></linearGradient></defs></svg>"""
        . read[Svg]

        svg.defs.head
      .assert:
          case lg: Svg.LinearGradient[Srgb @unchecked] => lg.stops.head.color == Srgb(1.0, 0.0, 0.0)

      test(m"Parse rgb function"):
        val svg =
          t"""<svg width="10" height="10"><defs><linearGradient id="g"><stop offset="0.5" stop-color="rgb(255,0,0)"/></linearGradient></defs></svg>"""
        . read[Svg]

        svg.defs.head
      .assert:
          case lg: Svg.LinearGradient[Srgb @unchecked] => lg.stops.head.color == Srgb(1.0, 0.0, 0.0)

      test(m"Parse named color red"):
        val svg =
          t"""<svg width="10" height="10"><defs><linearGradient id="g"><stop offset="0" stop-color="red"/></linearGradient></defs></svg>"""
        . read[Svg]

        svg.defs.head
      .assert:
          case lg: Svg.LinearGradient[Srgb @unchecked] => lg.stops.head.color == Srgb(1.0, 0.0, 0.0)

      test(m"Parse linear gradient with id"):
        val svg =
          t"""<svg width="10" height="10"><defs><linearGradient id="myGrad"><stop offset="0" stop-color="#ff0000"/></linearGradient></defs></svg>"""

        . read[Svg]

        svg.defs.head
      .assert:
          case lg: Svg.LinearGradient[?] => lg.id == Svg.Id(t"myGrad")

      test(m"Skip unknown element"):
        val svg =
          t"""<svg width="10" height="10"><image href="x.png"/><rect x="0" y="0" width="5" height="5"/></svg>"""
        . read[Svg]

        svg.figures.size
      .assert(_ == 1)

      test(m"Parse group as a Group figure"):
        val svg =
          t"""<svg width="10" height="10"><g id="pair"><rect x="0" y="0" width="5" height="5"/><circle cx="0" cy="0" r="3"/></g></svg>"""
        . read[Svg]

        svg.figures.head
      .assert:
          case Group(figures, id, _, _) =>
            id == Svg.Id(t"pair") && figures == List(Rectangle((0, 0), 5, 5), Circle((0, 0), 3))
          case _ => false

      test(m"Parse polyline points"):
        val svg =
          t"""<svg width="10" height="10"><polyline points="0,0 10,5 20 0"/></svg>""".read[Svg]

        svg.figures.head
      .assert(_ == Polyline(List(Point(0, 0), Point(10, 5), Point(20, 0))))

      test(m"Parse polygon as closed polyline"):
        val svg =
          t"""<svg width="10" height="10"><polygon points="0,0 10,5 20,0"/></svg>""".read[Svg]

        svg.figures.head
      .assert(_ == Polyline(List(Point(0, 0), Point(10, 5), Point(20, 0)), closed = true))

      test(m"Parse text with anchor and baseline"):
        val svg =
          t"""<svg width="10" height="10"><text x="1" y="2" text-anchor="middle" dominant-baseline="hanging">Hi</text></svg>"""
        . read[Svg]

        svg.figures.head
      .assert:
          case Lettering(position, text, anchor, baseline, _, _, _, _) =>
            position == Point(1, 2) && text == t"Hi" && anchor == Lettering.Anchor.Middle
            && baseline == Lettering.Baseline.Hanging
          case _ => false

      test(m"Parse rectangle style and id"):
        val svg =
          t"""<svg width="10" height="10"><rect x="0" y="0" width="5" height="5" id="r" style="fill: red; stroke-width: 2px"/></svg>"""
        . read[Svg]

        svg.figures.head
      .assert:
          case Rectangle(_, _, _, _, style, id) =>
            id == Svg.Id(t"r") && style.let(_.text) == t"fill: red; stroke-width: 2px"
          case _ => false

      test(m"Ignore unknown attributes"):
        val svg = t"""<svg width="10" height="10"><rect x="0" y="0" width="5" height="5" cue="exit"/></svg>"""
                . read[Svg]

        svg.figures.head
      .assert(_ == Rectangle(Point(0, 0), 5, 5))

      test(m"Default missing attributes to zero"):
        val svg = t"""<svg width="10" height="10"><rect width="5" height="5"/></svg>""".read[Svg]
        svg.figures.head
      .assert(_ == Rectangle(Point(0, 0), 5, 5))

      test(m"Round-trip: rectangle"):
        val encoded = Svg(100, 100, figures = List(Rectangle((2, 3), 8, 4))).in[Xml].show
        encoded.read[Svg].in[Xml].show == encoded
      .assert(_ == true)

      test(m"Round-trip: circle"):
        val encoded = Svg(100, 100, figures = List(Circle((50, 50), 10))).in[Xml].show
        encoded.read[Svg].in[Xml].show == encoded
      .assert(_ == true)

      test(m"Round-trip: ellipse"):
        val encoded = Svg(100, 100, figures = List(Ellipse((0, 0), 5, 3, Angle(0)))).in[Xml].show
        encoded.read[Svg].in[Xml].show == encoded
      .assert(_ == true)

      test(m"Round-trip: path"):
        val encoded =
          Svg(100, 100, figures = List(Outline().moveTo((0, 0)).lineTo((1, 1)).closed)).in[Xml].show

        encoded.read[Svg].in[Xml].show == encoded
      .assert(_ == true)

      test(m"Round-trip: path with id and transform"):
        val encoded = Svg
         (100,
          100,
          figures = List
           (Outline
             (id         = Svg.Id(t"shape1"),
              transforms = List(Transform.Translate(Delta(5, 10))))
            . moveTo((0, 0)).closed))
        . in[Xml].show

        encoded.read[Svg].in[Xml].show == encoded
      .assert(_ == true)

      test(m"Round-trip: group with nested figures and text"):
        val encoded = Svg
         (100,
          100,
          figures = List
           (Group
             (List
               (Rectangle((0, 0), 10, 10, style = Css.Style(fill = Srgb(1, 0, 0)), id = Svg.Id(t"box")),
                Polyline(List(Point(0, 0), Point(5, 5))),
                Polyline(List(Point(0, 0), Point(5, 5), Point(0, 5)), closed = true),
                Lettering((1, 2), t"label", Lettering.Anchor.End, Lettering.Baseline.Middle)),
              id = Svg.Id(t"axes"),
              transforms = List(Transform.Translate(Delta(5, 10))))))
        . in[Xml].show

        encoded.read[Svg].in[Xml].show == encoded
      .assert(_ == true)

      test(m"Round-trip: SVG with multiple figures"):
        val encoded = Svg
         (100, 100, figures = List(Rectangle((0, 0), 10, 10), Circle((50, 50), 5)))
        . in[Xml].show

        encoded.read[Svg].in[Xml].show == encoded
      .assert(_ == true)

      test(m"Round-trip: Document[Svg]"):
        val encoded =
          Document(Svg(50, 50, figures = List(Circle((25, 25), 10))), enc"UTF-8").show

        encoded.load[Svg].show == encoded
      .assert(_ == true)

      test(m"load[Svg] preserves encoding metadata"):
        val original = Document(Svg(10, 10), enc"UTF-8")
        val parsed: Document[Svg] = original.show.load[Svg]
        parsed.metadata.name
      .assert(_ == t"UTF-8")

      test(m"load[Svg] from bytes"):
        val original = Document(Svg(10, 10), enc"UTF-8")
        val bytes: Data = Array.unsafeFrozen(original.show.s.getBytes("UTF-8").nn)
        val parsed: Document[Svg] = bytes.load[Svg]
        (parsed.show == original.show, parsed.metadata.name)
      .assert(_ == (true, t"UTF-8"))

      test(m"Non-SVG root raises NotAnSvg"):
        capture[Svg.Error](t"""<html/>""".read[Svg])
      .assert:
          case Svg.Error(Svg.Error.Reason.NotAnSvg(_)) => true
          case _                                     => false

    suite(m"Native-rendering coverage"):
      test(m"savagery's types inspect natively"):
        Inspectable.fallbacks
         ( Point(3, 4).inspect,
           Delta(1, -2).inspect,
           Svg.Id(t"logo").inspect,
           Rectangle((0, 0), 10, 5).inspect,
           Ellipse((1, 2), 3, 4, Angle(0)).inspect,
           Outline().moveTo((0, 0)).lineTo((3, 4)).inspect,
           Group(List(Rectangle((0, 0), 1, 1)), id = Svg.Id(t"g")).inspect,
           Polyline(List(Point(0, 0), Point(1, 1)), closed = true).inspect,
           Lettering((0, 0), t"x", Lettering.Anchor.End, Lettering.Baseline.Middle).inspect,
           Transform.Rotate(Angle(0)).inspect,
           Transform.Matrix(Affine[Float](1, 0, 0, 1, 0, 0)).inspect,
           Stroke.MoveTo(Point(0, 0)).inspect )

      . assert(_ == Nil)

      test(m"a point shows both coordinates"):
        Point(3, 4).inspect
      . assert(_ == t"Point(x:3.0F ╱ y:4.0F)")

      test(m"a delta shows both components"):
        Delta(1, -2).inspect
      . assert(_ == t"Delta(dx:1.0F ╱ dy:-2.0F)")

      test(m"an SVG id names its type"):
        Svg.Id(t"logo").inspect
      . assert(_ == t"""Svg.Id(t"logo")""")
