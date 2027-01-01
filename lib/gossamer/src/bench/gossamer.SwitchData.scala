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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package gossamer

import anticipation.*
import proscenium.*

// What a `switch` saves in four places which choose among texts: the names of CSS's value
// primitives, of SVG's figures, of HTTP's methods and of the aliases of the standard PDF
// fonts, each chosen as its library chooses it, by a `switch`, and as it did before, by a
// `match`. The subjects are fresh texts equal to the names, in a shuffled order.
enum Dispatch:
  case Switched, Matched

object SwitchData:
  inline val size = 1024

  private def subjects(from: Array[Text]^{}): Array[Text]^{} =
    val random = new java.util.Random(2718281828L)
    Array.tabulate(size) { index => new String(from(random.nextInt(from.length))) }

  val cssEvenNames: Array[Text]^{} =
    Array
      (
        "length", "percentage", "number", "number-token", "integer", "angle", "time",
        "resolution", "frequency", "flex", "ratio", "declaration-value", "any-value",
        "dimension", "dimension-token", "string", "string-token", "url", "url-token",
        "hex-color", "hash-token", "custom-ident", "ident", "ident-token", "dashed-ident",
        "custom-property-name" )

  val cssEven: Array[Text]^{} = subjects(cssEvenNames)

  val svgEvenNames: Array[Text]^{} =
    Array
      (
        "rect", "circle", "ellipse", "path", "g", "polyline", "polygon", "text" )

  val svgEven: Array[Text]^{} = subjects(svgEvenNames)

  val svgUsualNames: Array[Text]^{} =
    Array.from:
        scala.List.fill(50)("path") ++ scala.List.fill(20)("g") ++
        scala.List.fill(10)("rect") ++ scala.List.fill(8)("circle") ++
        scala.List.fill(6)("text") ++ scala.List.fill(2)("polyline") ++
        scala.List.fill(2)("polygon") ++ scala.List.fill(2)("ellipse")

  val svgUsual: Array[Text]^{} = subjects(svgUsualNames)

  val httpUsualNames: Array[Text]^{} =
    Array.from:
        scala.List.fill(60)("GET") ++ scala.List.fill(25)("POST") ++
        scala.List.fill(5)("PUT") ++ scala.List.fill(5)("DELETE") ++
        scala.List.fill(3)("HEAD") ++ scala.List.fill(2)("OPTIONS")

  val httpUsual: Array[Text]^{} = subjects(httpUsualNames)

  val fontEvenNames: Array[Text]^{} =
    Array
      (
        "Arial", "ArialMT", "Arial-BoldMT", "Arial-ItalicMT", "Arial-BoldItalicMT",
        "TimesNewRomanPSMT", "TimesNewRomanPS-BoldMT", "TimesNewRomanPS-ItalicMT",
        "TimesNewRomanPS-BoldItalicMT", "CourierNew", "CourierNewPSMT",
        "CourierNewPS-BoldMT", "CourierNewPS-ItalicMT", "CourierNewPS-BoldItalicMT" )

  val fontEven: Array[Text]^{} = subjects(fontEvenNames)

  def cssSwitched(label: Text): Int = label.switch:
    case "length" => 1
    case "percentage" => 2
    case "number" | "number-token" | "integer" => 3
    case "angle" => 4
    case "time" => 5
    case "resolution" => 6
    case "frequency" => 7
    case "flex" => 8
    case "ratio" => 9
    case "declaration-value" | "any-value" => 10
    case "dimension" | "dimension-token" => 11
    case "string" | "string-token" => 12
    case "url" | "url-token" => 13
    case "hex-color" | "hash-token" => 14
    case "custom-ident" | "ident" | "ident-token" | "dashed-ident" | "custom-property-name" => 15
    case _ => 0

  def cssMatched(label: Text): Int = label match
    case "length" => 1
    case "percentage" => 2
    case "number" | "number-token" | "integer" => 3
    case "angle" => 4
    case "time" => 5
    case "resolution" => 6
    case "frequency" => 7
    case "flex" => 8
    case "ratio" => 9
    case "declaration-value" | "any-value" => 10
    case "dimension" | "dimension-token" => 11
    case "string" | "string-token" => 12
    case "url" | "url-token" => 13
    case "hex-color" | "hash-token" => 14
    case "custom-ident" | "ident" | "ident-token" | "dashed-ident" | "custom-property-name" => 15
    case _ => 0

  def svgSwitched(label: Text): Int = label.switch:
    case "rect" => 1
    case "circle" => 2
    case "ellipse" => 3
    case "path" => 4
    case "g" => 5
    case "polyline" => 6
    case "polygon" => 7
    case "text" => 8
    case _ => 0

  def svgMatched(label: Text): Int = label match
    case "rect" => 1
    case "circle" => 2
    case "ellipse" => 3
    case "path" => 4
    case "g" => 5
    case "polyline" => 6
    case "polygon" => 7
    case "text" => 8
    case _ => 0

  def httpSwitched(label: Text): Int = label.switch:
    case "HEAD" => 1
    case "POST" => 2
    case "PUT" => 3
    case "DELETE" => 4
    case "CONNECT" => 5
    case "OPTIONS" => 6
    case "TRACE" => 7
    case "PATCH" => 8
    case _ => 0

  def httpMatched(label: Text): Int = label match
    case "HEAD" => 1
    case "POST" => 2
    case "PUT" => 3
    case "DELETE" => 4
    case "CONNECT" => 5
    case "OPTIONS" => 6
    case "TRACE" => 7
    case "PATCH" => 8
    case _ => 0

  def fontSwitched(label: Text): Int = label.switch:
    case "Arial" | "ArialMT" => 1
    case "Arial-BoldMT" => 2
    case "Arial-ItalicMT" => 3
    case "Arial-BoldItalicMT" => 4
    case "TimesNewRomanPSMT" => 5
    case "TimesNewRomanPS-BoldMT" => 6
    case "TimesNewRomanPS-ItalicMT" => 7
    case "TimesNewRomanPS-BoldItalicMT" => 8
    case "CourierNew" | "CourierNewPSMT" => 9
    case "CourierNewPS-BoldMT" => 10
    case "CourierNewPS-ItalicMT" => 11
    case "CourierNewPS-BoldItalicMT" => 12
    case _ => 0

  def fontMatched(label: Text): Int = label match
    case "Arial" | "ArialMT" => 1
    case "Arial-BoldMT" => 2
    case "Arial-ItalicMT" => 3
    case "Arial-BoldItalicMT" => 4
    case "TimesNewRomanPSMT" => 5
    case "TimesNewRomanPS-BoldMT" => 6
    case "TimesNewRomanPS-ItalicMT" => 7
    case "TimesNewRomanPS-BoldItalicMT" => 8
    case "CourierNew" | "CourierNewPSMT" => 9
    case "CourierNewPS-BoldMT" => 10
    case "CourierNewPS-ItalicMT" => 11
    case "CourierNewPS-BoldItalicMT" => 12
    case _ => 0

  def cssEvenSwitched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += cssSwitched(cssEven(index)) }
    sum

  def cssEvenMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += cssMatched(cssEven(index)) }
    sum

  def svgEvenSwitched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += svgSwitched(svgEven(index)) }
    sum

  def svgEvenMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += svgMatched(svgEven(index)) }
    sum

  def svgUsualSwitched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += svgSwitched(svgUsual(index)) }
    sum

  def svgUsualMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += svgMatched(svgUsual(index)) }
    sum

  def httpUsualSwitched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += httpSwitched(httpUsual(index)) }
    sum

  def httpUsualMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += httpMatched(httpUsual(index)) }
    sum

  def fontEvenSwitched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += fontSwitched(fontEven(index)) }
    sum

  def fontEvenMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += fontMatched(fontEven(index)) }
    sum
