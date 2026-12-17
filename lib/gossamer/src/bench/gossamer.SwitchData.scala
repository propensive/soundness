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
    Array.tabulate(size) { index => new String(from(random.nextInt(from.length)).s).tt }

  val cssEvenNames: Array[Text]^{} =
    Array
      (
        t"length", t"percentage", t"number", t"number-token", t"integer", t"angle", t"time",
        t"resolution", t"frequency", t"flex", t"ratio", t"declaration-value", t"any-value",
        t"dimension", t"dimension-token", t"string", t"string-token", t"url", t"url-token",
        t"hex-color", t"hash-token", t"custom-ident", t"ident", t"ident-token", t"dashed-ident",
        t"custom-property-name" )

  val cssEven: Array[Text]^{} = subjects(cssEvenNames)

  val svgEvenNames: Array[Text]^{} =
    Array
      (
        t"rect", t"circle", t"ellipse", t"path", t"g", t"polyline", t"polygon", t"text" )

  val svgEven: Array[Text]^{} = subjects(svgEvenNames)

  val svgUsualNames: Array[Text]^{} =
    Array.from:
        scala.List.fill(50)(t"path") ++ scala.List.fill(20)(t"g") ++
        scala.List.fill(10)(t"rect") ++ scala.List.fill(8)(t"circle") ++
        scala.List.fill(6)(t"text") ++ scala.List.fill(2)(t"polyline") ++
        scala.List.fill(2)(t"polygon") ++ scala.List.fill(2)(t"ellipse")

  val svgUsual: Array[Text]^{} = subjects(svgUsualNames)

  val httpUsualNames: Array[Text]^{} =
    Array.from:
        scala.List.fill(60)(t"GET") ++ scala.List.fill(25)(t"POST") ++
        scala.List.fill(5)(t"PUT") ++ scala.List.fill(5)(t"DELETE") ++
        scala.List.fill(3)(t"HEAD") ++ scala.List.fill(2)(t"OPTIONS")

  val httpUsual: Array[Text]^{} = subjects(httpUsualNames)

  val fontEvenNames: Array[Text]^{} =
    Array
      (
        t"Arial", t"ArialMT", t"Arial-BoldMT", t"Arial-ItalicMT", t"Arial-BoldItalicMT",
        t"TimesNewRomanPSMT", t"TimesNewRomanPS-BoldMT", t"TimesNewRomanPS-ItalicMT",
        t"TimesNewRomanPS-BoldItalicMT", t"CourierNew", t"CourierNewPSMT",
        t"CourierNewPS-BoldMT", t"CourierNewPS-ItalicMT", t"CourierNewPS-BoldItalicMT" )

  val fontEven: Array[Text]^{} = subjects(fontEvenNames)

  def cssSwitched(label: Text): Int = label.switch:
    case t"length" => 1
    case t"percentage" => 2
    case t"number" | t"number-token" | t"integer" => 3
    case t"angle" => 4
    case t"time" => 5
    case t"resolution" => 6
    case t"frequency" => 7
    case t"flex" => 8
    case t"ratio" => 9
    case t"declaration-value" | t"any-value" => 10
    case t"dimension" | t"dimension-token" => 11
    case t"string" | t"string-token" => 12
    case t"url" | t"url-token" => 13
    case t"hex-color" | t"hash-token" => 14
    case t"custom-ident" | t"ident" | t"ident-token" | t"dashed-ident" | t"custom-property-name" => 15
    case _ => 0

  def cssMatched(label: Text): Int = label match
    case t"length" => 1
    case t"percentage" => 2
    case t"number" | t"number-token" | t"integer" => 3
    case t"angle" => 4
    case t"time" => 5
    case t"resolution" => 6
    case t"frequency" => 7
    case t"flex" => 8
    case t"ratio" => 9
    case t"declaration-value" | t"any-value" => 10
    case t"dimension" | t"dimension-token" => 11
    case t"string" | t"string-token" => 12
    case t"url" | t"url-token" => 13
    case t"hex-color" | t"hash-token" => 14
    case t"custom-ident" | t"ident" | t"ident-token" | t"dashed-ident" | t"custom-property-name" => 15
    case _ => 0

  def svgSwitched(label: Text): Int = label.switch:
    case t"rect" => 1
    case t"circle" => 2
    case t"ellipse" => 3
    case t"path" => 4
    case t"g" => 5
    case t"polyline" => 6
    case t"polygon" => 7
    case t"text" => 8
    case _ => 0

  def svgMatched(label: Text): Int = label match
    case t"rect" => 1
    case t"circle" => 2
    case t"ellipse" => 3
    case t"path" => 4
    case t"g" => 5
    case t"polyline" => 6
    case t"polygon" => 7
    case t"text" => 8
    case _ => 0

  def httpSwitched(label: Text): Int = label.switch:
    case t"HEAD" => 1
    case t"POST" => 2
    case t"PUT" => 3
    case t"DELETE" => 4
    case t"CONNECT" => 5
    case t"OPTIONS" => 6
    case t"TRACE" => 7
    case t"PATCH" => 8
    case _ => 0

  def httpMatched(label: Text): Int = label match
    case t"HEAD" => 1
    case t"POST" => 2
    case t"PUT" => 3
    case t"DELETE" => 4
    case t"CONNECT" => 5
    case t"OPTIONS" => 6
    case t"TRACE" => 7
    case t"PATCH" => 8
    case _ => 0

  def fontSwitched(label: Text): Int = label.switch:
    case t"Arial" | t"ArialMT" => 1
    case t"Arial-BoldMT" => 2
    case t"Arial-ItalicMT" => 3
    case t"Arial-BoldItalicMT" => 4
    case t"TimesNewRomanPSMT" => 5
    case t"TimesNewRomanPS-BoldMT" => 6
    case t"TimesNewRomanPS-ItalicMT" => 7
    case t"TimesNewRomanPS-BoldItalicMT" => 8
    case t"CourierNew" | t"CourierNewPSMT" => 9
    case t"CourierNewPS-BoldMT" => 10
    case t"CourierNewPS-ItalicMT" => 11
    case t"CourierNewPS-BoldItalicMT" => 12
    case _ => 0

  def fontMatched(label: Text): Int = label match
    case t"Arial" | t"ArialMT" => 1
    case t"Arial-BoldMT" => 2
    case t"Arial-ItalicMT" => 3
    case t"Arial-BoldItalicMT" => 4
    case t"TimesNewRomanPSMT" => 5
    case t"TimesNewRomanPS-BoldMT" => 6
    case t"TimesNewRomanPS-ItalicMT" => 7
    case t"TimesNewRomanPS-BoldItalicMT" => 8
    case t"CourierNew" | t"CourierNewPSMT" => 9
    case t"CourierNewPS-BoldMT" => 10
    case t"CourierNewPS-ItalicMT" => 11
    case t"CourierNewPS-BoldItalicMT" => 12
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
