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
package querencia

import soundness.*

// The calls to the browser which the definitions must reject. Each is checked where it is
// written, before anything is emitted, so these need no JavaScript classpath; they are kept
// apart from the calls which should compile because Larceny compiles the whole of a file
// again for each `demilitarize`.
object BrowserErrors:
  type Event = Foreign of "Event" from Browser
  type Element = Foreign of "HTMLElement" from Browser

  def unreadable: List[Subcompiler.Diagnostic] = demilitarize:
    document.nodeName = t"Elsinore"

  def uncallable: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"ghost").narrow["HTMLElement"].let((found: Element) => found.click = t"Elsinore")

  def missing: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"ghost").narrow["HTMLElement"].let((found: Element) => found.crown = t"Elsinore")

  def mistyped: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"ghost").narrow["HTMLElement"].let((found: Element) => found.draggable = t"Elsinore")

  def unwanted: List[Subcompiler.Diagnostic] = demilitarize:
    window.alert((event: Event) => ())

  def crowded: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"bell").or(document.createElement(t"p")).addEventListener(t"toll", (event: Event, again: Event) => ())

  def unrelated: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"bell").or(document.createElement(t"p")).addEventListener(t"toll", (element: Element) => ())

  def untyped: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"bell").or(document.createElement(t"p")).addEventListener(t"toll", (event: Foreign) => ())

  def fruitless: List[Subcompiler.Diagnostic] = demilitarize:
    val all: U32 = 1
    document.createNodeIterator(document, all, (node: Foreign of "Node" from Browser) => t"rose")

  def inherited: List[Subcompiler.Diagnostic] = demilitarize:
    window.dispatchEvent(document)

  def unawaited: List[Subcompiler.Diagnostic] = demilitarize:
    document.title.await()

  def unchained: List[Subcompiler.Diagnostic] = demilitarize:
    document.title.map((title: Text) => ())

  def mismatched: List[Subcompiler.Diagnostic] = demilitarize:
    window.fetch(t"/hamlet").map((body: Text) => ())

  def undefined: List[Subcompiler.Diagnostic] = demilitarize:
    Browser.Macbeth(t"Thane of Cawdor")

  def unmakeable: List[Subcompiler.Diagnostic] = demilitarize:
    Browser.Window()

  def overfull: List[Subcompiler.Diagnostic] = demilitarize:
    Browser.URL(t"/lear", t"https://globe.example", t"/hamlet")

  def stray: List[Subcompiler.Diagnostic] = demilitarize:
    Browser.Request(t"/lear", (crown = t"gold"))

  def misfiled: List[Subcompiler.Diagnostic] = demilitarize:
    Browser.Request(t"/lear", (method = true))

  def lacking: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"ghost").or(document.createElement(t"p")).attachShadow((delegatesFocus = true))

  def unrecorded: List[Subcompiler.Diagnostic] = demilitarize:
    window.alert((method = t"POST"))

  def nullable: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"ghost").remove()

  def certain: List[Subcompiler.Diagnostic] = demilitarize:
    document.createElement(t"p").or(document.createElement(t"div"))

  def unfit: List[Subcompiler.Diagnostic] = demilitarize:
    document.getElementById(t"ghost").let((event: Event) => event.preventDefault())

  def unlike: List[Subcompiler.Diagnostic] = demilitarize:
    document.title.narrow["Element"]

  def unshared: List[Subcompiler.Diagnostic] = demilitarize:
    Browser.Window.name

  def unknown: List[Subcompiler.Diagnostic] = demilitarize:
    Browser.Macbeth.crown

  def overloaded: List[Subcompiler.Diagnostic] = demilitarize:
    window.scrollTo(1, 2, 3)

  def irrecoverable: List[Subcompiler.Diagnostic] = demilitarize:
    window.fetch(t"/hamlet").recover((error: Foreign of "any" from Browser) => t"silence")

  def unmade: List[Subcompiler.Diagnostic] = demilitarize:
    case class Knell(name: Text)

    given knell: (Knell is Constructible in Browser of "Event" by Text) = Constructible(_.name)

    document.createElement(t"p").appendChild(Knell(t"toll"))

  def misbuilt: List[Subcompiler.Diagnostic] = demilitarize:
    case class Knell(count: Int)

    given knell: (Knell is Constructible in Browser of "Event" by Int) = Constructible(_.count)

    window.dispatchEvent(Knell(3))
