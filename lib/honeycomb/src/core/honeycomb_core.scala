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
package honeycomb

import scala.language.dynamics
import scala.util.NotGiven

import anticipation.*
import contextual.*
import gesticulate.*
import gossamer.*
import prepositional.*
import rudiments.*
import turbulence.*

export honeycomb.internal.Attributes

extension [renderable: Renderable](value: renderable)
  def html: Html of renderable.Form = renderable.render(value)

package attributives:
  given textAttributive: [target] => Text is Attributive to target =
    (key, value) => (key, value)

extension (inline context: StringContext)
  transparent inline def h: Interpolation = interpolation[Html](context)

// How two HTML nodes or fragments are compared, other than as the content they are.
package equalities:
  // An element is its attributes in the order they are in, and a fragment of one node is not
  // that node.
  given representationalHtmlEquality: Html is Discernible =
    Discernible.by[Html](html => Html.shape(html, false))

package htmlDoms:
  given whatwg: Whatwg = Whatwg()
  given html4Transitional: Html4Transitional = Html4Transitional()

package formatting:
  given indentedHtmlFormatting: Html.Formatting = Html.Formatting(indented = true)
  given compactHtmlFormatting: Html.Formatting = Html.Formatting(indented = false)

package stylesheets:
  given uncheckedClasses: [classname <: Label: ValueOf] => NotGiven[classname =:= "apply"]
  =>  Attribution of classname =

    new Attribution(t"class"):
      type Topic = classname

package recoveries:
  given permissiveRecovery: Html.Recovery.Permissive = new Html.Recovery.Permissive

package construables:
  given htmlConstruable: ("text/html" is Construable to Document[Html]) = Construable()

package detectables:
  // A document type declaration or an `html` element, in any case; neither is required, and
  // XHTML may open with an XML declaration instead.
  given htmlDetectable
  :   ("text/html" is Detectable under Detection.Plausible over Probe to Document[Html]) =

    Detectable: probe =>
      probe.skipWhitespace()
      val opening = probe.take(14).ascii.lower
      opening == t"<!doctype html" || opening.starts(t"<html")
