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
package harlequin

import anticipation.*
import contingency.*
import gossamer.*
import harlequin.*
import honeycomb.*
import nomenclature.*
import prepositional.*
import punctuation.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

import harlequin.SourceCode.{Accent, Token}
import murmuration.to
import htmlDoms.whatwg, whatwg.*

trait CommonFormattable extends Formattable:
  given lineClass: (Attribution of "line" | "amok") = Attribution.classes()

  // The accent becomes a CSS class; a term/type token's `Token.Role` (binding/usage) becomes a
  // second class, so a stylesheet — the styling policy for this front-end — can e.g.
  // italicise `.binding` on top of the accent's colour. A name's `Token.Sort` is a class too,
  // and so is each `Token.Quality` it has: `.parameter`, `.erased`, `.deprecated`.
  def classes
    ( accent:    Accent,
      role:      Optional[Token.Role],
      sort:      Optional[Token.Sort] = Unset,
      qualities: Set[Token.Quality]   = Set() )
  :   ClassList =

    // The name is a case name of `Accent`, `Token.Role`, `Token.Sort` or `Token.Quality` in
    // lower case: letters only, which is a valid CSS identifier.
    def cssClass(name: Text): Name[CssClass] = unsafely(Name[CssClass](name))

    val named: List[Name[CssClass]] =
      List(cssClass(accent.show.lower))
      + role.lay(Nil) { role => List(cssClass(role.show.lower)) }
      + sort.lay(Nil) { sort => List(cssClass(sort.show.lower)) }
      + Token.Quality.all.filter(qualities.has(_)).map { quality => cssClass(quality.show.lower) }

    ClassList(named.to[Set])

  def element(accent: Accent, role: Optional[Token.Role], text: Text): Html.Element of "code" =
    whatwg.Code(`class` = classes(accent, role))(text)

  def element(token: Token): Html.Element of "code" =
    whatwg.Code(`class` = classes(token.accent, token.role, token.sort, token.qualities))(token.text)

  protected def postprocess(source: SourceCode): Html of Flow =
    val code = source.lines.remap: line => Span.line(line.map(element(_))*)

    Html.Fragment(Div.amok(Pre(code*)))
