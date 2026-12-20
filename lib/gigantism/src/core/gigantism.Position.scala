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
package gigantism

import dotty.tools.dotc.util.SourcePosition

import anticipation.*
import vacuous.*

// A place in a source file, as a macro sees it: where a term was written, and so where an
// error about it belongs. It is the compiler's own position, and not path-dependent on a
// `Quotes`.
//
// Its representation is not named here. A method which takes a `Position` — `halt` does — is
// then one any library can call or overload-resolve against without the compiler on its
// classpath, which the compiler's own type in this alias would demand of all of them.
@unexported
opaque type Position <: Matchable & scala.caps.Pure = Matchable & scala.caps.Pure

private[gigantism] def wrapPosition(position: SourcePosition): Position =
  Universal.cast[Position](position)

object Position:
  // Where the macro being expanded was called.
  def expansion(using quotes: scala.quoted.Quotes): Position =
    wrapPosition(Universal.cast[SourcePosition](quotes.reflect.Position.ofMacroExpansion))

  extension (position: Position)
    private def raw: SourcePosition = Universal.cast[SourcePosition](position)

    // The path of the source file, as the compiler was given it.
    def path: Text = raw.source.path.tt

    // The name of the source file, without its directory.
    def file: Text = raw.source.name.tt

    // The offsets into the source file of the first character, and of the one after the last.
    def start: Int = raw.start
    def end: Int = raw.end

    // The line and column of the first character, each counted from zero.
    def line: Int = raw.startLine
    def column: Int = raw.startColumn

    // The whole text of the source file, if the compiler has it.
    def content: Optional[Text] =
      if raw.source.exists then raw.source.textContent.tt else Unset

    // The text the position covers, if the compiler has it.
    def source: Optional[Text] =
      if raw.source.exists && raw.span.exists
      then raw.source.textContent.substring(raw.start, raw.end).nn.tt
      else Unset

    // Another range of the same source file, by its offsets.
    def span(start: Int, end: Int): Position =
      wrapPosition(SourcePosition(raw.source, dotty.tools.dotc.util.Spans.Span(start, end)))
