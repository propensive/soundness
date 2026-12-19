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
import gossamer.*
import vacuous.*

object Highlight:
  // How far highlighting goes: tokens alone, or the types and symbols a compiler infers.
  enum Depth derives Discernible:
    case Tokenized, Typechecked, Compiled

  given default: Highlight = highlighting.tokenizedScala

  // The language features source is taken to be written under when nothing says otherwise. A
  // word highlighted as a modifier in a modifier's position is rarely wrong, and `consume`,
  // `update`, `erased` and `tracked` are modifiers only under these.
  val features: List[Text] =
    List
      ( t"experimental.captureChecking", t"experimental.erasedDefinitions",
        t"experimental.modularity" )

  // What typechecked or compiled highlighting needs of a compiler: its command-line arguments, a
  // classpath string and the compiler instance to run. `harlequin.typed` builds one from an
  // anthology `Scalac` and a hellenism `LocalClasspath`; this module knows neither.
  trait Compilation:
    def arguments: List[Text]
    def classpath: Text
    def compiler(): dotty.tools.dotc.Compiler

    // A context to type in, for a compilation which keeps a compiler warm: each run is given a
    // fresh child of it, so the symbol table it has loaded is not loaded again, and what it
    // has compiled is in scope. `Unset`, the default, has a context made afresh from
    // `classpath` and `arguments` for every run.
    def context(): Optional[dotty.tools.dotc.core.Contexts.Context] = Unset

trait Highlight:
  def depth: Highlight.Depth
  def compilation: Optional[Highlight.Compilation]

  // The language features the source is written under, as `-language:` names them, which
  // decide what the parser reads as a modifier. They are read from the options of the
  // `compilation` when there is one.
  def features: List[Text] = Highlight.features

package highlighting:
  given tokenizedScala: Highlight = new Highlight:
    def depth: Highlight.Depth = Highlight.Depth.Tokenized
    def compilation: Optional[Highlight.Compilation] = Unset
