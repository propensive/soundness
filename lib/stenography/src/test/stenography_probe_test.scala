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
package stenographyProbe

import scala.quoted.*

import soundness.*

// A package other than `stenography`, so the own-package rule cannot shorten the name: only the
// `export stenography.Syntax` alias reached through `import soundness.*` can, which is the same
// shape as `jacinta.Json` under the same import.
object Probe:
  def exportedName: Text = Syntax.name[stenography.Syntax]
  def companionName: Text = Syntax.name[stenography.Syntax.type]

  // `Parse` is an object with no companion class, so `soundness` re-exports it as a term alone;
  // a type nested in it is written through that term (#2596).
  def nestedInExportedObjectName: Text = Syntax.name[zephyrine.Parse.Error]
  def appliedToNestedName: Text = Syntax.name[Tactic[zephyrine.Parse.Error]]

  // `anticipation.Text` is not the type `soundness.Text` forwards to, but a second forwarder to
  // the same `anticipation.internal.Text`: a sibling, which is written the same way (#2596).
  def siblingForwarderName: Text = Syntax.name[anticipation.Text]

  // `on` reaches this scope only through `soundness`'s re-export of `prepositional.on`, so
  // its infix alias must be recognised through the forwarder, both when the alias is written
  // (and kept by the compiler) and when the refinement it expands to is met.
  trait Planar { type Plane }
  def infixExportName: Text = Syntax.name[Planar on Int]
  def refinedExportName: Text = Syntax.name[Planar { type Plane = Int }]

  // The type of `value`'s own tree, rendered as `Syntax.name` would render it: what a REPL reads
  // off a typechecked `final val`, and the one place a skolem survives to be rendered, since
  // inferring it into a type parameter widens it away.
  inline def typeName(inline value: Any): Text = ${typeNameMacro('value)}

  def typeNameMacro(value: Expr[Any])(using Quotes): Expr[Text] =
    import quotes.reflect.*
    soundness.Term(stenography.internal.name(value.asTerm.tpe)).expr
