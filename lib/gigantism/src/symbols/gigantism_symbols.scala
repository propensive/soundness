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

import scala.quoted.Quotes

import dotty.tools.dotc.core.Symbols.toDenot
import dotty.tools.dotc.core.{Contexts, Flags, Symbols}

import prepositional.*
import vacuous.*

// A phantom symbol is one the compiler invents — the constructor proxy which lets `Lonely()` be
// written for `new Lonely()` looks like a companion object — and is no definition of the program.
private def optional(symbol: Symbols.Symbol)(using Contexts.Context): Optional[Symbol] =
  if symbol.exists && !symbol.is(Flags.PhantomSymbol) then wrapSymbol(symbol) else Unset

// The definition a term refers to, if it refers to one.
extension (term: Term)
  def symbol(using Quotes): Optional[Symbol] =
    given Contexts.Context = context
    optional(term.tree.symbol)

extension (tpe: Type)
  // The definition a type refers to, if it refers to one: its class, or the alias it names.
  def symbol(using Quotes): Optional[Symbol] =
    given Contexts.Context = context
    optional(tpe.rawType.typeSymbol)

  // The class of a type's values, seen through its aliases, if it has one.
  def classSymbol(using Quotes): Optional[Symbol in Symbol.Class] =
    given Contexts.Context = context
    optional(tpe.rawType.classSymbol).let(_.asInstanceOf[Symbol in Symbol.Class])

extension (symbol: Symbol)
  // The definition a symbol is declared in; the root package has none.
  def owner(using Quotes): Optional[Symbol] =
    given Contexts.Context = context
    optional(symbol.raw.maybeOwner)

  // The object of the same name as a class, or the class of the same name as an object.
  def companion(using Quotes): Optional[Symbol] =
    given Contexts.Context = context
    val raw = symbol.raw
    optional(if raw.isClass then raw.companionModule else raw.companionClass)
