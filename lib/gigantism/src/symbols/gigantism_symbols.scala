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

import scala.annotation.targetName
import scala.quoted.{Expr, FromExpr, Quotes}

import dotty.tools.dotc.core.Symbols.toDenot
import dotty.tools.dotc.core.{Contexts, Flags, Symbols}

import anticipation.*
import prepositional.*
import vacuous.*

// A phantom symbol is one the compiler invents — the constructor proxy which lets `Lonely()` be
// written for `new Lonely()` looks like a companion object — and is no definition of the program.
private def optional(symbol: Symbols.Symbol)(using Contexts.Context): Optional[Symbol] =
  if symbol.exists && !symbol.is(Flags.PhantomSymbol) then wrapSymbol(symbol) else Unset

// The definition a term refers to, if it refers to one.
extension (term: Term)
  @targetName("termSymbol")
  def symbol(using Quotes): Optional[Symbol] =
    given Contexts.Context = context
    optional(term.tree.symbol)

extension (tpe: Type)
  // The definition a type refers to, if it refers to one: its class, or the alias it names.
  def symbol(using Quotes): Optional[Symbol] =
    given Contexts.Context = context
    optional(tpe.rawType.typeSymbol)

  // The class of a type's values, seen through its aliases, if it has one.
  def classSymbol(using Quotes): Optional[Symbol.Class] =
    given Contexts.Context = context
    optional(tpe.rawType.classSymbol).let(_.asInstanceOf[Symbol.Class])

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

// The companion object of a type: the object of the same name as the class or the alias which
// the type refers to, if it has one.
extension (tpe: Type)
  @targetName("typeCompanion")
  def companion(using Quotes): Optional[Symbol.Module] =
    given Contexts.Context = context
    optional(tpe.rawType.typeSymbol.companionModule).let(_.asInstanceOf[Symbol.Module])

// The object of the same name as a class, if it has one. A kind is erased to `Symbol`, so the
// two forms of `companion` are told apart to the JVM by name.
extension (symbol: Symbol.Class)
  @targetName("classCompanion")
  def companion(using Quotes): Optional[Symbol.Module] =
    given Contexts.Context = context
    optional(symbol.raw.companionModule).let(_.asInstanceOf[Symbol.Module])

// The method of a given name which a class or an object declares itself, if it declares one.
extension (symbol: Symbol.Class)
  @targetName("classMethod")
  def method(name: Text)(using Quotes): Optional[Symbol.Method] =
    List.iterator(symbol.ownMethods).find(_.name == name).optional

extension (symbol: Symbol.Module)
  @targetName("moduleMethod")
  def method(name: Text)(using Quotes): Optional[Symbol.Method] =
    List.iterator(symbol.ownMethods).find(_.name == name).optional

// The type of a given name which a definition has as a member, if it has one.
extension (symbol: Symbol)
  def typeMember(name: Text)(using Quotes): Optional[Symbol] =
    given Contexts.Context = context
    optional(symbol.raw.info.member(dotty.tools.dotc.core.Names.typeName(name.s)).symbol)

// The value of a term which is a constant, or is built only of constants; a macro which needs
// one says what is wrong where there is none, with `.or(halt(..))`. It is not called `value`:
// an `Expr` converts to a `Term`, so that name here would be found before `Expr`'s own `value`
// in every macro not yet converted.
extension [topic](term: Term of topic)
  def constant(using extract: FromExpr[topic], quotes: Quotes): Optional[topic] =
    extract.unapply(term.expr).optional

// The given instance of a type which is in scope where the macro is expanded, if there is one.
// It is not called `summon`: an extension here is a name in this package, which would hide
// `Predef.summon` in every file which imports it.
extension (term: Term.type)
  def instance[topic: Lucid](using Quotes): Optional[Term of topic] =
    Expr.summon[topic].map(_.term).optional
