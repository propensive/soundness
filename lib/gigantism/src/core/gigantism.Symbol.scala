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

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Symbols.toDenot
import dotty.tools.dotc.core.{Contexts, Flags, Symbols}

import anticipation.*
import prepositional.*

object Symbol extends scala.caps.Pure:
  // The kinds of definition a symbol can stand for. They are nested here, not beside the shapes
  // of terms and types, since `Method` and `Field` are names other libraries already export.
  private def kinded[kind](symbol: Symbol)(using Quotes)
    ( test: Contexts.Context ?=> Symbols.Symbol => Boolean )
  :   Option[Symbol in kind] =

    if test(using context)(symbol.raw) then Some(symbol.asInstanceOf[Symbol in kind]) else None

  // A class or a trait, but not the class which implements an object.
  object Class:
    def unapply(symbol: Symbol)(using Quotes): Option[Symbol in Class] =
      kinded(symbol): raw => raw.isClass && !raw.is(Flags.Module)

  sealed trait Class

  // An object, as the value it is.
  object Module:
    def unapply(symbol: Symbol)(using Quotes): Option[Symbol in Module] =
      kinded(symbol): raw => raw.isTerm && raw.is(Flags.Module, butNot = Flags.Package)

  sealed trait Module

  object Method:
    def unapply(symbol: Symbol)(using Quotes): Option[Symbol in Method] =
      kinded(symbol): raw => raw.isTerm && raw.is(Flags.Method)

  sealed trait Method

  // A `val`, a `var` or a parameter.
  object Field:
    def unapply(symbol: Symbol)(using Quotes): Option[Symbol in Field] =
      kinded(symbol): raw => raw.isTerm && !raw.isOneOf(Flags.Method | Flags.Module)

  sealed trait Field

  object Package:
    def unapply(symbol: Symbol)(using Quotes): Option[Symbol in Package] =
      kinded(symbol): raw => raw.is(Flags.Package)

  sealed trait Package

  // A type which is not a class: an alias, an opaque or abstract type, or a type parameter.
  object Alias:
    def unapply(symbol: Symbol)(using Quotes): Option[Symbol in Alias] =
      kinded(symbol): raw => raw.isType && !raw.isClass

  sealed trait Alias

  extension (symbol: Symbol)
    def name(using Quotes): Text =
      given Contexts.Context = context
      symbol.raw.name.toString.tt

    def fullName(using Quotes): Text =
      given Contexts.Context = context
      symbol.raw.fullName.toString.tt

    def show(using Quotes): Text =
      given Contexts.Context = context
      symbol.raw.show.tt

  // A class or an alias is also a type; an object, a method or a field is also a term.
  extension (symbol: Symbol { type Form <: Class | Alias })
    def tpe(using Quotes): Type =
      given Contexts.Context = context
      wrapType(symbol.raw.typeRef)

  extension (symbol: Symbol { type Form <: Module | Method | Field })
    def ref(using Quotes): Term =
      given Contexts.Context = context
      wrapTerm(tpd.ref(symbol.raw))

// A definition in a program, as a macro sees it: a class, an object, a method, a field, a
// package or a type alias, which a `Symbol in Symbol.Class` and its like say it is known to be.
// Every `Symbol` is a definition which exists: an operation which may find none yields an
// `Optional[Symbol]`, and there is no `noSymbol` to test for. Those operations are in the
// `symbols` component, since `Optional` is defined above this one.
opaque type Symbol <: scala.caps.Pure & { type Form } =
  Symbols.Symbol & scala.caps.Pure & { type Form }

// The bridge between a symbol and the compiler's, for other files, where `Symbol` is opaque.
private[gigantism] def wrapSymbol(symbol: Symbols.Symbol): Symbol = symbol.asInstanceOf[Symbol]
extension (symbol: Symbol) private[gigantism] def raw: Symbols.Symbol = symbol
