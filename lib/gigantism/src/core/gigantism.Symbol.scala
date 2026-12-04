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
import scala.reflect.TypeTest

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Symbols.toDenot
import dotty.tools.dotc.core.{Contexts, Flags, Symbols}

import anticipation.*
import murmuration.*

object Symbol extends scala.caps.Pure:
  // The kinds of definition a symbol can stand for, each a subtype of `Symbol`. They are nested
  // here since `Method` and `Field` are names other libraries already export.
  private def kindTest[kind <: Symbol](using Quotes)
    ( test: Contexts.Context ?-> Symbols.Symbol -> Boolean )
  :   TypeTest[Symbol, kind] =

    new TypeTest[Symbol, kind]:
      def unapply(symbol: Symbol): Option[symbol.type & kind] =
        if test(using context)(symbol.raw) then Some(symbol.asInstanceOf[symbol.type & kind])
        else None

  private def declared(symbol: Symbols.Symbol)(using Contexts.Context): List[Symbols.Symbol] =
    List.from(symbol.info.decls.toList)

  private def members(symbol: Symbols.Symbol)(using Contexts.Context): List[Method] =
    val all = symbol.typeRef.allMembers.iterator.map(_.symbol).filter: member =>
      member.isTerm && member.is(Flags.Method) && !member.isConstructor

    List.from(all.toList).map(_.asInstanceOf[Method])

  // A class or a trait, but not the class which implements an object.
  opaque type Class <: Symbol = Symbol

  object Class:
    given test: Quotes => TypeTest[Symbol, Class] =
      kindTest: raw => raw.isClass && !raw.is(Flags.Module)

    def unapply(symbol: Class): Some[Class] = Some(symbol)

    // A class is also a type.
    extension (symbol: Class)
      def tpe(using Quotes): Type =
        given Contexts.Context = context
        wrapType(symbol.raw.typeRef)

      // The methods a class has, its own and those it inherits; the methods it declares
      // itself; and its cases, if it is an enumeration or is sealed, in the order they are
      // declared.
      def methods(using Quotes): List[Method] =
        given Contexts.Context = context
        members(symbol.raw)

      def ownMethods(using Quotes): List[Method] =
        given Contexts.Context = context
        declared(symbol.raw).filter(_.is(Flags.Method)).map(_.asInstanceOf[Method])

      def children(using Quotes): List[Symbol] =
        given Contexts.Context = context
        List.from(symbol.raw.children).map(wrapSymbol(_))

  // An object, as the value it is.
  opaque type Module <: Symbol = Symbol

  object Module:
    given test: Quotes => TypeTest[Symbol, Module] =
      kindTest: raw => raw.isTerm && raw.is(Flags.Module, butNot = Flags.Package)

    def unapply(symbol: Module): Some[Module] = Some(symbol)

    // An object is also a term.
    extension (symbol: Module)
      def ref(using Quotes): Term =
        given Contexts.Context = context
        wrapTerm(tpd.ref(symbol.raw))

      // The methods an object has, its own and those it inherits; and those it declares itself.
      def methods(using Quotes): List[Method] =
        given Contexts.Context = context
        members(symbol.raw.moduleClass)

      def ownMethods(using Quotes): List[Method] =
        given Contexts.Context = context
        declared(symbol.raw.moduleClass).filter(_.is(Flags.Method)).map(_.asInstanceOf[Method])

  opaque type Method <: Symbol = Symbol

  object Method:
    given test: Quotes => TypeTest[Symbol, Method] =
      kindTest: raw => raw.isTerm && raw.is(Flags.Method)

    def unapply(symbol: Method): Some[Method] = Some(symbol)

    // A method's signature: its type parameters, and its clauses of parameters, each a list.
    extension (symbol: Method)
      def typeParameters(using Quotes): List[Abstract] =
        given Contexts.Context = context
        List.from(symbol.raw.paramSymss.flatten.filter(_.isType)).map(_.asInstanceOf[Abstract])

      def parameters(using Quotes): List[List[Field]] =
        given Contexts.Context = context
        val clauses = symbol.raw.paramSymss.filter(clause => clause.isEmpty || clause.head.isTerm)
        List.from(clauses).map(clause => List.from(clause).map(_.asInstanceOf[Field]))

  // A `val`, a `var` or a parameter.
  opaque type Field <: Symbol = Symbol

  object Field:
    given test: Quotes => TypeTest[Symbol, Field] =
      kindTest: raw => raw.isTerm && !raw.isOneOf(Flags.Method | Flags.Module)

    def unapply(symbol: Field): Some[Field] = Some(symbol)

    // The type a field is declared with: for a parameter, perhaps a `Type.ByName` or a
    // `Type.Repeated`.
    extension (symbol: Field)
      def info(using Quotes): Type =
        given Contexts.Context = context
        wrapType(symbol.raw.info)

    // A field is also a term, where it is in scope by its name alone: a local value or a
    // parameter. A member is selected from the term it belongs to, with `select`, as a method is.
    extension (symbol: Field)
      def ref(using Quotes): Term =
        given Contexts.Context = context
        wrapTerm(tpd.ref(symbol.raw))

  opaque type Package <: Symbol = Symbol

  object Package:
    given test: Quotes => TypeTest[Symbol, Package] = kindTest: raw => raw.is(Flags.Package)

    def unapply(symbol: Package): Some[Package] = Some(symbol)

  // A type which is defined to be another: an alias, or an opaque type.
  opaque type Alias <: Symbol = Symbol

  object Alias:
    given test: Quotes => TypeTest[Symbol, Alias] =
      kindTest: raw => raw.isType && !raw.isClass && !raw.isAbstractOrParamType

    def unapply(symbol: Alias): Some[Alias] = Some(symbol)

    // An alias is also a type.
    extension (symbol: Alias)
      def tpe(using Quotes): Type =
        given Contexts.Context = context
        wrapType(symbol.raw.typeRef)

  // A type which is not defined where it is declared: an abstract type member, or a type
  // parameter.
  opaque type Abstract <: Symbol = Symbol

  object Abstract:
    given test: Quotes => TypeTest[Symbol, Abstract] = kindTest: raw => raw.isAbstractOrParamType

    def unapply(symbol: Abstract): Some[Abstract] = Some(symbol)

    // An abstract type is also a type.
    extension (symbol: Abstract)
      def tpe(using Quotes): Type =
        given Contexts.Context = context
        wrapType(symbol.raw.typeRef)

  // Two symbols are equal where they are the same definition.
  given equality: CanEqual[Symbol, Symbol] = CanEqual.derived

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

// A definition in a program, as a macro sees it: a class, an object, a method, a field, a
// package or a type alias, which a `Symbol.Class` and its like say it is known to be.
// Every `Symbol` is a definition which exists: an operation which may find none yields an
// `Optional[Symbol]`, and there is no `noSymbol` to test for. Those operations are in the
// `symbols` component, since `Optional` is defined above this one.
opaque type Symbol <: scala.caps.Pure = AnyRef & scala.caps.Pure

// The bridge between a symbol and the compiler's, for other files, where `Symbol` is opaque.
private[gigantism] def wrapSymbol(symbol: Symbols.Symbol): Symbol = symbol.asInstanceOf[Symbol]
extension (symbol: Symbol) private[gigantism] def raw: Symbols.Symbol =
  symbol.asInstanceOf[Symbols.Symbol]
