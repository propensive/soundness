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
import dotty.tools.dotc.core.{Annotations, Contexts, Flags, Names, Symbols}

import anticipation.*
import murmuration.*
import vacuous.*

object Symbol extends scala.caps.Pure:
  // The kinds of definition a symbol can stand for, each a subtype of `Symbol`. They are nested
  // here since `Method` and `Field` are names other libraries already export.
  //
  // A kind is tested of a symbol which may be absent, so that the result of a lookup is
  // matched as it is: `tpe.symbol match case Symbol.Class(symbol) => …`. An absent symbol is of
  // no kind. (`Unset` is `null` beneath its opaque type, which is how it is told apart here.)
  private def kindTest[kind <: Symbol](using Quotes)
    ( test: Contexts.Context ?-> Symbols.Symbol -> Boolean )
  :   TypeTest[Optional[Symbol], kind] =

    new TypeTest[Optional[Symbol], kind]:
      def unapply(symbol: Optional[Symbol]): Option[symbol.type & kind] =
        val raw = symbol.asInstanceOf[Symbols.Symbol | Null]

        if raw == null || !test(using context)(raw) then None
        else Some(symbol.asInstanceOf[symbol.type & kind])

  // Inside this object a kind is seen as what it is made of, so an element of a list of
  // methods is said to be a symbol before it is asked its name.
  private def named(methods: List[Method], name: Text)(using Quotes): Optional[Method] =
    val found = List.iterator(methods).find(_.asInstanceOf[Symbol].name == name)
    found.getOrElse(Unset).asInstanceOf[Optional[Method]]

  private def declared(symbol: Symbols.Symbol)(using Contexts.Context): List[Symbols.Symbol] =
    List.from(symbol.info.decls.toList)

  private def members(symbol: Symbols.Symbol)(using Contexts.Context): List[Method] =
    val all = symbol.typeRef.allMembers.iterator.map(_.symbol).filter: member =>
      member.isTerm && member.is(Flags.Method) && !member.isConstructor

    List.from(all.toList).map(_.asInstanceOf[Method])

  // A class or a trait, but not the class which implements an object.
  opaque type Class <: Symbol = Symbol

  object Class:
    given test: Quotes => TypeTest[Optional[Symbol], Class] =
      kindTest: raw => raw.isClass && !raw.is(Flags.Module)

    def unapply(symbol: Class): Some[Class] = Some(symbol)

    extension (symbol: Class)
      // The object of the same name as the class, if it has one.
      def companion(using Quotes): Optional[Module] =
        given Contexts.Context = context
        optional(symbol.raw.companionModule).asInstanceOf[Optional[Module]]

      // The method of a given name which the class declares itself, if it declares one.
      def method(name: Text)(using Quotes): Optional[Method] =
        named(symbol.ownMethods, name)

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

      // Whether the class is a case class, and the fields it is then made of, in the order of
      // its parameters; a class which is not a case class has none.
      def caseClass(using Quotes): Boolean =
        given Contexts.Context = context
        symbol.raw.is(Flags.Case)

      def fields(using Quotes): List[Field] =
        given Contexts.Context = context
        val accessors = symbol.raw.asClass.paramAccessors.filter(_.is(Flags.CaseAccessor))
        List.from(accessors).map(_.asInstanceOf[Field])

      // The values an instance of the class has: its `val`s, `var`s and objects, its own and
      // those it inherits.
      def values(using Quotes): List[Field] =
        given Contexts.Context = context
        val self = symbol.raw.typeRef.appliedTo(symbol.raw.typeParams.map(_.typeRef))
        val all = self.allMembers.iterator.map(_.symbol).filter: member =>
          member.isTerm && !member.is(Flags.Method)

        List.from(all.toList).map(_.asInstanceOf[Field])

      // The constructor which the class is declared with, whose parameters are the class's own.
      def constructor(using Quotes): Method =
        given Contexts.Context = context
        symbol.raw.primaryConstructor.asInstanceOf[Method]

  // An object, as the value it is.
  opaque type Module <: Symbol = Symbol

  object Module:
    given test: Quotes => TypeTest[Optional[Symbol], Module] =
      kindTest: raw => raw.isTerm && raw.is(Flags.Module, butNot = Flags.Package)

    def unapply(symbol: Module): Some[Module] = Some(symbol)

    extension (symbol: Module)
      // The class of the same name as the object, if it has one.
      def companion(using Quotes): Optional[Class] =
        given Contexts.Context = context
        optional(symbol.raw.companionClass).asInstanceOf[Optional[Class]]

      // The method of a given name which the object declares itself, if it declares one.
      def method(name: Text)(using Quotes): Optional[Method] =
        named(symbol.ownMethods, name)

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
    given test: Quotes => TypeTest[Optional[Symbol], Method] =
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

      // The type of the method's application to every clause of its arguments.
      def result(using Quotes): Type =
        given Contexts.Context = context
        wrapType(symbol.raw.info.finalResultType)

      // The methods this one overrides, in the classes its own class extends, nearest first.
      def overridden(using Quotes): List[Method] =
        given Contexts.Context = context
        List.from(symbol.raw.allOverriddenSymbols.toList).map(_.asInstanceOf[Method])

  // A `val`, a `var` or a parameter.
  opaque type Field <: Symbol = Symbol

  object Field:
    given test: Quotes => TypeTest[Optional[Symbol], Field] =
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

      // What the field is defined as, where the compiler has its definition: it has that of a
      // field defined in the source file being compiled, and not, as a rule, of any other.
      def body(using Quotes): Optional[Term] =
        given Contexts.Context = context

        symbol.raw.defTree match
          case definition: tpd.ValDef if !definition.rhs.isEmpty => wrapTerm(definition.rhs)
          case _                                                 => Unset

  opaque type Package <: Symbol = Symbol

  object Package:
    given test: Quotes => TypeTest[Optional[Symbol], Package] =
      kindTest: raw => raw.is(Flags.Package)

    def unapply(symbol: Package): Some[Package] = Some(symbol)

    extension (symbol: Package)
      // Whether the package is the one every other is in, or the one a definition with no
      // `package` clause is in: neither has a name to write.
      def root(using Quotes): Boolean =
        given Contexts.Context = context
        symbol.raw.isRoot || symbol.raw.isEmptyPackage

  // A type which is defined to be another: an alias, or an opaque type.
  opaque type Alias <: Symbol = Symbol

  object Alias:
    given test: Quotes => TypeTest[Optional[Symbol], Alias] =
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
    given test: Quotes => TypeTest[Optional[Symbol], Abstract] =
      kindTest: raw => raw.isAbstractOrParamType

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

    // The annotations a definition was written with, each as the term which constructs it.
    def annotations(using Quotes): List[Term] =
      given Contexts.Context = context

      val trees = symbol.raw.annotations.filter(!_.isInstanceOf[Annotations.BodyAnnotation])
      List.from(trees.map(_.tree)).map(wrapTerm(_))

    // Whether the definition is `inline`.
    def inline(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Inline)

    // The definition a symbol is declared in; the root package has none. A member of an object
    // is declared in the object, a `Symbol.Module`, and not in the class the compiler gives it.
    def owner(using Quotes): Optional[Symbol] =
      given Contexts.Context = context
      val owner = symbol.raw.maybeOwner

      if owner.exists && owner.is(Flags.ModuleClass) && !owner.is(Flags.Package)
      then optional(owner.sourceModule)
      else optional(owner)

    // The type of a given name which a definition has as a member, if it has one.
    def typeMember(name: Text)(using Quotes): Optional[Symbol] =
      given Contexts.Context = context
      optional(symbol.raw.info.member(Names.typeName(name.s)).symbol)

// A definition in a program, as a macro sees it: a class, an object, a method, a field, a
// package or a type alias, which a `Symbol.Class` and its like say it is known to be.
// Every `Symbol` is a definition which exists: an operation which may find none yields an
// `Optional[Symbol]`, and there is no `noSymbol` to test for.
opaque type Symbol <: scala.caps.Pure = AnyRef & scala.caps.Pure

// A symbol of the compiler's as one of the program's definitions, if it is one. A phantom
// symbol is one the compiler invents — the constructor proxy which lets `Lonely()` be written
// for `new Lonely()` looks like a companion object — and is no definition of the program.
private[gigantism] def optional(symbol: Symbols.Symbol)(using Contexts.Context)
:   Optional[Symbol] =

  if symbol.exists && !symbol.is(Flags.PhantomSymbol) then wrapSymbol(symbol) else Unset

// The bridge between a symbol and the compiler's, for other files, where `Symbol` is opaque.
private[gigantism] def wrapSymbol(symbol: Symbols.Symbol): Symbol = symbol.asInstanceOf[Symbol]
extension (symbol: Symbol) private[gigantism] def raw: Symbols.Symbol =
  symbol.asInstanceOf[Symbols.Symbol]
