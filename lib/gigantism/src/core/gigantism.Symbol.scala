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
  // A symbol is unique to its definition, and is told apart by which object it is.
  given discernible: [symbol <: Symbol] => (symbol is Discernible) =
    scala.Universal.cast[symbol is Discernible](proscenium.equalities.identityEquality[AnyRef])

  // The definition a macro is being expanded in: the method or the value whose body its call
  // is part of. What the macro defines is local to it.
  def enclosing(using Quotes): Symbol =
    given Contexts.Context = context
    val owner = context.owner
    wrapSymbol(if owner.is(Flags.Macro) && owner.maybeOwner.exists then owner.owner else owner)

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
        val raw = Universal.cast[Symbols.Symbol | Null](symbol)

        if raw == null || !test(using context)(raw) then None
        else Some(Universal.cast[symbol.type & kind](symbol))

  // Inside this object a kind is seen as what it is made of, so an element of a list of
  // methods is said to be a symbol before it is asked its name.
  private def methodNamed(methods: List[Method], name: Text)(using Quotes): Optional[Method] =
    Universal.cast[Optional[Method]]:
      methods.fold(Unset: Optional[Symbol]): (found, method) =>
        found match
          case Unset =>
            val symbol: Symbol = Universal.cast[Symbol](method)
            if symbol.name == name then symbol else Unset

          case _ =>
            found

  private def memberNamed(scope: Symbols.Symbol, name: Text)(using Contexts.Context)
  :   Optional[Symbol] =

    val named = scope.info.decls.toList.filter: member =>
      member.isTerm && !member.isConstructor && scala.Universal.toString(member.name) == name.s

    named.find(_.is(Flags.Method)).orElse(named.headOption) match
      case Some(member) => optional(member)
      case None         => Unset

  private def declared(symbol: Symbols.Symbol)(using Contexts.Context): List[Symbols.Symbol] =
    List.from(symbol.info.decls.toList)

  private def members(symbol: Symbols.Symbol)(using Contexts.Context): List[Method] =
    val all = symbol.typeRef.allMembers.iterator.map(_.symbol).filter: member =>
      member.isTerm && member.is(Flags.Method) && !member.isConstructor

    List.from(all.toList).map(Universal.cast[Method](_))

  // What a scope has of a given name, its own and what it inherits, as a value of its type
  // sees it: every overload of a method, and whatever else has the name.
  private def alternatives(scope: Symbols.Symbol, name: Text)(using Contexts.Context)
  :   scala.List[Symbols.Symbol] =

    val self =
      if scope.is(Flags.Package) then scope.info
      else scope.typeRef.appliedTo(scope.typeParams.map(_.typeRef))

    self.member(Names.termName(name.s)).alternatives.map(_.symbol)

  private def methodsNamed(scope: Symbols.Symbol, name: Text)(using Contexts.Context)
  :   List[Method] =

    val found = alternatives(scope, name).filter: member =>
      member.isTerm && member.is(Flags.Method) && !member.isConstructor

    List.from(found).map(Universal.cast[Method](_))

  private def valueNamed(scope: Symbols.Symbol, name: Text)(using Contexts.Context)
  :   Optional[Field] =

    alternatives(scope, name).find(member => member.isTerm && !member.is(Flags.Method)) match
      case Some(member) => Universal.cast[Optional[Field]](optional(member))
      case None         => Unset

  // A class or a trait, but not the class which implements an object.
  opaque type Class <: Symbol = Symbol

  object Class:
    given test: Quotes => TypeTest[Optional[Symbol], Class] =
      kindTest: raw => raw.isClass && !raw.is(Flags.Module)

    def unapply(symbol: Class): Some[Class] = Some(symbol)

    // The class of a given name in full, `scala.Option`, if there is one.
    def named(name: Text)(using Quotes): Optional[Class] =
      given Contexts.Context = context
      val found = Symbols.getClassIfDefined(name.s)

      // An object has a class file of its own name, which the compiler takes for a class
      // until it is asked what the class is.
      if !found.exists || found.isAbsent() || found.is(Flags.Module) then Unset
      else Universal.cast[Optional[Class]](optional(found))

    extension (symbol: Class)
      // The object of the same name as the class, if it has one.
      def companion(using Quotes): Optional[Module] =
        given Contexts.Context = context
        Universal.cast[Optional[Module]](optional(symbol.raw.companionModule))

      // The method of a given name which the class declares itself, if it declares one.
      def method(name: Text)(using Quotes): Optional[Method] =
        methodNamed(symbol.ownMethods, name)

      // The method, the value or the object of a given name which the class declares itself:
      // the method, where one name is two of them.
      def member(name: Text)(using Quotes): Optional[Symbol] =
        given Contexts.Context = context
        memberNamed(symbol.raw, name)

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
        declared(symbol.raw).filter(_.is(Flags.Method)).map(Universal.cast[Method](_))

      // The methods of a given name which a class has, its own and those it inherits: more
      // than one where the name is overloaded, as the names of a Java class's methods often
      // are, and none where it has no such method. A macro which resolves an overload itself
      // chooses among them by their parameters.
      def methods(name: Text)(using Quotes): List[Method] =
        given Contexts.Context = context
        methodsNamed(symbol.raw, name)

      // The value of a given name which an instance of the class has, its own or one it
      // inherits, if it has one: a `val`, a `var`, an object, or a field of a Java class.
      def value(name: Text)(using Quotes): Optional[Field] =
        given Contexts.Context = context
        valueNamed(symbol.raw, name)

      // An object which is a case arrives, from a class file which Scala 2 compiled, as the
      // class which implements it, which is of no kind: it is the object here, as it is
      // from any other source.
      def children(using Quotes): List[Symbol] =
        given Contexts.Context = context

        val cases = symbol.raw.children.map: child =>
          if child.is(Flags.ModuleClass) && child.sourceModule.exists then child.sourceModule
          else child

        List.from(cases).map(wrapSymbol(_))

      // Whether the class is a case class, and the fields it is then made of, in the order of
      // its parameters; a class which is not a case class has none.
      def caseClass(using Quotes): Boolean =
        given Contexts.Context = context
        symbol.raw.is(Flags.Case)

      def fields(using Quotes): List[Field] =
        given Contexts.Context = context
        val accessors = symbol.raw.asClass.paramAccessors.filter(_.is(Flags.CaseAccessor))
        List.from(accessors).map(Universal.cast[Field](_))

      // The values an instance of the class has: its `val`s, `var`s and objects, its own and
      // those it inherits.
      def values(using Quotes): List[Field] =
        given Contexts.Context = context
        val self = symbol.raw.typeRef.appliedTo(symbol.raw.typeParams.map(_.typeRef))
        val all = self.allMembers.iterator.map(_.symbol).filter: member =>
          member.isTerm && !member.is(Flags.Method)

        List.from(all.toList).map(Universal.cast[Field](_))

      // The values the class declares itself, in the order they are declared.
      def ownValues(using Quotes): List[Field] =
        given Contexts.Context = context

        declared(symbol.raw).filter { member => member.isTerm && !member.is(Flags.Method) }
        . map(Universal.cast[Field](_))

      // The constructor which the class is declared with, whose parameters are the class's own.
      def constructor(using Quotes): Method =
        given Contexts.Context = context
        Universal.cast[Method](symbol.raw.primaryConstructor)

      // Every constructor the class declares, in the order they are declared: a Java class
      // may have several, and none of them is its primary one.
      def constructors(using Quotes): List[Method] =
        given Contexts.Context = context
        declared(symbol.raw).filter(_.isClassConstructor).map(Universal.cast[Method](_))

      // The type parameters the class is declared with, in order: `element`, for `List`.
      def typeParameters(using Quotes): List[Abstract] =
        given Contexts.Context = context
        List.from(symbol.raw.typeParams).map(Universal.cast[Abstract](_))

      // The types which are members of the class, its own and those it inherits, without its
      // type parameters.
      def typeMembers(using Quotes): List[Symbol] =
        given Contexts.Context = context

        val all = symbol.raw.typeRef.typeMembers.iterator.map(_.symbol).filter: member =>
          !member.is(Flags.Param)

        List.from(all.toList).map(wrapSymbol(_))

      // Whether every class which extends this one is known: it is `sealed`, or an enumeration.
      def sealedClass(using Quotes): Boolean =
        given Contexts.Context = context
        symbol.raw.is(Flags.Sealed)

      // Whether the class is an enumeration, and whether it is a trait.
      def enumeration(using Quotes): Boolean =
        given Contexts.Context = context
        symbol.raw.is(Flags.Enum)

      def interface(using Quotes): Boolean =
        given Contexts.Context = context
        symbol.raw.is(Flags.Trait)

  // An object, as the value it is.
  opaque type Module <: Symbol = Symbol

  object Module:
    given test: Quotes => TypeTest[Optional[Symbol], Module] =
      kindTest: raw => raw.isTerm && raw.is(Flags.Module, butNot = Flags.Package)

    def unapply(symbol: Module): Some[Module] = Some(symbol)

    // The object of a given name in full, `scala.None`, if there is one.
    def named(name: Text)(using Quotes): Optional[Module] =
      given Contexts.Context = context
      val found = Symbols.getModuleIfDefined(name.s)

      if !found.exists || found.isAbsent() || !found.is(Flags.Module) then Unset
      else Universal.cast[Optional[Module]](optional(found))

    extension (symbol: Module)
      // The class of the same name as the object, if it has one.
      def companion(using Quotes): Optional[Class] =
        given Contexts.Context = context
        Universal.cast[Optional[Class]](optional(symbol.raw.companionClass))

      // The method of a given name which the object declares itself, if it declares one.
      def method(name: Text)(using Quotes): Optional[Method] =
        methodNamed(symbol.ownMethods, name)

      // The method, the value or the object of a given name which the object declares itself:
      // the method, where one name is two of them.
      def member(name: Text)(using Quotes): Optional[Symbol] =
        given Contexts.Context = context
        memberNamed(symbol.raw.moduleClass, name)

    // An object is also a term.
    extension (symbol: Module)
      def ref(using Quotes): Term =
        given Contexts.Context = context
        positioned(tpd.ref(symbol.raw))

      // The methods an object has, its own and those it inherits; and those it declares itself.
      def methods(using Quotes): List[Method] =
        given Contexts.Context = context
        members(symbol.raw.moduleClass)

      def ownMethods(using Quotes): List[Method] =
        given Contexts.Context = context
        declared(symbol.raw.moduleClass).filter(_.is(Flags.Method)).map(Universal.cast[Method](_))

      // The methods of a given name which an object has, its own and those it inherits: every
      // overload. The static methods of a Java class are its companion object's.
      def methods(name: Text)(using Quotes): List[Method] =
        given Contexts.Context = context
        methodsNamed(symbol.raw.moduleClass, name)

      // The value of a given name which an object has, its own or one it inherits, if it has
      // one. A static field of a Java class is its companion object's.
      def value(name: Text)(using Quotes): Optional[Field] =
        given Contexts.Context = context
        valueNamed(symbol.raw.moduleClass, name)

  opaque type Method <: Symbol = Symbol

  object Method:
    given test: Quotes => TypeTest[Optional[Symbol], Method] =
      kindTest: raw => raw.isTerm && raw.is(Flags.Method)

    def unapply(symbol: Method): Some[Method] = Some(symbol)

    // The method of a given name in full, `scala.Predef.identity`, of an object or of a class,
    // if there is one; the first, where it is overloaded.
    def named(name: Text)(using Quotes): Optional[Method] =
      given Contexts.Context = context
      val separator = name.s.lastIndexOf('.')

      if separator < 0 then Unset else
        val owner = name.s.substring(0, separator).nn
        val member = Names.termName(name.s.substring(separator + 1).nn)
        val module = Symbols.getModuleIfDefined(owner)

        val scope =
          if module.exists && !module.isAbsent() && module.is(Flags.Module) then module.moduleClass
          else Symbols.getClassIfDefined(owner)

        if !scope.exists || scope.isAbsent() then Unset else
          val found = scope.info.member(member).alternatives.map(_.symbol).find(_.is(Flags.Method))
          Universal.cast[Optional[Method]](found.map(optional(_)).getOrElse(Unset))

    // A new method, local to the place the macro is expanded, of one clause of parameters,
    // each a name and a type, which is not yet defined: `Definition.Method(symbol)(body)`
    // defines it. It is declared apart from its definition only so that the bodies of several
    // methods may call each other; `Definition.Method(name, parameters, result)(body)` does
    // both for a method which stands alone.
    def local(name: Text, parameters: List[(Text, Type)], result: Type)(using Quotes): Method =
      given Contexts.Context = context
      val signature = Type.Method(parameters, result).rawType

      Universal.cast[Method]:
        Symbols.newSymbol(context.owner, Names.termName(name.s), Flags.Method, signature)

    // A method is also a term, where it is in scope by its name alone — a local method, or one
    // of an object — to be applied to its arguments. A method of an instance is selected from
    // the term it belongs to, with `select`.
    extension (symbol: Method)
      def ref(using Quotes): Term =
        given Contexts.Context = context
        positioned(tpd.ref(symbol.raw))

    // A method's signature: its type parameters, and its clauses of parameters, each a list.
    extension (symbol: Method)
      def typeParameters(using Quotes): List[Abstract] =
        given Contexts.Context = context
        List.from(symbol.raw.paramSymss.flatten.filter(_.isType)).map(Universal.cast[Abstract](_))

      def parameters(using Quotes): List[List[Field]] =
        given Contexts.Context = context
        val clauses = symbol.raw.paramSymss.filter(clause => clause.isEmpty || clause.head.isTerm)
        List.from(clauses).map(clause => List.from(clause).map(Universal.cast[Field](_)))

      // The type of the method's application to every clause of its arguments.
      def result(using Quotes): Type =
        given Contexts.Context = context
        wrapType(symbol.raw.info.finalResultType)

      // The methods this one overrides, in the classes its own class extends, nearest first.
      def overridden(using Quotes): List[Method] =
        given Contexts.Context = context
        List.from(symbol.raw.allOverriddenSymbols.toList).map(Universal.cast[Method](_))

      // What the method is defined as, where the compiler has its definition, as it has of a
      // field's.
      def body(using Quotes): Optional[Term] =
        given Contexts.Context = context

        symbol.raw.defTree match
          case definition: tpd.DefDef if !definition.rhs.isEmpty => wrapTerm(definition.rhs)
          case _                                                 => Unset

  // A `val`, a `var` or a parameter.
  opaque type Field <: Symbol = Symbol

  object Field:
    given test: Quotes => TypeTest[Optional[Symbol], Field] =
      kindTest: raw => raw.isTerm && !raw.isOneOf(Flags.Method | Flags.Module)

    def unapply(symbol: Field): Some[Field] = Some(symbol)

    // A field is also a term, where it is in scope by its name alone: a local value or a
    // parameter. A member is selected from the term it belongs to, with `select`, as a method is.
    extension (symbol: Field)
      def ref(using Quotes): Term =
        given Contexts.Context = context
        positioned(tpd.ref(symbol.raw))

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

    // The package of a given name in full, `scala.collection`, if there is one.
    def named(name: Text)(using Quotes): Optional[Package] =
      given Contexts.Context = context
      val found = Symbols.getModuleIfDefined(name.s)

      // A package is the same symbol here as the one a definition in it has for its owner.
      if !found.exists || found.isAbsent() || !found.is(Flags.Package) then Unset
      else Universal.cast[Optional[Package]](optional(found.moduleClass))

    extension (symbol: Package)
      // The methods of a given name which are defined in the package itself — at the top
      // level of a source file, or in its package object — and not in an object or a class
      // in it: every overload.
      def methods(name: Text)(using Quotes): List[Method] =
        given Contexts.Context = context
        methodsNamed(if symbol.raw.isClass then symbol.raw else symbol.raw.moduleClass, name)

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
      scala.Universal.toString(symbol.raw.name).tt

    def fullName(using Quotes): Text =
      given Contexts.Context = context
      scala.Universal.toString(symbol.raw.fullName).tt

    def show(using Quotes): Text =
      given Contexts.Context = context
      symbol.raw.show.tt

    // The type a definition is, where it is one — a class, an alias or an abstract type — as
    // its name alone refers to it, with no arguments; a value has none. A symbol whose kind is
    // known has it as `tpe`.
    def reference(using Quotes): Optional[Type] =
      given Contexts.Context = context
      if symbol.raw.isType then wrapType(symbol.raw.typeRef) else Unset

    // The type a definition is declared with. A field's is the type of its value: for a
    // parameter, perhaps a `Type.ByName` or a `Type.Repeated`. A method's is a `Type.Method`
    // or a `Type.Polymorphic`, and an abstract type's or a type parameter's is its
    // `Type.Bounds`.
    def info(using Quotes): Type =
      given Contexts.Context = context
      wrapType(symbol.raw.info)

    // The type which only the value a definition defines has, where it defines a value: the
    // stock `termRef`. A type's own is its `reference`.
    def singleton(using Quotes): Optional[Type] =
      given Contexts.Context = context
      if symbol.raw.isTerm then wrapType(symbol.raw.termRef) else Unset

    // Where the definition was written, if the compiler knows: a definition read from a class
    // file may have no place.
    def position(using Quotes): Optional[Position] =
      given Contexts.Context = context
      val found = symbol.raw.sourcePos
      if found.exists then wrapPosition(found) else Unset

    // The annotations a definition was written with, each as the term which constructs it.
    def annotations(using Quotes): List[Term] =
      given Contexts.Context = context

      val trees = symbol.raw.annotations.filter(!_.isInstanceOf[Annotations.BodyAnnotation])
      List.from(trees.map(_.tree)).map(wrapTerm(_))

    // Whether the definition is `inline`.
    def inline(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Inline)

    // What else a definition was declared to be, each an adjective. They stand for the stock
    // `symbol.flags.is(Flags.…)`; a flag which says what kind of definition a symbol is — a
    // module, a method, a package — is asked by matching on the kind instead.
    //
    // Whether it may be given another value: a `var`.
    def mutable(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Mutable)

    // Whether it is found by a search for a given instance: a `given`, a `using` parameter, or
    // an `implicit` definition.
    def contextual(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.isOneOf(Flags.GivenOrImplicit)

    // Whether the compiler made it, and it was not written: a case class's `copy`, which a
    // program may still name, or a bridge method, which none could. The compiler tells the two
    // apart, and a Java class's own "synthetic" members are of the second kind; a macro asks
    // only whether a definition is the programmer's.
    def synthetic(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.isOneOf(Flags.Synthetic | Flags.Artifact)

    // Whether it is the forwarder which an `export` clause makes.
    def exported(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Exported)

    // Whether it is a parameter, of a method or of a class.
    def parameter(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Param)

    // Whether it is a parameter which has a default argument.
    def defaulted(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.HasDefault)

    // Whether it is declared without being defined: an abstract member.
    def deferred(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Deferred)

    // Whether it is `private` or `protected`, and so not a member for all to use.
    def restricted(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.isOneOf(Flags.AccessFlags)

    // Whether it is `protected`: restricted, but still a member for a subclass to use.
    def guarded(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Protected)

    // The package or the class which a definition is restricted to, where it is written
    // `private[scope]` or `protected[scope]`; a member of a Java class which is declared
    // neither `public` nor `private` is restricted, in this way, to its package. A definition
    // which is restricted to no such scope has none, though it may be `restricted` all the same.
    def within(using Quotes): Optional[Symbol] =
      given Contexts.Context = context
      optional(symbol.raw.privateWithin)

    // Whether it was defined in Java, and not in Scala: it is read from a Java class file,
    // or from a Java source file.
    def foreign(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.JavaDefined)

    // Whether it is a case of an enumeration or a `case object`: a value which is one of its
    // type's cases. (A case class is asked `caseClass`.)
    def caseValue(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Case) && !symbol.raw.isClass

    // Whether it is an `opaque type`, whose alias is hidden outside the scope it is defined in.
    def opaqueAlias(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Opaque) && !symbol.raw.isClass

    // Whether it is a `lazy val`, whose body is not evaluated where it is written.
    def lazyValue(using Quotes): Boolean =
      given Contexts.Context = context
      symbol.raw.is(Flags.Lazy) && !symbol.raw.is(Flags.Module)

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
private[gigantism] def wrapSymbol(symbol: Symbols.Symbol): Symbol = Universal.cast[Symbol](symbol)
extension (symbol: Symbol) private[gigantism] def raw: Symbols.Symbol =
  Universal.cast[Symbols.Symbol](symbol)
