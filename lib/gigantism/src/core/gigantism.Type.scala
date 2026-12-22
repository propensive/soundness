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
import scala.quoted.runtime.impl.{SpliceScope, TypeImpl}
import scala.reflect.TypeTest

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Symbols.toDenot
import dotty.tools.dotc.core.{Constants, Contexts, Flags, Names, Symbols, TypeOps, Types}

import anticipation.*
import murmuration.*
import prepositional.*
import vacuous.*

// A type of a program, as a macro sees it: the one type which stands for both
// `scala.quoted.Type[topic]` and `quotes.reflect.TypeRepr`. A `Type of topic` is statically known
// to be `topic`, which may be of any kind (`Type of List`). A type whose shape is known has a
// subtype of `Type`, refined in the same way: a `Type.Applied of List[Int]`. The representation
// is the compiler's own type.
@unexported
opaque type Type <: scala.caps.Pure & { type Topic <: AnyKind } =
  AnyRef & scala.caps.Pure & { type Topic <: AnyKind }

object Type extends scala.caps.Pure, TypeFallback, TypeShapes:
  // As the compiler compares its types: by their structure, where it is the same structure.
  given discernible: [typ <: Type] => (typ is Discernible) =
    scala.Universal.cast[typ is Discernible](proscenium.Equatable.Universal)

  given typeIsQuoted: [topic <: AnyKind] => Quotes
  =>  Conversion[Type of topic, scala.quoted.Type[topic]] =
    _.quoted

  // A `Type of topic` wherever `topic` is `Lucid`.
  given typeFromQuoted: [topic <: AnyKind] => Lucid[topic] => Quotes => (Type of topic) =
    Type[topic]

  // A type which was written where the macro was called can arrive marked
  // `@scala.caps.internal.inferred`, which hides its shape from every pattern; the mark says
  // nothing a macro wants to know, so it is removed here.
  def apply[topic <: AnyKind](using quoted: Lucid[topic], quotes: Quotes)
  :   Type of topic =

    Universal.cast[Type of topic]
      ( unmarked(Universal.cast[TypeImpl](quoted).typeTree.tpe)(using context) )

  // The type which the stock reflection API has as a `TypeRepr`: for a macro which is only
  // partly written with this vocabulary, or which calls one that is not.
  def apply(using quotes: Quotes)(repr: quotes.reflect.TypeRepr): Type =
    wrapType(Universal.cast[Types.Type](repr))

  // The same type, as a `Type` which does not say what it is. Under capture checking, a type
  // which captures — an impure function type, `value => result` — cannot be a `Topic`, which is
  // invariant, so `Type[value => result]` does not check; this does.
  def untyped[topic <: AnyKind](using quoted: Lucid[topic], quotes: Quotes): Type =
    wrapType(unmarked(Universal.cast[TypeImpl](quoted).typeTree.tpe)(using context))

  // The type of a tuple whose elements have the given types, in order.
  def tuple(elements: Type*)(using Quotes): Type =
    given Contexts.Context = context

    wrapType:
      Symbols.defn.tupleType(lowered(elements)(Universal.cast[Types.Type](_)))

  extension [topic <: AnyKind](tpe: Type of topic)
    // The evidence that `topic` is `Lucid`, for a type which is held only as a value.
    def quoted(using Quotes): scala.quoted.Type[topic] =
      Universal.cast[scala.quoted.Type[topic]]:
        TypeImpl(typeTree(tpe.rawType)(using context), SpliceScope.getCurrent(using context))

  extension (tpe: Type)
    // The type as it would be written, with every name in full: two types which are shown
    // alike are the same type.
    def show(using quotes: Quotes): Text =
      import quotes.reflect.*
      Universal.cast[TypeRepr](tpe.rawType).show.tt

    // The type as it would be written where every name in it is in scope: with no name in
    // full, so two types which are shown alike in short need not be the same type.
    def short(using quotes: Quotes): Text =
      import quotes.reflect.*
      val repr = Universal.cast[TypeRepr](unmarked(tpe.rawType)(using context))
      repr.show(using Printer.TypeReprShortCode).tt

    def dealias(using Quotes): Type = wrapType(tpe.rawType.dealias(using context))
    def widen(using Quotes): Type = wrapType(tpe.rawType.widen(using context))

    // The same type, written as simply as the compiler can: with what an applied type lambda
    // or a match type reduces to, and with unions and intersections of the same thing merged.
    def simplified(using Quotes): Type = wrapType(tpe.rawType.simplified(using context))

    // The type as the stock API has it, for a callee which is still written against that. It
    // goes when the last of those is converted.
    def repr(using quotes: Quotes): quotes.reflect.TypeRepr =
      Universal.cast[quotes.reflect.TypeRepr](tpe.rawType)

    // The types a type constructor is applied to in this type, in order; a type which is not
    // an application has none.
    def arguments: List[Type] = tpe.rawType match
      case applied: Types.AppliedType => List.from(applied.args).map(wrapType(_))
      case _                          => Nil

    // The definition a type refers to, if it refers to one: its class, or the alias it names.
    def symbol(using Quotes): Optional[Symbol] =
      given Contexts.Context = context
      optional(tpe.rawType.typeSymbol)

    // The definition whose value a singleton type is the type of, if it is one's: an object,
    // or a case of an enumeration which takes no parameters.
    def termSymbol(using Quotes): Optional[Symbol] =
      given Contexts.Context = context
      optional(tpe.rawType.termSymbol)

    // The class of a type's values, seen through its aliases, if it has one.
    def classSymbol(using Quotes): Optional[Symbol.Class] =
      given Contexts.Context = context
      Universal.cast[Optional[Symbol.Class]](optional(tpe.rawType.classSymbol))

    // The companion object of a type: the object of the same name as the class or the alias
    // which the type refers to, if it has one.
    def companion(using Quotes): Optional[Symbol.Module] =
      given Contexts.Context = context
      Universal.cast[Optional[Symbol.Module]](optional(tpe.rawType.typeSymbol.companionModule))

    // The methods which a value of this type has, its class's own and those it inherits.
    def methods(using Quotes): List[Symbol.Method] =
      given Contexts.Context = context

      val all = tpe.rawType.typeSymbol.typeRef.allMembers.iterator.map(_.symbol).filter: member =>
        member.isTerm && member.is(Flags.Method) && !member.isConstructor

      List.from(all.toList).map: member => Universal.cast[Symbol.Method](wrapSymbol(member))

    // Whether every value of this type is a value of another.
    infix def <:< (other: Type)(using Quotes): Boolean =
      tpe.rawType.<:<(other.rawType)(using context)

    // Whether two types have the same values.
    infix def =:= (other: Type)(using Quotes): Boolean =
      tpe.rawType.=:=(other.rawType)(using context)

    // The type a member has in a value of this type: the type it is declared with, with this
    // type's arguments in place of the parameters of its class.
    def memberType(member: Symbol)(using Quotes): Type =
      given Contexts.Context = context
      wrapType(tpe.rawType.memberInfo(member.raw))

    // This type as an instance of a class it extends, with the arguments it gives that class:
    // `Iterable[Text]`, for `List[Text]` and the class `Iterable`. A type which does not
    // extend the class has none.
    def baseType(parent: Symbol)(using Quotes): Optional[Type] =
      given Contexts.Context = context
      val base = tpe.rawType.baseType(parent.raw)
      if base.exists then wrapType(base) else Unset

    // The type which a type member of a given name is in a value of this type, if it has one:
    // `specification.Sequence`, for the type of `specification`.
    def typeMember(name: Text)(using Quotes): Optional[Type] =
      given Contexts.Context = context
      val member = Names.typeName(name.s)
      if tpe.rawType.member(member).exists then wrapType(tpe.rawType.select(member)) else Unset

    // The term a singleton type is the type of, where it can be referred to: a stable path, or
    // an object. A literal's type has a value instead, as a `Type.Constant`.
    def term(using Quotes): Optional[Term] =
      given Contexts.Context = context

      tpe.rawType match
        case ref: Types.TermRef =>
          positioned[Term](tpd.ref(ref))

        case other =>
          val symbol = other.termSymbol
          if symbol.exists then positioned[Term](tpd.ref(symbol)) else Unset

    // Whether a type has exactly one value: the type of a stable path, or of a literal.
    def singleton(using Quotes): Boolean = tpe.rawType.isSingleton(using context)

    // The kind of a type: `*` for a type which has values, whatever they are, and for a type
    // constructor, its parameters with their variances and bounds. A type constructor's are
    // its class's, or a type lambda's own, or, for an abstract type, those it is declared with.
    def kind(using Quotes): Kind =
      given Contexts.Context = context
      wrapKind(kindOf(tpe.rawType))

    // Whether the application of this type constructor to the given types is a type which
    // could be written: whether they are as many as its parameters, each of its parameter's
    // kind, and each within its parameter's bounds, as they are for these arguments.
    // `Type.Applied` does not check.
    def applicable(arguments: Type*)(using Quotes): Boolean =
      given Contexts.Context = context
      val constructor = tpe.rawType
      val parameters = constructor.typeParams
      val types = lowered(arguments)(Universal.cast[Types.Type](_))

      parameters.nonEmpty && parameters.length == types.length && {
        val application = constructor.appliedTo(types)
        val bounds = parameters.map(_.paramInfoAsSeenFrom(application).bounds)

        // As the compiler has it, where it checks an applied type which was written.
        def instantiate(bound: Types.Type, arguments: scala.List[Types.Type]): Types.Type =
          if !parameters.head.isInstanceOf[Types.LambdaParam] then bound
          else Types.HKTypeLambda.fromParams(parameters, bound).appliedTo(arguments)

        val kinded = types.lazyZip(bounds).forall: (argument, bound) =>
          argument.isRef(Symbols.defn.NothingClass) || argument.hasSameKindAs(bound.hi)

        def violations =
          TypeOps.boundsViolations(types.map(typeTree(_)), bounds, instantiate, application)

        kinded && violations.isEmpty
      }

  // The shape of a type which refers to a named type through a prefix.
  opaque type Ref <: Type = Type

  object Ref:
    given test: TypeTest[Type, Ref] = typeShapeTest(_.isInstanceOf[Types.TypeRef])

    def unapply(tpe: Ref)(using Quotes): Some[Text] = Some(tpe.name)

    extension (tpe: Ref)
      def name(using Quotes): Text =
        scala.Universal.toString(Universal.cast[Types.TypeRef](tpe.rawType).name(using context)).tt

      // The type the name is a member of: the type of the object or the package it is in, or
      // of the `this` of an enclosing class. A local type, or a type parameter, has none.
      def prefix: Optional[Type] = Universal.cast[Types.TypeRef](tpe.rawType).prefix match
        case Types.NoPrefix => Unset
        case prefix         => wrapType(prefix)

  // The shape of a type which applies a type constructor to arguments.
  opaque type Applied <: Type = Type

  object Applied:
    given test: TypeTest[Type, Applied] =
      typeShapeTest(_.isInstanceOf[Types.AppliedType])

    // Its arguments are written out, or are a list followed by `*`.
    def apply(constructor: Type, arguments: Type*)(using Quotes): Applied =
      val raw = lowered(arguments)(Universal.cast[Types.Type](_))
      wrapType(constructor.rawType.appliedTo(raw)(using context))

    // Matched with its arguments written out, `Type.Applied(constructor, argument)`, or all
    // together, `Type.Applied(constructor, arguments*)`.
    def unapplySeq(tpe: Applied): (Type, List[Type]) = (tpe.constructor, tpe.args)

    extension (tpe: Applied)
      def constructor: Type = wrapType(Universal.cast[Types.AppliedType](tpe.rawType).tycon)

      def args: List[Type] =
        List.from(Universal.cast[Types.AppliedType](tpe.rawType).args).map(wrapType(_))

      // The last of its arguments, which an applied type always has one of: the type of a
      // collection's elements, however many parameters the collection has before it.
      def lastArgument: Type =
        wrapType(Universal.cast[Types.AppliedType](tpe.rawType).args.last)

  // The shape of a type which carries an annotation, over the type it annotates. Capture
  // checking leaves such annotations on the parts of a type it has inferred.
  opaque type Annotated <: Type = Type

  object Annotated:
    given test: TypeTest[Type, Annotated] = typeShapeTest(_.isInstanceOf[Types.AnnotatedType])

    def unapply(tpe: Annotated): Some[Type] =
      Some(wrapType(Universal.cast[Types.AnnotatedType](tpe.rawType).parent))

    extension (tpe: Annotated)
      // The annotation, as the term which constructs it.
      def annotation(using Quotes): Term =
        wrapTerm(Universal.cast[Types.AnnotatedType](tpe.rawType).annot.tree(using context))

      // Another type, carrying the same annotation as this one.
      def annotating(other: Type)(using Quotes): Annotated =
        val annotation = Universal.cast[Types.AnnotatedType](tpe.rawType).annot
        wrapType(Types.AnnotatedType(other.rawType, annotation)(using context))

  // The shape of a type constructor which is written as a function of types, over its body.
  opaque type Lambda <: Type = Type

  object Lambda:
    given test: TypeTest[Type, Lambda] = typeShapeTest(_.isInstanceOf[Types.HKTypeLambda])

    // A type constructor of the given parameters, each unbounded, whose body is made from the
    // types which refer to them: `Type.Lambda("element".tt)(_ => …)` is `[element] =>> …`.
    def apply(names: Text*)(body: List[Type] => Type)(using Quotes): Lambda =
      given Contexts.Context = context
      val parameters = lowered(names): name => Names.typeName(name.s)

      wrapType:
        Types.HKTypeLambda(parameters)
          ( _ => parameters.map(_ => Types.TypeBounds.empty),
            lambda => body(Universal.cast[List[Type]](List.from(lambda.paramRefs))).rawType )

    def unapply(tpe: Lambda): Some[Type] =
      Some(wrapType(Universal.cast[Types.HKTypeLambda](tpe.rawType).resType))

  // The shape of the type of a by-name parameter, `=> result`.
  opaque type ByName <: Type = Type

  object ByName:
    given test: TypeTest[Type, ByName] = typeShapeTest(_.isInstanceOf[Types.ExprType])

    def apply(result: Type)(using Quotes): ByName =
      wrapType(Types.ExprType(result.rawType)(using context))

    def unapply(tpe: ByName): Some[Type] =
      Some(wrapType(Universal.cast[Types.ExprType](tpe.rawType).resType))

  // The shape of the type of a repeated parameter, `element*`. The compiler has it in two
  // forms, by where the method was compiled: its own `<repeated>[element]`, and a sequence
  // marked `@Repeated`.
  opaque type Repeated <: Type = Type

  object Repeated:
    private def element(tpe: Types.Type)(using Contexts.Context): Option[Types.Type] = tpe match
      case Types.AnnotatedType(applied: Types.AppliedType, annotation)
      if annotation.symbol == Symbols.defn.RepeatedAnnot =>
        applied.args.headOption

      case _ =>
        if tpe.isRepeatedParam then tpe.argInfos.headOption else None

    given test: Quotes => TypeTest[Type, Repeated] =
      val ctx = context
      typeShapeTest(element(_)(using ctx).isDefined)

    def unapply(tpe: Repeated)(using Quotes): Some[Type] =
      Some(wrapType(element(tpe.rawType)(using context).get))

  // The shape of a type which has one value: a literal's singleton type.
  opaque type Constant <: Type = Type

  object Constant:
    given test: TypeTest[Type, Constant] =
      typeShapeTest(_.isInstanceOf[Types.ConstantType])

    def apply(using Quotes)
      ( value: Boolean | Byte | Short | Int | Long | Float | Double | Char | String )
    :   Constant =

      val constant = value match
        case value: Boolean => Constants.Constant(value)
        case value: Byte    => Constants.Constant(value)
        case value: Short   => Constants.Constant(value)
        case value: Int     => Constants.Constant(value)
        case value: Long    => Constants.Constant(value)
        case value: Float   => Constants.Constant(value)
        case value: Double  => Constants.Constant(value)
        case value: Char    => Constants.Constant(value)
        case value: String  => Constants.Constant(value)

      wrapType(Types.ConstantType(constant)(using context))

    def unapply(tpe: Constant): Some[Any] = Some(tpe.value)

    extension (tpe: Constant)
      def value: Any = Universal.cast[Types.ConstantType](tpe.rawType).value.value

  // The shape of a type whose values are those of either of two types.
  opaque type Union <: Type = Type

  object Union:
    given test: TypeTest[Type, Union] = typeShapeTest(_.isInstanceOf[Types.OrType])

    def apply(left: Type, right: Type)(using Quotes): Union =
      wrapType(Types.OrType(left.rawType, right.rawType, soft = false)(using context))

    // Either side of a union which the compiler inferred may be marked as `Type[topic]` may
    // be, and has the mark removed in the same way.
    def unapply(tpe: Union)(using Quotes): (Type, Type) =
      val union = Universal.cast[Types.OrType](tpe.rawType)
      (wrapType(unmarked(union.tp1)(using context)), wrapType(unmarked(union.tp2)(using context)))

  // The shape of a type which says more of one of its parent's members: for a type member,
  // what it is.
  opaque type Refinement <: Type = Type

  object Refinement:
    given test: TypeTest[Type, Refinement] = typeShapeTest(_.isInstanceOf[Types.RefinedType])

    // A type which is its parent's, with a type member of the given name fixed as an alias; or
    // only bounded, where it is given as a `Type.Bounds`.
    def apply(parent: Type, name: Text, alias: Type)(using Quotes): Refinement =
      given Contexts.Context = context

      val info = alias.rawType match
        case bounds: Types.TypeBounds => bounds
        case alias                    => Types.TypeAlias(alias)

      wrapType(Types.RefinedType(parent.rawType, Names.typeName(name.s), info))

    // A type which is its parent's, with a value member of the given name and type.
    def value(parent: Type, name: Text, member: Type)(using Quotes): Refinement =
      given Contexts.Context = context

      wrapType:
        Types.RefinedType
          ( parent.rawType, Names.termName(name.s), member.rawType )

    def unapply(tpe: Refinement)(using Quotes): (Type, Text, Type) =
      (tpe.parent, tpe.name, tpe.member)

    extension (tpe: Refinement)
      def parent: Type = wrapType(Universal.cast[Types.RefinedType](tpe.rawType).parent)
      def name: Text =
        scala.Universal.toString(Universal.cast[Types.RefinedType](tpe.rawType).refinedName).tt

      // What the member is declared as: for a type member, its `Type.Bounds`, which are the
      // same type twice for an alias.
      def info: Type = wrapType(Universal.cast[Types.RefinedType](tpe.rawType).refinedInfo)

      // What the member is refined to: the type a type member is an alias of, the type of a
      // value member, or, for a type member which is only bounded, its upper bound.
      def member(using Quotes): Type =
        given Contexts.Context = context

        Universal.cast[Types.RefinedType](tpe.rawType).refinedInfo match
          case Types.TypeAlias(alias)   => wrapType(alias)
          case bounds: Types.TypeBounds => wrapType(bounds.hi)
          case other                    => wrapType(other)

  // The shape of a type whose values are those of both of two types.
  opaque type Intersection <: Type = Type

  object Intersection:
    given test: TypeTest[Type, Intersection] =
      typeShapeTest(_.isInstanceOf[Types.AndType])

    def apply(left: Type, right: Type)(using Quotes): Intersection =
      wrapType(Types.AndType(left.rawType, right.rawType)(using context))

    def unapply(tpe: Intersection): (Type, Type) =
      val intersection = Universal.cast[Types.AndType](tpe.rawType)
      (wrapType(intersection.tp1), wrapType(intersection.tp2))

// A type whose static type is not known still matches a quote, as a type of any kind. It is
// here, where it yields to the conversion of a `Type of topic` in `Type` itself.
private[gigantism] trait TypeFallback:
  given anyTypeIsQuoted: Quotes => Conversion[Type, scala.quoted.Type[AnyKind]] = tpe =>
    Universal.cast[scala.quoted.Type[AnyKind]]:
      TypeImpl(typeTree(tpe.rawType)(using context), SpliceScope.getCurrent(using context))

// A tree for a type, at the position of the macro's expansion: the compiler requires every
// tree it is given to have one.
private[gigantism] def typeTree(tpe: Types.Type)(using Contexts.Context): tpd.Tree =
  val tree = tpd.TypeTree(tpe)

  dotty.tools.dotc.quoted.MacroExpansion.position match
    case Some(position) => tree.withSpan(position.span)
    case None           => tree

private def unmarked(tpe: Types.Type)(using Contexts.Context): Types.Type = tpe match
  case Types.AnnotatedType(parent, annotation) =>
    val symbol = annotation.symbol
    val internal = scala.Universal.toString(symbol.owner.fullName).startsWith("scala.caps.internal")

    if scala.Universal.toString(symbol.name) == "inferred" && internal then unmarked(parent)
    else tpe

  case _ =>
    tpe

private[gigantism] def wrapType(raw: Types.Type): Type = Universal.cast[Type](raw)
extension (tpe: Type) private[gigantism] def rawType: Types.Type = Universal.cast[Types.Type](tpe)

private[gigantism] def typeShapeTest[shape <: Type](predicate: Types.Type -> Boolean)
:   TypeTest[Type, shape] =

  new TypeTest[Type, shape]:
    def unapply(tpe: Type): Option[tpe.type & shape] =
      if predicate(tpe.rawType) then Some(Universal.cast[tpe.type & shape](tpe)) else None
