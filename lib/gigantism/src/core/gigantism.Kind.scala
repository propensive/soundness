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

import dotty.tools.dotc.core.{Contexts, Flags, Symbols, TypeApplications, Types}

import anticipation.*
import murmuration.*

// The kind of a type: what a type is, as a type is what a value is. It says whether a type is a
// type of values or takes other types as arguments first, and of which kinds. Neither the
// compiler nor the stock API has kinds as such: the representation is the compiler's own bounds
// for a type of that kind, which keep the names its parameters are bound to, so that the bounds
// of one may refer to another.
@unexported
opaque type Kind <: scala.caps.Pure = AnyRef & scala.caps.Pure

object Kind:
  // How a type constructor varies with one of its parameters. A parameter which a type
  // lambda does not use in its body is `Bivariant`: the constructor varies with it both ways.
  enum Variance:
    case Covariant, Invariant, Contravariant, Bivariant

  extension (kind: Kind)
    // The kind as it would be written, with `*` for the kind of a type which has values:
    // `[+A] =>> *` for `List`, `[stage[_]] =>> *` for a type which takes a type constructor,
    // `[line <: Text] =>> *` where an argument is bounded, and `?` for a kind which is not
    // known.
    def show(using Quotes): Text = kindText(kind.rawKind)

    // Whether a type is of this kind: whether it takes arguments of the same kinds, varies
    // with them in a way this kind allows, and lies within its bounds.
    def admits(tpe: Type)(using Quotes): Boolean =
      given Contexts.Context = context
      val bounds = kind.rawKind
      val raw = tpe.rawType

      def within: Boolean = bounds.lo <:< raw && raw <:< bounds.hi
      def bottom: Boolean = raw.isRef(Symbols.defn.NothingClass)

      bounds.hi.isAnyKind || bottom || raw.hasSameKindAs(bounds.hi) && within

    // Whether every type of this kind is a type of another.
    infix def <:< (other: Kind)(using Quotes): Boolean =
      given Contexts.Context = context
      val left = kind.rawKind
      val right = other.rawKind

      def within: Boolean = right.lo <:< left.lo && left.hi <:< right.hi

      right.hi.isAnyKind || left.hi.hasSameKindAs(right.hi) && within

  // The shape of the kind of a type which has values, `*`: the types it lies between, which
  // are `Nothing` and `Any` unless it is the kind of a bounded parameter.
  opaque type Proper <: Kind = Kind

  object Proper:
    given test: Quotes => TypeTest[Kind, Proper] =
      val ctx = context

      kindShapeTest: bounds =>
        !bounds.hi.isInstanceOf[Types.HKTypeLambda] && !bounds.hi.isAnyKind(using ctx)

    def apply(lower: Type, upper: Type)(using Quotes): Proper =
      Universal.cast[Proper]
        ( wrapKind(Types.TypeBounds(lower.rawType, upper.rawType)(using context)) )

    // The kind of every type which has values: `*`.
    def apply()(using Quotes): Proper =
      Universal.cast[Proper](wrapKind(Types.TypeBounds.empty(using context)))

    def unapply(kind: Proper): (Type, Type) = (kind.lower, kind.upper)

    extension (kind: Proper)
      def lower: Type = wrapType(kind.rawKind.lo)
      def upper: Type = wrapType(kind.rawKind.hi)

  // The shape of the kind of a type which takes arguments: its parameters, and the kind of
  // its application to them.
  opaque type Constructor <: Kind = Kind

  object Constructor:
    given test: TypeTest[Kind, Constructor] =
      kindShapeTest(_.hi.isInstanceOf[Types.HKTypeLambda])

    def unapply(kind: Constructor)(using Quotes): (List[Parameter], Kind) =
      (kind.parameters, kind.result)

    extension (kind: Constructor)
      def parameters: List[Parameter] =
        List.from(lambda(kind.rawKind).typeParams).map(Universal.cast[Parameter](_))

      // The number of arguments a type of this kind takes.
      def arity: Int = lambda(kind.rawKind).paramNames.length

      // The kind of a type of this kind, applied: `*`, unless it then takes more arguments.
      def result(using Quotes): Kind =
        wrapKind(Types.TypeBounds.upper(lambda(kind.rawKind).resType)(using context))

  // The shape of the kind of a type of which nothing is known but that it is a type: one
  // bounded by `AnyKind`. A type of any kind is of this one.
  opaque type Indefinite <: Kind = Kind

  object Indefinite:
    given test: Quotes => TypeTest[Kind, Indefinite] =
      val ctx = context
      kindShapeTest(_.hi.isAnyKind(using ctx))

    def apply()(using Quotes): Indefinite =
      given Contexts.Context = context
      Universal.cast[Indefinite](wrapKind(Types.TypeBounds.upper(Symbols.defn.AnyKindType)))

    def unapply(kind: Indefinite): true = true

  // A parameter of a type constructor, as its kind has it.
  opaque type Parameter <: scala.caps.Pure = AnyRef & scala.caps.Pure

  object Parameter:
    extension (parameter: Parameter)
      // The name the parameter was declared with; a parameter written `_` has a name the
      // compiler made for it.
      def name(using Quotes): Text =
        scala.Universal.toString(rawParameter(parameter).paramName(using context))

      def variance(using Quotes): Variance =
        val flags = rawParameter(parameter).paramVariance(using context)

        if flags.is(Flags.Covariant) && flags.is(Flags.Contravariant) then Variance.Bivariant
        else if flags.is(Flags.Covariant) then Variance.Covariant
        else if flags.is(Flags.Contravariant) then Variance.Contravariant
        else Variance.Invariant

      // The kind which an argument for this parameter must be of. Its bounds may refer to
      // the other parameters of the same constructor.
      def kind(using Quotes): Kind =
        given Contexts.Context = context
        wrapKind(rawParameter(parameter).paramInfo.bounds)

// The bridge between a kind and the compiler's bounds, where `Kind` is opaque.
private[gigantism] def wrapKind(raw: Types.TypeBounds): Kind = Universal.cast[Kind](raw)

extension (kind: Kind)
  private[gigantism] def rawKind: Types.TypeBounds = Universal.cast[Types.TypeBounds](kind)

private def rawParameter(parameter: Kind.Parameter): Types.LambdaParam =
  Universal.cast[Types.LambdaParam](parameter)

private def kindShapeTest[shape <: Kind](predicate: Types.TypeBounds -> Boolean)
:   TypeTest[Kind, shape] =

  new TypeTest[Kind, shape]:
    def unapply(kind: Kind): Option[kind.type & shape] =
      if predicate(kind.rawKind) then Some(Universal.cast[kind.type & shape](kind)) else None

private def lambda(bounds: Types.TypeBounds): Types.HKTypeLambda =
  Universal.cast[Types.HKTypeLambda](bounds.hi)

// The bounds which the compiler would give an abstract type of the same kind as a type: a type
// lambda over the top of the kind of its application, which has the type's own parameters with
// the variances and the bounds they are declared with or, for a type lambda, are used with.
private[gigantism] def kindOf(tpe: Types.Type)(using Contexts.Context): Types.TypeBounds =
  if tpe.hasAnyKind then Types.TypeBounds.upper(Symbols.defn.AnyKindType) else
    val parameters = tpe.typeParams

    if parameters.isEmpty then Types.TypeBounds.empty else
      val application = tpe.appliedTo(parameters.map(_.paramRef))

      // A class's parameters are bounded as they are for the prefix it is referred to through.
      def info(parameter: TypeApplications.TypeParamInfo): Types.Type = tpe.dealias match
        case ref: Types.TypeRef if ref.symbol.isClass =>
          parameter.paramInfo.asSeenFrom(ref.prefix, ref.symbol.owner)

        case _ =>
          parameter.paramInfo

      val lambda =
        Types.HKTypeLambda(parameters.map(_.paramName), parameters.map(_.paramVariance))
          ( lambda => parameters.map { each => lambda.integrate(parameters, info(each)).bounds },
            lambda => lambda.integrate(parameters, kindOf(application).hi) )

      Types.TypeBounds.upper(lambda)

private def kindText(bounds: Types.TypeBounds)(using quotes: Quotes): String =
  given Contexts.Context = context

  // A bound which refers to its own parameter is held by the compiler behind a reference it
  // resolves late, which the stock API cannot show.
  val resolved = new Types.TypeMap:
    def apply(tpe: Types.Type): Types.Type = tpe match
      case reference: Types.LazyRef => apply(reference.ref)
      case _                        => mapOver(tpe)

  def written(tpe: Types.Type): String =
    import quotes.reflect.*
    Universal.cast[TypeRepr](resolved(tpe)).show(using Printer.TypeReprShortCode)

  def interval(bounds: Types.TypeBounds): String =
    val lower = if bounds.lo.isRef(Symbols.defn.NothingClass) then "" else " >: "+written(bounds.lo)
    val upper = if bounds.hi.isRef(Symbols.defn.AnyClass) then "" else " <: "+written(bounds.hi)
    lower+upper

  def parameters(lambda: Types.HKTypeLambda): String =
    lambda.typeParams.map(parameter).mkString("[", ", ", "]")

  def parameter(parameter: Types.LambdaParam): String =
    val flags = parameter.paramVariance
    val name = scala.Universal.toString(parameter.paramName)

    val sign =
      if flags.is(Flags.Covariant) && flags.is(Flags.Contravariant) then "±"
      else if flags.is(Flags.Covariant) then "+"
      else if flags.is(Flags.Contravariant) then "-"
      else ""

    val suffix = parameter.paramInfo.bounds.hi match
      case lambda: Types.HKTypeLambda   => parameters(lambda)
      case upper if upper.isAnyKind     => " <: AnyKind"
      case _                            => interval(parameter.paramInfo.bounds)

    sign+(if Primitive.startsWith(name, "_$") then "_" else name)+suffix

  bounds.hi match
    case lambda: Types.HKTypeLambda =>
      parameters(lambda)+" =>> "+kindText(Types.TypeBounds.upper(lambda.resType))

    case upper if upper.isAnyKind =>
      "?"

    case _ =>
      "*"+interval(bounds)
