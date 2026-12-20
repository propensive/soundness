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

import dotty.tools.dotc.core.{Contexts, Names, Symbols, Types}

import anticipation.*

// The shapes of a type which are not the type of any value — the type of a method, and the
// bounds of a type — and the types of functions: they are members of `Type`, as its other
// shapes are, and are written here only so that neither file is long.
@unexported
trait TypeShapes:
  // The type of a function from the given parameters to a result, and of a context function,
  // whose parameters are given instances: `(Int, Text) => result` and `(Int, Text) ?=> result`.
  def function(parameters: List[Type], result: Type)(using Quotes): Type =
    arrow(parameters, result, contextual = false)

  def contextual(parameters: List[Type], result: Type)(using Quotes): Type =
    arrow(parameters, result, contextual = true)

  private def arrow(parameters: List[Type], result: Type, contextual: Boolean)(using Quotes)
  :   Type =

    given Contexts.Context = context
    val types = lowered(parameters)(_.rawType)
    val constructor = Symbols.defn.FunctionType(types.length, isContextual = contextual)
    wrapType(constructor.appliedTo(types :+ result.rawType))

  // The shape of the type of a context function, `(Int, Text) ?=> result`, seen through its
  // aliases: the types of the given instances it takes, and its result.
  opaque type Contextual <: Type = Type

  object Contextual:
    given test: Quotes => TypeTest[Type, Contextual] =
      val ctx = context
      typeShapeTest: tpe => Symbols.defn(using ctx).isContextFunctionType(tpe)(using ctx)

    def unapply(tpe: Contextual)(using Quotes): (List[Type], Type) = (tpe.parameters, tpe.result)

    extension (tpe: Contextual)
      def parameters(using Quotes): List[Type] =
        val arguments = tpe.rawType.dealias(using context).argInfos(using context)
        List.from(arguments.init.map(wrapType(_)))

      def result(using Quotes): Type =
        wrapType(tpe.rawType.dealias(using context).argInfos(using context).last)

  // The shape of the type of a method with a clause of parameters: their types, and the type
  // of its application to them, which is another `Type.Method` where there is a further
  // clause. It is what a method's symbol has as its `info`, and what `memberType` gives for a
  // method.
  opaque type Method <: Type = Type

  object Method:
    given test: TypeTest[Type, Method] = typeShapeTest(_.isInstanceOf[Types.MethodType])

    def apply(parameters: List[(Text, Type)], result: Type)(using Quotes): Method =
      given Contexts.Context = context
      val names = lowered(parameters): (name, _) => Names.termName(name.s)
      val types = lowered(parameters)(_(1).rawType)
      Universal.cast[Method](wrapType(Types.MethodType(names)(_ => types, _ => result.rawType)))

    def unapply(tpe: Method): (List[Type], Type) = (tpe.parameters, tpe.result)

    extension (tpe: Method)
      def parameters: List[Type] =
        List.from(Universal.cast[Types.MethodType](tpe.rawType).paramInfos.map(wrapType(_)))

      def names: List[Text] =
        List.from:
          Universal.cast[Types.MethodType](tpe.rawType).paramNames
          . map(scala.Universal.toString(_).tt)

      def result: Type = wrapType(Universal.cast[Types.MethodType](tpe.rawType).resType)

      // Whether the parameters are given instances: a `using` clause.
      def contextual: Boolean = Universal.cast[Types.MethodType](tpe.rawType).isImplicitMethod

  // The shape of a type which came from Java, where nothing says whether its values may be
  // `null`: under explicit nulls it is a type which both admits `null` and is a subtype of
  // the type it would be if it did not. It is over that type, which a macro that deals with
  // absence in its own way takes it for.
  opaque type Flexible <: Type = Type

  object Flexible:
    given test: Quotes => TypeTest[Type, Flexible] =
      val ctx = context
      typeShapeTest(Types.FlexibleType.isInstance(_)(using ctx))

    def unapply(tpe: Flexible)(using Quotes): Some[Type] =
      val applied = Universal.cast[Types.AppliedType](tpe.rawType)
      Some(wrapType(Types.FlexibleType.unapply(applied)(using context).get))

  // The shape of the type of a method which takes type parameters, over the type of the rest
  // of it, in which they are not yet any particular types.
  opaque type Polymorphic <: Type = Type

  object Polymorphic:
    given test: TypeTest[Type, Polymorphic] = typeShapeTest(_.isInstanceOf[Types.PolyType])
    def unapply(tpe: Polymorphic): Some[Type] = Some(tpe.result)

    extension (tpe: Polymorphic)
      def result: Type = wrapType(Universal.cast[Types.PolyType](tpe.rawType).resType)

      def names: List[Text] =
        List.from:
          Universal.cast[Types.PolyType](tpe.rawType).paramNames
          . map(scala.Universal.toString(_).tt)

      // The types which stand for the type parameters in the rest of the method's type.
      def parameters: List[Type] =
        List.from(Universal.cast[Types.PolyType](tpe.rawType).paramRefs.map(wrapType(_)))

  // The shape of what is known of a type which is not known exactly: the types it lies
  // between. It stands where a type argument is a wildcard, `List[? <: Text]`, and for an
  // abstract type member.
  opaque type Bounds <: Type = Type

  object Bounds:
    given test: TypeTest[Type, Bounds] = typeShapeTest(_.isInstanceOf[Types.TypeBounds])

    def apply(lower: Type, upper: Type)(using Quotes): Bounds =
      Universal.cast[Bounds]
        ( wrapType(Types.TypeBounds(lower.rawType, upper.rawType)(using context)) )

    // The bounds which any type lies between: the wildcard `?`.
    def apply()(using Quotes): Bounds =
      Universal.cast[Bounds](wrapType(Types.TypeBounds.empty(using context)))

    def unapply(tpe: Bounds): (Type, Type) =
      val bounds = Universal.cast[Types.TypeBounds](tpe.rawType)
      (wrapType(bounds.lo), wrapType(bounds.hi))
