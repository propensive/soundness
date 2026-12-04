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
import dotty.tools.dotc.core.{Constants, Contexts, Types}

import anticipation.*
import murmuration.*
import prepositional.*

// A type of a program, as a macro sees it: the one type which stands for both
// `scala.quoted.Type[topic]` and `quotes.reflect.TypeRepr`. A `Type of topic` is statically known
// to be `topic`, which may be of any kind (`Type of List`); a `Type in Type.Ref` is known by its
// shape. The representation is the compiler's own type.
opaque type Type <: scala.caps.Pure & { type Topic <: AnyKind; type Form } =
  Types.Type & scala.caps.Pure & { type Topic <: AnyKind; type Form }

object Type extends scala.caps.Pure, TypeFallback:
  given typeIsQuoted: [topic <: AnyKind] => Quotes
  =>  Conversion[Type of topic, scala.quoted.Type[topic]] =
    _.quoted

  // A `Type of topic` wherever the compiler can supply a `scala.quoted.Type[topic]`, as it does
  // for the type parameter of an inline method in a splice.
  given quoted: [topic <: AnyKind] => scala.quoted.Type[topic] => Quotes => (Type of topic) =
    Type[topic]

  // A type which was written where the macro was called can arrive marked
  // `@scala.caps.internal.inferred`, which hides its shape from every pattern; the mark says
  // nothing a macro wants to know, so it is removed here.
  def apply[topic <: AnyKind](using quoted: scala.quoted.Type[topic], quotes: Quotes)
  :   Type of topic =

    unmarked(quoted.asInstanceOf[TypeImpl].typeTree.tpe)(using context).asInstanceOf[Type of topic]

  extension [topic <: AnyKind](tpe: Type of topic)
    // The `scala.quoted.Type` which a quote mentioning `topic` needs as a given; it must be bound
    // to a name (`given scala.quoted.Type[topic] = tpe.quoted`), since staging accepts only a
    // stable reference.
    def quoted(using Quotes): scala.quoted.Type[topic] =
      TypeImpl(tpd.TypeTree(tpe.rawType)(using context), SpliceScope.getCurrent(using context))
      . asInstanceOf[scala.quoted.Type[topic]]

  extension (tpe: Type)
    def show(using Quotes): Text = tpe.rawType.show(using context).tt
    def dealias(using Quotes): Type = wrapType(tpe.rawType.dealias(using context))
    def widen(using Quotes): Type = wrapType(tpe.rawType.widen(using context))

  private def shaped[form](raw: Types.Type): Type in form = wrapType(raw).asInstanceOf[Type in form]

  // The shape of a type which refers to a named type through a prefix.
  object Ref:
    given test: TypeTest[Type, Type in Ref] = typeShapeTest(_.isInstanceOf[Types.TypeRef])

    def unapply(tpe: Type in Ref)(using Quotes): Some[Text] = Some(tpe.name)

    extension (tpe: Type { type Form <: Ref })
      def name(using Quotes): Text =
        tpe.rawType.asInstanceOf[Types.TypeRef].name(using context).toString.tt

  sealed trait Ref

  // The shape of a type which applies a type constructor to arguments.
  object Applied:
    given test: TypeTest[Type, Type in Applied] =
      typeShapeTest(_.isInstanceOf[Types.AppliedType])

    def apply(constructor: Type, arguments: List[Type])(using Quotes): Type in Applied =
      val raw = List.iterator(arguments).map(_.asInstanceOf[Types.Type]).toList
      shaped(constructor.rawType.appliedTo(raw)(using context))

    def unapply(tpe: Type in Applied): (Type, List[Type]) = (tpe.constructor, tpe.args)

    extension (tpe: Type { type Form <: Applied })
      def constructor: Type = wrapType(tpe.rawType.asInstanceOf[Types.AppliedType].tycon)

      def args: List[Type] =
        List.from(tpe.rawType.asInstanceOf[Types.AppliedType].args).map(wrapType(_))

  sealed trait Applied

  // The shape of a type which has one value: a literal's singleton type.
  object Constant:
    given test: TypeTest[Type, Type in Constant] =
      typeShapeTest(_.isInstanceOf[Types.ConstantType])

    def apply(value: Boolean | Byte | Short | Int | Long | Float | Double | Char | String)
       ( using Quotes )
    :   Type in Constant =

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

      shaped(Types.ConstantType(constant)(using context))

    def unapply(tpe: Type in Constant): Some[Any] = Some(tpe.value)

    extension (tpe: Type { type Form <: Constant })
      def value: Any = tpe.rawType.asInstanceOf[Types.ConstantType].value.value

  sealed trait Constant

  // The shape of a type whose values are those of either of two types.
  object Union:
    given test: TypeTest[Type, Type in Union] = typeShapeTest(_.isInstanceOf[Types.OrType])

    def apply(left: Type, right: Type)(using Quotes): Type in Union =
      shaped(Types.OrType(left.rawType, right.rawType, soft = false)(using context))

    def unapply(tpe: Type in Union): (Type, Type) =
      val union = tpe.rawType.asInstanceOf[Types.OrType]
      (wrapType(union.tp1), wrapType(union.tp2))

  sealed trait Union

  // The shape of a type whose values are those of both of two types.
  object Intersection:
    given test: TypeTest[Type, Type in Intersection] =
      typeShapeTest(_.isInstanceOf[Types.AndType])

    def apply(left: Type, right: Type)(using Quotes): Type in Intersection =
      shaped(Types.AndType(left.rawType, right.rawType)(using context))

    def unapply(tpe: Type in Intersection): (Type, Type) =
      val intersection = tpe.rawType.asInstanceOf[Types.AndType]
      (wrapType(intersection.tp1), wrapType(intersection.tp2))

  sealed trait Intersection

// A type whose static type is not known still matches a quote, as a type of any kind. It is
// here, where it yields to the conversion of a `Type of topic` in `Type` itself.
private[gigantism] trait TypeFallback:
  given anyTypeIsQuoted: Quotes => Conversion[Type, scala.quoted.Type[AnyKind]] = tpe =>
    TypeImpl(tpd.TypeTree(tpe.rawType)(using context), SpliceScope.getCurrent(using context))
    . asInstanceOf[scala.quoted.Type[AnyKind]]

private def unmarked(tpe: Types.Type)(using Contexts.Context): Types.Type = tpe match
  case Types.AnnotatedType(parent, annotation) =>
    val symbol = annotation.symbol
    val internal = symbol.owner.fullName.toString.startsWith("scala.caps.internal")

    if symbol.name.toString == "inferred" && internal then unmarked(parent) else tpe

  case _ =>
    tpe

private[gigantism] def wrapType(raw: Types.Type): Type = raw.asInstanceOf[Type]
extension (tpe: Type) private[gigantism] def rawType: Types.Type = tpe

private[gigantism] def typeShapeTest[form](predicate: Types.Type -> Boolean)
:   TypeTest[Type, Type in form] =

  new TypeTest[Type, Type in form]:
    def unapply(tpe: Type): Option[tpe.type & (Type in form)] =
      if predicate(tpe) then Some(tpe.asInstanceOf[tpe.type & (Type in form)]) else None
