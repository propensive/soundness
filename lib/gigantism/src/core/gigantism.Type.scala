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
import dotty.tools.dotc.core.{Contexts, Types}

import anticipation.*
import prepositional.*

// A type of a program, as a macro sees it: the one type which stands for both
// `scala.quoted.Type[topic]` and `quotes.reflect.TypeRepr`. A `Type of topic` is statically known
// to be `topic`, which may be of any kind (`Type of List`); a `Type in TypeRef` is known by its
// shape. The representation is the compiler's own type.
opaque type Type <: scala.caps.Pure & { type Topic <: AnyKind; type Form } =
  Types.Type & scala.caps.Pure & { type Topic <: AnyKind; type Form }

opaque type TypeShaped[form] <: Type in form = Type in form

object Type extends scala.caps.Pure:
  given typeIsQuoted: [topic <: AnyKind] => Quotes
  =>  Conversion[Type of topic, scala.quoted.Type[topic]] =
    _.quoted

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

private def unmarked(tpe: Types.Type)(using Contexts.Context): Types.Type = tpe match
  case Types.AnnotatedType(parent, annotation) =>
    val symbol = annotation.symbol
    val internal = symbol.owner.fullName.toString.startsWith("scala.caps.internal")

    if symbol.name.toString == "inferred" && internal then unmarked(parent) else tpe

  case _ =>
    tpe

private[gigantism] def wrapType(raw: Types.Type): Type = raw.asInstanceOf[Type]
extension (tpe: Type) private[gigantism] def rawType: Types.Type = tpe

private[gigantism] def typeShapeTest[scrutinee <: Type, form](predicate: Types.Type -> Boolean)
:   TypeTest[scrutinee, TypeShaped[form]] =

  new TypeTest[scrutinee, TypeShaped[form]]:
    def unapply(tpe: scrutinee): Option[tpe.type & TypeShaped[form]] =
      if predicate(tpe) then Some(tpe.asInstanceOf[tpe.type & TypeShaped[form]]) else None
