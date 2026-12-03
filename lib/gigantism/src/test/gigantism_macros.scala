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

import scala.quoted.{Expr, Quotes}

import soundness.*

object Macros:
  private def lift(text: Text)(using Quotes): Term of Text = '{${Expr(text.s)}.tt}

  // Describes the shape of an expression, matching on the tree alone.
  def shape(term: Term of Int)(using Quotes): Term of Text =
    val description: Text = term.uninlined match
      case term@Apply(function@Select(qualifier, name), arguments) =>
        val application: Term in Apply = term
        val selection: Term in Select = function
        t"apply ${qualifier.show} $name ${List.size(application.args)}"

      case Apply(_, _)     => t"apply"
      case Select(_, name) => t"select $name"
      case Ident(name)     => t"ident $name"
      case Literal(value)  => t"literal ${value.toString.tt}"
      case _               => t"other"

    lift(description)

  // Swaps the operands of an addition, matching on a quote.
  def swap(term: Term of Int)(using Quotes): Term of Int = term match
    case Quoted('{ ($left: Int) + ($right: Int) }) => '{$right + $left}
    case _                                        => term

  // Describes a type by its shape.
  def typeShape[topic <: AnyKind](tpe: Type of topic)(using Quotes): Term of Text =
    val description: Text = tpe match
      case tpe@AppliedType(TypeRef(name), arguments) =>
        val applied: Type in AppliedType = tpe
        t"applied $name ${List.size(applied.args)}"

      case TypeRef(name) => t"ref $name"
      case _             => t"other"

    lift(description)

  // Builds a value of a type which is known only as a `Type of topic`.
  def none[topic](tpe: Type of topic)(using Quotes): Term of Option[topic] =
    given scala.quoted.Type[topic] = tpe.quoted
    '{None}

  // The `Expr`-typed entry points: a top-level splice admits no conversion.
  def shapeEntry(expr: Expr[Int])(using Quotes): Expr[Text] = shape(expr)
  def swapEntry(expr: Expr[Int])(using Quotes): Expr[Int] = swap(expr)

  def typeShapeEntry[topic <: AnyKind: scala.quoted.Type](using Quotes): Expr[Text] =
    typeShape(Type[topic])

  def noneEntry[topic: scala.quoted.Type](using Quotes): Expr[Option[topic]] =
    none(Type[topic])

inline def shape(inline value: Int): Text = ${Macros.shapeEntry('value)}
inline def swap(inline value: Int): Int = ${Macros.swapEntry('value)}
inline def typeShape[topic <: AnyKind]: Text = ${Macros.typeShapeEntry[topic]}
inline def none[topic]: Option[topic] = ${Macros.noneEntry[topic]}
