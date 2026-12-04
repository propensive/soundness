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
package typonym

import scala.quoted.Quotes

import gigantism.*
import murmuration.*
import prepositional.*

object internal:
  private def untuple(tuple: Type)(using Quotes): List[Type] = tuple match
    case '[type tail <: Tuple; head *: tail] => Type[head] :: untuple(Type[tail])
    case _                                   => Nil

  def reifyAs[result](phantom: Type, result: Type of result)(using Quotes): Term of result =
    given scala.quoted.Type[result] = result.quoted
    reify(phantom).as[result]

  def reify(phantom: Type)(using Quotes): Term of Any =
    def constant(tpe: Type): Term of Any = tpe.absolve match
      case Type.Constant(boolean: Boolean) => Term(boolean)
      case Type.Constant(int: Int)         => Term(int)
      case Type.Constant(double: Double)   => Term(double)
      case Type.Constant(string: String)   => Term(string)

    phantom match
      case '[type list <: Tuple; TypeList[list]] =>
        Term.list(untuple(Type[list]).map(reify))

      case '[type map <: Tuple; TypeMap[map]] =>
        def pair(tpe: Type): Term of (Any, Any) = tpe.absolve match
          case '[(key, value)] => '{(${reify(Type[key])}, ${reify(Type[value])})}

        val entries = Term.list(untuple(Type[map]).map(pair))

        '{Map.from(List.iterator($entries))}

      case '[type set; TypeSet[set]] =>
        def recur(tpe: Type): List[Term of set] = tpe.dealias match
          case Type.Union(left, right) => List.concat(recur(left), recur(right))
          case other                   => List(constant(other).as[set])

        '{List[set](${Term.varargs(recur(Type[set]))}*)}

      case _ =>
        constant(phantom)

  def reflect(value: Any)(using Quotes): Type = value.absolve match
    case string: String   => Type.Constant(string)
    case int: Int         => Type.Constant(int)
    case double: Double   => Type.Constant(double)
    case boolean: Boolean => Type.Constant(boolean)

    case list: List[?] =>
      val reflected: List[Type] = List.from(List.iterator(list).map(reflect))

      val tuple = List.invert(reflected).fold(Type[Zero]: Type): (tuple, next) =>
        Type.Applied(Type[*:], List(next, tuple))

      Type.Applied(Type[TypeList], List(tuple))
