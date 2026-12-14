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
import symbolism.*
import vacuous.*

object internal:
  private def untuple(tuple: Type)(using Quotes): List[Type] = tuple match
    case '[type tail <: Tuple; head *: tail] => Type[head] :: untuple(Type[tail])
    case _                                   => Nil

  def reifyAs[result: Lucid](phantom: Type): Macro[result] =
    reify(phantom).narrow[result]

  // The common type of `types`, or `Any` where they differ.
  private def common(types: List[Type])(using Quotes): Type =
    val found = types.fold(Type[Nothing]: Type): (found: Type, next: Type) =>
      if found =:= Type[Nothing] || found =:= next then next else Type[Any]

    if found =:= Type[Nothing] then Type[Any] else found

  // The key and value types of each entry of a `TypeMap`, as they reify.
  private def entries(map: Type)(using Quotes): List[(Type, Type)] = untuple(map).map: pair =>
    pair.absolve match
      case '[(key, value)] => (reification(Type[key]), reification(Type[value]))

  // The static type of what `phantom` reifies to: a constant widens to its primitive type, and
  // a list or a map takes the common type of its elements.
  private def reification(phantom: Type)(using Quotes): Type = phantom match
    case '[type list <: Tuple; TypeList[list]] =>
      Type.Applied(Type[List], common(untuple(Type[list]).map(reification)))

    case '[type map <: Tuple; TypeMap[map]] =>
      val types = entries(Type[map])
      Type.Applied(Type[Map], common(types.map(_(0))), common(types.map(_(1))))

    case '[type set; TypeSet[set]] =>
      Type.Applied(Type[List], Type[set])

    case _ =>
      phantom.widen

  def reify(phantom: Type): Macro[Any] = reification(phantom).absolve match
    case '[result] => '{Universal.cast[result](${reifyUntyped(phantom)})}

  private def reifyUntyped(phantom: Type): Macro[Any] =
    def constant(tpe: Type): Term of (? <: Any) = tpe.absolve match
      case Type.Constant(boolean: Boolean) => Term(boolean)
      case Type.Constant(int: Int)         => Term(int)
      case Type.Constant(double: Double)   => Term(double)
      case Type.Constant(string: String)   => Term(string)

    phantom match
      case '[type list <: Tuple; TypeList[list]] =>
        Term.list[Any](untuple(Type[list]).map(reifyUntyped))

      case '[type map <: Tuple; TypeMap[map]] =>
        // The keys are compared by the instance of their common type, so the entries are typed.
        val types = entries(Type[map])

        (common(types.map(_(0))), common(types.map(_(1)))).absolve match
          case ('[key], '[value]) =>
            def pair(tpe: Type): Term of (key, value) = tpe.absolve match
              case '[(key0, value0)] =>
                '{  ( Universal.cast[key](${reifyUntyped(Type[key0])}),
                      Universal.cast[value](${reifyUntyped(Type[value0])}) )  }

            val entries = Term.list(untuple(Type[map]).map(pair))
            val discernible: Term of (key is Discernible) =
              Term.summon[key is Discernible].absolve match
                case term: Term => term.narrow[key is Discernible]

                case _ =>
                  scala.quoted.quotes.reflect.report.errorAndAbort
                    ( "typonym: the keys of the map have no common type with a Discernible "
                      + "instance" )

            '{Map.from(List.iterator($entries))(using $discernible)}

      case '[type set; TypeSet[set]] =>
        def recur(tpe: Type): List[Term of set] = tpe.dealias match
          case Type.Union(left, right) => recur(left) + recur(right)
          case other                   => List(constant(other).narrow[set])

        '{List[set](${Term.variadic(recur(Type[set]))}*)}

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
        Type.Applied(Type[*:], next, tuple)

      Type.Applied(Type[TypeList], tuple)
