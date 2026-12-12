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
package serpentine

import scala.quoted.Quotes

import anticipation.*
import denominative.*
import gigantism.*
import murmuration.*
import prepositional.*
import vacuous.*

object internal:
  // The platform-aware `p"…"` literal macro (which decodes POSIX/Windows paths) lives in galilei
  // with the OS platform types; the generic compile-time path helpers below stay here.

  // The plane of a path's type, where it is known: not left abstract.
  private def plane(path: Type)(using Quotes): Optional[Type] = path match
    case '[Path { type Plane = plane }] =>
      Type[plane].symbol.let:
        case Symbol.Abstract(_) => Unset
        case _                  => Type[plane]

    case _ =>
      Unset

  private def limit(path: Type)(using Quotes): Optional[Symbol] = path match
    case '[Path { type Limit = limit }] =>
      if Type[limit].singleton then Type[limit].symbol else Unset

    case _ =>
      Unset

  private def topic(path: Type)(using Quotes): Optional[Either[List[String], List[String]]] =
    def decompose(tuple: Type, done: List[String] = Nil)
    :   Optional[Either[List[String], List[String]]] =

      tuple match
        case '[type head; type tail <: Tuple; head *: tail] =>
          Type[head].absolve match
            case Type.Constant(element: String) => decompose(Type[tail], element :: done)

        case '[EmptyTuple] =>
          Right(done.reverse)

        case _ =>
          if done.nil then Unset else Left(done.reverse)

    path match
      case '[type topic <: Tuple; Path { type Topic = topic }] => decompose(Type[topic])
      case _                                                   => Unset

  private def sameRoot(left: Type, right: Type)(using Quotes): Optional[Boolean] =
    val leftPlane = plane(left).let(_.symbol)

    // Whether the plane both paths are on says it has one root, so that they share it.
    def uniqueRoot: Boolean =
      val member = leftPlane.let(_.typeMember("UniqueRoot".tt)).let:
        case Symbol.Alias(member) => member.tpe.dealias
        case _                    => Unset

      member.lay(false):
        case Type.Constant(boolean: Boolean) => boolean
        case _                               => false

    limit(left).present && limit(left) == limit(right) ||
      leftPlane == plane(right).let(_.symbol) && uniqueRoot

  def toward[subject <: Path: Lucid, target <: Path: Lucid]
    ( subject: Term of subject, target: Term of target )
  :   Macro[Relative] =

    conjunction[target, subject](target, subject).absolve match
      case '{type base <: Path; $base: base} =>
        plane(Type[target]).or(Type[Any]).absolve match
          case '[plane] =>
            topic(Type[subject]).let:
              case Right(subjectDescent) =>
                topic(Type[base]).let:
                  case Right(baseDescent) =>
                    // A path is a few names deep, and each descent is counted once where
                    // the relation is expanded.
                    import dysasymptotics.linearSize
                    val ascent: Int = subjectDescent.size - baseDescent.size

                    Type.Constant(ascent).absolve match
                      case '[type limit <: Int; limit] =>
                        topic(Type[target]).let:
                          case Right(targetDescent) =>
                            val descent =
                              without(targetDescent.reverse, baseDescent.size).reverse

                            tuple(descent).absolve match
                              case '[type tuple <: Tuple; tuple] =>
                                val varargs = elements(descent)
                                '{Relative[plane, tuple, limit](${Term(ascent)}, $varargs*)}

                          case Left(_) => Unset

                  case Left(_) => Unset

              case Left(_) => Unset

            . or:
                val depth = '{$target.depth - $base.depth}
                val ascent = '{$subject.depth - $base.depth}
                '{Relative[plane, Tuple, Nat]($ascent, $target.descent.take($depth)*)}

  def conjunction[left <: Path: Lucid, right <: Path: Lucid]
    ( left: Term of left, right: Term of right )
  :   Macro[Path] =

    if !sameRoot(Type[left], Type[right]).or(false) then '{$left.calculate($right)} else
      topic(Type[left]) match
        case Right(leftDescent) =>
          topic(Type[right]) match
            case Right(rightDescent) =>
              val left2 = Universal.cast[List[String]](leftDescent)
              val right2 = Universal.cast[List[String]](rightDescent)

              calculate(left2, right2).absolve match
                case '[type tuple <: Tuple; tuple] =>
                  '{Universal.cast[Path of tuple]($left.calculate($right))}

            case _ =>
              '{$left.calculate($right)}

        case _ =>
          '{$left.calculate($right)}

  // The elements of a path, as the repeated argument of a `Relative`.
  private def elements(descent: List[String]): Macro[scala.Seq[Text]] =
    Term.variadic(descent.map { element => Term(element.tt): Term of Text })

  private def tuple(elements: List[String])(using Quotes): Type =
    elements.fold(Type[EmptyTuple]: Type): (tuple, string) =>
      Type.Applied(Type[*:], Type.Constant(string), tuple)

  // A list without the first `count` of its elements: all of it, if `count` is not positive.
  private def without(list: List[String], count: Int): List[String] = list match
    case _ :: tail if count > 0 => without(tail, count - 1)
    case _                      => list

  private def calculate(left: List[String], right: List[String])(using Quotes): Type =
    // A path is a few names deep, and each side is counted once.
    import dysasymptotics.linearSize
    val difference = left.size - right.size
    val left0 = without(left, difference)
    val right0 = without(right, -difference)

    def recur(left: List[String], right: List[String], size: Int, count: Int): List[String] =
      (left, right) match
        case (leftHead :: leftTail, rightHead :: rightTail) =>
          recur(leftTail, rightTail, size + 1, if leftHead == rightHead then count + 1 else 0)

        case _ =>
          without(left0, size - count)

    tuple(recur(left0, right0, 0, 0).reverse)
