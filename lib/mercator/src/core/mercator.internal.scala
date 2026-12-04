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
package mercator

import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import murmuration.*
import prepositional.*
import vacuous.*

object internal:
  def point[typeConstructor[_]: Lucid](using Quotes): Term of Identity[typeConstructor] =
    val name = Type[typeConstructor].symbol.lay(Type[typeConstructor].show)(_.name)

    val companion: Symbol.Module =
      Type[typeConstructor].symbol.let(_.companion).let:
        case Symbol.Module(module) => module
        case _                     => Unset

      . or(halt(17, 4, m"the companion object $name has no candidate apply methods"))

    // An `apply` which takes one type and one value of it: as it is, by name, or repeated.
    def lifts(method: Symbol.Method): Boolean =
      (method.typeParameters, method.parameters) match
        case (parameter :: Nil, (argument :: Nil) :: Nil) => argument.info match
          case Type.Repeated(element) => element.symbol.lay(false)(_ == parameter)
          case Type.ByName(result)    => parameter.tpe <:< result
          case other                  => parameter.tpe <:< other

        case _ =>
          false

    companion.methods.filter { method => method.name == "apply".tt && lifts(method) } match
      case apply :: Nil =>
        ' {
            new Identity[typeConstructor]:
              def point[value](value: value): typeConstructor[value] =
                $ {
                    val function = Term.TypeApply(companion.ref.select(apply), List(Type[value]))
                    Term.Apply(function, List('value)).narrow[typeConstructor[value]]
                  }
          }

      case Nil =>
        halt(17, 4, m"the companion object $name has no candidate apply methods")

      case _ =>
        halt(17, 6, m"the companion object $name has more than one candidate apply method")

  def functor[functor[_]: Lucid](using Quotes): Term of Functor[functor] =
    val name = Type[functor].symbol.lay(Type[functor].show)(_.name)

    val identity = Term.instance[Identity[functor]].or:
      halt(17, 8, m"could not find Identity value for $name")

    Type[functor].methods.filter(_.name == "map".tt) match
      case mapMethod :: Nil =>
        ' {
            new Functor[functor]:
              def point[value](value: value): functor[value] = $identity.point(value)

              def apply[value, value2](value: functor[value])(lambda: value => value2)
              :   functor[value2] =

                // Build `(v, l) => v.map(l)` as a function whose parameters are terms of its
                // own, then apply it to `value`/`lambda` at the quote level. Quoting the `lambda`
                // parameter directly into the splice (`'lambda`) would reify it as a boxed `Expr`
                // hole that does not conform to its unboxed `value ->{any} value2` type under
                // capture checking.
                $ {
                    val v: (Text, Type) = "v".tt -> Type[functor[value]]
                    val l: (Text, Type) = "l".tt -> Type.untyped[value => value2]

                    val function = Term.lambda(v, l)(Type[functor[value2]]): (v, l) =>
                      Term.Apply(Term.TypeApply(v.select(mapMethod), List(Type[value2])), List(l))

                    function.narrow[(functor[value], value => value2) => functor[value2]]
                  }

                // The cast keeps the function from being applied where it is written, which
                // would put `lambda` back in the method's own body.
                . asInstanceOf[(functor[value], value => value2) => functor[value2]]
                . apply(value, lambda)
          }

      case Nil =>
        halt(17, 7, m"the type $name has no map methods")

      case _ =>
        halt(17, 2, m"the type $name has more than one possible map method")

  def monad[monad[_]: Lucid](using Quotes): Term of Monad[monad] =
    val name = Type[monad].symbol.lay(Type[monad].show)(_.name)

    val functor = Term.instance[Functor[monad]].or:
      halt(17, 5, m"could not find Functor value for $name")

    Type[monad].methods.filter(_.name == "flatMap".tt) match
      case flatMapMethod :: Nil =>
        ' {
            new Monad[monad]:
              def point[value](value: value): monad[value] = $functor.point(value)

              def apply[value, value2](value: monad[value])(lambda: value => value2)
              :   monad[value2] =

                $functor.map(value)(lambda)

              def bind[value, value2](value: monad[value])(lambda: value => monad[value2])
              :   monad[value2] =

                // As in `Functor.apply`: build `(v, l) => v.flatMap(l)` and apply it at the
                // quote level, so the capturing `lambda` never crosses a splice boundary as a
                // boxed `Expr` hole (which capture checking rejects).
                $ {
                    val v: (Text, Type) = "v".tt -> Type[monad[value]]
                    val l: (Text, Type) = "l".tt -> Type.untyped[value => monad[value2]]

                    val function = Term.lambda(v, l)(Type[monad[value2]]): (v, l) =>
                      Term.Apply(Term.TypeApply(v.select(flatMapMethod), List(Type[value2])), List(l))

                    function.narrow[(monad[value], value => monad[value2]) => monad[value2]]
                  }

                . asInstanceOf[(monad[value], value => monad[value2]) => monad[value2]]
                . apply(value, lambda)
          }

      case Nil =>
        halt(17, 1, m"the type $name has no flatMap methods")

      case _ =>
        halt(17, 3, m"the type $name has more than one possible flatMap method")
