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
package legerdemain

import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.fold
import spectacular.*
import symbolism.*
import vacuous.*

object internal:
  def query(values: Term of Seq[(Label, Any)])(using Quotes): Term of Query =
    def recur(terms: List[Term of (Label, Any)], done: List[Term of List[(Text, Text)]] = Nil)
    :   Term of Query =

      terms match
        case
          ' {
              type keyType <: Label
              ($key: keyType, $value: valueType)
            } ::
            tail =>
          val name: Text = key.term.value.or(halt(m"the parameter name is not a literal"))

          Term.summon[keyType is Parametric to (? >: valueType)].or:
            val parametric = Term.summon[keyType is Parametric].or:
              halt(87, 4, m"could not find a contextual Parametric value for $name")

            parametric.absolve match
              case '{$parametric: (Parametric { type Result = resultType })} =>
                halt
                  ( 87, 1,
                    m"""
                      the parameter $name takes values of ${Type[resultType].quoted.show} but the
                      provided value had type ${Type[valueType].quoted.show}
                    """ )

          val encodable = Term.summon[valueType is Encodable in Query].or:
            halt
              ( 87, 3,
                m"""
                  there is no contextual ${Type[Encodable in Query].quoted.show} instance for values of
                  ${Type[valueType].quoted.show}
                """ )

          val parameters =
            ' {
                given valueType is Encodable in Query = $encodable
                $value.encode.prefix($key.tt).values
              }

          recur(tail, parameters :: done)

        case _ =>
          // `done` accumulates by prepending, so folding it left-to-right and concatenating
          // each group in front of the accumulator restores the parameters' source order.
          val combined: Term of List[(Text, Text)] =
            done.fold('{List.empty[(Text, Text)]}): (accumulator, group) => '{$group + $accumulator}

          '{Query($combined)}

    values.absolve match
      case Term.Varargs(terms) => recur(terms)
