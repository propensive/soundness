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
package cardinality

import scala.compiletime.*
import scala.compiletime.ops.double.*
import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

object internal:
  type Asym[value <: Double, truth <: Double, falsehood <: Double] <: Double =
    (value > 0.0) match
      case true  => truth
      case false => falsehood

  type Min4
    [ Value1Type <: Double, Value2Type <: Double, Value3Type <: Double, Value4Type <: Double ] =

    Min[Min[Value1Type, Value2Type], Min[Value3Type, Value4Type]]

  type Max4
    [ Value1Type <: Double, Value2Type <: Double, Value3Type <: Double, Value4Type <: Double ] =

    Max[Max[Value1Type, Value2Type], Max[Value3Type, Value4Type]]


  def apply[left <: Double: Lucid, right <: Double: Lucid](digits: Term of String)
  :   Macro[left ~ right] =

    digits.value.lay('{NumericRange(java.lang.Double.parseDouble($digits))}): string =>
      Type[left] match
        case Type.Constant(lowerBound: Double) =>
          Type[right] match
            case Type.Constant(upperBound: Double) =>
              val value = java.lang.Double.parseDouble(string)

              if value < lowerBound
              then halt
                ( 16, 4,
                  m"""
                    the value $string is less than the lower bound for this value,
                    ${Text(lowerBound)}
                  """ )

              if value > upperBound
              then halt
                ( 16, 3,
                  m"""
                    the value $string is greater than the upper bound for this value,
                    ${Text(upperBound)}
                  """ )

              '{Universal.cast[left ~ right](${Term(value)})}

            case _ =>
              halt(16, 2, m"the upper bound must be a Double singleton literal types")

        case _ =>
          halt(16, 1, m"the lower bound must be a Double singleton literal types")
