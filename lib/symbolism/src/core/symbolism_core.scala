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
package symbolism

import scala.annotation.*

import prepositional.*

extension [value: Rootable[2] as rootable](value: value)
  inline def sqrt: rootable.Result = rootable.root(value)

extension [value: Rootable[3] as rootable](value: value)
  inline def cbrt: rootable.Result = rootable.root(value)

extension [self](operand: self)
  @targetName("negate")
  inline def `unary_-`(using negatable: self is Negatable): negatable.Result =
    negatable.negate(operand)

extension [augend](left: augend)
  inline infix def + [addend](right: addend)(using addable: (augend is Addable by addend)^)
  :   addable.Result =

    scala.compiletime.summonFrom:
      case op: (`augend` is AddOp by `addend`) =>
        Universal.cast[addable.Result]
          ( op.op(Universal.cast[op.Self](left), Universal.cast[op.Operand](right)) )

      case _ =>
        addable.add(left, right)


extension [minuend](left: minuend)
  inline infix def - [subtrahend](right: subtrahend)
    ( using subtractable: minuend is Subtractable by subtrahend )
  :   subtractable.Result =

    scala.compiletime.summonFrom:
      case op: (`minuend` is SubOp by `subtrahend`) =>
        Universal.cast[subtractable.Result]
          ( op.op(Universal.cast[op.Self](left), Universal.cast[op.Operand](right)) )

      case _ =>
        subtractable.subtract(left, right)


extension [dividend](left: dividend)
  @targetName("divide")
  inline infix def / [divisor](right: divisor)(using divisible: dividend is Divisible by divisor)
  :   divisible.Result =

    scala.compiletime.summonFrom:
      case op: (`dividend` is DivOp by `divisor`) =>
        Universal.cast[divisible.Result]
          ( op.op(Universal.cast[op.Self](left), Universal.cast[op.Operand](right)) )

      case _ =>
        divisible.divide(left, right)


extension [multiplicand](left: multiplicand)
  @targetName("multiply")
  inline infix def * [multiplier](right: multiplier)
    ( using multiplicable: multiplicand is Multiplicable by multiplier )
  :   multiplicable.Result =

    scala.compiletime.summonFrom:
      case op: (`multiplicand` is MulOp by `multiplier`) =>
        Universal.cast[multiplicable.Result]
          ( op.op(Universal.cast[op.Self](left), Universal.cast[op.Operand](right)) )

      case _ =>
        multiplicable.multiply(left, right)

object `/:`:
  def unapply[entity: Quotient](value: entity): Option[(entity.Numerator, entity.Denominator)] =
    entity.decompose(value)

inline def zero[value: Zeroic]: value = value.zero
