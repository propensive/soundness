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
package quantitative

import scala.language.implicitConversions
import scala.quoted.*

import anticipation.*
import gossamer.*
import hypotenuse.*
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*
import murmuration.to

object internal extends protointernal:
  opaque type Quantity[units <: Measure] = Double
  opaque type MetricUnit[units <: Measure] <: Quantity[units] = Double
  opaque type Temperature = Double

  extension (temperature: Temperature)
    def kelvin: Double = temperature

    def celsius: Double = temperature - 273.15
    def fahrenheit: Double = celsius*9/5 + 32
    def rankine: Double = temperature*9/5

  object Temperature extends Temperature2:
    trait Scale:
      def suffix: Text
      def reading(value: Temperature): Double
      def unapply(value: Temperature): Some[Double] = Some(reading(value))

    def apply(value: Double): Temperature = value

    // By the bits of its kelvins, as a `Quantity` is compared.
    given discernible: Temperature is Discernible = summon[Double is Discernible]

    given showable: (scale: Temperature.Scale, decimalizer: Decimalizer)
    =>  Temperature is Showable =

      temperature => t"${scale.reading(temperature)} ${scale.suffix}"

    given zeroic: Temperature is Zeroic:
      inline def zero: Temperature = Temperature(0)

    given addable: Temperature is Addable by Quantity[Kelvins[1]] to Temperature =
      Addable(_ + _.value)

    given addable2: Temperature is Addable by Quantity[Rankines[1]] to Temperature =
      Addable(_ + _.value*5/9)

    given subtractable: Temperature is Subtractable by Quantity[Kelvins[1]] to Temperature =
      Subtractable(_ - _.value)

    given subtractable2: Temperature is Subtractable by Quantity[Rankines[1]] to Temperature =
      Subtractable(_ - _.value*5/9)

    given subtractable3: Temperature is Subtractable by Temperature to Quantity[Kelvins[1]] =
      Subtractable: (left, right) => Quantity(left.kelvin - right.kelvin)

  extension [units <: Measure](quantity: Quantity[units])
    def underlying: Double = quantity

    inline def value: Double = quantity
    inline def amount[name <: Label]: Text = ${quantitative.internal.amount[units]}

  object MetricUnit:
    inline given underlying: [units <: Measure] => Underlying[MetricUnit[units], Double] = !!

    def apply[units <: Measure](value: Double): MetricUnit[units] = value

    @targetName("makeDerivedUnit")
    def apply[units <: Measure](value: Quantity[units]): MetricUnit[units] = value

  object Quantity extends quantitative.internal2.Protoquantity:
    inline given underlying: [units <: Measure] => Underlying[Quantity[units], Double] = !!

    // By the bits of the `Double`, as every `Double` is compared: so `0.0` and `-0.0` are two
    // quantities, and a `NaN` is equal to itself.
    given discernible: [units <: Measure] => (Quantity[units] is Discernible) =
      summon[Double is Discernible]

    inline def unitsMap[units <: Measure]: Ledger[Text, Int] =
      ${quantitative.internal.collectUnits[units]}

    inline def units[units <: Measure]: Text = expressUnits(unitsMap[units])

    // The name of the physical quantity some units measure — `distance`, `velocity` — or
    // `Unset` for a combination of dimensions that has none.
    inline def dimension[units <: Measure]: Optional[Text] =
      ${quantitative.internal.describeOptional[units]}

    // Concrete inline-friendly operator instances. These are summoned via
    // `transparent inline given`s below so the static type at the use site
    // is the concrete class (with its `inline def op`), enabling
    // end-to-end inline expansion to primitive `Dadd`/`Dsub`/`Dmul`/`Ddiv`
    // bytecode.
    final class QuantityAddOp[u <: Measure, v <: Measure, r <: Measure] extends AddOp:
      type Self = Quantity[u]
      type Operand = Quantity[v]
      type Result = Quantity[r]

      inline def op(left: Quantity[u], right: Quantity[v]): Quantity[r] =
        ${quantitative.internal.addQuantity[u, v, r]('left, 'right)}

    final class QuantitySubOp[u <: Measure, v <: Measure, r <: Measure] extends SubOp:
      type Self = Quantity[u]
      type Operand = Quantity[v]
      type Result = Quantity[r]

      inline def op(left: Quantity[u], right: Quantity[v]): Quantity[r] =
        ${quantitative.internal.subQuantity[u, v, r]('left, 'right)}

    final class QuantityMulOp[u <: Measure, v <: Measure, r <: Measure] extends MulOp:
      type Self = Quantity[u]
      type Operand = Quantity[v]
      type Result = Quantity[r]

      inline def op(left: Quantity[u], right: Quantity[v]): Quantity[r] =
        ${quantitative.internal.mulQuantity[u, v, r]('left, 'right)}

    final class QuantityMulOpDouble[u <: Measure, v <: Measure] extends MulOp:
      type Self = Quantity[u]
      type Operand = Quantity[v]
      type Result = Double

      inline def op(left: Quantity[u], right: Quantity[v]): Double =
        ${quantitative.internal.mulQuantityDouble[u, v]('left, 'right)}

    final class QuantityDivOp[u <: Measure, v <: Measure, r <: Measure] extends DivOp:
      type Self = Quantity[u]
      type Operand = Quantity[v]
      type Result = Quantity[r]

      inline def op(left: Quantity[u], right: Quantity[v]): Quantity[r] =
        ${quantitative.internal.divQuantity[u, v, r]('left, 'right)}

    final class QuantityDivOpDouble[u <: Measure, v <: Measure] extends DivOp:
      type Self = Quantity[u]
      type Operand = Quantity[v]
      type Result = Double

      inline def op(left: Quantity[u], right: Quantity[v]): Double =
        ${quantitative.internal.divQuantityDouble[u, v]('left, 'right)}


    transparent inline given quantityAddOp
    :   [ u <: Measure, v <: Measure ] => Quantity[u] is AddOp by Quantity[v] =

      ${quantitative.internal.makeAddOp[u, v]}

    transparent inline given quantitySubOp
    :   [ u <: Measure, v <: Measure ] => Quantity[u] is SubOp by Quantity[v] =

      ${quantitative.internal.makeSubOp[u, v]}

    transparent inline given quantityMulOp
    :   [ u <: Measure, v <: Measure ] => Quantity[u] is MulOp by Quantity[v] =

      ${quantitative.internal.makeMulOp[u, v]}

    transparent inline given quantityDivOp
    :   [ u <: Measure, v <: Measure ] => Quantity[u] is DivOp by Quantity[v] =

      ${quantitative.internal.makeDivOp[u, v]}


    given zeroic: [units <: Measure] => Quantity[units] is Zeroic:
      inline def zero: Quantity[units] = Quantity(0.0)

    given numeric: [units <: Measure] => Numeric[Quantity[units]] = summon[Numeric[Double]]

    given genericDuration: [units <: Measure: Normalizable to Seconds[1]]
    =>  Quantity[units] is Abstractable across Durations to Long =

      quantity => (quantity.normalize*1_000_000_000.0).toLong

    given specificDuration: [units <: Measure: Normalizable to Seconds[1]]
    =>  Quantity[units] is Instantiable across Durations from Long =

      long => Quantity[units](long*units.ratio()/1_000_000_000.0)

    transparent inline given addable
    :   [ left      <: Measure,
          quantity  <: Quantity[left],
          right     <: Measure,
          quantity2 <: Quantity[right] ]
    =>  quantity is Addable by quantity2 =

      ${quantitative.internal.addTypeclass[left, quantity, right, quantity2]}

    inline given checkable
    :   [ left      <: Measure,
          quantity  <: Quantity[left],
          right     <: Measure,
          quantity2 <: Quantity[right] ]
    =>  quantity is Checkable against quantity2 =

      ${quantitative.internal.checkable[left, quantity, right, quantity2]}

    transparent inline given subtractable
    :   [ left      <: Measure,
          quantity  <: Quantity[left],
          right     <: Measure,
          quantity2 <: Quantity[right] ]
    =>  quantity is Subtractable by quantity2 =

      ${quantitative.internal.subTypeclass[left, quantity, right, quantity2]}

    transparent inline given multiplicable
    :   [ left         <: Measure,
          multiplicand <: Quantity[left],
          right        <: Measure,
          multiplier   <: Quantity[right] ]
    =>  multiplicand is Multiplicable by multiplier =

      ${quantitative.internal.mulTypeclass[left, multiplicand, right, multiplier]}

    given negatable: [left <: Measure, operand <: Quantity[left]] => operand is Negatable:
      type Self = operand
      type Result = Quantity[left]

      inline def negate(operand: Self): Quantity[left] = -operand

    given multiplicable2: [left <: Measure, multiplicand <: Quantity[left]]
    =>  multiplicand is Multiplicable:

      type Self = multiplicand
      type Operand = Double
      type Result = Quantity[left]

      inline def multiply(left: multiplicand, right: Double): Quantity[left] = left*right

    given multiplicable3: [right <: Measure, multiplier <: Quantity[right]]
    =>  Double is Multiplicable:

      type Self = Double
      type Operand = multiplier
      type Result = Quantity[right]

      inline def multiply(left: Double, right: multiplier): Quantity[right] = left*right

    given multiplicable4: [right <: Measure, multiplier <: Quantity[right]] => Int is Multiplicable:
      type Self = Int
      type Operand = multiplier
      type Result = Quantity[right]

      inline def multiply(left: Int, right: multiplier): Quantity[right] = left*right

    given multiplicable5: [left <: Measure, multiplicand <: Quantity[left]]
    =>  multiplicand is Multiplicable:

      type Self = multiplicand
      type Operand = Int
      type Result = Quantity[left]

      inline def multiply(left: multiplicand, right: Int): Quantity[left] = left*right

    transparent inline given divisible
    :   [ left     <: Measure,
          dividend <: Quantity[left],
          right    <: Measure,
          divisor  <: Quantity[right] ]
    =>  dividend is Divisible by divisor =

      ${quantitative.internal.divTypeclass[left, dividend, right, divisor]}

    transparent inline given divisible2: [right <: Measure, divisor <: Quantity[right]]
    =>  Double is Divisible by divisor =

      ${quantitative.internal.divTypeclass2[right, divisor]}

    transparent inline given divisible3: [right <: Measure, divisor <: Quantity[right]]
    =>  Int is Divisible by divisor =

      ${quantitative.internal.divTypeclass3[right, divisor]}

    given divisibleDouble: [left <: Measure, dividend <: Quantity[left]] => dividend is Divisible:
      type Self = dividend
      type Result = Quantity[left]
      type Operand = Double

      inline def divide(left: dividend, right: Double): Quantity[left] = left/right

    given divisibleInt: [left <: Measure, dividend <: Quantity[left]] => dividend is Divisible:
      type Self = dividend
      type Result = Quantity[left]
      type Operand = Int

      inline def divide(left: dividend, right: Int): Quantity[left] = left/right.toDouble

    transparent inline given squareRoot: [value <: Measure] =>  Quantity[value] is Rootable[2] =
      ${quantitative.internal.sqrtTypeclass[value]}

    transparent inline given cubeRoot: [value <: Measure] =>  Quantity[value] is Rootable[3] =
      ${quantitative.internal.cbrtTypeclass[value]}

    inline def apply[units <: Measure](value: Double): Quantity[units] = value

    given commensurable: [units <: Measure, units2 <: Measure] => Quantity[units] is Commensurable:
      type Contrast = Quantity[units2]


      inline def compare
        ( inline left:        Quantity[units],
          inline right:       Quantity[units2],
          inline strict:      Boolean,
          inline greaterThan: Boolean )
      :   Boolean =

        ${quantitative.internal.greaterThan[units, units2]('left, 'right, 'strict, 'greaterThan)}

    class ShowableQuantity[units <: Measure](fn: Quantity[units] => Text)(using Decimalizer)
    extends Showable:
      type Self = Quantity[units]
      def text(value: Quantity[units]): Text = fn(value)

    class InspectableQuantity[units <: Measure](fn: Quantity[units] => Text)(using Decimalizer)
    extends Inspectable:
      type Self = Quantity[units]
      def text(value: Quantity[units]): Text = fn(value)

    inline given showable: [units <: Measure] => Decimalizer => Quantity[units] is Showable =
      ShowableQuantity[units](_.express)

    inline given inspectable: [units <: Measure] => Decimalizer => Quantity[units] is Inspectable =
      InspectableQuantity[units](_.express)

    def expressUnits(units: Ledger[Text, Int]): Text =
      units.to[List].map: (unit, power) =>
        if power == 1 then unit else
          val exponent: Text =
            power.show.tr:
              case '0' => '⁰'
              case '1' => '¹'
              case '2' => '²'
              case '3' => '³'
              case '4' => '⁴'
              case '5' => '⁵'
              case '6' => '⁶'
              case '7' => '⁷'
              case '8' => '⁸'
              case '9' => '⁹'
              case '-' => '¯'
              case _   => ' '

          t"$unit$exponent"

      . join(t"·")
