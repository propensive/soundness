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
package abacist

import scala.collection.immutable.*
import scala.collection.immutable.Seq
import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import gossamer.*
import hieroglyph.*
import prepositional.*
import quantitative.*
import rudiments.*
import symbolism.*
import vacuous.*

object internal:
  import quantitative.internal.*

  // Encodes the (reversed, smallest-first) unit values against the (reversed, smallest-first)
  // multipliers into the packed `Long` representation.
  private def encode(multipliers: List[Multiplier], values: List[Term of Int]): Macro[Long] =
    def recur(multipliers: List[Multiplier], values: List[Term of Int], term: Term of Long)
    :   Term of Long =

      values match
        case Nil => term

        case unitValue :: valuesTail =>
          multipliers match
            case Multiplier(unitPower, subdivision, max) :: tail =>
              unitValue.value.absolve match
                case Unset =>
                  recur(tail, valuesTail, '{$term + ($unitValue.toLong*${Term(subdivision)})})

                case unitValue: Int =>
                  if unitValue < 0
                  then halt:
                    m"the value for the ${unitPower.ref.name} unit ($unitValue) cannot be negative"
                  else if unitValue >= max
                  then halt:
                    m"""
                      the value for the ${unitPower.ref.name} unit $unitValue must be less than $max
                    """

                  recur
                    ( tail,
                      valuesTail,
                      '{$term + (${Term(unitValue.toLong)}*${Term(subdivision)})} )

            case Nil => halt:
              m"""
                ${values.length} unit values were provided, but this Quanta has fewer units
              """

    recur(multipliers, values, '{0L})

  private def inputsOf(values: Term of Variadic[Int])(using Quotes): List[Term of Int] =
    values.absolve match
      case Term.Variadic(values) =>
        values.fold[List[Term of Int]](Nil): (reversed, value) => value :: reversed

  // Construction (`Quanta(...)`): `base` and `form` come from the expected type, so the cascade
  // is built directly from them rather than by decomposing an opaque `Quanta` type (whose parent
  // would dealias to `Long` within this scope).
  // Returns just the encoded `Long`; the caller casts it to `Quanta[base] { type Form = form }` in
  // an inline body. Producing the refined `Quanta` type *inside* the splice makes capture checking
  // box the `Form` tuple with a fresh capture set, which then fails to unify with the
  // (independently boxed) expected type; casting in the inline body keeps the refined type out of
  // the macro and clean.
  def assembleParts[base <: AnyUnit: Lucid, form <: Divisions: Lucid](values: Term of Variadic[Int])
  :   Macro[Long] =

    // A bare single-unit `Quanta` (no `Form` in the expected type) leaves `form` unconstrained,
    // so it is inferred as `Nothing`, `Any`, or its bound `Divisions`; either way the form is
    // empty. (An `=:=` check is needed because the `'[Any]` quote pattern would match every type.)
    val form: Type = Type[form]
    val empty: List[Type] = List(Type[Nothing], Type[Any], Type[Divisions])
    val formUnits = if empty.exists(_ =:= form) then Nil else elements(form)

    val multipliers = multipliersOf(Type[base] :: formUnits)

    encode(multipliers.reverse, inputsOf(values))


  def describeQuanta[quanta: Lucid](count: Term of quanta): Macro[Ledger[Text, Long]] =
    def recur(slices: List[Multiplier], term: Term of Ledger[Text, Long])
    :   Term of Ledger[Text, Long] =

      slices match
        case Nil => term

        case (slice@Multiplier(unitPower, subdivision, max)) :: tail =>
          val power: Text = if unitPower.power == 1 then t"" else
            t"${unitPower.power}".tr(_.superscript.or(' '))

          val value = '{((Universal.cast[Long]($count)/${Term(subdivision)})%(${Term(max)}))}

          recur
            ( tail,
              ' {
                  // one entry for each unit of the few a count is made of
                  import proscenium.dysasymptotics.linearEdit

                  ( $term.define
                      ( ${unitPower.ref.designation}+Universal.cast[Text](${Term(power)}),
                        $value ) )
                } )

    recur(multipliers[quanta], '{Ledger()})


  def multiplyQuanta[quanta: Lucid]
    ( count: Term of quanta, multiplier: Term of Double, division: Boolean )
  :   Macro[Any] =

    val long = '{Universal.cast[Long]($count)}

    if division then '{Quanta.fromLong[quanta](Math.round($long/$multiplier))}
    else '{Quanta.fromLong[quanta](Math.round($long*$multiplier))}


  def toQuantity[quanta: Lucid](count: Term of quanta): Macro[Any] =
    val lastUnit = multipliers[quanta].last
    val quantityUnit = lastUnit.unitPower.ref.dimensionRef.principal
    val ratioTerm = ratio(lastUnit.unitPower.ref, quantityUnit, lastUnit.unitPower.power)

    quantityUnit.power(1).absolve match
      case '[type quantity <: Measure; quantity] =>
        '{Quantity[quantity](Universal.cast[Long]($count)*$ratioTerm)}


  def fromQuantity[quantity <: Measure: Lucid, result: Lucid]
    ( quantity: Term of Quantity[quantity] )
  :   Macro[result] =

    val lastUnit = multipliers[result].last.unitPower
    val quantityUnit = readUnitPower(Type[quantity].dealias)
    val ratioTerm = ratio(quantityUnit.ref, lastUnit.ref, lastUnit.power)

    '{Universal.cast[result](Math.round($quantity.value*$ratioTerm))}


  def get[quanta: Lucid, unit <: Units[1, ? <: Dimension]: Lucid](value: Term of quanta)
  :   Macro[Int] =

    val lookupUnit = readUnitPower(Type[unit])

    val multiplier: Multiplier = multipliers[quanta].seek(_.unitPower == lookupUnit).or:
      halt(54, 1, m"the Quanta does not include this unit")

    val subdivision = Term(multiplier.subdivision)
    val max = Term(multiplier.max)

    '{((Universal.cast[Long]($value)/$subdivision)%$max).toInt}


  def collapse[quanta: Lucid](count: Term of quanta, length: Term of Int): Macro[Any] =
    val drop = length.value.or(halt(m"the number of units to collapse is not a literal"))
    val (parent, formElements) = decompose(Type[quanta])

    if drop < 0 || drop > formElements.length then halt:
      m"""
        cannot collapse $drop units; this Quanta has ${formElements.length} divisions above its base
        unit
      """

    def tupleType(elements: List[Type]): Type =
      elements.foldRight[Type](Type[EmptyTuple]): (head, tail) => Type.Applied(Type[*:], head, tail)

    val remaining = formElements.dropRight(drop)

    val resultType =
      if remaining.isEmpty then parent else Type.Refinement(parent, "Form".tt, tupleType(remaining))

    resultType.absolve match
      case '[result] => '{Quanta.fromLong[result](Universal.cast[Long]($count))}

  private case class Multiplier(unitPower: UnitPower, subdivision: Int, max: Int)

  private def elements(tpe: Type)(using Quotes): List[Type] =
    tpe.dealias match
      case '[EmptyTuple]   => Nil
      case '[head *: tail] => Type[head] :: elements(Type[tail])
      case _               => List(tpe)

  private def decompose(tpe: Type)(using Quotes): (Type, List[Type]) =
    tpe.dealias match
      case Type.Refinement(parent, name, form) if name == "Form".tt =>
        (parent, elements(form))

      // An unreduced `prepositional.in[Quanta[base], form]` applied alias (the `Quanta` opaque
      // can dealias to `Long` here, so the refinement is not always recovered).
      case Type.Applied(_, parent, form) =>
        (parent, elements(form))

      case other =>
        (other, Nil)

  // Computes the `Multiplier`s from the units in smallest-to-largest (base-first) order.
  private def multipliersOf(units: List[Type])(using Quotes): List[Multiplier] =
    val cascade: List[UnitPower] = units.map(readUnitPower(_))
    val dimension = cascade.head.ref.dimensionRef

    cascade.tail.each: unitPower =>
      if unitPower.ref.dimensionRef != dimension then halt:
        m"""
          the Quanta type incorrectly mixes units of ${unitPower.ref.dimensionRef.name} and
          ${dimension.name}
        """

    def constant(ratio: Term of Double): Double =
      ratio.value.or(halt(m"the ratio between two units of this Quanta is not a constant"))

    def recur(todo: List[UnitPower], units: List[Multiplier] = Nil): List[Multiplier] = todo match
      case Nil => units

      case head :: tail =>
        val value = constant(ratio(head.ref, cascade.head.ref, head.power))

        val value2 =
          (if tail.isEmpty then Unset else tail.head)
          . let(_.ref).let: ref => constant(ratio(ref, head.ref, head.power)) + 0.5

        recur
          ( tail,
            Multiplier(head, (value + 0.5).toInt, value2.let(_.toInt).or(Int.MaxValue)) :: units )

    recur(cascade)

  private def multipliers[quanta: Lucid](using Quotes): List[Multiplier] =
    val (parent, formElements) = decompose(Type[quanta])

    // Match the application directly without dealiasing: the `Quanta` opaque type can dealias
    // to `Long` in this scope, which would discard the base unit.
    val base = parent match
      case Type.Applied(_, base) => base
      case _                     => halt(m"this is not a valid Quanta type")

    multipliersOf(base :: formElements)
