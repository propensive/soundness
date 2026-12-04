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

// Deliberate stdlib opt-out: macro-internal unit algebra.
import scala.collection.immutable.{List, Map, Nil, ::}
import scala.compiletime.*
import scala.quoted.Quotes
import scala.{caps, compiletime, math}

import anticipation.*
import fulminate.*
import gigantism.*
import hypotenuse.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*

// `caps.Pure`: a stateless namespace of macro-support value classes; without the marker, the
// nested classes' references to sibling members capture `protointernal.this`, which their pure
// self types reject under capture checking.
trait protointernal extends caps.Pure:
  case class UnitPower(ref: UnitRef, power: Int)

  trait Temperature2:
    inline given orderable: Temperature is Commensurable:
      type Contrast = Temperature


      inline def compare
        ( inline left:    Temperature,
          inline right:   Temperature,
          inline strict:  Boolean,
          inline greater: Boolean )
      :   Boolean =

        !strict && left.kelvin == right.kelvin || (left.kelvin < right.kelvin) ^ greater

  // A type as its structure is matched on: with its aliases followed, and without the
  // annotations which capture checking leaves on a type it has inferred (and on the branches of
  // its intersections), which the structural matches below do not expect.
  private def strip(tpe: Type)(using Quotes): Type = tpe.dealias match
    case Type.Annotated(underlying) => strip(underlying)
    case other                      => other

  private object UnitsMap:
    def apply(measure: Type)(using Quotes): UnitsMap =
      def recur(tpe: Type): Map[DimensionRef, UnitPower] = strip(tpe) match
        case Type.Intersection(left, right) => recur(left) ++ recur(right)

        case Type.Applied(_, proscenium.List(_)) =>
          val unitPower = readUnitPower(tpe)
          Map(unitPower.ref.dimensionRef -> unitPower)

        case other =>
          Map()

      new UnitsMap(recur(measure))

  case class Dimensionality(map: Map[DimensionRef, Int]):
    def quantityName(using Quotes): Option[String] =
      val units = map.to(List).foldLeft(Type[Units[?, ?]]: Type): (current, entry) =>
        Type.Intersection(current, entry(0).power(entry(1)))

      units.absolve match
        case '[type units <: Units[?, ?]; units] =>
          Term.instance[Amount[units, ?]].option.map: amount =>
            amount.tpe.widen.absolve match
              case '[Amount[?, name]] => Type[name].absolve match
                case Type.Constant(name: String) => name

  def readUnitPower(tpe: Type)(using Quotes): UnitPower = strip(tpe).absolve match
    case Type.Applied(unit, proscenium.List(constant)) => strip(constant).absolve match
      case Type.Constant(power: Int) => strip(unit).absolve match
        case unit: Type.Ref => UnitPower(UnitRef(unit, unit.show.s), power)

  case class UnitsMap(map: Map[DimensionRef, UnitPower]):
    def repr(using Quotes): Option[Type] = apply(map.values.to(List))

    def inverseMap: Map[DimensionRef, UnitPower] =
      map.view.mapValues { case UnitPower(unit, power) => UnitPower(unit, -power) }.to(Map)

    def dimensionality: Dimensionality = Dimensionality(map.view.mapValues(_.power).to(Map))
    def dimensions: List[DimensionRef] = map.keys.to(List)
    def nil: Boolean = map.values.all(_.power == 0)

    @targetName("multiply")
    infix def * (that: UnitsMap): UnitsMap =
      new UnitsMap
        ( (dimensions ++ that.dimensions).toSet.to(List).map: dim =>
            val dimUnit = unit(dim).orElse(that.unit(dim)).get
            dim -> UnitPower(dimUnit, (unitPower(dim) + that.unitPower(dim)))

          . to(Map).filter(_(1).power != 0) )

    @targetName("divide")
    infix def / (that: UnitsMap): UnitsMap =
      new UnitsMap
        ( (dimensions ++ that.dimensions).toSet.to(List).map: dim =>
            val dimUnit = unit(dim).orElse(that.unit(dim)).get
            dim -> UnitPower(dimUnit, (unitPower(dim) - that.unitPower(dim)))

          . to(Map).filter(_(1).power != 0) )

    def apply(types: List[UnitPower])(using Quotes): Option[Type] =
      types.filter(_.power != 0) match
        case Nil =>
          None

        case UnitPower(unit, power) :: Nil =>
          Some(unit.power(power))

        case UnitPower(unit, power) :: more =>
          Some(Type.Intersection(unit.power(power), apply(more).get))

    def sub(dimension: DimensionRef, unit: UnitRef, power: Int): UnitsMap =
      new UnitsMap(map.updated(dimension, UnitPower(unit, power)))

    def unit(dimension: DimensionRef): Option[UnitRef] = map.get(dimension).map(_.ref)
    def unitPower(dimension: DimensionRef): Int = map.get(dimension).map(_.power).getOrElse(0)

  class UnitRef(val ref: Type, val name: String):
    def designation(using Quotes): Term of Text =
      power(1).absolve match
        case '[unit] =>
          Term.instance[Designation[unit]].lay[Term of Text]('{${Term(name)}.tt}): designation =>
            '{$designation.text}

    def dimensionRef(using Quotes): DimensionRef = ref.absolve match
      case '[Units[power, unit]] => Type[unit].absolve match
        case dimension: Type.Ref => DimensionRef(dimension, dimension.show.s)

    def power(n: Int)(using Quotes): Type = Type.Applied(ref, proscenium.List(Type.Constant(n)))

    override def equals(that: Any): Boolean = that.asMatchable match
      case that: UnitRef => name == that.name
      case _             => false

    override def hashCode: Int = name.hashCode
    override def toString(): String = name

  class DimensionRef(val ref: Type, val name: String):
    def dimensionality(using Quotes): Dimensionality = Dimensionality(Map(this -> 1))

    def power(n: Int)(using Quotes): Type =
      Type.Applied(Type[Units], proscenium.List(Type.Constant(n), ref))

    def principal(using Quotes): UnitRef = ref.absolve match
      case '[type dimension <: Dimension; dimension] =>
        val principal = Term.instance[Principal[dimension, ?]].or:
          val dimensionName =
            dimensionality.quantityName.map: name => "the physical quantity "+name
            . getOrElse("the same quantity")

          halt:
            m"""
              the operands both represent $dimensionName, but there is no principal unit specified
              for this dimension
            """

        principal.tpe.widen.absolve match
          case '[Principal[dimension, units]] => Type[units] match
            case Type.Lambda(body) => body.absolve match
              case Type.Applied(unit: Type.Ref, _) => UnitRef(unit, unit.show.s)

            case other =>
              halt(m"principal units had an unexpected type: ${other.show}")

    override def equals(that: Any): Boolean = that.asMatchable match
      case that: DimensionRef => name == that.name
      case _                  => false

    override def hashCode: Int = name.hashCode
    override def toString(): String = name


  def normalizable[source <: Measure: Lucid, result <: Measure: Lucid](using Quotes)
  :   Term of (source is Normalizable to result) =

    val sourceUnits = UnitsMap(Type[source])
    val resultUnits = UnitsMap(Type[result])

    if sourceUnits.dimensionality != resultUnits.dimensionality
    then incompatibleTypes(sourceUnits, resultUnits)

    val ratio = normalize(resultUnits, sourceUnits, Term(1.0))(1)
    val ratio2 = normalize(sourceUnits, resultUnits, Term(1.0))(1)

    '{(() => $ratio/$ratio2): (source is Normalizable to result)}


  def ratio
    ( from: UnitRef, to: UnitRef, power: Int, retry: Boolean = true, viaPrincipal: Boolean = true )
    ( using Quotes )
  :   Term of Double =

    val principal = from.dimensionRef.principal

    if from == to then Term(1.0)
    else (from.power(-1), to.power(1)).absolve match
      case ('[type from <: Measure; from], '[type to <: Measure; to]) =>
        Term.instance[Ratio[from & to, ?]].let: instance =>
          instance.tpe.widen.absolve match
            case '[Ratio[?, double]] => Type[double].absolve match
              case Type.Constant(double: Double) => Term(double**power): Term of Double

        . or:
            if retry then ratio(to, from, -power, false)
            else if viaPrincipal && from != principal && to != principal then
              val numerator = ratio(from, principal, power, true, false)
              val denominator = ratio(to, principal, power, true, false)
              '{$numerator/$denominator}
            else
              val quantityName = from.dimensionRef.dimensionality.quantityName

              val dimensionName = quantityName.map("the physical quantity "+_).getOrElse:
                "the same physical quantity"

              halt:
                m"""
                  both operands represent $dimensionName, but the coversion ratio between them is
                  not known

                  To provide the conversion ratio, please provide a contextual instance in scope,
                  with the type, `Ratio[${from.name}[1] & ${to.name}[-1]]`, or
                  `Ratio[${to.name}[1] & ${from.name}[-1]]`.
                """


  private def normalize
    ( units: UnitsMap, other: UnitsMap, init: Term of Double, force: Boolean = false )
    ( using Quotes )
  :   (UnitsMap, Term of Double) =

    def recur(dimensions: List[DimensionRef], target: UnitsMap, term: Term of Double)
    :   (UnitsMap, Term of Double) =

      dimensions match
        case Nil => (target, term)

        case dimension :: dimensions =>
          if other.unitPower(dimension) == 0 || units.unit(dimension) == other.unit(dimension)
          then recur(dimensions, target, term)
          else
            val unit = target.unit(dimension).get
            val power = target.unitPower(dimension)

            val unit2 =
              if force then other.unit(dimension).orElse(target.unit(dimension)).get
              else dimension.principal

            val value: Term of Double = '{$term*${ratio(unit, unit2, power)}}
            recur(dimensions, target.sub(dimension, unit2, power), value)

    recur(units.dimensions, units, init)


  def collectUnits[units <: Measure: Lucid](using Quotes): Term of proscenium.Map[Text, Int] =
    def recur(term: Term of proscenium.Map[Text, Int], todo: List[UnitPower])
    :   Term of proscenium.Map[Text, Int] =

      todo match
        case Nil => term

        case UnitPower(unit, power) :: todo2 =>
          unit.power(1).absolve match
            case '[ref] =>
              val designation = Term.instance[Designation[ref]].or:
                halt(m"the unit ${unit.name} has no designation")

              // `Map.from` inside the quote, not a conversion: a `Factory` conversion in
              // *generated* code carries a capture into a capture-set position, which crashes
              // capture checking with `IllegalCaptureRef` at every use of the macro.
              recur
                ( '{proscenium.Map.from($term.stdlib.updated($designation.text, ${Term(power)}))},
                  todo2 )

    Term.instance[Redesignation[units]].lay[Term of proscenium.Map[Text, Int]]
      ( recur('{proscenium.Map[Text, Int]()}, UnitsMap(Type[units]).map.values.to(List)) ):
      redesignation => '{proscenium.Map[Text, Int](($redesignation.name -> 1))}


  def multiply[left <: Measure: Lucid, right <: Measure: Lucid]
    ( leftTerm: Term of Quantity[left], rightTerm: Term of Quantity[right] )
    ( using Quotes )
  :   Term of Any =

    val left: UnitsMap = UnitsMap(Type[left])
    val right: UnitsMap = UnitsMap(Type[right])
    val (left2, leftValue) = normalize(left, right, '{$leftTerm.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightTerm.underlying})
    val resultUnits = left2*right2
    val resultValue: Term of Double = '{$leftValue*$rightValue}

    resultUnits.repr match
      case Some('[type units <: Measure; units]) => '{Quantity[units]($resultValue)}
      case _                                     => resultValue


  def divide[left <: Measure: Lucid, right <: Measure: Lucid]
    ( leftTerm: Term of Quantity[left], rightTerm: Term of Quantity[right] )
    ( using Quotes )
  :   Term of Any =

    val left: UnitsMap = UnitsMap(Type[left])
    val right: UnitsMap = UnitsMap(Type[right])
    val (left2, leftValue) = normalize(left, right, '{$leftTerm.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightTerm.underlying})
    val resultUnits = left2/right2
    val resultValue: Term of Double = '{$leftValue/$rightValue}

    resultUnits.repr match
      case Some('[type units <: Measure; units]) => '{Quantity[units]($resultValue)}
      case _                                     => resultValue


  def amount[units <: Measure: Lucid](using Quotes): Term of Text =
    val amount = UnitsMap(Type[units]).dimensionality.quantityName.getOrElse:
      halt(m"the name of this amount is not known")

    '{${Term(amount)}.tt}

  private def incompatibleTypes(left: UnitsMap, right: UnitsMap)(using Quotes): Nothing =
    (left.dimensionality.quantityName, right.dimensionality.quantityName) match
      case (Some(leftName), Some(rightName)) =>
        halt:
          m"""
            the left operand represents $leftName, but the right operand represents $rightName;
            these are incompatible physical quantities
          """

      case _ =>
        halt(m"the operands represent different physical quantities")

  private def incompatibleTypeText(left: UnitsMap, right: UnitsMap)(using Quotes): String =
    (left.dimensionality.quantityName, right.dimensionality.quantityName) match
      case (Some(leftName), Some(rightName)) =>
        "the left operand represents "+leftName+", but the right " +
          "operand represents "+rightName+"; these are incompatible physical quantities"

      case _ =>
        "the operands represent different physical quantities"

  // The value of a term which a macro's caller must write as a literal.
  private def literal(term: Term of Boolean)(using Quotes): Boolean =
    term.constant.or(halt(m"expected a literal `true` or `false`"))


  def mulTypeclass
    [ left         <: Measure:         Lucid,
      multiplicand <: Quantity[left]:  Lucid,
      right        <: Measure:         Lucid,
      multiplier   <: Quantity[right]: Lucid ]
    ( using Quotes )
  :   Term of (multiplicand is Multiplicable by multiplier) =

    val left = UnitsMap(Type[left])
    val right = UnitsMap(Type[right])
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm*rightNorm).repr match
      case Some('[type result <: Measure; result]) =>
        ' {
            Multiplicable[multiplicand, multiplier, Quantity[result]]:
              (left, right) =>
                $ {
                    quantitative.internal.multiply[left, right]('left, 'right)
                    . narrow[Quantity[result]]
                  }
          }

      case None =>
        ' {
            Multiplicable[multiplicand, multiplier, Double]: (left, right) =>
              ${quantitative.internal.multiply[left, right]('left, 'right).narrow[Double]}
          }


  def divTypeclass
    [ left     <: Measure:         Lucid,
      dividend <: Quantity[left]:  Lucid,
      right    <: Measure:         Lucid,
      divisor  <: Quantity[right]: Lucid ]
    ( using Quotes )
  :   Term of (dividend is Divisible by divisor) =

    val left = UnitsMap(Type[left])
    val right = UnitsMap(Type[right])
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr match
      case Some('[type result <: Measure; result]) =>
        ' {
            Divisible[dividend, divisor, Quantity[result]]: (left, right) =>
              $ {
                  quantitative.internal.divide[left, right]('left, 'right)
                  . narrow[Quantity[result]]
                }
          }

      case None =>
        ' {
            Divisible[dividend, divisor, Double]: (left, right) =>
              ${quantitative.internal.divide[left, right]('left, 'right).narrow[Double]}
          }


  def divTypeclass2[right <: Measure: Lucid, divisor <: Quantity[right]: Lucid](using Quotes)
  :   Term of (Double is Divisible by divisor) =

    val left = UnitsMap(Map())
    val right = UnitsMap(Type[right])
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr match
      case Some('[type result <: Measure; result]) =>
        ' {
            Divisible[Double, divisor, Quantity[result]]: (left, right) =>
              $ {
                  quantitative.internal.divide[Nothing, right]('{Quantity[Nothing](left)}, 'right)
                  . narrow[Quantity[result]]
                }
          }

      case None =>
        ' {
            Divisible[Double, divisor, Double]: (left, right) =>
              $ {
                  quantitative.internal.divide[Nothing, right]('{Quantity[Nothing](left)}, 'right)
                  . narrow[Double]
                }
          }


  def divTypeclass3[right <: Measure: Lucid, divisor <: Quantity[right]: Lucid](using Quotes)
  :   Term of (Int is Divisible by divisor) =

    val left = UnitsMap(Map())
    val right = UnitsMap(Type[right])
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr match
      case Some('[type result <: Measure; result]) =>
        ' {
            Divisible[Int, divisor, Quantity[result]]:
              (left, right) =>
                $ {
                    quantitative.internal.divide[Nothing, right]
                      ( '{Quantity[Nothing](left.toDouble)}, 'right )
                    . narrow[Quantity[result]]
                  }
          }

      case None =>
        ' {
            Divisible[Int, divisor, Double]: (left, right) =>
              $ {
                  quantitative.internal.divide[Nothing, right]
                    ( '{Quantity[Nothing](left.toDouble)}, 'right )
                  . narrow[Double]
                }
          }


  def sqrtTypeclass[value <: Measure: Lucid](using Quotes)
  :   Term of (Quantity[value] is Rootable[2]) =

    val units = UnitsMap(Type[value])

    if !units.map.values.all(_.power%2 == 0)
    then halt(m"only quantities with units in even powers can have square roots calculated")
    else
      val unitsType =
        UnitsMap:
          units.map.view.mapValues:
            case UnitPower(unit, power) => UnitPower(unit, power/2)

          . toMap

        . repr.get

      unitsType.absolve match case '[type result <: Measure; result] =>
        val sqrt: Term = '{(value: Quantity[value]) => Quantity[result](math.sqrt(value.value))}
        val cast = sqrt.narrow[Quantity[value] => Quantity[result]]

        '{Rootable[2, Quantity[value], Quantity[result]]($cast(_))}

  def cbrtTypeclass[value <: Measure: Lucid](using Quotes)
  :   Term of (Quantity[value] is Rootable[3]) =

    val units = UnitsMap(Type[value])

    if !units.map.values.all(_.power%3 == 0)
    then halt:
      m"only quantities with units whose powers are multiples of 3 can have cube roots calculated"
    else
      val unitsType =
        UnitsMap:
          units.map.view.mapValues:
            case UnitPower(unit, power) => UnitPower(unit, power/3)

          . toMap

        . repr.get

      unitsType.absolve match case '[type result <: Measure; result] =>
        val cbrt: Term = '{(value: Quantity[value]) => Quantity(math.cbrt(value.value))}
        val cast = cbrt.narrow[Quantity[value] => Quantity[result]]

        '{Rootable[3, Quantity[value], Quantity[result]]($cast(_))}


  def greaterThan[left <: Measure: Lucid, right <: Measure: Lucid]
    ( leftTerm:  Term of Quantity[left],
      rightTerm: Term of Quantity[right],
      strict:    Term of Boolean,
      invert:    Term of Boolean )
    ( using Quotes )
  :   Term of Boolean =

    val left: UnitsMap = UnitsMap(Type[left])
    val right: UnitsMap = UnitsMap(Type[right])
    val closed = !literal(strict)
    val (left2, leftValue) = normalize(left, right, '{$leftTerm.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightTerm.underlying})

    if left2 != right2 then '{compiletime.error(${Term(incompatibleTypeText(left, right))})} else
      if !literal(invert)
      then if closed then '{$leftValue <= $rightValue} else '{$leftValue < $rightValue}
      else if closed then '{$leftValue >= $rightValue} else '{$leftValue > $rightValue}


  def add[left <: Measure: Lucid, right <: Measure: Lucid]
    ( leftTerm: Term of Quantity[left], rightTerm: Term of Quantity[right] )
    ( using Quotes )
  :   Term of Any =

    val left: UnitsMap = UnitsMap(Type[left])
    val right: UnitsMap = UnitsMap(Type[right])
    val (left2, leftValue) = normalize(left, right, '{$leftTerm.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightTerm.underlying})

    if left2 != right2 then '{compiletime.error(${Term(incompatibleTypeText(left, right))})} else
      val resultValue: Term of Double = '{$leftValue + $rightValue}

      left2.repr match
        case Some('[type unitsType <: Measure; unitsType]) => '{Quantity[unitsType]($resultValue)}
        case _                                             => resultValue


  def check[left <: Measure: Lucid, right <: Measure: Lucid]
    ( leftTerm: Term of Quantity[left], rightTerm: Term of Quantity[right] )
    ( using Quotes )
  :   Term of Boolean =

    val left: UnitsMap = UnitsMap(Type[left])
    val right: UnitsMap = UnitsMap(Type[right])
    val (left2, leftValue) = normalize(left, right, '{$leftTerm.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightTerm.underlying})

    if left2 != right2 then '{compiletime.error(${Term(incompatibleTypeText(left, right))})}
    else '{$leftValue == $rightValue}


  def sub[left <: Measure: Lucid, right <: Measure: Lucid]
    ( leftTerm: Term of Quantity[left], rightTerm: Term of Quantity[right] )
    ( using Quotes )
  :   Term of Any =

    val left: UnitsMap = UnitsMap(Type[left])
    val right: UnitsMap = UnitsMap(Type[right])
    val (left2, leftValue) = normalize(left, right, '{$leftTerm.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightTerm.underlying})

    if left2 != right2 then '{compiletime.error(${Term(incompatibleTypeText(left, right))})} else
      val resultValue: Term of Double = '{$leftValue - $rightValue}

      left2.repr match
        case Some('[type unitsType <: Measure; unitsType]) => '{Quantity[unitsType]($resultValue)}
        case _                                             => resultValue


  def subTypeclass
    [ left      <: Measure:         Lucid,
      quantity  <: Quantity[left]:  Lucid,
      right     <: Measure:         Lucid,
      quantity2 <: Quantity[right]: Lucid ]
    ( using Quotes )
  :   Term of (quantity is Subtractable by quantity2) =

    val (units, _) = normalize(UnitsMap(Type[left]), UnitsMap(Type[right]), '{0.0})

    units.repr.absolve match case Some('[type measure <: Measure; measure]) =>
      ' {
          Subtractable[quantity, quantity2, Quantity[measure]]:
            (left, right) =>
              ${quantitative.internal.sub[left, right]('left, 'right).narrow[Quantity[measure]]}
        }


  def addTypeclass
    [ left      <: Measure:         Lucid,
      quantity  <: Quantity[left]:  Lucid,
      right     <: Measure:         Lucid,
      quantity2 <: Quantity[right]: Lucid ]
    ( using Quotes )
  :   Term of (quantity is Addable by quantity2) =

    val (units, other) = normalize(UnitsMap(Type[left]), UnitsMap(Type[right]), '{0.0})

    units.repr.absolve match case Some('[type result <: Measure; result]) =>
      ' {
          Addable[quantity, quantity2, Quantity[result]]: (left, right) =>
            ${quantitative.internal.add[left, right]('left, 'right).narrow[Quantity[result]]}
        }


  def addQuantity[u <: Measure: Lucid, v <: Measure: Lucid, r <: Measure: Lucid]
    ( left: Term of Quantity[u], right: Term of Quantity[v] )
    ( using Quotes )
  :   Term of Quantity[r] =

    add[u, v](left, right).narrow[Quantity[r]]


  def subQuantity[u <: Measure: Lucid, v <: Measure: Lucid, r <: Measure: Lucid]
    ( left: Term of Quantity[u], right: Term of Quantity[v] )
    ( using Quotes )
  :   Term of Quantity[r] =

    sub[u, v](left, right).narrow[Quantity[r]]


  def mulQuantity[u <: Measure: Lucid, v <: Measure: Lucid, r <: Measure: Lucid]
    ( left: Term of Quantity[u], right: Term of Quantity[v] )
    ( using Quotes )
  :   Term of Quantity[r] =

    multiply[u, v](left, right).narrow[Quantity[r]]


  def mulQuantityDouble[u <: Measure: Lucid, v <: Measure: Lucid]
    ( left: Term of Quantity[u], right: Term of Quantity[v] )
    ( using Quotes )
  :   Term of Double =

    multiply[u, v](left, right).narrow[Double]


  def divQuantity[u <: Measure: Lucid, v <: Measure: Lucid, r <: Measure: Lucid]
    ( left: Term of Quantity[u], right: Term of Quantity[v] )
    ( using Quotes )
  :   Term of Quantity[r] =

    divide[u, v](left, right).narrow[Quantity[r]]


  def divQuantityDouble[u <: Measure: Lucid, v <: Measure: Lucid]
    ( left: Term of Quantity[u], right: Term of Quantity[v] )
    ( using Quotes )
  :   Term of Double =

    divide[u, v](left, right).narrow[Double]


  // The operator macros are typed by the classes they construct, not by the `is`/`by` refinement
  // their givens declare: Scala 3.10 dealiases the opaque `Quantity` in a refinement an
  // expansion is checked against, to `Double`, which the class's own `Self = Quantity[u]` then
  // fails to match. The given keeps the refinement for resolution, and its transparent expansion
  // takes the class's type, whose inline `op` is what reaches primitive arithmetic.
  def makeAddOp[u <: Measure: Lucid, v <: Measure: Lucid](using Quotes)
  :   Term of Quantity.QuantityAddOp[u, v, ? <: Measure] =

    val left = UnitsMap(Type[u])
    val right = UnitsMap(Type[v])
    val (left2, _) = normalize(left, right, '{0.0})
    val (right2, _) = normalize(right, left, '{0.0})

    // Incompatible units. Abort, so that `summonFrom` falls through to the regular
    // `Addable`-based path, which produces the canonical error message exactly once.
    if left2 != right2 then halt(m"${incompatibleTypeText(left, right).tt}")
    else
      left2.repr.absolve match case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantityAddOp[u, v, result]}


  def makeSubOp[u <: Measure: Lucid, v <: Measure: Lucid](using Quotes)
  :   Term of Quantity.QuantitySubOp[u, v, ? <: Measure] =

    val left = UnitsMap(Type[u])
    val right = UnitsMap(Type[v])
    val (left2, _) = normalize(left, right, '{0.0})
    val (right2, _) = normalize(right, left, '{0.0})

    if left2 != right2 then halt(m"${incompatibleTypeText(left, right).tt}")
    else
      left2.repr.absolve match case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantitySubOp[u, v, result]}


  def makeMulOp[u <: Measure: Lucid, v <: Measure: Lucid](using Quotes)
  :   Term of (Quantity.QuantityMulOp[u, v, ? <: Measure] | Quantity.QuantityMulOpDouble[u, v]) =

    val left = UnitsMap(Type[u])
    val right = UnitsMap(Type[v])
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm*rightNorm).repr match
      case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantityMulOp[u, v, result]}

      case None =>
        '{new quantitative.internal.Quantity.QuantityMulOpDouble[u, v]}


  def makeDivOp[u <: Measure: Lucid, v <: Measure: Lucid](using Quotes)
  :   Term of (Quantity.QuantityDivOp[u, v, ? <: Measure] | Quantity.QuantityDivOpDouble[u, v]) =

    val left = UnitsMap(Type[u])
    val right = UnitsMap(Type[v])
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr match
      case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantityDivOp[u, v, result]}

      case None =>
        '{new quantitative.internal.Quantity.QuantityDivOpDouble[u, v]}


  def checkable
    [ left      <: Measure:         Lucid,
      quantity  <: Quantity[left]:  Lucid,
      right     <: Measure:         Lucid,
      quantity2 <: Quantity[right]: Lucid ]
    ( using Quotes )
  :   Term of (quantity is Checkable against quantity2) =

    val (units, other) = normalize(UnitsMap(Type[left]), UnitsMap(Type[right]), '{0.0})

    units.repr.absolve match case Some('[type result <: Measure; result]) =>
      ' {
          Checkable[quantity, quantity2]: (left, right) =>
            ${quantitative.internal.check[left, right]('left, 'right)}
        }


  def norm[units <: Measure: Lucid, norm[power <: Nat] <: Units[power, ?]: Lucid]
    ( term: Term of Quantity[units] )
    ( using Quotes )
  :   Term of Any =

    val units: UnitsMap = UnitsMap(Type[units])
    val norm: UnitsMap = UnitsMap(Type[norm[1]])

    // A conversion to units of a dimension which the quantity does not have would change
    // nothing, so it is refused.
    if norm.dimensions.all(units.unitPower(_) == 0) then
      (units.dimensionality.quantityName, norm.dimensionality.quantityName) match
        case (Some(quantity), Some(target)) =>
          halt(m"a quantity of $quantity cannot be converted to units of $target")

        case _ =>
          halt(m"the quantity has no dimension which these units measure")

    val (units2, value) = normalize(units, norm, '{$term.underlying}, true)

    units2.repr match
      case Some('[type unitsType <: Measure; unitsType]) => '{Quantity[unitsType]($value)}
      case None                                          => value


  def describe[units <: Measure: Lucid](using Quotes): Term of Text =
    UnitsMap(Type[units]).dimensionality.quantityName match
      case Some(name) => '{${Term(name)}.tt}
      case None       => halt(m"there is no descriptive name for this physical quantity")

  // The same name, or `Unset` where the dimension has none, for callers that can do without.
  def describeOptional[units <: Measure: Lucid](using Quotes): Term of Optional[Text] =
    UnitsMap(Type[units]).dimensionality.quantityName match
      case Some(name) => '{${Term(name)}.tt}
      case None       => '{Unset}
