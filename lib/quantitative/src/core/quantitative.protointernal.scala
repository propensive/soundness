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
import scala.quoted.{Type, *}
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

  private object UnitsMap:
    def apply[measure <: Measure: Type](using Quotes): UnitsMap =
      import quotes.reflect.*

      // Capture checking can wrap the instantiated `measure` (and the branches of its
      // intersections) in `@caps.internal.inferred` `AnnotatedType`s, which the structural
      // matches below don't expect; strip annotations (and dealias) before each match, as
      // `readUnitPower` already does. Without this, an annotated measure falls through to
      // the empty map and `repr` becomes `None` downstream.
      def strip(repr: TypeRepr): TypeRepr = repr.dealias.asMatchable match
        case AnnotatedType(underlying, _) => strip(underlying)
        case other                        => other

      def recur(repr: TypeRepr): scala.collection.immutable.Map[DimensionRef, UnitPower] =
        strip(repr).asMatchable match
          case AndType(left, right) => recur(left) ++ recur(right)

          case AppliedType(_, List(_)) =>
            val unitPower = readUnitPower(repr)
            scala.collection.immutable.Map(unitPower.ref.dimensionRef -> unitPower)

          case other =>
            scala.collection.immutable.Map()

      new UnitsMap(recur(quotes.reflect.TypeRepr.of[measure]))

  case class Dimensionality(map: scala.collection.immutable.Map[DimensionRef, Int]):
    def quantityName(using Quotes): Option[String] =
      import quotes.reflect.*

      def recur(todo: List[(DimensionRef, Int)], current: TypeRepr): TypeRepr = todo match
        case Nil => current

        case (dimension, n) :: tail =>
          (current.asType, dimension.power(n).asType).absolve match case ('[current], '[next]) =>
            recur(tail, TypeRepr.of[current & next])

      recur(map.to(List), TypeRepr.of[Units[?, ?]]).asType.absolve match
        case '[type units <: Units[?, ?]; units] =>
          Expr.summon[Amount[units, ?]].map: value =>
            value.absolve match
              case '{$name: dimension} => Type.of[dimension].absolve match
                case '[Amount[?, name]] =>
                  TypeRepr.of[name].asMatchable.absolve match
                    case ConstantType(StringConstant(name)) => name

  def readUnitPower(using Quotes)(typeRepr: quotes.reflect.TypeRepr): UnitPower =
    import quotes.reflect.*

    // Capture checking can wrap inferred types in `@caps.internal.inferred` `AnnotatedType`s, which
    // these structural matches don't expect; strip annotations (and dealias) before each match.
    def strip(repr: TypeRepr): TypeRepr = repr.dealias.asMatchable match
      case AnnotatedType(underlying, _) => strip(underlying)
      case other                        => other

    strip(typeRepr).asMatchable.absolve match
      case AppliedType(unit, List(constantType)) => strip(constantType).asMatchable.absolve match
        case ConstantType(constant) => constant.absolve match
          case IntConstant(power) => strip(unit).asMatchable.absolve match
            case unit@TypeRef(_, _) =>
              UnitPower(UnitRef(unit.asType, unit.show), power)

  case class UnitsMap(map: scala.collection.immutable.Map[DimensionRef, UnitPower]):
    def repr(using Quotes): Option[quotes.reflect.TypeRepr] = apply(map.values.to(List))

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

    def apply(using Quotes)(types: List[UnitPower]): Option[quotes.reflect.TypeRepr] =
      import quotes.reflect.*

      types.filter(_.power != 0) match
        case Nil => None

        case UnitPower(unit, power) :: Nil =>
          Some(AppliedType(unit.ref, List(ConstantType(IntConstant(power)))))

        case UnitPower(unit, power) :: more =>
          Some
            ( AndType
                ( AppliedType(unit.ref, List(ConstantType(IntConstant(power)))),
                  apply(more).get ) )

    def sub(dimension: DimensionRef, unit: UnitRef, power: Int): UnitsMap =
      new UnitsMap(map.updated(dimension, UnitPower(unit, power)))

    def unit(dimension: DimensionRef): Option[UnitRef] = map.get(dimension).map(_.ref)
    def unitPower(dimension: DimensionRef): Int = map.get(dimension).map(_.power).getOrElse(0)

  class UnitRef(val unitType: Type[?], val name: String):
    def designation: Macro[Text] =
      power(1).asType.absolve match case '[unit] => Expr.summon[Designation[unit]] match
        case None       => '{${Expr(name)}.tt}
        case Some(name) => '{$name.text}

    def ref(using Quotes): quotes.reflect.TypeRepr =
      unitType.absolve match case '[ref] => quotes.reflect.TypeRepr.of[ref]

    def dimensionRef(using Quotes): DimensionRef =
      import quotes.reflect.*

      unitType.absolve match case '[Units[power, unit]] =>
        TypeRepr.of[unit].asMatchable.absolve match
          case ref@TypeRef(_, _) => DimensionRef(ref.asType, ref.show)

    def power(n: Int)(using Quotes): quotes.reflect.TypeRepr =
      import quotes.reflect.*
      AppliedType(ref, List(ConstantType(IntConstant(n))))

    override def equals(that: Any): Boolean = that.asMatchable match
      case that: UnitRef => name == that.name
      case _             => false

    override def hashCode: Int = name.hashCode
    override def toString(): String = name

  class DimensionRef(val dimensionType: Type[?], val name: String):
    def ref(using Quotes): quotes.reflect.TypeRepr =
      dimensionType.absolve match case '[ref] => quotes.reflect.TypeRepr.of[ref]

    def dimensionality(using Quotes): Dimensionality = Dimensionality(Map(this -> 1))

    def power(n: Int)(using Quotes): quotes.reflect.TypeRepr =
      import quotes.reflect.*

      (ConstantType(IntConstant(n)).asType, ref.asType).absolve match
        case ('[type power <: Nat; power], '[type dimension <: Dimension; dimension]) =>
          TypeRepr.of[Units[power, dimension]]

    def principal(using Quotes): UnitRef =
      import quotes.reflect.*

      dimensionType.absolve match case '[type dimension <: Dimension; dimension] =>
        Expr.summon[Principal[dimension, ?]].absolve match
          case None =>
            val dimensionName =
              dimensionality.quantityName.map: name => "the physical quantity "+name
              . getOrElse("the same quantity")

            halt:
              m"""
                the operands both represent $dimensionName, but there is no principal unit specified
                for this dimension
              """

          case Some('{$expr: principal}) => Type.of[principal].absolve match
            case '[Principal[dimension, units]] =>
              TypeRepr.of[units].asMatchable.absolve match
                case TypeLambda(_, _, appliedType) => appliedType.asMatchable.absolve match
                  case AppliedType(typeRef, _) => typeRef.asMatchable.absolve match
                    case typeRef@TypeRef(_, _) => UnitRef(typeRef.asType, typeRef.show)

                case other =>
                  halt(m"principal units had an unexpected type: ${other.show}")

    override def equals(that: Any): Boolean = that.asMatchable match
      case that: DimensionRef => name == that.name
      case _                  => false

    override def hashCode: Int = name.hashCode
    override def toString(): String = name


  def normalizable[source <: Measure: Type, result <: Measure: Type]
  :   Macro[source is Normalizable to result] =

    val sourceUnits = UnitsMap[source]
    val resultUnits = UnitsMap[result]

    if sourceUnits.dimensionality != resultUnits.dimensionality
    then incompatibleTypes(sourceUnits, resultUnits)

    val ratio = normalize(resultUnits, sourceUnits, Expr(1.0))(1)
    val ratio2 = normalize(sourceUnits, resultUnits, Expr(1.0))(1)

    '{() => $ratio/$ratio2}


  def ratio
    ( from: UnitRef, to: UnitRef, power: Int, retry: Boolean = true, viaPrincipal: Boolean = true )
  :   Macro[Double] =

    import quotes.reflect.*

    val principal = from.dimensionRef.principal

    if from == to then Expr(1.0)
    else (from.power(-1).asType, to.power(1).asType).absolve match
      case ('[type from <: Measure; from], '[type to <: Measure; to]) =>
        Expr.summon[Ratio[from & to, ?]].absolve match
          case None =>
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

          case Some('{$ratio: ratio}) => Type.of[ratio].absolve match
            case '[Ratio[?, double]] => TypeRepr.of[double].asMatchable.absolve match
              case ConstantType(constant) => constant.absolve match
                case DoubleConstant(double) => Expr(double**power)


  private def normalize(using Quotes)
    ( units: UnitsMap, other: UnitsMap, init: Expr[Double], force: Boolean = false )
  :   (UnitsMap, Expr[Double]) =

    def recur(dimensions: List[DimensionRef], target: UnitsMap, expr: Expr[Double])
    :   (UnitsMap, Expr[Double]) =

      dimensions match
        case Nil => (target, expr)

        case dimension :: dimensions =>
          if other.unitPower(dimension) == 0 || units.unit(dimension) == other.unit(dimension)
          then recur(dimensions, target, expr)
          else
            val unit = target.unit(dimension).get
            val power = target.unitPower(dimension)

            val unit2 =
              if force then other.unit(dimension).orElse(target.unit(dimension)).get
              else dimension.principal

            val value = '{$expr*${ratio(unit, unit2, power)}}
            recur(dimensions, target.sub(dimension, unit2, power), value)

    recur(units.dimensions, units, init)


  def collectUnits[units <: Measure: Type]: Macro[proscenium.Map[Text, Int]] =
    def recur(expr: Expr[proscenium.Map[Text, Int]], todo: List[UnitPower])
    :   Expr[proscenium.Map[Text, Int]] =

      todo match
        case Nil => expr

        case UnitPower(unit, power) :: todo2 =>
          unit.power(1).asType.absolve match
            case '[ref] =>
              val designation = Expr.summon[Designation[ref]].get
              // `Map.from` inside the quote, not a conversion: a `Factory` conversion in
              // *generated* code carries a capture into a capture-set position, which crashes
              // capture checking with `IllegalCaptureRef` at every use of the macro.
              recur
                ( '{proscenium.Map.from($expr.stdlib.updated($designation.text, ${Expr(power)}))},
                  todo2 )

    Expr.summon[Redesignation[units]].absolve match
      case Some('{$redesignation: Redesignation[?]}) =>
        '{proscenium.Map[Text, Int](($redesignation.name -> 1))}

      case None =>
        recur('{proscenium.Map[Text, Int]()}, UnitsMap[units].map.values.to(List))


  def multiply[left <: Measure: Type, right <: Measure: Type]
    ( leftExpr: Expr[Quantity[left]], rightExpr: Expr[Quantity[right]] )
  :   Macro[Any] =

    val left: UnitsMap = UnitsMap[left]
    val right: UnitsMap = UnitsMap[right]
    val (left2, leftValue) = normalize(left, right, '{$leftExpr.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightExpr.underlying})
    val resultUnits = left2*right2
    val resultValue = '{$leftValue*$rightValue}

    resultUnits.repr.map(_.asType).absolve match
      case Some('[type units <: Measure; units]) => '{Quantity[units]($resultValue)}
      case _                                     => resultValue


  def divide[left <: Measure: Type, right <: Measure: Type]
    ( leftExpr: Expr[Quantity[left]], rightExpr: Expr[Quantity[right]] )
  :   Macro[Any] =

    val left: UnitsMap = UnitsMap[left]
    val right: UnitsMap = UnitsMap[right]
    val (left2, leftValue) = normalize(left, right, '{$leftExpr.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightExpr.underlying})
    val resultUnits = left2/right2
    val resultValue = '{$leftValue/$rightValue}

    resultUnits.repr.map(_.asType).absolve match
      case Some('[type units <: Measure; units]) => '{Quantity[units]($resultValue)}
      case _                                     => resultValue


  def amount[units <: Measure: Type]: Macro[Text] =
    val amount = UnitsMap[units].dimensionality.quantityName.getOrElse:
      halt(m"the name of this amount is not known")

    '{${Expr(amount)}.tt}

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


  def mulTypeclass
    [ left         <: Measure:         Type,
      multiplicand <: Quantity[left]:  Type,
      right        <: Measure:         Type,
      multiplier   <: Quantity[right]: Type ]
  :   Macro[multiplicand is Multiplicable by multiplier] =

    val left = UnitsMap[left]
    val right = UnitsMap[right]
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm*rightNorm).repr.map(_.asType).absolve match
      case Some('[type result <: Measure; result]) =>
        ' {
            Multiplicable[multiplicand, multiplier, Quantity[result]]:
              (left, right) =>
                ${quantitative.internal.multiply('left, 'right).asExprOf[Quantity[result]]}
          }

      case None =>
        ' {
            Multiplicable[multiplicand, multiplier, Double]: (left, right) =>
              ${quantitative.internal.multiply('left, 'right).asExprOf[Double]}
          }


  def divTypeclass
    [ left     <: Measure:         Type,
      dividend <: Quantity[left]:  Type,
      right    <: Measure:         Type,
      divisor  <: Quantity[right]: Type ]
  :   Macro[dividend is Divisible by divisor] =

    val left = UnitsMap[left]
    val right = UnitsMap[right]
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr.map(_.asType).absolve match
      case Some('[type result <: Measure; result]) =>
        ' {
            Divisible[dividend, divisor, Quantity[result]]: (left, right) =>
              ${quantitative.internal.divide('left, 'right).asExprOf[Quantity[result]]}
          }

      case None =>
        ' {
            Divisible[dividend, divisor, Double]: (left, right) =>
              ${quantitative.internal.divide('left, 'right).asExprOf[Double]}
          }


  def divTypeclass2[right <: Measure: Type, divisor <: Quantity[right]: Type]
  :   Macro[Double is Divisible by divisor] =

    val left = UnitsMap(scala.collection.immutable.Map())
    val right = UnitsMap[right]
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr.map(_.asType).absolve match
      case Some('[type result <: Measure; result]) =>
        ' {
            Divisible[Double, divisor, Quantity[result]]: (left, right) =>
              ${quantitative.internal.divide('{Quantity(left)}, 'right).asExprOf[Quantity[result]]}
          }

      case None =>
        ' {
            Divisible[Double, divisor, Double]: (left, right) =>
              ${quantitative.internal.divide('{Quantity(left)}, 'right).asExprOf[Double]}
          }


  def divTypeclass3[right <: Measure: Type, divisor <: Quantity[right]: Type]
  :   Macro[Int is Divisible by divisor] =

    val left = UnitsMap(scala.collection.immutable.Map())
    val right = UnitsMap[right]
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr.map(_.asType).absolve match
      case Some('[type result <: Measure; result]) =>
        ' {
            Divisible[Int, divisor, Quantity[result]]:
              (left, right) =>
                $ {
                    quantitative.internal.divide('{Quantity(left.toDouble)}, 'right)
                    . asExprOf[Quantity[result]]
                  }
          }

      case None =>
        ' {
            Divisible[Int, divisor, Double]: (left, right) =>
              ${quantitative.internal.divide('{Quantity(left.toDouble)}, 'right).asExprOf[Double]}
          }


  def sqrtTypeclass[value <: Measure: Type]: Macro[Quantity[value] is Rootable[2]] =
    val units = UnitsMap[value]

    if !units.map.values.all(_.power%2 == 0)
    then halt(m"only quantities with units in even powers can have square roots calculated")
    else
      val unitsType =
        UnitsMap:
          units.map.view.mapValues:
            case UnitPower(unit, power) => UnitPower(unit, power/2)

          . toMap

        . repr.get.asType

      unitsType.absolve match case '[type result <: Measure; result] =>
        val sqrt = '{(value: Quantity[value]) => Quantity[result](math.sqrt(value.value))}
        val cast = sqrt.asExprOf[Quantity[value] => Quantity[result]]

        '{Rootable[2, Quantity[value], Quantity[result]]($cast(_))}

  def cbrtTypeclass[value <: Measure: Type](using Quotes): Expr[Quantity[value] is Rootable[3]] =
    val units = UnitsMap[value]

    if !units.map.values.all(_.power%3 == 0)
    then halt:
      m"only quantities with units whose powers are multiples of 3 can have cube roots calculated"
    else
      val unitsType =
        UnitsMap:
          units.map.view.mapValues:
            case UnitPower(unit, power) => UnitPower(unit, power/3)

          . toMap

        . repr.get.asType

      unitsType.absolve match case '[type result <: Measure; result] =>
        val cbrt = '{(value: Quantity[value]) => Quantity(math.cbrt(value.value))}
        val cast = cbrt.asExprOf[Quantity[value] => Quantity[result]]

        '{Rootable[3, Quantity[value], Quantity[result]]($cast(_))}


  def greaterThan[left <: Measure: Type, right <: Measure: Type]
    ( leftExpr:  Expr[Quantity[left]],
      rightExpr: Expr[Quantity[right]],
      strict:    Expr[Boolean],
      invert:    Expr[Boolean] )
    ( using Quotes )
  :   Expr[Boolean] =

    val left: UnitsMap = UnitsMap[left]
    val right: UnitsMap = UnitsMap[right]
    val closed = !strict.valueOrAbort
    val (left2, leftValue) = normalize(left, right, '{$leftExpr.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightExpr.underlying})

    if left2 != right2 then '{compiletime.error(${Expr(incompatibleTypeText(left, right))})} else
      if !invert.valueOrAbort
      then if closed then '{$leftValue <= $rightValue} else '{$leftValue < $rightValue}
      else if closed then '{$leftValue >= $rightValue} else '{$leftValue > $rightValue}


  def add[left <: Measure: Type, right <: Measure: Type]
    ( leftExpr: Expr[Quantity[left]], rightExpr: Expr[Quantity[right]] )
    ( using Quotes )
  :   Expr[Any] =

    val left: UnitsMap = UnitsMap[left]
    val right: UnitsMap = UnitsMap[right]
    val (left2, leftValue) = normalize(left, right, '{$leftExpr.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightExpr.underlying})

    if left2 != right2 then '{compiletime.error(${Expr(incompatibleTypeText(left, right))})} else
      val resultValue = '{$leftValue + $rightValue}

      left2.repr.map(_.asType).absolve match
        case Some('[type unitsType <: Measure; unitsType]) => '{Quantity[unitsType]($resultValue)}
        case _                                             => resultValue


  def check[left <: Measure: Type, right <: Measure: Type]
    ( leftExpr: Expr[Quantity[left]], rightExpr: Expr[Quantity[right]] )
    ( using Quotes )
  :   Expr[Boolean] =

    val left: UnitsMap = UnitsMap[left]
    val right: UnitsMap = UnitsMap[right]
    val (left2, leftValue) = normalize(left, right, '{$leftExpr.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightExpr.underlying})

    if left2 != right2 then '{compiletime.error(${Expr(incompatibleTypeText(left, right))})}
    else '{$leftValue == $rightValue}


  def sub[left <: Measure: Type, right <: Measure: Type]
    ( leftExpr: Expr[Quantity[left]], rightExpr: Expr[Quantity[right]] )
    ( using Quotes )
  :   Expr[Any] =

    val left: UnitsMap = UnitsMap[left]
    val right: UnitsMap = UnitsMap[right]
    val (left2, leftValue) = normalize(left, right, '{$leftExpr.underlying})
    val (right2, rightValue) = normalize(right, left, '{$rightExpr.underlying})

    if left2 != right2 then '{compiletime.error(${Expr(incompatibleTypeText(left, right))})} else
      val resultValue = '{$leftValue - $rightValue}

      left2.repr.map(_.asType).absolve match
        case Some('[type unitsType <: Measure; unitsType]) => '{Quantity[unitsType]($resultValue)}
        case _                                             => resultValue


  def subTypeclass
    [ left      <: Measure:         Type,
      quantity  <: Quantity[left]:  Type,
      right     <: Measure:         Type,
      quantity2 <: Quantity[right]: Type ]
    ( using Quotes )
  :   Expr[quantity is Subtractable by quantity2] =

    val (units, _) = normalize(UnitsMap[left], UnitsMap[right], '{0.0})

    units.repr.map(_.asType).absolve match case Some('[type measure <: Measure; measure]) =>
      ' {
          Subtractable[quantity, quantity2, Quantity[measure]]:
            (left, right) =>
              ${quantitative.internal.sub('left, 'right).asExprOf[Quantity[measure]]}
        }


  def addTypeclass
    [ left      <: Measure:         Type,
      quantity  <: Quantity[left]:  Type,
      right     <: Measure:         Type,
      quantity2 <: Quantity[right]: Type ]
    ( using Quotes )
  :   Expr[quantity is Addable by quantity2] =

    val (units, other) = normalize(UnitsMap[left], UnitsMap[right], '{0.0})

    units.repr.map(_.asType).absolve match case Some('[type result <: Measure; result]) =>
      ' {
          Addable[quantity, quantity2, Quantity[result]]: (left, right) =>
            ${quantitative.internal.add('left, 'right).asExprOf[Quantity[result]]}
        }


  def addQuantity[u <: Measure: Type, v <: Measure: Type, r <: Measure: Type]
    ( left: Expr[Quantity[u]], right: Expr[Quantity[v]] )
    ( using Quotes )
  :   Expr[Quantity[r]] =

    add[u, v](left, right).asExprOf[Quantity[r]]


  def subQuantity[u <: Measure: Type, v <: Measure: Type, r <: Measure: Type]
    ( left: Expr[Quantity[u]], right: Expr[Quantity[v]] )
    ( using Quotes )
  :   Expr[Quantity[r]] =

    sub[u, v](left, right).asExprOf[Quantity[r]]


  def mulQuantity[u <: Measure: Type, v <: Measure: Type, r <: Measure: Type]
    ( left: Expr[Quantity[u]], right: Expr[Quantity[v]] )
    ( using Quotes )
  :   Expr[Quantity[r]] =

    multiply[u, v](left, right).asExprOf[Quantity[r]]


  def mulQuantityDouble[u <: Measure: Type, v <: Measure: Type]
    ( left: Expr[Quantity[u]], right: Expr[Quantity[v]] )
    ( using Quotes )
  :   Expr[Double] =

    multiply[u, v](left, right).asExprOf[Double]


  def divQuantity[u <: Measure: Type, v <: Measure: Type, r <: Measure: Type]
    ( left: Expr[Quantity[u]], right: Expr[Quantity[v]] )
    ( using Quotes )
  :   Expr[Quantity[r]] =

    divide[u, v](left, right).asExprOf[Quantity[r]]


  def divQuantityDouble[u <: Measure: Type, v <: Measure: Type]
    ( left: Expr[Quantity[u]], right: Expr[Quantity[v]] )
    ( using Quotes )
  :   Expr[Double] =

    divide[u, v](left, right).asExprOf[Double]


  // The operator macros are typed by the classes they construct, not by the `is`/`by` refinement
  // their givens declare: Scala 3.10 dealiases the opaque `Quantity` in a refinement an
  // expansion is checked against, to `Double`, which the class's own `Self = Quantity[u]` then
  // fails to match. The given keeps the refinement for resolution, and its transparent expansion
  // takes the class's type, whose inline `op` is what reaches primitive arithmetic.
  def makeAddOp[u <: Measure: Type, v <: Measure: Type](using Quotes)
  :   Expr[Quantity.QuantityAddOp[u, v, ? <: Measure]] =

    val left = UnitsMap[u]
    val right = UnitsMap[v]
    val (left2, _) = normalize(left, right, '{0.0})
    val (right2, _) = normalize(right, left, '{0.0})

    if left2 != right2 then
      // Incompatible units. Abort silently so that `summonFrom` falls
      // through to the regular `Addable`-based path, which produces the
      // canonical error message exactly once.
      import quotes.reflect.report
      report.errorAndAbort(incompatibleTypeText(left, right))
    else
      left2.repr.map(_.asType).absolve match case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantityAddOp[u, v, result]}


  def makeSubOp[u <: Measure: Type, v <: Measure: Type](using Quotes)
  :   Expr[Quantity.QuantitySubOp[u, v, ? <: Measure]] =

    val left = UnitsMap[u]
    val right = UnitsMap[v]
    val (left2, _) = normalize(left, right, '{0.0})
    val (right2, _) = normalize(right, left, '{0.0})

    if left2 != right2 then
      import quotes.reflect.report
      report.errorAndAbort(incompatibleTypeText(left, right))
    else
      left2.repr.map(_.asType).absolve match case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantitySubOp[u, v, result]}


  def makeMulOp[u <: Measure: Type, v <: Measure: Type](using Quotes)
  :   Expr[Quantity.QuantityMulOp[u, v, ? <: Measure] | Quantity.QuantityMulOpDouble[u, v]] =

    val left = UnitsMap[u]
    val right = UnitsMap[v]
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm*rightNorm).repr.map(_.asType).absolve match
      case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantityMulOp[u, v, result]}

      case None =>
        '{new quantitative.internal.Quantity.QuantityMulOpDouble[u, v]}


  def makeDivOp[u <: Measure: Type, v <: Measure: Type](using Quotes)
  :   Expr[Quantity.QuantityDivOp[u, v, ? <: Measure] | Quantity.QuantityDivOpDouble[u, v]] =

    val left = UnitsMap[u]
    val right = UnitsMap[v]
    val (leftNorm, _) = normalize(left, right, '{1.0})
    val (rightNorm, _) = normalize(right, left, '{1.0})

    (leftNorm/rightNorm).repr.map(_.asType).absolve match
      case Some('[type result <: Measure; result]) =>
        '{new quantitative.internal.Quantity.QuantityDivOp[u, v, result]}

      case None =>
        '{new quantitative.internal.Quantity.QuantityDivOpDouble[u, v]}


  def checkable
    [ left      <: Measure:         Type,
      quantity  <: Quantity[left]:  Type,
      right     <: Measure:         Type,
      quantity2 <: Quantity[right]: Type ]
    ( using Quotes )
  :   Expr[quantity is Checkable against quantity2] =

    val (units, other) = normalize(UnitsMap[left], UnitsMap[right], '{0.0})

    units.repr.map(_.asType).absolve match case Some('[type result <: Measure; result]) =>
      ' {
          Checkable[quantity, quantity2]: (left, right) =>
            ${quantitative.internal.check('left, 'right)}
        }


  def norm[units <: Measure: Type, norm[power <: Nat] <: Units[power, ?]: Type]
    ( expr: Expr[Quantity[units]] )
    ( using Quotes )
  :   Expr[Any] =

    val units: UnitsMap = UnitsMap[units]
    val norm: UnitsMap = UnitsMap[norm[1]]

    // A conversion to units of a dimension which the quantity does not have would change
    // nothing, so it is refused.
    if norm.dimensions.all(units.unitPower(_) == 0) then
      (units.dimensionality.quantityName, norm.dimensionality.quantityName) match
        case (Some(quantity), Some(target)) =>
          halt(m"a quantity of $quantity cannot be converted to units of $target")

        case _ =>
          halt(m"the quantity has no dimension which these units measure")

    val (units2, value) = normalize(units, norm, '{$expr.underlying}, true)

    units2.repr.map(_.asType).absolve match
      case Some('[type unitsType <: Measure; unitsType]) => '{Quantity[unitsType]($value)}
      case None                                          => value


  def describe[units <: Measure: Type](using Quotes): Expr[Text] =
    UnitsMap[units].dimensionality.quantityName match
      case Some(name) => '{${Expr(name)}.tt}
      case None       => halt(m"there is no descriptive name for this physical quantity")

  // The same name, or `Unset` where the dimension has none, for callers that can do without.
  def describeOptional[units <: Measure: Type](using Quotes): Expr[Optional[Text]] =
    UnitsMap[units].dimensionality.quantityName match
      case Some(name) => '{${Expr(name)}.tt}
      case None       => '{Unset}
