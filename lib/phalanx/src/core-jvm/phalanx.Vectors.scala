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
package phalanx

import scala.quoted.{Expr, Quotes}

import jdk.incubator.vector.{ByteVector, VectorMask, VectorOperators, VectorSpecies}

import vacuous.*

import protointernal.{Comparison, Condition, Operator, Plan, Reduction, Store, Value, Variable}

// The generator of vector kernels: a plan, written as a loop of Vector API instructions over as
// many whole vectors of the preferred width as the collections hold. It leaves `index` at the
// first element it has not dealt with, and what it has accumulated in the same variables the
// sequential loop goes on with, so the two are one loop in two strides.
//
// Nothing here is run where a loop is: these are quotes, which become the body of an
// `internal.Kernel` in the class which uses the loop.
object Vectors:
  val generated: Boolean = true

  private type Bytes = ByteVector
  private type Truths = VectorMask[java.lang.Byte]
  private type Species = VectorSpecies[java.lang.Byte]

  private def vector(value: Value, lanes: List[Expr[Bytes]], constants: List[Expr[Bytes]])
    ( using Quotes )
  :   Expr[Bytes] =

    value match
      case Value.Element(lane)   => List.at(lanes, lane)
      case Value.Constant(index) => List.at(constants, index)

      case Value.Binary(operator, left0, right0) =>
        val left = vector(left0, lanes, constants)
        val right = vector(right0, lanes, constants)

        operator match
          case Operator.Add      => '{$left.add($right).nn}
          case Operator.Subtract => '{$left.sub($right).nn}
          case Operator.Multiply => '{$left.mul($right).nn}
          case Operator.And      => '{$left.and($right).nn}
          case Operator.Or       => '{$left.or($right).nn}
          case Operator.Xor      => '{$left.lanewise(VectorOperators.XOR.nn, $right).nn}

      case Value.Negation(inner) =>
        '{${vector(inner, lanes, constants)}.neg().nn}

      case Value.Complement(inner) =>
        '{${vector(inner, lanes, constants)}.not().nn}

      case Value.Blend(condition, affirmative, negative) =>
        ' {
            ${vector(negative, lanes, constants)}
            . blend(${vector(affirmative, lanes, constants)}, ${mask(condition, lanes, constants)})
            . nn
          }

  private def mask(condition: Condition, lanes: List[Expr[Bytes]], constants: List[Expr[Bytes]])
    ( using Quotes )
  :   Expr[Truths] =

    condition match
      case Condition.Compare(comparison, left0, right0) =>
        val left = vector(left0, lanes, constants)
        val right = vector(right0, lanes, constants)

        comparison match
          case Comparison.Equal =>
            '{$left.compare(VectorOperators.EQ.nn, $right).nn}

          case Comparison.Unequal =>
            '{$left.compare(VectorOperators.NE.nn, $right).nn}

          case Comparison.Less =>
            '{$left.compare(VectorOperators.LT.nn, $right).nn}

          case Comparison.LessOrEqual =>
            '{$left.compare(VectorOperators.LE.nn, $right).nn}

          case Comparison.Greater =>
            '{$left.compare(VectorOperators.GT.nn, $right).nn}

          case Comparison.GreaterOrEqual =>
            '{$left.compare(VectorOperators.GE.nn, $right).nn}

      case Condition.Conjunction(left, right) =>
        '{${mask(left, lanes, constants)}.and(${mask(right, lanes, constants)}).nn}

      case Condition.Disjunction(left, right) =>
        '{${mask(left, lanes, constants)}.or(${mask(right, lanes, constants)}).nn}

      case Condition.Inversion(inner) =>
        '{${mask(inner, lanes, constants)}.not().nn}

  def loop
    ( plan:         Plan,
      arrays:       List[Expr[scala.Array[Byte]]],
      targets:      List[Optional[Expr[scala.Array[Byte]^]]],
      offsets:      List[Expr[Int]],
      length:       Expr[Int],
      constants:    List[Expr[Byte]],
      accumulators: List[Variable[Int]],
      index:        Variable[Int],
      base:         Expr[Int] )
    ( using Quotes )
  :   Expr[Unit] =

    val reads = protointernal.used(plan)
    val proceed: Expr[Boolean] = protointernal.continuing(plan, accumulators).or('{true})

    // The reductions which accumulate a vector have a variable for it; the rest go straight
    // into the sequential loop's.
    def accumulate(reductions: List[Reduction], species: Expr[Species])
      ( body: List[Optional[Variable[Bytes]]] => Expr[Unit] )
    :   Expr[Unit] =

      reductions match
        case reduction :: tail =>
          val initial: Optional[Expr[Bytes]] = reduction match
            case Reduction.Sum(_)     => '{ByteVector.zero($species).nn}
            case Reduction.Minimum(_) => '{ByteVector.broadcast($species, 127.toByte).nn}
            case Reduction.Maximum(_) => '{ByteVector.broadcast($species, (-128).toByte).nn}
            case _                    => Unset

          initial.lay(accumulate(tail, species) { rest => body(Unset :: rest) }): initial =>
            protointernal.variable[Bytes, Unit](initial): accumulator =>
              accumulate(tail, species): rest => body(accumulator :: rest)

        case _ =>
          body(List())

    def iteration
      ( species:   Expr[Species],
        step:      Expr[Int],
        constants: List[Expr[Bytes]],
        vectors:   List[Optional[Variable[Bytes]]] )
    :   Expr[Unit] =

      val position = index.read

      def loads(lane: Int, arrays: List[Expr[scala.Array[Byte]]], offsets: List[Expr[Int]])
      :   List[Expr[Bytes]] =

        (arrays, offsets) match
          case (array :: arrays, offset :: offsets) =>
            val load: Expr[Bytes] =
              if List.has(reads, lane)
              then '{ByteVector.fromArray($species, $array, $offset + $position).nn}
              else '{ByteVector.zero($species).nn}

            load :: loads(lane + 1, arrays, offsets)

          case _ =>
            List()

      protointernal.lets[Bytes, Unit](loads(0, arrays, offsets)): lanes =>
        val values = List.map(plan.stores, store => vector(store.value, lanes, constants))

        def guard(store: Store): Expr[Truths] =
          store.condition.lay('{$species.maskAll(true).nn})(mask(_, lanes, constants))

        val guards: List[Expr[Truths]] = List.map(plan.stores, guard)

        protointernal.lets[Bytes, Unit](values): values =>
          protointernal.lets[Truths, Unit](guards): guards =>
            def writes(stores: List[Store], values: List[Expr[Bytes]], guards: List[Expr[Truths]])
            :   List[Expr[Unit]] =

              (stores, values, guards) match
                case (store :: stores, value :: values, guard :: guards) =>
                  val offset = List.at(offsets, store.lane)

                  val write: Expr[Unit] = List.at(targets, store.lane).lay('{()}): array =>
                    if store.condition.absent then '{$value.intoArray($array, $offset + $position)}
                    else '{$value.intoArray($array, $offset + $position, $guard)}

                  write :: writes(stores, values, guards)

                case _ =>
                  List()

            def updates
              ( reductions:   List[Reduction],
                accumulators: List[Variable[Int]],
                vectors:      List[Optional[Variable[Bytes]]] )
            :   List[Expr[Unit]] =

              (reductions, accumulators, vectors) match
                case (reduction :: reductions, accumulator :: accumulators, held :: vectors) =>
                  val current = accumulator.read

                  val update: Expr[Unit] = reduction match
                    case Reduction.Sum(value) =>
                      held.lay('{()}): held =>
                        held.assign('{${held.read}.add(${vector(value, lanes, constants)}).nn})

                    case Reduction.Minimum(value) =>
                      held.lay('{()}): held =>
                        held.assign('{${held.read}.min(${vector(value, lanes, constants)}).nn})

                    case Reduction.Maximum(value) =>
                      held.lay('{()}): held =>
                        held.assign('{${held.read}.max(${vector(value, lanes, constants)}).nn})

                    case Reduction.Count(condition) =>
                      accumulator.assign:
                        '{$current + ${mask(condition, lanes, constants)}.trueCount()}

                    case Reduction.Exists(condition) =>
                      ' {
                          if $current == 0 then
                            val hit: Int = ${mask(condition, lanes, constants)}.firstTrue()

                            if hit < $step
                            then ${accumulator.assign('{$base + $position + hit + 1})}
                        }

                    case Reduction.Forall(condition) =>
                      ' {
                          if $current == 0 then
                            val hit: Int =
                              ${mask(condition, lanes, constants)}.not().nn.firstTrue()

                            if hit < $step
                            then ${accumulator.assign('{$base + $position + hit + 1})}
                        }

                    case Reduction.First(condition) =>
                      ' {
                          if $current < 0 then
                            val hit: Int = ${mask(condition, lanes, constants)}.firstTrue()
                            if hit < $step then ${accumulator.assign('{$base + $position + hit})}
                        }

                    case Reduction.Last(condition) =>
                      ' {
                          val hit: Int = ${mask(condition, lanes, constants)}.lastTrue()
                          if hit >= 0 then ${accumulator.assign('{$base + $position + hit})}
                        }

                  update :: updates(reductions, accumulators, vectors)

                case _ =>
                  List()

            protointernal.sequence:
              List.concat
                ( writes(plan.stores, values, guards),
                  updates(plan.reductions, accumulators, vectors) )

    // What the vector accumulators hold goes into the sequential loop's when the vectors run
    // out.
    def settle
      ( reductions:   List[Reduction],
        accumulators: List[Variable[Int]],
        vectors:      List[Optional[Variable[Bytes]]] )
    :   List[Expr[Unit]] =

      (reductions, accumulators, vectors) match
        case (reduction :: reductions, accumulator :: accumulators, held :: vectors) =>
          val current = accumulator.read

          val settled: Expr[Unit] = held.lay('{()}): held =>
            reduction match
              case Reduction.Sum(_) =>
                accumulator.assign:
                  '{$current + ${held.read}.reduceLanes(VectorOperators.ADD.nn)}

              case Reduction.Minimum(_) =>
                accumulator.assign:
                  '{Math.min($current, ${held.read}.reduceLanes(VectorOperators.MIN.nn).toInt)}

              case Reduction.Maximum(_) =>
                accumulator.assign:
                  '{Math.max($current, ${held.read}.reduceLanes(VectorOperators.MAX.nn).toInt)}

              case _ =>
                '{()}

          settled :: settle(reductions, accumulators, vectors)

        case _ =>
          List()

    ' {
        val species: Species = ByteVector.SPECIES_PREFERRED.nn
        val step: Int = species.length()
        val bound: Int = species.loopBound($length)

        $ {
            val broadcasts: List[Expr[Bytes]] =
              List.map(constants, constant => '{ByteVector.broadcast(species, $constant).nn})

            protointernal.lets[Bytes, Unit](broadcasts): constants =>
              accumulate(plan.reductions, 'species): vectors =>
                ' {
                    while ${index.read} < bound && $proceed do
                      ${iteration('species, 'step, constants, vectors)}
                      ${index.assign('{${index.read} + step})}

                    ${protointernal.sequence(settle(plan.reductions, accumulators, vectors))}
                  }
          }
      }
