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

import jdk.incubator.vector.{ByteVector, DoubleVector, FloatVector, IntVector, LongVector,
    ShortVector, Vector, VectorMask, VectorOperators, VectorSpecies}

import anticipation.*
import gigantism.*
import vacuous.*

import protointernal.{Accumulator, Binder, Comparison, Condition, Kind, Operator, Plan,
    Reduction, Store, Value, Variable}

// The generator of vector kernels: a plan, written as a loop of Vector API instructions over as
// many whole vectors of the preferred width as the collections hold. It leaves `index` at the
// first element it has not dealt with, and what it has accumulated in the same variables the
// sequential loop goes on with, so the two are one loop in two strides.
//
// The instructions are those of `Vector`, which every kind of vector has, so that one
// generator serves every kind; a vector is taken as the class of its own kind only to be
// stored into an array or reduced to an element, which `Vector` cannot do. `boxed` is the type
// by which the Vector API names a kind's elements.
//
// Nothing here is run where a loop is: these are quotes, which become the body of an
// `internal.Kernel` in the class which uses the loop.
object Vectors:
  val generated: Boolean = true

  private def boxed(kind: Kind)(using Quotes): Type = kind match
    case Kind.Bytes   => Type[java.lang.Byte]
    case Kind.Shorts  => Type[java.lang.Short]
    case Kind.Ints    => Type[java.lang.Integer]
    case Kind.Longs   => Type[java.lang.Long]
    case Kind.Floats  => Type[java.lang.Float]
    case Kind.Doubles => Type[java.lang.Double]

  private def preferred[boxed: Lucid](kind: Kind)(using Quotes): Expr[VectorSpecies[boxed]] =
    val species: Term = kind match
      case Kind.Bytes   => '{ByteVector.SPECIES_PREFERRED.nn}.untyped
      case Kind.Shorts  => '{ShortVector.SPECIES_PREFERRED.nn}.untyped
      case Kind.Ints    => '{IntVector.SPECIES_PREFERRED.nn}.untyped
      case Kind.Longs   => '{LongVector.SPECIES_PREFERRED.nn}.untyped
      case Kind.Floats  => '{FloatVector.SPECIES_PREFERRED.nn}.untyped
      case Kind.Doubles => '{DoubleVector.SPECIES_PREFERRED.nn}.untyped

    species.narrow[VectorSpecies[boxed]].expr

  // A vector as the class of its kind.
  private def concrete[boxed: Lucid](kind: Kind, vector: Expr[Vector[boxed]])(using Quotes)
  :   Term =

    kind match
      case Kind.Bytes   => '{$vector.asInstanceOf[ByteVector]}.untyped
      case Kind.Shorts  => '{$vector.asInstanceOf[ShortVector]}.untyped
      case Kind.Ints    => '{$vector.asInstanceOf[IntVector]}.untyped
      case Kind.Longs   => '{$vector.asInstanceOf[LongVector]}.untyped
      case Kind.Floats  => '{$vector.asInstanceOf[FloatVector]}.untyped
      case Kind.Doubles => '{$vector.asInstanceOf[DoubleVector]}.untyped

  // An element in every lane of a vector.
  private def broadcast[boxed: Lucid]
    ( kind: Kind, species: Expr[VectorSpecies[boxed]], operand: Term )
    ( using Quotes )
  :   Expr[Vector[boxed]] =

    val made: Term = kind match
      case Kind.Bytes =>
        val shape = species.untyped.narrow[VectorSpecies[java.lang.Byte]].expr
        '{ByteVector.broadcast($shape, ${operand.narrow[Byte].expr}).nn}.untyped

      case Kind.Shorts =>
        val shape = species.untyped.narrow[VectorSpecies[java.lang.Short]].expr
        '{ShortVector.broadcast($shape, ${operand.narrow[Short].expr}).nn}.untyped

      case Kind.Ints =>
        val shape = species.untyped.narrow[VectorSpecies[java.lang.Integer]].expr
        '{IntVector.broadcast($shape, ${operand.narrow[Int].expr}).nn}.untyped

      case Kind.Longs =>
        val shape = species.untyped.narrow[VectorSpecies[java.lang.Long]].expr
        '{LongVector.broadcast($shape, ${operand.narrow[Long].expr}).nn}.untyped

      case Kind.Floats =>
        val shape = species.untyped.narrow[VectorSpecies[java.lang.Float]].expr
        '{FloatVector.broadcast($shape, ${operand.narrow[Float].expr}).nn}.untyped

      case Kind.Doubles =>
        val shape = species.untyped.narrow[VectorSpecies[java.lang.Double]].expr
        '{DoubleVector.broadcast($shape, ${operand.narrow[Double].expr}).nn}.untyped

    made.narrow[Vector[boxed]].expr

  // What a vector's lanes reduce to under an operator, as a value of the type its kind is
  // accumulated in.
  private def reduced[boxed: Lucid]
    ( kind:     Kind,
      vector:   Expr[Vector[boxed]],
      operator: Expr[VectorOperators.Associative],
      unsigned: Boolean = false )
    ( using Quotes )
  :   Term =

    protointernal.ranked
      ( kind, unsigned, concrete(kind, vector).call("reduceLanes".tt)(operator.untyped) )

  private def vector[boxed: Lucid]
    ( value: Value, lanes: List[Expr[Vector[boxed]]], constants: List[Expr[Vector[boxed]]] )
    ( using Quotes )
  :   Expr[Vector[boxed]] =

    value match
      case Value.Element(lane)   => List.at(lanes, lane)
      case Value.Constant(index) => List.at(constants, index)
      case Value.Extra(slot)     => List.at(lanes, List.size(lanes) - 1 - slot)

      case Value.Shifted(shift, inner, places) =>
        val operand = vector(inner, lanes, constants)
        val count: Expr[Long] = Expr(places.toLong)

        shift match
          case protointernal.Shift.Left =>
            '{$operand.lanewise(VectorOperators.LSHL.nn, $count).nn}

          case protointernal.Shift.Right =>
            '{$operand.lanewise(VectorOperators.ASHR.nn, $count).nn}

          case protointernal.Shift.Logical =>
            '{$operand.lanewise(VectorOperators.LSHR.nn, $count).nn}

      case Value.Binary(operator, left0, right0) =>
        val left = vector(left0, lanes, constants)
        val right = vector(right0, lanes, constants)

        operator match
          case Operator.Add      => '{$left.add($right).nn}
          case Operator.Subtract => '{$left.sub($right).nn}
          case Operator.Multiply => '{$left.mul($right).nn}
          case Operator.Divide   => '{$left.div($right).nn}
          case Operator.And      => '{$left.lanewise(VectorOperators.AND.nn, $right).nn}
          case Operator.Or       => '{$left.lanewise(VectorOperators.OR.nn, $right).nn}
          case Operator.Xor      => '{$left.lanewise(VectorOperators.XOR.nn, $right).nn}

      case Value.Negation(inner) =>
        '{${vector(inner, lanes, constants)}.neg().nn}

      case Value.Complement(inner) =>
        '{${vector(inner, lanes, constants)}.lanewise(VectorOperators.NOT.nn).nn}

      case Value.Blend(condition, affirmative, negative) =>
        ' {
            ${vector(negative, lanes, constants)}
            . blend(${vector(affirmative, lanes, constants)}, ${mask(condition, lanes, constants)})
            . nn
          }

      // Which of the elements are there is for whatever reduces or stores them to say.
      case Value.Filtered(inner, _) =>
        vector(inner, lanes, constants)

  private def mask[boxed: Lucid]
    ( condition: Condition,
      lanes:     List[Expr[Vector[boxed]]],
      constants: List[Expr[Vector[boxed]]] )
    ( using Quotes )
  :   Expr[VectorMask[boxed]] =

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

          case Comparison.Lower =>
            '{$left.compare(VectorOperators.ULT.nn, $right).nn}

          case Comparison.LowerOrEqual =>
            '{$left.compare(VectorOperators.ULE.nn, $right).nn}

          case Comparison.Higher =>
            '{$left.compare(VectorOperators.UGT.nn, $right).nn}

          case Comparison.HigherOrEqual =>
            '{$left.compare(VectorOperators.UGE.nn, $right).nn}

      case Condition.Conjunction(left, right) =>
        '{${mask(left, lanes, constants)}.and(${mask(right, lanes, constants)}).nn}

      case Condition.Disjunction(left, right) =>
        '{${mask(left, lanes, constants)}.or(${mask(right, lanes, constants)}).nn}

      case Condition.Inversion(inner) =>
        '{${mask(inner, lanes, constants)}.not().nn}

  private def width(kind: Kind): Int = protointernal.width(kind)

  // How many elements a preferred vector of a kind holds.
  private def capacity(kind: Kind)(using Quotes): Expr[Int] = kind match
    case Kind.Bytes   => '{ByteVector.SPECIES_PREFERRED.nn.length()}
    case Kind.Shorts  => '{ShortVector.SPECIES_PREFERRED.nn.length()}
    case Kind.Ints    => '{IntVector.SPECIES_PREFERRED.nn.length()}
    case Kind.Longs   => '{LongVector.SPECIES_PREFERRED.nn.length()}
    case Kind.Floats  => '{FloatVector.SPECIES_PREFERRED.nn.length()}
    case Kind.Doubles => '{DoubleVector.SPECIES_PREFERRED.nn.length()}

  // How many elements a loop whose collections are of several kinds takes at each step: as
  // many as a preferred vector of the widest of them holds, so that every kind has a vector
  // of at least that many lanes; and no more than a vector of 512 bits holds of the widest,
  // which is the largest there is a name for.
  private def stride(kinds: List[Kind])(using Quotes): Expr[Int] =
    def least(kinds: List[Kind]): Expr[Int] = kinds match
      case kind :: Nil  => capacity(kind)
      case kind :: tail => '{Math.min(${capacity(kind)}, ${least(tail)})}
      case _            => '{1}

    def widest(kinds: List[Kind], most: Int): Int = kinds match
      case kind :: tail => widest(tail, if width(kind) > most then width(kind) else most)
      case _            => most

    '{Math.min(${least(kinds)}, ${Expr(512/widest(kinds, 8))})}

  // The smallest vector of a kind which has at least a number of lanes. It is chosen from
  // the ones which have names, by a number which is fixed for the machine, so that it is
  // as constant to the JIT compiler as the preferred one is.
  private def narrowest[boxed: Lucid](kind: Kind, lanes: Expr[Int])(using Quotes)
  :   Expr[VectorSpecies[boxed]] =

    val bits: Expr[Int] = '{$lanes*${Expr(width(kind))}}

    def among[species: Lucid]
      ( small: Expr[species], medium: Expr[species], large: Expr[species], huge: Expr[species] )
    :   Term =

      val chosen: Expr[species] =
        ' {
            if $bits <= 64 then $small else if $bits <= 128 then $medium
            else if $bits <= 256 then $large
            else $huge
          }

      chosen.untyped

    val species: Term = kind match
      case Kind.Bytes =>
        among
          ( '{ByteVector.SPECIES_64.nn},
            '{ByteVector.SPECIES_128.nn},
            '{ByteVector.SPECIES_256.nn},
            '{ByteVector.SPECIES_512.nn} )

      case Kind.Shorts =>
        among
          ( '{ShortVector.SPECIES_64.nn},
            '{ShortVector.SPECIES_128.nn},
            '{ShortVector.SPECIES_256.nn},
            '{ShortVector.SPECIES_512.nn} )

      case Kind.Ints =>
        among
          ( '{IntVector.SPECIES_64.nn},
            '{IntVector.SPECIES_128.nn},
            '{IntVector.SPECIES_256.nn},
            '{IntVector.SPECIES_512.nn} )

      case Kind.Longs =>
        among
          ( '{LongVector.SPECIES_64.nn},
            '{LongVector.SPECIES_128.nn},
            '{LongVector.SPECIES_256.nn},
            '{LongVector.SPECIES_512.nn} )

      case Kind.Floats =>
        among
          ( '{FloatVector.SPECIES_64.nn},
            '{FloatVector.SPECIES_128.nn},
            '{FloatVector.SPECIES_256.nn},
            '{FloatVector.SPECIES_512.nn} )

      case Kind.Doubles =>
        among
          ( '{DoubleVector.SPECIES_64.nn},
            '{DoubleVector.SPECIES_128.nn},
            '{DoubleVector.SPECIES_256.nn},
            '{DoubleVector.SPECIES_512.nn} )

    species.narrow[VectorSpecies[boxed]].expr

  // A vector of one kind as the vector of another which the conversion of each element
  // gives: the first lanes of it, as many as the two have in common. The instructions are
  // those of the primitives' own conversions. An unsigned whole number is widened by the
  // instruction which fills with noughts; to a float or a double, it is converted as the
  // signed number with its bits, and then put right where that was negative, as
  // `protointernal.converted` does with one element.
  private def convert[origin: Lucid, target: Lucid]
    ( vector:   Expr[Vector[origin]],
      from:     Kind,
      unsigned: Boolean,
      to:       Kind,
      species:  Expr[VectorSpecies[target]] )
    ( using Quotes )
  :   Expr[Vector[target]] =

    def cast: Expr[Vector[target]] = '{$vector.castShape($species, 0).nn}

    def extended(operator: Expr[Any]): Expr[Vector[target]] =
      ' {
          val conversion: VectorOperators.Conversion[origin, target] =
            $operator.asInstanceOf[VectorOperators.Conversion[origin, target]]

          $vector.convertShape(conversion, $species, 0).nn
        }

    def widened: Expr[Vector[target]] = (from, to) match
      case (Kind.Bytes, Kind.Shorts) => extended('{VectorOperators.ZERO_EXTEND_B2S.nn})
      case (Kind.Bytes, Kind.Ints)   => extended('{VectorOperators.ZERO_EXTEND_B2I.nn})
      case (Kind.Bytes, Kind.Longs)  => extended('{VectorOperators.ZERO_EXTEND_B2L.nn})
      case (Kind.Shorts, Kind.Ints)  => extended('{VectorOperators.ZERO_EXTEND_S2I.nn})
      case (Kind.Shorts, Kind.Longs) => extended('{VectorOperators.ZERO_EXTEND_S2L.nn})
      case (Kind.Ints, Kind.Longs)   => extended('{VectorOperators.ZERO_EXTEND_I2L.nn})
      case _                         => cast

    if !unsigned then cast
    else if !protointernal.floating(to) then widened
    else
      val excess: Term =
        if to == Kind.Floats then Expr(Math.pow(2.0, width(from).toDouble).toFloat).term
        else Expr(Math.pow(2.0, width(from).toDouble)).term

      val nought: Term = protointernal.integral(to, 0)

      ' {
          val signed: Vector[target] = $cast

          val negative: VectorMask[target] =
            signed.compare(VectorOperators.LT.nn, ${broadcast(to, species, nought)}).nn

          signed.add(${broadcast(to, species, excess)}, negative).nn
        }

  // Whether a vector kernel can be generated for a loop whose collections are of more
  // than one kind.
  val widths: Boolean = true

  def loop[element: Lucid]
    ( plan:         Plan,
      arrays:       List[Term],
      targets:      List[Optional[Term]],
      offsets:      List[Expr[Int]],
      length:       Expr[Int],
      constants:    List[Expr[element]],
      accumulators: List[Accumulator],
      index:        Variable[Int],
      base:         Expr[Int] )
    ( using Quotes )
  :   Expr[Unit] =

    boxed(plan.kind).absolve match
      case '[boxed] =>
        generate[element, boxed]
          ( plan, arrays, targets, offsets, length, constants, accumulators, index, base )

  private def generate[element: Lucid, boxed: Lucid]
    ( plan:         Plan,
      arrays:       List[Term],
      targets:      List[Optional[Term]],
      offsets:      List[Expr[Int]],
      length:       Expr[Int],
      constants:    List[Expr[element]],
      accumulators: List[Accumulator],
      index:        Variable[Int],
      base:         Expr[Int] )
    ( using Quotes )
  :   Expr[Unit] =

    val kind: Kind = plan.kind
    val reads = protointernal.used(plan)
    val proceed: Expr[Boolean] = protointernal.continuing(plan, accumulators).or('{true})

    // What the kernel of a loop whose collections are of more than one kind has beside a
    // vector to work in. `lanes` is how many elements a step takes, which is as many as the
    // widest kind's vector holds. A vector of a narrower kind may have more lanes than that,
    // of which only the first `lanes` are the loop's: `valid` is the mask of those in the
    // vector the loop works in, and `junk` whether it has any others. `slack` is how far
    // beyond its step the longest vector reaches, which the loop must stop short of the end
    // by; and `species` is the vector of each other kind.
    case class Mixing
      ( lanes:   Expr[Int],
        valid:   Expr[VectorMask[boxed]],
        junk:    Expr[Boolean],
        slack:   Expr[Int],
        species: List[(Kind, Term)] )

    // The kinds of the collections which are not of the kind the loop works in.
    def foreign(binders: List[Binder], found: List[Kind]): List[Kind] = binders match
      case head :: tail =>
        if head.kind == kind || List.has(found, head.kind) then foreign(tail, found)
        else foreign(tail, head.kind :: found)

      case _ =>
        found

    // The reductions which accumulate a vector have a variable for it; the rest go straight
    // into the sequential loop's.
    def accumulate(reductions: List[Reduction], species: Expr[VectorSpecies[boxed]])
      ( body: List[Optional[Variable[Vector[boxed]]]] => Expr[Unit] )
    :   Expr[Unit] =

      reductions match
        case reduction :: tail =>
          val initial: Optional[Expr[Vector[boxed]]] = reduction match
            // Made by the kind's own `broadcast`, as every vector here is which is not
            // loaded: the zero which a species keeps is an object on the heap, and a
            // variable which begins as one is a vector on the heap at every step.
            case Reduction.Sum(_) =>
              broadcast(kind, species, protointernal.integral(kind, 0))

            case Reduction.Minimum(_) =>
              broadcast(kind, species, protointernal.extremity(kind, true, plan.unsigned))

            case Reduction.Maximum(_) =>
              broadcast(kind, species, protointernal.extremity(kind, false, plan.unsigned))

            case _ =>
              Unset

          initial.lay(accumulate(tail, species) { rest => body(Unset :: rest) }): initial =>
            protointernal.variable[Vector[boxed], Unit](initial): accumulator =>
              accumulate(tail, species): rest => body(accumulator :: rest)

        case _ =>
          body(List())

    def iteration
      ( species:   Expr[VectorSpecies[boxed]],
        step:      Expr[Int],
        constants: List[Expr[Vector[boxed]]],
        vectors:   List[Optional[Variable[Vector[boxed]]]],
        mixing:    Optional[Mixing],
        tables:    List[Expr[Vector[boxed]]] )
    :   Expr[Unit] =

      val position = index.read

      // A mask, of the lanes which are the loop's alone.
      def confined(mask: Expr[VectorMask[boxed]]): Expr[VectorMask[boxed]] =
        mixing.lay(mask): mixing => '{$mask.and(${mixing.valid}).nn}

      // The vector of another kind than the loop works in.
      def other(sort: Kind): Term =
        def recur(known: List[(Kind, Term)]): Term = known match
          case (found, term) :: tail => if found == sort then term else recur(tail)
          case _                     => species.untyped

        recur(mixing.lay(List())(_.species))

      // A vector of a collection's elements, as one of the kind the loop works in: loaded
      // as a vector of their own kind and converted, if that is another.
      def fetched(lane: Int, array: Term, place: Expr[Int]): Expr[Vector[boxed]] =
        val (sort, order) = protointernal.laneKind(plan, lane)

        if sort == kind then '{$species.fromArray(${array.narrow[AnyRef].expr}, $place).nn}
        else Vectors.boxed(sort).absolve match
          case '[origin] =>
            val from: Expr[VectorSpecies[origin]] = other(sort).narrow[VectorSpecies[origin]].expr

            val loaded: Expr[Vector[origin]] =
              '{$from.fromArray(${array.narrow[AnyRef].expr}, $place).nn}

            convert[origin, boxed](loaded, sort, order, kind, species)

      def loads(lane: Int, arrays: List[Term], offsets: List[Expr[Int]])
      :   List[Expr[Vector[boxed]]] =

        (arrays, offsets) match
          case (array :: arrays, offset :: offsets) =>
            val load: Expr[Vector[boxed]] =
              if List.has(reads, lane) then fetched(lane, array, '{$offset + $position})
              else broadcast(kind, species, protointernal.integral(kind, 0))

            load :: loads(lane + 1, arrays, offsets)

          case _ =>
            List()

      // The positions of a vector's elements are that of its first in every lane, with the
      // number of each lane added to it. A neighbor is loaded as a vector from as far along
      // as its distance, and the loop keeps to the positions at which the whole of every such
      // vector is within it.
      def extra(extra: protointernal.Extra): Expr[Vector[boxed]] = extra match
        case protointernal.Extra.Position =>
          val first: Term = protointernal.positional(kind, '{$base + $position})
          '{${broadcast(kind, species, first)}.addIndex(1).nn}

        case protointernal.Extra.Neighbor(lane, shift) =>
          fetched(lane, List.at(arrays, lane), '{${List.at(offsets, lane)} + $position + $shift})

        // Worked out below, from the lanes which are there by then.
        case protointernal.Extra.Lookup(_, _) | protointernal.Extra.Running(_) =>
          broadcast(kind, species, protointernal.integral(kind, 0))

      val every: List[Expr[Vector[boxed]]] =
        List.concat
          ( loads(0, arrays, offsets),
            protointernal.reversed(List.map(plan.extras, extra), List()) )

      // An extra which is made from other lanes, as a vector of the lanes so far. An element
      // is looked up in a table by the instruction which chooses the lanes of one vector by
      // the numbers in another: the table is the one, and the low four bits of each element
      // the other.
      def derived(extra: protointernal.Extra, slot: Int, lanes: List[Expr[Vector[boxed]]])
      :   Optional[Expr[Vector[boxed]]] =

        extra match
          // The running totals of a vector's elements are made in as many steps as double
          // one to its length: at each, every lane is added to the one as far below it as the
          // step, so that it has the sum of twice as many as before. The total up to the
          // vector is then added to every lane, and the last lane is the total up to the next.
          case protointernal.Extra.Running(value) =>
            val state: Accumulator = List.at(accumulators, protointernal.tally(plan, slot))
            val addend: Expr[Vector[boxed]] = vector(value, lanes, constants)
            val carried: Expr[Vector[boxed]] = broadcast(kind, species, state.held)

            ' {
                var sums: Vector[boxed] = $addend
                var reach: Int = 1

                while reach < $step do
                  sums = sums.add(sums.unslice(reach)).nn
                  reach = reach*2

                val totals: Vector[boxed] = sums.add($carried).nn

                $ {
                    state.hold:
                      concrete(kind, 'totals).call("lane".tt)('{$step - 1}.untyped)
                  }

                totals
              }

          case protointernal.Extra.Lookup(table, index) =>
            val entries: Expr[Vector[boxed]] = List.at(tables, table)
            val operand: Expr[Vector[boxed]] = vector(index, lanes, constants)
            val nibbles = '{$operand.lanewise(VectorOperators.AND.nn, 15L).nn}
            '{$nibbles.selectFrom($entries).nn}

          case _ =>
            Unset

      def staged(basic: List[Expr[Vector[boxed]]])
        ( body: List[Expr[Vector[boxed]]] => Expr[Unit] )
      :   Expr[Unit] =

        def recur(extras: List[protointernal.Extra], slot: Int, lanes: List[Expr[Vector[boxed]]])
        :   Expr[Unit] =

          extras match
            case extra :: tail =>
              derived(extra, slot, lanes).lay(recur(tail, slot + 1, lanes)): made =>
                protointernal.let[Vector[boxed], Unit](made): value =>
                  val place: Int = List.size(lanes) - 1 - slot
                  recur(tail, slot + 1, protointernal.replaced(lanes, place, value))

            case _ =>
              body(lanes)

        protointernal.lets[Vector[boxed], Unit](basic)(recur(plan.extras, 0, _))

      staged(every): lanes =>
        val values = List.map(plan.stores, store => vector(store.value, lanes, constants))

        def guard(store: Store): Expr[VectorMask[boxed]] =
          confined(store.condition.lay('{$species.maskAll(true).nn})(mask(_, lanes, constants)))

        val guards: List[Expr[VectorMask[boxed]]] = List.map(plan.stores, guard)

        protointernal.lets[Vector[boxed], Unit](values): values =>
          protointernal.lets[VectorMask[boxed], Unit](guards): guards =>
            def writes
              ( stores: List[Store],
                values: List[Expr[Vector[boxed]]],
                guards: List[Expr[VectorMask[boxed]]] )
            :   List[Expr[Unit]] =

              (stores, values, guards) match
                case (store :: stores, value :: values, guard :: guards) =>
                  val offset = List.at(offsets, store.lane)
                  val place: Term = '{$offset + $position}.untyped

                  val (sort, _) = protointernal.laneKind(plan, store.lane)

                  val write: Expr[Unit] = List.at(targets, store.lane).lay('{()}): array =>
                    def whole: Term = concrete(kind, value).call("intoArray".tt)(array, place)

                    def partial: Term =
                      concrete(kind, value).call("intoArray".tt)(array, place, guard.untyped)

                    // A store into a collection of another kind is of the vector converted
                    // to that kind, under the same lanes of it. Its mask is made again from
                    // the bits of the one the loop works in, since the two vectors need not
                    // have as many lanes as each other.
                    def elsewhere(mixing: Mixing): Term = Vectors.boxed(sort).absolve match
                      case '[target] =>
                        val into: Expr[VectorSpecies[target]] =
                          other(sort).narrow[VectorSpecies[target]].expr

                        val suited: Expr[Vector[target]] =
                          convert[boxed, target](value, kind, plan.unsigned, sort, into)

                        val reach: Expr[VectorMask[target]] =
                          '{VectorMask.fromLong($into, $guard.toLong()).nn}

                        val all: Expr[Unit] =
                          concrete[target](sort, suited).call("intoArray".tt)(array, place)
                          . narrow[Unit].expr

                        val some: Expr[Unit] =
                          concrete[target](sort, suited)
                          . call("intoArray".tt)(array, place, reach.untyped)
                          . narrow[Unit].expr

                        if store.condition.present then some.untyped
                        else '{if $into.length() > ${mixing.lanes} then $some else $all}.untyped

                    // A store by a loop whose vectors may have lanes which are not its own
                    // is of its own lanes alone, which the guard has been confined to.
                    def simply: Term = if store.condition.absent then whole else partial

                    def placed: Term = mixing.lay(simply): mixing =>
                      if sort != kind then elsewhere(mixing)
                      else if store.condition.present then partial
                      else
                        val all: Expr[Unit] = whole.narrow[Unit].expr
                        val some: Expr[Unit] = partial.narrow[Unit].expr
                        '{if ${mixing.junk} then $some else $all}.untyped

                    // The elements which are kept are brought to the front of the vector,
                    // and the whole of it is stored after those kept before. What follows
                    // them in it is written over by the next store, or is past the end of
                    // what the loop will say it kept; and it is within the array, since no
                    // more can have been kept than the loop has passed.
                    val stored: Term = store.packed.lay(placed): slot =>
                      val kept: Expr[Int] = List.at(accumulators, slot).count

                      concrete(kind, '{$value.compress($guard).nn})
                      . call("intoArray".tt)(array, '{$offset + $kept}.untyped)

                    stored.narrow[Unit].expr

                  write :: writes(stores, values, guards)

                case _ =>
                  List()

            // A value as a vector, with `neutral` in the place of every element which a
            // filter leaves out.
            def sieved(value: Value, neutral: Term): Expr[Vector[boxed]] =
              val operand = vector(value, lanes, constants)

              // The lanes which are not the loop's own are left out as a filter's are.
              val only: Optional[Expr[VectorMask[boxed]]] =
                protointernal.sifted(value).lay(mixing.let(_.valid)): condition =>
                  confined(mask(condition, lanes, constants))

              only.lay(operand): only =>
                '{${broadcast(kind, species, neutral)}.blend($operand, $only).nn}

            def updates
              ( reductions:   List[Reduction],
                accumulators: List[Accumulator],
                vectors:      List[Optional[Variable[Vector[boxed]]]] )
            :   List[Expr[Unit]] =

              (reductions, accumulators, vectors) match
                case (reduction :: reductions, accumulator :: accumulators, held :: vectors) =>
                  val current = accumulator.count

                  val update: Expr[Unit] = reduction match
                    // A filtered lane is accumulated as a vector in which the elements
                    // which do not satisfy its condition have given way to one which
                    // changes nothing: nought in a sum, and the bound the accumulator began
                    // at in a least or a greatest. The choice is made before the
                    // accumulation, and so is not one more step between each accumulation
                    // and the next.
                    case Reduction.Sum(value) =>
                      held.lay('{()}): held =>
                        val operand = sieved(value, protointernal.integral(kind, 0))
                        held.assign('{${held.read}.add($operand).nn})

                    // The least and greatest of unsigned elements have instructions of
                    // their own.
                    case Reduction.Minimum(value) =>
                      held.lay('{()}): held =>
                        val operand =
                          sieved(value, protointernal.extremity(kind, true, plan.unsigned))

                        if !plan.unsigned then held.assign('{${held.read}.min($operand).nn}) else
                          held.assign:
                            '{${held.read}.lanewise(VectorOperators.UMIN.nn, $operand).nn}

                    case Reduction.Maximum(value) =>
                      held.lay('{()}): held =>
                        val operand =
                          sieved(value, protointernal.extremity(kind, false, plan.unsigned))

                        if !plan.unsigned then held.assign('{${held.read}.max($operand).nn}) else
                          held.assign:
                            '{${held.read}.lanewise(VectorOperators.UMAX.nn, $operand).nn}

                    case Reduction.Count(condition) =>
                      accumulator.put:
                        '{$current + ${confined(mask(condition, lanes, constants))}.trueCount()}

                    case Reduction.Exists(condition) =>
                      ' {
                          if $current == 0 then
                            val hit: Int =
                              ${confined(mask(condition, lanes, constants))}.firstTrue()

                            if hit < $step then ${accumulator.put('{$base + $position + hit + 1})}
                        }

                    case Reduction.Forall(condition) =>
                      ' {
                          if $current == 0 then
                            val unmet: VectorMask[boxed] =
                              ${confined('{${mask(condition, lanes, constants)}.not().nn})}

                            val hit: Int = unmet.firstTrue()

                            if hit < $step then ${accumulator.put('{$base + $position + hit + 1})}
                        }

                    case Reduction.First(condition) =>
                      ' {
                          if $current < 0 then
                            val hit: Int =
                              ${confined(mask(condition, lanes, constants))}.firstTrue()

                            if hit < $step then ${accumulator.put('{$base + $position + hit})}
                        }

                    case Reduction.Last(condition) =>
                      ' {
                          val hit: Int =
                            ${confined(mask(condition, lanes, constants))}.lastTrue()

                          if hit >= 0 then ${accumulator.put('{$base + $position + hit})}
                        }

                  update :: updates(reductions, accumulators, vectors)

                case _ =>
                  List()

            // The positions of the elements of this vector which are being located are
            // read from the bits of its mask, and go after those found before it, of which
            // the count is taken before these are added to it.
            val placed: List[Expr[Unit]] = plan.located.lay(List()): locating =>
              locating.target.lay(List()): target =>
                val found: Expr[Int] = List.at(accumulators, locating.slot).count
                val bits = '{${confined(mask(locating.condition, lanes, constants))}.toLong()}
                List('{phalanx.internal.scatter($bits, $base + $position, $target, $found)})

            // The bits of this vector's mask are the bits of its elements in the map.
            val marked: List[Expr[Unit]] = plan.charted.lay(List()): charting =>
              charting.target.lay(List()): target =>
                val bits = '{${confined(mask(charting.condition, lanes, constants))}.toLong()}
                List('{phalanx.internal.imprint($bits, $base + $position, $target)})

            protointernal.sequence:
              List.concat
                ( List.concat
                    ( writes(plan.stores, values, guards), List.concat(placed, marked) ),
                  updates(plan.reductions, accumulators, vectors) )

    // Whether there is another whole vector to take. A loop which reads neighbors ahead of
    // the position stops as far short of the end as they reach, and one which reads them
    // behind it did not begin at the start, so its vectors are not counted from there.
    def more(bound: Expr[Int], step: Expr[Int], mixing: Optional[Mixing]): Expr[Boolean] =
      def reaching: Expr[Boolean] = plan.margin.lay('{${index.read} < $bound}): (behind, ahead) =>
        '{${index.read} + $step <= $length - $ahead}

      // A loop whose vectors are of several kinds stops short of the end by as much as the
      // longest of them reaches beyond a step, too.
      mixing.lay(reaching): mixing =>
        val ahead: Expr[Int] = plan.margin.lay('{0})(_(1))
        '{${index.read} + $step + ${mixing.slack} <= $length - $ahead}

    // What the vector accumulators hold goes into the sequential loop's when the vectors run
    // out.
    def settle
      ( reductions:   List[Reduction],
        accumulators: List[Accumulator],
        vectors:      List[Optional[Variable[Vector[boxed]]]] )
    :   List[Expr[Unit]] =

      (reductions, accumulators, vectors) match
        case (reduction :: reductions, accumulator :: accumulators, held :: vectors) =>
          val settled: Expr[Unit] = held.lay('{()}): held =>
            reduction match
              case Reduction.Sum(_) =>
                val sum: Term = reduced(kind, held.read, '{VectorOperators.ADD.nn})
                accumulator.hold(accumulator.held.call("+".tt)(sum))

              case Reduction.Minimum(_) =>
                val least: Term =
                  if !plan.unsigned then reduced(kind, held.read, '{VectorOperators.MIN.nn})
                  else reduced(kind, held.read, '{VectorOperators.UMIN.nn}, true)

                accumulator.hold(protointernal.extreme(kind, false, accumulator.held, least))

              case Reduction.Maximum(_) =>
                val greatest: Term =
                  if !plan.unsigned then reduced(kind, held.read, '{VectorOperators.MAX.nn})
                  else reduced(kind, held.read, '{VectorOperators.UMAX.nn}, true)

                accumulator.hold(protointernal.extreme(kind, true, accumulator.held, greatest))

              case _ =>
                '{()}

          settled :: settle(reductions, accumulators, vectors)

        case _ =>
          List()

    def looping
      ( species: Expr[VectorSpecies[boxed]],
        step:    Expr[Int],
        bound:   Expr[Int],
        mixing:  Optional[Mixing] )
    :   Expr[Unit] =

      val broadcasts: List[Expr[Vector[boxed]]] =
        List.map(constants, constant => broadcast(kind, species, constant.untyped))

      // Each table is a vector, loaded once: its array is long enough for one of any width.
      def entries(table: protointernal.Table): Expr[Vector[boxed]] =
        val loaded: Optional[Expr[Vector[boxed]]] = table.array.let: array =>
          table.offset.let: offset =>
            '{$species.fromArray(${array.narrow[AnyRef].expr}, $offset).nn}

        loaded.or(broadcast(kind, species, protointernal.integral(kind, 0)))

      protointernal.lets[Vector[boxed], Unit](broadcasts): constants =>
        protointernal.lets[Vector[boxed], Unit](List.map(plan.tables, entries)): tables =>
          accumulate(plan.reductions, species): vectors =>
            ' {
                while ${more(bound, step, mixing)} && $proceed do
                  ${iteration(species, step, constants, vectors, mixing, tables)}
                  ${index.assign('{${index.read} + $step})}

                ${protointernal.sequence(settle(plan.reductions, accumulators, vectors))}
              }

    // The vector of each other kind, and the lanes of the longest of them all.
    def others(kinds: List[Kind], lanes: Expr[Int], done: List[(Kind, Term)], longest: Expr[Int])
      ( body: (List[(Kind, Term)], Expr[Int]) => Expr[Unit] )
    :   Expr[Unit] =

      kinds match
        case sort :: tail =>
          Vectors.boxed(sort).absolve match
            case '[other] =>
              protointernal.let[VectorSpecies[other], Unit](narrowest[other](sort, lanes)):
                species =>
                  others
                    ( tail,
                      lanes,
                      (sort, species.untyped) :: done,
                      '{Math.max($longest, $species.length())} )
                    ( body )

        case _ =>
          body(done, longest)

    if !protointernal.mixed(plan) then
      ' {
          val species: VectorSpecies[boxed] = ${preferred[boxed](kind)}
          val step: Int = species.length()
          val bound: Int = species.loopBound($length)
          ${looping('species, 'step, 'bound, Unset)}
        }
    else
      val kinds: List[Kind] = foreign(plan.binders, List())

      ' {
          val lanes: Int = ${stride(kind :: kinds)}
          val species: VectorSpecies[boxed] = ${narrowest[boxed](kind, 'lanes)}
          val valid: VectorMask[boxed] = species.indexInRange(0, lanes).nn
          val junk: Boolean = species.length() > lanes

          $ {
              others(kinds, 'lanes, List(), '{species.length()}): (species0, longest) =>
                ' {
                    val slack: Int = $longest - lanes

                    $ {
                        looping
                          ( 'species,
                            'lanes,
                            '{0},
                            Mixing('lanes, 'valid, 'junk, 'slack, species0) )
                      }
                  }
            }
        }
