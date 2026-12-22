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

import java.lang.foreign.MemorySegment
import java.nio.ByteOrder

import scala.quoted.{Expr, Quotes}

import jdk.incubator.vector.{ByteVector, DoubleVector, FloatVector, IntVector, LongVector,
    ShortVector, Vector, VectorMask, VectorOperators, VectorShuffle, VectorSpecies}

import anticipation.*
import denominative.{protointernal as _, *}
import gigantism.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*
import murmuration.to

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

  // How many vectors a table is loaded as.
  private def pieces(table: protointernal.Table): Int = if table.bits <= 4 then 1 else 4

  // Where the vectors of a loop's table of that number start, among those of all its tables.
  private def placed(plan: protointernal.Plan, table: Int): Int =
    def recur(index: Int, total: Int): Int =
      if index >= table then total
      else recur(index + 1, total + pieces(plan.tables.at(index.z).or(protointernal.unplanned)))

    recur(0, 0)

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
      case Kind.Bytes   => '{scala.Universal.cast[ByteVector]($vector)}.untyped
      case Kind.Shorts  => '{scala.Universal.cast[ShortVector]($vector)}.untyped
      case Kind.Ints    => '{scala.Universal.cast[IntVector]($vector)}.untyped
      case Kind.Longs   => '{scala.Universal.cast[LongVector]($vector)}.untyped
      case Kind.Floats  => '{scala.Universal.cast[FloatVector]($vector)}.untyped
      case Kind.Doubles => '{scala.Universal.cast[DoubleVector]($vector)}.untyped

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
  // The instruction which combines lanes as a bitwise reduction does: one which is associative,
  // and so also folds a vector into one element.
  private def bitwise(operator: Operator)(using Quotes): Expr[VectorOperators.Associative] =
    operator match
      case Operator.And => '{VectorOperators.AND.nn}
      case Operator.Or  => '{VectorOperators.OR.nn}
      case _            => '{VectorOperators.XOR.nn}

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
    ( value: Value, lanes: Sequence[Expr[Vector[boxed]]], constants: Sequence[Expr[Vector[boxed]]] )
    ( using Quotes )
  :   Expr[Vector[boxed]] =

    value match
      case Value.Element(lane)   => lanes.at(lane.z).or(protointernal.unplanned)
      case Value.Constant(index) => constants.at(index.z).or(protointernal.unplanned)
      case Value.Extra(slot)     => lanes.at((lanes.size - 1 - slot).z).or(protointernal.unplanned)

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

          case protointernal.Shift.RotateLeft =>
            '{$operand.lanewise(VectorOperators.ROL.nn, $count).nn}

          case protointernal.Shift.RotateRight =>
            '{$operand.lanewise(VectorOperators.ROR.nn, $count).nn}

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
          case Operator.Least    => '{$left.lanewise(VectorOperators.MIN.nn, $right).nn}
          case Operator.Greatest => '{$left.lanewise(VectorOperators.MAX.nn, $right).nn}

          case Operator.UnsignedLeast =>
            '{$left.lanewise(VectorOperators.UMIN.nn, $right).nn}

          case Operator.UnsignedGreatest =>
            '{$left.lanewise(VectorOperators.UMAX.nn, $right).nn}

          case Operator.SaturatingAdd =>
            '{$left.lanewise(VectorOperators.SADD.nn, $right).nn}

          case Operator.SaturatingSubtract =>
            '{$left.lanewise(VectorOperators.SSUB.nn, $right).nn}

          case Operator.UnsignedSaturatingAdd =>
            '{$left.lanewise(VectorOperators.SUADD.nn, $right).nn}

          case Operator.UnsignedSaturatingSubtract =>
            '{$left.lanewise(VectorOperators.SUSUB.nn, $right).nn}

      case Value.Negation(inner) =>
        '{${vector(inner, lanes, constants)}.neg().nn}

      case Value.Complement(inner) =>
        '{${vector(inner, lanes, constants)}.lanewise(VectorOperators.NOT.nn).nn}

      case Value.Absolute(inner) =>
        '{${vector(inner, lanes, constants)}.lanewise(VectorOperators.ABS.nn).nn}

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
      lanes:     Sequence[Expr[Vector[boxed]]],
      constants: Sequence[Expr[Vector[boxed]]] )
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

  // How many positions a loop whose vectors are not all of one shape takes at each step. Each
  // kind is given with the size of the largest groups in which a collection of it is taken,
  // which is one if none is: a preferred vector of the kind holds that many groups, and the
  // step is the least of those, so that every collection has a vector which holds a step's
  // worth of it; and no more than a vector of 512 bits holds, which is the largest there is
  // a name for.
  private def step(kinds: List[(Kind, Int)])(using Quotes): Expr[Int] =
    def held(kind: Kind, group: Int): Expr[Int] =
      '{Math.min(${capacity(kind)}, ${Expr(512/width(kind))})/${Expr(group)}}

    kinds match
      case (kind, group) :: Nil  => held(kind, group)
      case (kind, group) :: tail => '{Math.min(${held(kind, group)}, ${step(tail)})}
      case _                     => '{1}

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
            scala.Universal.cast[VectorOperators.Conversion[origin, target]]($operator)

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
      arrays:       Sequence[Term],
      targets:      Sequence[Optional[Term]],
      offsets:      Sequence[Expr[Int]],
      length:       Expr[Int],
      constants:    Sequence[Expr[element]],
      accumulators: Sequence[Accumulator],
      index:        Variable[Int],
      base:         Expr[Int],
      memories:     Sequence[Optional[Term]] )
    ( using Quotes )
  :   Expr[Unit] =

    boxed(plan.kind).absolve match
      case '[boxed] =>
        generate[element, boxed]
          ( plan, arrays, targets, offsets, length, constants, accumulators, index, base,
            memories )

  private def generate[element: Lucid, boxed: Lucid]
    ( plan:         Plan,
      arrays:       Sequence[Term],
      targets:      Sequence[Optional[Term]],
      offsets:      Sequence[Expr[Int]],
      length:       Expr[Int],
      constants:    Sequence[Expr[element]],
      accumulators: Sequence[Accumulator],
      index:        Variable[Int],
      base:         Expr[Int],
      memories:     Sequence[Optional[Term]] )
    ( using Quotes )
  :   Expr[Unit] =

    val kind: Kind = plan.kind

    // The memory which the `Offheap` of a lane has lent, which the vectors of that lane are
    // loaded from and stored into.
    def memory(lane: Int): Expr[MemorySegment] =
      val lent: Optional[Term] = memories.at(lane.z)
      lent.or(arrays.at(lane.z).or(protointernal.unplanned)).narrow[MemorySegment].expr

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
      ( lanes:    Expr[Int],
        valid:    Expr[VectorMask[boxed]],
        junk:     Expr[Boolean],
        slack:    Expr[Int],
        species:  List[(Kind, Term)],
        gathers:  List[Gather]   = List(),
        spreads:  List[Spread]   = List(),
        placings: List[Placing]  = List(),
        bytewise: List[Bytewise] = List() )

    // What a loop which takes the bytes of a collection as elements of another kind has, for
    // elements of `size` bytes: the shuffle which turns the bytes of each about, for those
    // whose most significant byte is first; the mask of the bytes which are the loop's; and
    // the first byte of each of its elements, as the bits of a mask.
    case class Bytewise(size: Int, mirror: Term, whole: Term, firsts: Expr[Long])

    type Bytes = java.lang.Byte

    // The sizes of the elements which the loop takes bytes as, or stores as bytes.
    def sizes: List[Int] =
      var found: List[Int] = List()

      plan.extras.each:
        case protointernal.Extra.Packed(_, sort, _, _) =>
          if !found.has(width(sort)/8) then found = width(sort)/8 :: found

        case _ =>
          ()

      plan.stores.each: store =>
        store.packing.let: (sort, _) =>
          if !found.has(width(sort)/8) then found = width(sort)/8 :: found

      found

    def bytewise
      ( sizes: List[Int], species: Kind => Term, lanes: Expr[Int], done: List[Bytewise] )
      ( body: List[Bytewise] => Expr[Unit] )
    :   Expr[Unit] =

      sizes match
        case size :: tail =>
          val bytes: Expr[VectorSpecies[Bytes]] =
            species(Kind.Bytes).narrow[VectorSpecies[Bytes]].expr

          val count: Expr[Int] = Expr(size)

          val mirror: Expr[VectorShuffle[Bytes]] =
            ' {
                val places = phalanx.internal.mirrored($bytes.length(), $count)
                VectorShuffle.fromArray($bytes, places, 0).nn
              }

          val whole: Expr[VectorMask[Bytes]] = '{$bytes.indexInRange(0, $lanes*$count).nn}
          val firsts: Expr[Long] = '{phalanx.internal.phased($lanes, $count, 0)}

          protointernal.let[VectorShuffle[Bytes], Unit](mirror): mirror =>
            protointernal.let[VectorMask[Bytes], Unit](whole): whole =>
              protointernal.let[Long, Unit](firsts): firsts =>
                val made = Bytewise(size, mirror.untyped, whole.untyped, firsts)
                bytewise(tail, species, lanes, made :: done)(body)

        case _ =>
          body(done)

    // What a loop which takes a collection a group at a time has, made once before it runs.
    // A vector of whole groups is loaded, and one of each group is brought to its first
    // lanes by a `Gather`: the shuffle which has, in each lane, the number of the lane that
    // one is in. A store is the reverse: a `Spread` is the shuffle which puts each of the
    // first lanes where its group is, and a `Placing` the lanes which are one place in each
    // group, as the bits of a mask and as the mask.
    case class Gather(sort: Kind, size: Int, start: Int, shuffle: Term)
    case class Spread(sort: Kind, size: Int, shuffle: Term)
    case class Placing(sort: Kind, size: Int, phase: Int, bits: Expr[Long], mask: Term)

    // The size of the largest groups in which a collection of a kind is taken.
    def group(sort: Kind): Int =
      def recur(binders: List[Binder], most: Int): Int = binders match
        case head :: tail =>
          recur(tail, if head.kind == sort && head.stride > most then head.stride else most)

        case _ =>
          most

      recur(plan.binders.to[List], 1)

    // The shuffles which the loop loads one of each group by: one for each kind, size of
    // group and place in it which the loop reads.
    def gathering(extras: List[protointernal.Extra], species: Kind => Term, done: List[Gather])
      ( body: List[Gather] => Expr[Unit] )
    :   Expr[Unit] =

      def known(sort: Kind, size: Int, start: Int, gathers: List[Gather]): Boolean =
        gathers match
          case head :: tail =>
            (head.sort == sort && head.size == size && head.start == start) ||
              known(sort, size, start, tail)

          case _ =>
            false

      extras match
        case protointernal.Extra.Phase(lane, start) :: tail =>
          val (sort, _) = protointernal.laneKind(plan, lane)
          val size: Int = protointernal.stride(plan, lane)

          if known(sort, size, start, done) then gathering(tail, species, done)(body)
          else Vectors.boxed(sort).absolve match
            case '[origin] =>
              val from: Expr[VectorSpecies[origin]] =
                species(sort).narrow[VectorSpecies[origin]].expr

              val made: Expr[VectorShuffle[origin]] =
                '{$from.iotaShuffle(${Expr(start)}, ${Expr(size)}, true).nn}

              protointernal.let[VectorShuffle[origin], Unit](made): shuffle =>
                gathering(tail, species, Gather(sort, size, start, shuffle.untyped) :: done)(body)

        case _ :: tail =>
          gathering(tail, species, done)(body)

        case _ =>
          body(done)

    // The shuffles and masks which the loop stores one of each group by.
    def spreading
      ( stores:  List[Store],
        species: Kind => Term,
        lanes:   Expr[Int],
        spreads: List[Spread],
        done:    List[Placing] )
      ( body: (List[Spread], List[Placing]) => Expr[Unit] )
    :   Expr[Unit] =

      def spread(sort: Kind, size: Int, spreads: List[Spread]): Boolean = spreads match
        case head :: tail => (head.sort == sort && head.size == size) || spread(sort, size, tail)
        case _            => false

      def placed(sort: Kind, size: Int, phase: Int, placings: List[Placing]): Boolean =
        placings match
          case head :: tail =>
            (head.sort == sort && head.size == size && head.phase == phase) ||
              placed(sort, size, phase, tail)

          case _ =>
            false

      stores match
        case store :: tail =>
          store.phase.lay(spreading(tail, species, lanes, spreads, done)(body)): phase =>
            val (sort, _) = protointernal.laneKind(plan, store.lane)
            val size: Int = protointernal.stride(plan, store.lane)

            Vectors.boxed(sort).absolve match
              case '[target] =>
                val into: Expr[VectorSpecies[target]] =
                  species(sort).narrow[VectorSpecies[target]].expr

                def masks(spreads: List[Spread]): Expr[Unit] =
                  if placed(sort, size, phase, done)
                  then spreading(tail, species, lanes, spreads, done)(body)
                  else
                    val made: Expr[Long] =
                      '{phalanx.internal.phased($lanes, ${Expr(size)}, ${Expr(phase)})}

                    protointernal.let[Long, Unit](made): bits =>
                      val mask: Expr[VectorMask[target]] = '{VectorMask.fromLong($into, $bits).nn}

                      protointernal.let[VectorMask[target], Unit](mask): mask =>
                        val placing = Placing(sort, size, phase, bits, mask.untyped)
                        spreading(tail, species, lanes, spreads, placing :: done)(body)

                if spread(sort, size, spreads) then masks(spreads) else
                  val count: Expr[Int] = Expr(size)

                  val made: Expr[VectorShuffle[target]] =
                    ' {
                        val places = phalanx.internal.spread($into.length(), $count)
                        VectorShuffle.fromArray($into, places, 0).nn
                      }

                  protointernal.let[VectorShuffle[target], Unit](made): shuffle =>
                    masks(Spread(sort, size, shuffle.untyped) :: spreads)

        case _ =>
          body(spreads, done)

    // The kinds of the collections which are not of the kind the loop works in.
    def foreign(binders: List[Binder], found: List[Kind]): List[Kind] = binders match
      case head :: tail =>
        if head.kind == kind || found.has(head.kind) then foreign(tail, found)
        else foreign(tail, head.kind :: found)

      case _ =>
        found

    // Those, and the kinds of the elements which the loop takes bytes as, or stores as bytes.
    def strangers: List[Kind] =
      var found: List[Kind] = foreign(plan.binders.to[List], List())

      plan.extras.each:
        case protointernal.Extra.Packed(_, sort, _, _) =>
          if sort != kind && !found.has(sort) then found = sort :: found

        case _ =>
          ()

      plan.stores.each: store =>
        store.packing.let: (sort, _) =>
          if sort != kind && !found.has(sort) then found = sort :: found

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

            case Reduction.Combined(operator, _) =>
              val neutral = protointernal.integral(kind, protointernal.identity(operator))
              broadcast(kind, species, neutral)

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
        constants: Sequence[Expr[Vector[boxed]]],
        vectors:   List[Optional[Variable[Vector[boxed]]]],
        mixing:    Optional[Mixing],
        tables:    Sequence[Expr[Vector[boxed]]] )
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
      // A vector loaded from where the elements of a lane's collection are, at a place in
      // it: an array, or the memory which an `Offheap` has lent. And a vector stored there.
      def load[sort: Lucid]
        ( shape: Expr[VectorSpecies[sort]], lane: Int, array: Term, place: Expr[Int] )
      :   Expr[Vector[sort]] =

        if !protointernal.foreign(plan, lane)
        then '{$shape.fromArray(${array.narrow[AnyRef].expr}, $place).nn}
        else
          val segment: Expr[MemorySegment] = memory(lane)
          '{$shape.fromMemorySegment($segment, $place.toLong, ByteOrder.LITTLE_ENDIAN.nn).nn}

      def save[sort: Lucid]
        ( form: Kind, vector: Expr[Vector[sort]], lane: Int, array: Term, place: Expr[Int] )
      :   Expr[Unit] =

        if !protointernal.foreign(plan, lane) then
          concrete[sort](form, vector).call("intoArray".tt)(array, place.untyped)
          . narrow[Unit].expr
        else
          val segment: Expr[MemorySegment] = memory(lane)
          '{$vector.intoMemorySegment($segment, $place.toLong, ByteOrder.LITTLE_ENDIAN.nn)}

      // The vector of bytes.
      def octets: Expr[VectorSpecies[Bytes]] =
        other(Kind.Bytes).narrow[VectorSpecies[Bytes]].expr

      // What the loop has for elements of a number of bytes.
      def bytewise(size: Int): Bytewise =
        def recur(known: List[Bytewise]): Bytewise = known match
          case head :: tail => if head.size == size then head else recur(tail)
          case _            => Bytewise(size, species.untyped, species.untyped, '{0L})

        recur(mixing.lay(List())(_.bytewise))

      // If the collection is taken in groups, the vector is of whole groups, and `gather` is
      // the shuffle which brings one of each group to its first lanes.
      def fetched(lane: Int, array: Term, place: Expr[Int], gather: Optional[Term] = Unset)
      :   Expr[Vector[boxed]] =

        val (sort, order) = protointernal.laneKind(plan, lane)

        Vectors.boxed(sort).absolve match
          case '[origin] =>
            val from: Expr[VectorSpecies[origin]] = other(sort).narrow[VectorSpecies[origin]].expr

            val loaded: Expr[Vector[origin]] = load[origin](from, lane, array, place)

            val picked: Expr[Vector[origin]] = gather.lay(loaded): shuffle =>
              '{$loaded.rearrange(${shuffle.narrow[VectorShuffle[origin]].expr}).nn}

            if sort == kind then picked.untyped.narrow[Vector[boxed]].expr
            else convert[origin, boxed](picked, sort, order, kind, species)

      def loads(lane: Int): List[Expr[Vector[boxed]]] =
        arrays.at(lane.z).lay(List()): array =>
          offsets.at(lane.z).lay(List()): offset =>
            val load: Expr[Vector[boxed]] =
              if reads.has(lane) then fetched(lane, array, '{$offset + $position})
              else broadcast(kind, species, protointernal.integral(kind, 0))

            load :: loads(lane + 1)

      // The positions of a vector's elements are that of its first in every lane, with the
      // number of each lane added to it. A neighbor is loaded as a vector from as far along
      // as its distance, and the loop keeps to the positions at which the whole of every such
      // vector is within it.
      def extra(extra: protointernal.Extra): Expr[Vector[boxed]] = extra match
        case protointernal.Extra.Position =>
          val first: Term = protointernal.positional(kind, '{$base + $position})
          '{${broadcast(kind, species, first)}.addIndex(1).nn}

        case protointernal.Extra.Neighbor(lane, shift) =>
          fetched
            ( lane,
              arrays.at(lane.z).or(protointernal.unplanned),
              '{${offsets.at(lane.z).or(protointernal.unplanned)} + $position + $shift} )

        case protointernal.Extra.Phase(lane, start) =>
          val (sort, _) = protointernal.laneKind(plan, lane)
          val size: Int = protointernal.stride(plan, lane)

          def gather(gathers: List[Gather]): Optional[Term] = gathers match
            case head :: tail =>
              if head.sort == sort && head.size == size && head.start == start then head.shuffle
              else gather(tail)

            case _ =>
              Unset

          fetched
            ( lane,
              arrays.at(lane.z).or(protointernal.unplanned),
              '{${offsets.at(lane.z).or(protointernal.unplanned)} + $position*${Expr(size)}},
              gather(mixing.lay(List())(_.gathers)) )

        // A vector of bytes is loaded, turned about within each element if the most
        // significant byte is first, and taken as the vector of the other kind which has
        // the same bytes.
        case protointernal.Extra.Packed(lane, sort, order, big) =>
          val size: Int = width(sort)/8

          val place: Expr[Int] =
            '{${offsets.at(lane.z).or(protointernal.unplanned)} + $position*${Expr(size)}}

          val loaded: Expr[Vector[Bytes]] =
            load[Bytes](octets, lane, arrays.at(lane.z).or(protointernal.unplanned), place)

          val ordered: Expr[Vector[Bytes]] = if !big then loaded else
            val mirror: Expr[VectorShuffle[Bytes]] =
              bytewise(size).mirror.narrow[VectorShuffle[Bytes]].expr

            '{$loaded.rearrange($mirror).nn}

          Vectors.boxed(sort).absolve match
            case '[origin] =>
              val into: Expr[VectorSpecies[origin]] =
                other(sort).narrow[VectorSpecies[origin]].expr

              val viewed: Expr[Vector[origin]] = '{$ordered.reinterpretShape($into, 0).nn}

              if sort == kind then viewed.untyped.narrow[Vector[boxed]].expr
              else convert[origin, boxed](viewed, sort, order, kind, species)

        // Worked out below, from the lanes which are there by then.
        case protointernal.Extra.Lookup(_, _) | protointernal.Extra.Running(_)
        |    protointernal.Extra.Local(_) =>
          broadcast(kind, species, protointernal.integral(kind, 0))

      val every: List[Expr[Vector[boxed]]] =
        loads(0) + protointernal.reversed(plan.extras.to[List].map(extra), List())

      // An extra which is made from other lanes, as a vector of the lanes so far. An element
      // is looked up in a table by the instruction which chooses the lanes of one vector by
      // the numbers in another: the table is the one, and the low four bits of each element
      // the other.
      def derived(extra: protointernal.Extra, slot: Int, lanes: Sequence[Expr[Vector[boxed]]])
      :   Optional[Expr[Vector[boxed]]] =

        extra match
          // The running totals of a vector's elements are made in as many steps as double
          // one to its length: at each, every lane is added to the one as far below it as the
          // step, so that it has the sum of twice as many as before. The total up to the
          // vector is then added to every lane, and the last lane is the total up to the next.
          case protointernal.Extra.Running(value) =>
            val state: Accumulator =
              accumulators.at(protointernal.tally(plan, slot).z).or(protointernal.unplanned)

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

          // A table of more than sixteen entries is in as many vectors as it fills, each
          // chosen from by the bits of an element below the vector's width, and the choices
          // blended by which vector the rest of its bits number. (The `selectFrom` of two
          // vectors at once would need fewer steps, but the JDK compiles it to no instruction
          // on every machine, and it is then many times slower.)
          case protointernal.Extra.Local(value) =>
            vector(value, lanes, constants)

          case protointernal.Extra.Lookup(table, index) =>
            val found: protointernal.Table = plan.tables.at(table.z).or(protointernal.unplanned)
            val start: Int = placed(plan, table)
            val operand: Expr[Vector[boxed]] = vector(index, lanes, constants)
            val size: Int = 1 << found.bits
            val numbers = '{$operand.lanewise(VectorOperators.AND.nn, ${Expr(size - 1L)}).nn}
            val first: Expr[Vector[boxed]] = tables.at(start.z).or(protointernal.unplanned)

            if found.bits <= 4 then '{$numbers.selectFrom($first).nn} else
              val second: Expr[Vector[boxed]] = tables.at((start + 1).z).or(protointernal.unplanned)
              val third: Expr[Vector[boxed]] = tables.at((start + 2).z).or(protointernal.unplanned)
              val fourth: Expr[Vector[boxed]] = tables.at((start + 3).z).or(protointernal.unplanned)

              ' {
                  val numbered: Vector[boxed] = $numbers
                  val length: Int = $species.length()

                  val low: Vector[boxed] =
                    numbered.lanewise(VectorOperators.AND.nn, length - 1L).nn

                  val one: Vector[boxed] = low.selectFrom($first).nn

                  val two: Vector[boxed] =
                    if ${Expr(size)} <= length then one
                    else
                      val above = numbered.compare(VectorOperators.GE.nn, length.toLong).nn
                      one.blend(low.selectFrom($second).nn, above).nn

                  val three: Vector[boxed] =
                    if ${Expr(size)} <= 2*length then two
                    else
                      val above = numbered.compare(VectorOperators.GE.nn, 2L*length).nn
                      two.blend(low.selectFrom($third).nn, above).nn

                  if ${Expr(size)} <= 3*length then three
                  else
                    val above = numbered.compare(VectorOperators.GE.nn, 3L*length).nn
                    three.blend(low.selectFrom($fourth).nn, above).nn
                }

          case _ =>
            Unset

      def staged(basic: List[Expr[Vector[boxed]]])
        ( body: Sequence[Expr[Vector[boxed]]] => Expr[Unit] )
      :   Expr[Unit] =

        def recur
          ( extras: List[protointernal.Extra],
            slot:   Int,
            lanes:  Sequence[Expr[Vector[boxed]]],
            made:   List[Statement] )
        :   Expr[Unit] =

          extras match
            case extra :: tail =>
              derived(extra, slot, lanes).lay(recur(tail, slot + 1, lanes, made)): value =>
                val name: Text = s"derived$slot".tt
                val local: Definition.Val = Definition.Val(name, Type[Vector[boxed]], value.untyped)
                val place: Int = lanes.size - 1 - slot
                val read: Expr[Vector[boxed]] = local.ref.narrow[Vector[boxed]].expr
                recur(tail, slot + 1, lanes.define(place.z, read), local :: made)

            case _ =>
              protointernal.flat(made, body(lanes))

        val locals: List[Definition.Val] = protointernal.locally[Vector[boxed]](basic, 0)
        val reads: List[Expr[Vector[boxed]]] = locals.map(_.ref.narrow[Vector[boxed]].expr)
        recur(plan.extras.to[List], 0, reads.to[Sequence], protointernal.reversed(locals, List()))

      staged(every): lanes =>
        val values = plan.stores.to[List].map: store => vector(store.value, lanes, constants)

        def guard(store: Store): Expr[VectorMask[boxed]] =
          confined(store.condition.lay('{$species.maskAll(true).nn})(mask(_, lanes, constants)))

        val guards: List[Expr[VectorMask[boxed]]] = plan.stores.to[List].map(guard)

        protointernal.lets[Vector[boxed], Unit](values): values =>
          protointernal.lets[VectorMask[boxed], Unit](guards): guards =>
            val every: List[Expr[Vector[boxed]]] = values
            val each: List[Expr[VectorMask[boxed]]] = guards

            // Every store into a collection which is taken in groups, as one store of a
            // vector of whole groups. It begins as what the array has there; each value is
            // spread, so that each of its lanes is in every lane of the group it is for, and
            // takes the lanes which are its place in each group; and the whole is stored.
            // A store which has a condition takes those of them which its condition picks,
            // which are the bits of the condition, each moved to its place in its group.
            def grouped(lane: Int, mixing: Mixing): Expr[Unit] =
              val (sort, _) = protointernal.laneKind(plan, lane)
              val size: Int = protointernal.stride(plan, lane)
              val array: Term = targets.at(lane.z).or(arrays.at(lane.z).or(protointernal.unplanned))

              val place: Expr[Int] =
                '{${offsets.at(lane.z).or(protointernal.unplanned)} + $position*${Expr(size)}}

              def spread(spreads: List[Spread]): Term = spreads match
                case head :: tail =>
                  if head.sort == sort && head.size == size then head.shuffle else spread(tail)

                case _ =>
                  species.untyped

              def placing(phase: Int, placings: List[Placing]): Optional[Placing] =
                placings match
                  case head :: tail =>
                    if head.sort == sort && head.size == size && head.phase == phase then head
                    else placing(phase, tail)

                  case _ =>
                    Unset

              Vectors.boxed(sort).absolve match
                case '[target] =>
                  val into: Expr[VectorSpecies[target]] =
                    other(sort).narrow[VectorSpecies[target]].expr

                  val shuffle: Expr[VectorShuffle[target]] =
                    spread(mixing.spreads).narrow[VectorShuffle[target]].expr

                  // A value, spread: each of its lanes in every lane of the group it is for.
                  def spreading(value: Expr[Vector[boxed]]): Expr[Vector[target]] =
                    val suited: Expr[Vector[target]] =
                      if sort == kind then value.untyped.narrow[Vector[target]].expr
                      else convert[boxed, target](value, kind, plan.unsigned, sort, into)

                    '{$suited.rearrange($shuffle).nn}

                  def blended
                    ( current: Expr[Vector[target]],
                      stores:  List[Store],
                      values:  List[Expr[Vector[boxed]]],
                      guards:  List[Expr[VectorMask[boxed]]],
                      skipped: Store => Boolean )
                  :   Expr[Vector[target]] =

                    (stores, values, guards) match
                      case (store :: stores, value :: values, guard :: guards) =>
                        val chosen: Optional[Placing] =
                          if store.lane != lane || skipped(store) then Unset
                          else store.phase.let(placing(_, mixing.placings))

                        chosen.lay(blended(current, stores, values, guards, skipped)): placing =>
                          val mask: Expr[VectorMask[target]] =
                            if store.condition.absent
                            then placing.mask.narrow[VectorMask[target]].expr
                            else
                              val bits: Expr[Long] =
                                '{java.lang.Long.expand($guard.toLong(), ${placing.bits})}

                              '{VectorMask.fromLong($into, $bits).nn}

                          blended
                            ( '{$current.blend(${spreading(value)}, $mask).nn},
                              stores,
                              values,
                              guards,
                              skipped )

                      case _ =>
                        current

                  // Whether every place in a group is stored into whatever the elements are.
                  def settled(phase: Int, stores: List[Store]): Boolean = stores match
                    case head :: tail =>
                      val here: Boolean =
                        head.lane == lane && head.condition.absent &&
                          head.phase.lay(false)(_ == phase)

                      here || settled(phase, tail)

                    case _ =>
                      false

                  def covered(phase: Int): Boolean =
                    phase >= size || settled(phase, plan.stores.to[List]) && covered(phase + 1)

                  // The first store into the collection which has no condition, and its value.
                  def leading(stores: List[Store], values: List[Expr[Vector[boxed]]])
                  :   Optional[(Store, Expr[Vector[boxed]])] =

                    (stores, values) match
                      case (store :: stores, value :: values) =>
                        if store.lane == lane && store.condition.absent then (store, value)
                        else leading(stores, values)

                      case _ =>
                        Unset

                  def loaded: Expr[Vector[target]] = load[target](into, lane, array, place)

                  // If no element of a group is left as it was, and the vector is of whole
                  // groups which are all the loop's, it need not begin as what the array has:
                  // it begins as the first value which is stored whatever the elements are,
                  // spread, and the others take their places in it. A store which the loop
                  // made before that one into the same place is written over by it.
                  val whole: Optional[(Store, Expr[Vector[boxed]])] =
                    if !covered(0) then Unset else leading(plan.stores.to[List], every)

                  def mended: Expr[Vector[target]] =
                    blended(loaded, plan.stores.to[List], every, each, _ => false)

                  val made: Expr[Vector[target]] =
                    whole.lay(mended):
                      (lead, value) =>
                        def before(stores: List[Store], found: List[Store]): List[Store] =
                          stores match
                            case head :: tail =>
                              if Universal.eq(head, lead) then head :: found
                              else if head.lane == lane && head.phase == lead.phase
                              then before(tail, head :: found)
                              else before(tail, found)

                            case _ =>
                              found

                        val passed: List[Store] = before(plan.stores.to[List], List())

                        def skipped(store: Store): Boolean =
                          def among(stores: List[Store]): Boolean = stores match
                            case head :: tail => Universal.eq(head, store) || among(tail)
                            case _            => false

                          among(passed)

                        val exact: Expr[Boolean] =
                          '{$into.length() == ${mixing.lanes}*${Expr(size)}}

                        val afresh: Expr[Vector[target]] =
                          blended(spreading(value), plan.stores.to[List], every, each, skipped)

                        '{if $exact then $afresh else $mended}

                  save[target](sort, made, lane, array, place)

            // Every store into a collection of the bytes of elements of another kind, as
            // one store of a vector of bytes. Each value is made a vector of that kind,
            // which is taken as the vector of bytes it is, turned about within each element
            // if the most significant byte is to be first; it takes the bytes which are the
            // loop's, or those of the elements its condition picks; and the whole is stored.
            def packed(lane: Int, mixing: Mixing): Expr[Unit] =
              val size: Int = protointernal.stride(plan, lane)
              val array: Term = targets.at(lane.z).or(arrays.at(lane.z).or(protointernal.unplanned))

              val place: Expr[Int] =
                '{${offsets.at(lane.z).or(protointernal.unplanned)} + $position*${Expr(size)}}

              val known: Bytewise = bytewise(size)
              val bytes: Expr[VectorSpecies[Bytes]] = octets
              val whole: Expr[VectorMask[Bytes]] = known.whole.narrow[VectorMask[Bytes]].expr

              def encoded(value: Expr[Vector[boxed]], sort: Kind, big: Boolean)
              :   Expr[Vector[Bytes]] =

                Vectors.boxed(sort).absolve match
                  case '[target] =>
                    val into: Expr[VectorSpecies[target]] =
                      other(sort).narrow[VectorSpecies[target]].expr

                    val suited: Expr[Vector[target]] =
                      if sort == kind then value.untyped.narrow[Vector[target]].expr
                      else convert[boxed, target](value, kind, plan.unsigned, sort, into)

                    val raw: Expr[Vector[Bytes]] = '{$suited.reinterpretShape($bytes, 0).nn}

                    if !big then raw else
                      val mirror: Expr[VectorShuffle[Bytes]] =
                        known.mirror.narrow[VectorShuffle[Bytes]].expr

                      '{$raw.rearrange($mirror).nn}

              // The bytes of the elements which a condition picks: the bit of each element,
              // moved to its first byte, and then made all of its bytes.
              def chosen(guard: Expr[VectorMask[boxed]]): Expr[VectorMask[Bytes]] =
                val fill: Expr[Long] = Expr((1L << size) - 1L)

                val bits: Expr[Long] =
                  '{java.lang.Long.expand($guard.toLong(), ${known.firsts})*$fill}

                '{VectorMask.fromLong($bytes, $bits).nn}

              def blended
                ( current: Expr[Vector[Bytes]],
                  stores:  List[Store],
                  values:  List[Expr[Vector[boxed]]],
                  guards:  List[Expr[VectorMask[boxed]]] )
              :   Expr[Vector[Bytes]] =

                (stores, values, guards) match
                  case (store :: stores, value :: values, guard :: guards) =>
                    val packing: Optional[(Kind, Boolean)] =
                      if store.lane != lane then Unset else store.packing

                    packing.lay(blended(current, stores, values, guards)): (sort, big) =>
                      val mask: Expr[VectorMask[Bytes]] =
                        if store.condition.absent then whole else chosen(guard)

                      blended
                        ( '{$current.blend(${encoded(value, sort, big)}, $mask).nn},
                          stores,
                          values,
                          guards )

                  case _ =>
                    current

              // The stores into the collection, with their values.
              def own(stores: List[Store], values: List[Expr[Vector[boxed]]])
              :   List[(Store, Expr[Vector[boxed]])] =

                (stores, values) match
                  case (store :: stores, value :: values) =>
                    if store.lane != lane then own(stores, values)
                    else (store, value) :: own(stores, values)

                  case _ =>
                    List()

              val before: Expr[Vector[Bytes]] = load[Bytes](bytes, lane, array, place)

              val mended: Expr[Vector[Bytes]] = blended(before, plan.stores.to[List], every, each)

              // If there is only one, and it has no condition, and the vector is all the
              // loop's, it is stored as it is.
              val made: Expr[Vector[Bytes]] = own(plan.stores.to[List], every) match
                case (store, value) :: Nil if store.condition.absent =>
                  store.packing.lay(mended): (sort, big) =>
                    val exact: Expr[Boolean] =
                      '{$bytes.length() == ${mixing.lanes}*${Expr(size)}}

                    '{if $exact then ${encoded(value, sort, big)} else $mended}

                case _ =>
                  mended

              save[Bytes](Kind.Bytes, made, lane, array, place)

            def writes
              ( stores: List[Store],
                values: List[Expr[Vector[boxed]]],
                guards: List[Expr[VectorMask[boxed]]],
                seen:   List[Int] = List() )
            :   List[Expr[Unit]] =

              (stores, values, guards) match
                // The stores of the bytes of elements of another kind are made together too.
                case (store :: stores, value :: values, guard :: guards)
                if store.packing.present =>
                  if seen.has(store.lane) then writes(stores, values, guards, seen) else
                    val write: Expr[Unit] = mixing.lay('{()})(packed(store.lane, _))
                    write :: writes(stores, values, guards, store.lane :: seen)

                // The stores into a collection which is taken in groups are made together,
                // where the first of them is.
                case (store :: stores, value :: values, guard :: guards)
                if store.phase.present =>
                  if seen.has(store.lane) then writes(stores, values, guards, seen) else
                    val write: Expr[Unit] =
                      mixing.lay('{()})(grouped(store.lane, _))

                    write :: writes(stores, values, guards, store.lane :: seen)

                case (store :: stores, value :: values, guard :: guards) =>
                  val offset = offsets.at(store.lane.z).or(protointernal.unplanned)
                  val at: Expr[Int] = '{$offset + $position}
                  val place: Term = at.untyped

                  val (sort, _) = protointernal.laneKind(plan, store.lane)

                  val write: Expr[Unit] = targets.at(store.lane.z).lay('{()}): array =>
                    def whole: Term = save[boxed](kind, value, store.lane, array, at).untyped

                    // A store of some lanes is a store of the whole vector, in which the
                    // other lanes are what the array had there already: it is loaded, the
                    // lanes are chosen, and all of it is stored. A store under a mask is an
                    // instruction which only some processors have, and where it is not one
                    // it is done an element at a time, and far slower than no vectors at
                    // all. Every vector the loop takes is whole and within its array, so the
                    // lanes which are left as they were are elements which are there.
                    def partial: Term =
                      val before: Expr[Vector[boxed]] =
                        load[boxed](species, store.lane, array, at)

                      save[boxed](kind, '{$before.blend($value, $guard).nn}, store.lane, array, at)
                      . untyped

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

                        val all: Expr[Unit] = save[target](sort, suited, store.lane, array, at)

                        val before: Expr[Vector[target]] =
                          load[target](into, store.lane, array, at)

                        val some: Expr[Unit] =
                          save[target]
                            ( sort, '{$before.blend($suited, $reach).nn}, store.lane, array, at )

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
                    //
                    // Where a vector is one `Packing` has shuffles for, and the loop is of
                    // one kind, they are brought to the front by the shuffle for the bits of
                    // its mask instead; and a vector of bytes by two, of its lower eight
                    // lanes and then, after those of them which were kept, of its upper. The
                    // second store reaches up to eight elements beyond the vector, which
                    // is why such a loop stops a vector early.
                    val stored: Term = store.packed.lay(placed): slot =>
                      val kept: Expr[Int] =
                        accumulators.at(slot.z).or(protointernal.unplanned).count

                      def pressed: Expr[Unit] =
                        concrete(kind, '{$value.compress($guard).nn})
                        . call("intoArray".tt)(array, '{$offset + $kept}.untyped)
                        . narrow[Unit].expr

                      def shuffled
                        ( whole: Expr[Vector[boxed]], shuffle: Expr[Any], place: Expr[Int] )
                      :   Expr[Unit] =

                        val order: Expr[VectorShuffle[boxed]] =
                          '{scala.Universal.cast[VectorShuffle[boxed]]($shuffle)}

                        concrete(kind, '{$whole.rearrange($order).nn})
                        . call("intoArray".tt)(array, place.untyped)
                        . narrow[Unit].expr

                      def single(pick: Expr[Int] => Expr[Any]): Expr[Unit] =
                        shuffled(value, pick('{$guard.toLong().toInt}), '{$offset + $kept})

                      def tabled: Expr[Unit] = kind match
                        case Kind.Shorts  => single: bits => '{Packing.shorts($bits)}
                        case Kind.Ints    => single: bits => '{Packing.ints($bits)}
                        case Kind.Longs   => single: bits => '{Packing.longs($bits)}
                        case Kind.Floats  => single: bits => '{Packing.floats($bits)}
                        case Kind.Doubles => single: bits => '{Packing.doubles($bits)}

                        case Kind.Bytes =>
                          ' {
                              val whole: Vector[boxed] = $value
                              val bits: Int = $guard.toLong().toInt
                              val lower: Int = bits & 0xFF
                              val place: Int = $offset + $kept
                              ${shuffled('whole, '{Packing.bytes(lower)}, 'place)}

                              $ {
                                  shuffled
                                    ( 'whole,
                                      '{Packing.bytes(256 + (bits >>> 8))},
                                      '{place + java.lang.Integer.bitCount(lower)} )
                                }
                            }

                      if mixing.present then pressed.untyped
                      else '{if Packing.narrow then $tabled else $pressed}.untyped

                    stored.narrow[Unit].expr

                  write :: writes(stores, values, guards, seen)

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

                    case Reduction.Combined(operator, value) =>
                      held.lay('{()}): held =>
                        val neutral = protointernal.integral(kind, protointernal.identity(operator))
                        val operand = sieved(value, neutral)
                        val instruction = bitwise(operator)
                        held.assign('{${held.read}.lanewise($instruction, $operand).nn})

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
                val found: Expr[Int] =
                  accumulators.at(locating.slot.z).or(protointernal.unplanned).count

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
                    ( writes(plan.stores.to[List], values, guards), placed + marked ),
                  updates(plan.reductions.to[List], accumulators.to[List], vectors) )

    // Whether there is another whole vector to take. A loop which reads neighbors ahead of
    // the position stops as far short of the end as they reach, and one which reads them
    // behind it did not begin at the start, so its vectors are not counted from there.
    def more(bound: Expr[Int], step: Expr[Int], mixing: Optional[Mixing]): Expr[Boolean] =
      def reaching: Expr[Boolean] = plan.margin.lay('{${index.read} < $bound}): (behind, ahead) =>
        '{${index.read} + $step <= $length - $ahead}

      // A loop whose vectors are of several kinds stops short of the end by as much as the
      // longest of them reaches beyond a step, too. It takes no vectors at all if a vector
      // does not hold one whole group of a collection which it takes in groups.
      mixing.lay(reaching): mixing =>
        val ahead: Expr[Int] = plan.margin.lay('{0})(_(1))
        '{$step > 0 && ${index.read} + $step + ${mixing.slack} <= $length - $ahead}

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

              case Reduction.Combined(operator, _) =>
                val combined: Term = reduced(kind, held.read, bitwise(operator))
                val symbol = protointernal.symbol(operator)
                accumulator.hold(accumulator.held.call(symbol)(combined))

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
        constants.to[List].map: constant => broadcast(kind, species, constant.untyped)

      // Each table is a vector, loaded once: its array is long enough for one of any width.
      // A table of more than sixteen entries is four, one after another, which is as many as
      // a vector of sixteen lanes, the narrowest a lookup has, needs for sixty-four; a wider
      // vector uses fewer of them.
      def entries(table: protointernal.Table): List[Expr[Vector[boxed]]] =
        def recur(piece: Int): List[Expr[Vector[boxed]]] =
          if piece >= pieces(table) then List() else
            val loaded: Optional[Expr[Vector[boxed]]] = table.array.let: array =>
              table.offset.let: offset =>
                val start: Expr[Int] = '{$offset + $species.length()*${Expr(piece)}}
                '{$species.fromArray(${array.narrow[AnyRef].expr}, $start).nn}

            loaded.or(broadcast(kind, species, protointernal.integral(kind, 0))) :: recur(piece + 1)

        recur(0)

      val loaded: List[Expr[Vector[boxed]]] = plan.tables.to[List].bind(entries)

      protointernal.lets[Vector[boxed], Unit](broadcasts): broadcasts =>
        protointernal.lets[Vector[boxed], Unit](loaded): loaded =>
          val constants: Sequence[Expr[Vector[boxed]]] = broadcasts.to[Sequence]
          val tables: Sequence[Expr[Vector[boxed]]] = loaded.to[Sequence]

          accumulate(plan.reductions.to[List], species): vectors =>
            ' {
                while ${more(bound, step, mixing)} && $proceed do
                  ${iteration(species, step, constants, vectors, mixing, tables)}
                  ${index.assign('{${index.read} + $step})}

                $ {
                    protointernal.sequence:
                      settle(plan.reductions.to[List], accumulators.to[List], vectors)
                  }
              }

    // The vector of each other kind, and the lanes of the longest of them all.
    def others(kinds: List[Kind], lanes: Expr[Int], done: List[(Kind, Term)], longest: Expr[Int])
      ( body: (List[(Kind, Term)], Expr[Int]) => Expr[Unit] )
    :   Expr[Unit] =

      kinds match
        case sort :: tail =>
          Vectors.boxed(sort).absolve match
            case '[other] =>
              val needed: Expr[Int] = '{$lanes*${Expr(group(sort))}}

              protointernal.let[VectorSpecies[other], Unit](narrowest[other](sort, needed)):
                species =>
                  others
                    ( tail,
                      lanes,
                      (sort, species.untyped) :: done,
                      '{Math.max($longest, $species.length())} )
                    ( body )

        case _ =>
          body(done, longest)

    def reach: Expr[Int] =
      if protointernal.packing(plan) && kind == Kind.Bytes then '{Math.max(0, $length - 8)}
      else length

    if !protointernal.mixed(plan) && !protointernal.grouping(plan) then
      ' {
          val species: VectorSpecies[boxed] = ${preferred[boxed](kind)}
          val step: Int = species.length()

          // A loop which packs the bytes it keeps stores up to eight elements beyond each
          // vector, so it leaves the last vector's worth to be taken one at a time.
          val bound: Int = species.loopBound(${reach})
          ${looping('species, 'step, 'bound, Unset)}
        }
    else
      val kinds: List[Kind] = strangers
      val groups: List[(Kind, Int)] = (kind :: kinds).map: sort => (sort, group(sort))

      ' {
          val lanes: Int = ${step(groups)}

          val species: VectorSpecies[boxed] =
            ${narrowest[boxed](kind, '{lanes*${Expr(group(kind))}})}

          val valid: VectorMask[boxed] = species.indexInRange(0, lanes).nn
          val junk: Boolean = species.length() > lanes

          $ {
              others(kinds, 'lanes, List(), '{species.length()}): (species0, longest) =>
                // The vector of a kind, which is the one the loop works in if it is no other.
                def shaped(sort: Kind): Term =
                  def recur(known: List[(Kind, Term)]): Term = known match
                    case (found, term) :: tail => if found == sort then term else recur(tail)
                    case _                     => 'species.untyped

                  recur(species0)

                val stores: List[Store] = plan.stores.to[List]

                gathering(plan.extras.to[List], shaped, List()): gathers =>
                  spreading(stores, shaped, 'lanes, List(), List()): (spreads, placings) =>
                    bytewise(sizes, shaped, 'lanes, List()): bytewise =>
                      ' {
                          val slack: Int = $longest - lanes

                          $ {
                              looping
                                ( 'species,
                                  'lanes,
                                  '{0},
                                  Mixing
                                    ( 'lanes, 'valid, 'junk, 'slack, species0, gathers, spreads,
                                      placings, bytewise ) )
                            }
                        }
            }
        }
