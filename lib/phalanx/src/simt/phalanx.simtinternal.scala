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

import anticipation.*
import denominative.*
import fulminate.*
import gigantism.*
import rudiments.*
import vacuous.*

// The generator of a loop which runs on a device.
//
// A nest of `simt` binders is read by the reader which reads a nest of `simd` ones,
// `protointernal.plan`, into the same `Plan`, so the two cannot disagree about what a lambda
// means. Here the plan is written out a third time: as the source of a kernel of OpenCL C,
// which is a string by the time the program is compiled, and as the call which gives that
// source, the loop's buffers and its operands to the device when the program runs.
//
// A kernel gives what the sequential loop would, to the last bit, which is what decides how
// each operation is written. Whole numbers are added and multiplied as unsigned ones, which
// wrap, where the signed ones of C need not; every operation on bytes and shorts is brought
// back to their width, which C's would leave as an `int`; floats are never contracted into a
// fused multiplication and addition; and the least and greatest of floats, and the whole
// numbers made from them, are those of the JVM.
object simtinternal:
  import phalanx.protointernal.{Comparison, Condition, Extra, Kind, Operator, Plan, Shift, Value}

  private def signed(kind: Kind): String = kind match
    case Kind.Bytes   => "char"
    case Kind.Shorts  => "short"
    case Kind.Ints    => "int"
    case Kind.Longs   => "long"
    case Kind.Floats  => "float"
    case Kind.Doubles => "double"

  private def unsigned(kind: Kind): String = kind match
    case Kind.Bytes  => "uchar"
    case Kind.Shorts => "ushort"
    case Kind.Ints   => "uint"
    case Kind.Longs  => "ulong"
    case other       => signed(other)

  // The unsigned type which the arithmetic of a kind is done in: one which is not promoted
  // to a signed type, whose overflow would be undefined.
  private def wide(kind: Kind): String = if kind == Kind.Longs then "ulong" else "uint"

  // A value of one kind as the value of another, as `protointernal.converted` has it.
  private def converted(from: Kind, order: Boolean, to: Kind, value: String): String =
    val target: String = signed(to)

    if from == to then value
    else if phalanx.protointernal.floating(from) then to match
      case Kind.Bytes | Kind.Shorts => s"(($target)convert_int_sat($value))"
      case Kind.Ints                => s"convert_int_sat($value)"
      case Kind.Longs               => s"convert_long_sat($value)"
      case _                        => s"(($target)$value)"
    else if !order then s"(($target)$value)"
    else from match
      case Kind.Ints =>
        to match
          case Kind.Floats =>
            s"(($value) < 0 ? (float)($value) + 4294967296.0f : (float)($value))"

          case Kind.Doubles =>
            s"((double)($value) + (($value) < 0 ? 4294967296.0 : 0.0))"

          case _ =>
            s"(($target)(uint)$value)"

      case Kind.Longs =>
        to match
          case Kind.Floats =>
            s"(($value) < 0 ? (float)($value) + 18446744073709551616.0f : (float)($value))"

          case Kind.Doubles =>
            s"(($value) < 0 ? (double)($value) + 18446744073709551616.0 : (double)($value))"

          case _ =>
            s"(($target)$value)"

      case _ =>
        s"(($target)(${unsigned(from)})$value)"

  // The least and the greatest of two floats as `Math.min` and `Math.max` have them: a value
  // which is not a number if either is not, and the noughts told apart by their signs.
  private def extremes(kind: Kind): String =
    val float: String = signed(kind)
    val bits: String = if kind == Kind.Floats then "uint" else "ulong"

    s"""
    |static $float least($float a, $float b) {
    |  if (a != a) return a;
    |  if (b != b) return b;
    |  if (a == 0 && b == 0) return as_$float(as_$bits(a) | as_$bits(b));
    |  return a < b ? a : b;
    |}
    |static $float greatest($float a, $float b) {
    |  if (a != a) return a;
    |  if (b != b) return b;
    |  if (a == 0 && b == 0) return as_$float(as_$bits(a) & as_$bits(b));
    |  return a > b ? a : b;
    |}
    |""".stripMargin.nn

  // The source of the kernel of a plan. Its arguments are the loop's buffers, in the order of
  // its lanes; its operands, in the order the plan numbers them; the distance of each
  // neighbor it reads, in the order of the plan's extras; and the number of its positions.
  def source(plan: Plan): String =
    val kind: Kind = plan.kind
    val element: String = signed(kind)
    val natural: String = unsigned(kind)
    val working: String = wide(kind)
    val fractional: Boolean = phalanx.protointernal.floating(kind)
    val reads: List[Int] = phalanx.protointernal.used(plan)
    val text: java.lang.StringBuilder = java.lang.StringBuilder()

    def line(content: String): Unit =
      text.append(content)
      text.append('\n')

    def shifted(shift: Shift, operand: String, places: Int): String =
      if fractional then operand
      else if kind == Kind.Bytes || kind == Kind.Shorts then
        val size: Int = phalanx.protointernal.width(kind)
        val mask: String = if size == 8 then "0xffu" else "0xffffu"
        val bits: String = s"((uint)$operand & $mask)"
        val count: Int = places & 31
        val back: Int = (size - places) & (size - 1)

        shift match
          case Shift.Left        => s"(($element)((uint)$operand << $count))"
          case Shift.Right       => s"(($element)((int)$operand >> $count))"
          case Shift.Logical     => s"(($element)($bits >> $count))"
          case Shift.RotateLeft  => s"(($element)(($bits << $count) | ($bits >> $back)))"
          case Shift.RotateRight => s"(($element)(($bits >> $count) | ($bits << $back)))"
      else
        val size: Int = phalanx.protointernal.width(kind)
        val count: Int = places & (size - 1)
        val back: Int = (size - count) & (size - 1)

        shift match
          case Shift.Left    => s"(($element)(($natural)$operand << $count))"
          case Shift.Right   => s"($operand >> $count)"
          case Shift.Logical => s"(($element)(($natural)$operand >> $count))"

          case Shift.RotateLeft =>
            s"(($element)rotate(($natural)$operand, ($natural)$count))"

          case Shift.RotateRight =>
            s"(($element)rotate(($natural)$operand, ($natural)$back))"

    def emit(value: Value): String = value match
      case Value.Element(lane)   => s"e$lane"
      case Value.Constant(index) => s"k$index"
      case Value.Extra(slot)     => s"x$slot"

      case Value.Shifted(shift, inner, places) =>
        shifted(shift, emit(inner), places)

      case Value.Binary(operator, left0, right0) =>
        val left: String = emit(left0)
        val right: String = emit(right0)

        def wrapping(symbol: String): String =
          if fractional then s"($left $symbol $right)"
          else s"(($element)(($working)$left $symbol ($working)$right))"

        def ordered(whole: String, float: String): String =
          if fractional then s"$float($left, $right)" else s"$whole($left, $right)"

        def unordered(name: String): String =
          s"(($element)$name(($natural)$left, ($natural)$right))"

        operator match
          case Operator.Add                        => wrapping("+")
          case Operator.Subtract                   => wrapping("-")
          case Operator.Multiply                   => wrapping("*")
          case Operator.Divide                     => s"($left / $right)"
          case Operator.And                        => s"(($element)($left & $right))"
          case Operator.Or                         => s"(($element)($left | $right))"
          case Operator.Xor                        => s"(($element)($left ^ $right))"
          case Operator.Least                      => ordered("min", "least")
          case Operator.Greatest                   => ordered("max", "greatest")
          case Operator.UnsignedLeast              => unordered("min")
          case Operator.UnsignedGreatest           => unordered("max")
          case Operator.SaturatingAdd              => s"add_sat($left, $right)"
          case Operator.SaturatingSubtract         => s"sub_sat($left, $right)"
          case Operator.UnsignedSaturatingAdd      => unordered("add_sat")
          case Operator.UnsignedSaturatingSubtract => unordered("sub_sat")

      case Value.Negation(inner) =>
        val operand: String = emit(inner)
        if fractional then s"(-$operand)" else s"(($element)(($working)0 - ($working)$operand))"

      case Value.Complement(inner) =>
        s"(($element)(~${emit(inner)}))"

      case Value.Absolute(inner) =>
        val operand: String = emit(inner)
        if fractional then s"fabs($operand)" else s"(($element)abs($operand))"

      case Value.Blend(test, affirmative, negative) =>
        s"(($element)(${tested(test)} ? ${emit(affirmative)} : ${emit(negative)}))"

      case Value.Filtered(inner, _) =>
        emit(inner)

    def tested(condition: Condition): String = condition match
      case Condition.Compare(comparison, left0, right0) =>
        val left: String = emit(left0)
        val right: String = emit(right0)
        def ranked(symbol: String): String = s"(($natural)$left $symbol ($natural)$right)"

        comparison match
          case Comparison.Equal          => s"($left == $right)"
          case Comparison.Unequal        => s"($left != $right)"
          case Comparison.Less           => s"($left < $right)"
          case Comparison.LessOrEqual    => s"($left <= $right)"
          case Comparison.Greater        => s"($left > $right)"
          case Comparison.GreaterOrEqual => s"($left >= $right)"
          case Comparison.Lower          => ranked("<")
          case Comparison.LowerOrEqual   => ranked("<=")
          case Comparison.Higher         => ranked(">")
          case Comparison.HigherOrEqual  => ranked(">=")

      case Condition.Conjunction(left, right) =>
        s"(${tested(left)} && ${tested(right)})"

      case Condition.Disjunction(left, right) =>
        s"(${tested(left)} || ${tested(right)})"

      case Condition.Inversion(inner) =>
        s"(!${tested(inner)})"

    // An element of a buffer, as a value of the kind the loop works in.
    def fetch(lane: Int, place: String): String =
      val (sort, order) = phalanx.protointernal.laneKind(plan, lane)
      converted(sort, order, kind, s"c$lane[$place]")

    val doubles: Boolean = kind == Kind.Doubles || plan.binders.exists(_.kind == Kind.Doubles)

    line("#pragma OPENCL FP_CONTRACT OFF")
    if doubles then line("#pragma OPENCL EXTENSION cl_khr_fp64 : enable")
    if fractional then text.append(extremes(kind))

    text.append("__kernel void loop(")

    plan.binders.fold(0): (lane, binder) =>
      text.append(s"__global ${signed(binder.kind)}* c$lane, ")
      lane + 1

    plan.constants.fold(0): (index, constant) =>
      text.append(s"const $element k$index, ")
      index + 1

    plan.extras.fold(0): (slot, extra) =>
      extra match
        case Extra.Neighbor(_, _) => text.append(s"const int s$slot, ")
        case _                    => ()

      slot + 1

    line("const int length) {")
    line("  const int i = (int)get_global_id(0);")

    plan.binders.fold(0): (lane, binder) =>
      if reads.has(lane) then line(s"  const $element e$lane = ${fetch(lane, "i")};")
      lane + 1

    // What a kernel has beside its elements: first what is read from a buffer or is the
    // position, and then, in their order, what is made from other lanes.
    plan.extras.fold(0): (slot, extra) =>
      extra match
        case Extra.Position =>
          line(s"  const $element x$slot = ($element)i;")

        case Extra.Neighbor(lane, _) =>
          line(s"  const int p$slot = i + s$slot;")

          val within: String = s"p$slot >= 0 && p$slot < length"
          line(s"  const $element x$slot = ($within) ? ${fetch(lane, s"p$slot")} : ($element)0;")

        case Extra.Phase(lane, start) =>
          val place: String = s"i*${phalanx.protointernal.stride(plan, lane)} + $start"
          line(s"  const $element x$slot = ${fetch(lane, place)};")

        case _ =>
          ()

      slot + 1

    plan.extras.fold(0): (slot, extra) =>
      extra match
        case Extra.Local(made) => line(s"  const $element x$slot = ${emit(made)};")
        case _                 => ()

      slot + 1

    // Everything which is stored is worked out before any of it is, so that every lane is
    // the element which was loaded.
    plan.stores.fold(0): (index, store) =>
      line(s"  const $element v$index = ${emit(store.value)};")
      line(s"  const int g$index = ${store.condition.lay("1")(tested(_))};")
      index + 1

    plan.stores.fold(0): (index, store) =>
      val (sort, _) = phalanx.protointernal.laneKind(plan, store.lane)

      val place: String = store.phase.lay("i"): phase =>
        s"i*${phalanx.protointernal.stride(plan, store.lane)} + $phase"

      val stored: String = converted(kind, plan.unsigned, sort, s"v$index")
      line(s"  if (g$index) c${store.lane}[$place] = $stored;")
      index + 1

    line("}")
    Universal.toString(text)

  // The operand of a kernel as the bits which are given to the device.
  private def bits(kind: Kind, term: Term)(using Quotes): Expr[Long] = kind match
    case Kind.Bytes   => '{${term.narrow[Byte].expr}.toLong}
    case Kind.Shorts  => '{${term.narrow[Short].expr}.toLong}
    case Kind.Ints    => '{${term.narrow[Int].expr}.toLong}
    case Kind.Longs   => term.narrow[Long].expr
    case Kind.Floats  => '{java.lang.Float.floatToRawIntBits(${term.narrow[Float].expr}).toLong}
    case Kind.Doubles => '{java.lang.Double.doubleToRawLongBits(${term.narrow[Double].expr})}

  // The outermost binder of a nest: the macro, given the marker which an inner binder would
  // have left.
  transparent inline def binding[element, result]
    ( inline buffer: Gpu.Buffer[element]^, inline backend: Simt.Backend )
    ( inline body: phalanx.internal.Scope ?=> Lane[element] => result )
  :   Any =

    $ {
        loop
          ( '{phalanx.internal.bound(buffer, Gpu.Buffer.vectorizable[element])(body)}, 'backend )
      }

  def loop(marker: Expr[Any], backend: Expr[Simt.Backend]): Macro[Any] =
    val tree: Term = phalanx.protointernal.strip(marker.untyped)
    val sequential: phalanx.protointernal.Dispatch = phalanx.protointernal.Dispatch.Sequential
    val plan: Plan = phalanx.protointernal.plan(tree, false, sequential)

    plan.binders.each: binder =>
      if !binder.resident then
        val message =
          m"""
            every collection of a `simt` loop is a buffer of the device the loop runs on: put
            this one in a `Gpu.Buffer`
          """

        halt(151, 13, message, binder.collection.position)

    def refuse(what: Message): Nothing =
      val message =
        m"""
          a loop which runs on a device cannot $what: its elements are worked out in no order,
          each without the others
        """

      halt(151, 13, message, tree.position)

    if !plan.reductions.nil then refuse(m"be reduced to a value yet")
    if plan.swept.present then refuse(m"sweep a lane into an array")
    if plan.located.present || plan.charted.present then refuse(m"give the places it finds")
    if !plan.tables.nil then refuse(m"look elements up in a table yet")

    plan.stores.each: store =>
      if store.packed.present then refuse(m"store the elements it keeps next to one another")
      if store.packing.present then refuse(m"store the bytes of elements of another type yet")

    plan.extras.each:
      case Extra.Running(_)         => refuse(m"keep a running total")
      case Extra.Lookup(_, _)       => refuse(m"look elements up in a table yet")
      case Extra.Packed(_, _, _, _) => refuse(m"read bytes as elements of another type yet")
      case _                        => ()

    def neighbored(lane: Int): Boolean = plan.extras.exists:
      case Extra.Neighbor(source, _) => source == lane
      case _                         => false

    def stored(lane: Int): Boolean = plan.stores.exists(_.lane == lane)

    val text: Expr[String] = Expr(source(plan))
    var call: Expr[Gpu.Call] = '{Gpu.Call($text.tt)}

    plan.binders.fold(0): (lane, binder) =>
      val buffer: Expr[Gpu.Buffer[?]] = binder.collection.narrow[Gpu.Buffer[?]].expr
      val role: Int = if neighbored(lane) then 1 else if stored(lane) then 2 else 0
      call = '{$call.buffer($buffer, ${Expr(binder.stride)}, ${Expr(role)})}
      lane + 1

    val width: Int = phalanx.protointernal.width(plan.kind)/8

    plan.constants.each: constant =>
      call = '{$call.scalar(${bits(plan.kind, constant)}, ${Expr(width)})}

    plan.extras.each:
      case Extra.Neighbor(_, shift) => call = '{$call.scalar($shift.toLong, 4)}
      case _                        => ()

    val first: Expr[Gpu.Buffer[?]] =
      plan.binders.at(Prim).or(phalanx.protointernal.unplanned).collection
      . narrow[Gpu.Buffer[?]].expr

    '{$call.run($first)}.untyped.narrow[Any]
