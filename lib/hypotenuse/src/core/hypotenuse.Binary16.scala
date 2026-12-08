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
package hypotenuse

import java.lang.{Double as JDouble, Float as JFloat}

// The conversions between IEEE 754 binary16, a floating-point number in sixteen bits, and the
// floats and doubles which arithmetic is done in. They are what `java.lang.Float` has had as
// `float16ToFloat` and `floatToFloat16` since Java 20, written out, because Scala.js has
// neither, and because nothing in `java.base` narrows a double: a double cannot be narrowed by
// way of a float, since rounding twice does not always give what rounding once would.
//
// A binary16 number has a sign bit, five bits of exponent and ten of fraction. Its greatest
// finite value is 65504, and its least positive one is two to the power of -24.
private[hypotenuse] object Binary16:
  // Two to the power of -24, the least positive binary16 number, and half of it, at and below
  // which a number is narrowed to nought.
  private val Least: Float = JFloat.intBitsToFloat(0x33800000)
  private val Negligible: Float = JFloat.intBitsToFloat(0x33000000)
  private val NegligibleDouble: Double = JDouble.longBitsToDouble(0x3e60000000000000L)

  // The float which sixteen bits are, as a binary16 number. Every one of them is a float
  // exactly. The fraction of a NaN is kept, in the upper bits of the float's.
  def widen(bits: Short): Float =
    val sign: Int = (bits & 0x8000) << 16
    val exponent: Int = (bits & 0x7c00) >>> 10
    val fraction: Int = bits & 0x03ff

    // Nought, or a subnormal number, which is its fraction of the least positive one.
    def subnormal: Float =
      val magnitude: Float = fraction*Least
      if sign == 0 then magnitude else -magnitude

    if exponent == 0x1f then JFloat.intBitsToFloat(sign | 0x7f800000 | (fraction << 13))
    else if exponent == 0 then subnormal
    else JFloat.intBitsToFloat(sign | ((exponent + 112) << 23) | (fraction << 13))

  // The sixteen bits of the binary16 number nearest to a float, and of the even one of two
  // which are equally near. A float beyond the greatest binary16 number by half the distance
  // to the next is an infinity. As much of a NaN's fraction is kept as there is room for.
  def narrow(float: Float): Short =
    val raw: Int = JFloat.floatToRawIntBits(float)
    val sign: Int = (raw >>> 16) & 0x8000

    if !Universal.equal(float, float) then
      val fraction: Int = ((raw & 0x007fe000) >> 13) | ((raw & 0x00001ff0) >> 4) | (raw & 0xf)
      (sign | 0x7c00 | fraction).toShort
    else
      val magnitude: Float = if float < 0.0f then -float else float

      if magnitude >= 65520.0f then (sign | 0x7c00).toShort
      else if magnitude <= Negligible then sign.toShort
      else rounded(sign, ((raw >>> 23) & 0xff) - 127, (raw & 0x007fffff).toLong, 23)

  // The same, of a double.
  def narrow(double: Double): Short =
    val raw: Long = JDouble.doubleToRawLongBits(double)
    val sign: Int = ((raw >>> 48) & 0x8000L).toInt

    if !Universal.equal(double, double) then (sign | 0x7e00 | ((raw >>> 42) & 0x1ffL).toInt).toShort else
      val magnitude: Double = if double < 0.0 then -double else double

      if magnitude >= 65520.0 then (sign | 0x7c00).toShort
      else if magnitude <= NegligibleDouble then sign.toShort
      else rounded(sign, ((raw >>> 52) & 0x7ffL).toInt - 1023, raw & 0x000fffffffffffffL, 52)

  // A normal number, given as its sign, its exponent and the `width` bits of its fraction,
  // as a binary16 number. A number too small to be a normal binary16 one is a subnormal one:
  // its leading bit is put back, and its fraction is shifted down by as far as its exponent
  // is short. What is shifted out decides the rounding: up, if it is more than half of the
  // last place kept, or exactly half and the last place is odd. A carry out of the fraction
  // goes into the exponent, which is how a number rounds up to the next power of two, and
  // the greatest to an infinity.
  private def rounded(sign: Int, exponent0: Int, fraction: Long, width: Int): Short =
    val subnormal: Boolean = exponent0 < -14
    val exponent: Int = if subnormal then -15 else exponent0
    val significand: Long = if subnormal then fraction | (1L << width) else fraction
    val shift: Int = width - 10 + (if subnormal then -14 - exponent0 else 0)
    val kept: Int = (significand >> shift).toInt
    val last: Long = significand & (1L << shift)
    val half: Long = significand & (1L << (shift - 1))
    val rest: Long = significand & ((1L << (shift - 1)) - 1L)
    val up: Int = if half != 0L && (last | rest) != 0L then 1 else 0

    (sign | (((exponent + 15) << 10) + kept + up)).toShort
