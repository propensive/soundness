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
package anticipation

import scala.annotation.tailrec

// The text of a `Double` or a `Float` as Java writes it, worked out from what a platform writes
// which is not Java's. Scala.js writes a `Double` as JavaScript does, so `10.0` is `10` and
// `1.0E21` is `1e+21`, and writes a `Float` as the `Double` it is held in, so `3.1f` is
// `3.0999999046325684`; Scala Native differs from Java only for a few numbers of each kind.
// Both are the same text on every platform here.
//
// Java's rule (`java.lang.Double.toString`, since Java 19) is to take the decimals which round
// to the number, find the least number of digits any of them has, but no fewer than two, and
// of those with that many write the nearest to the number, and of two equally near the one
// whose last digit is even. It is written in decimal notation from a thousandth up to ten
// million, and otherwise as one digit, a point, the rest and an exponent, always with a digit
// after the point.
//
// A platform's own `Double.toString` is relied on for the digits of a `Double`: JavaScript's
// rule differs from Java's only in allowing one digit, which matters only to the least
// subnormal numbers, and they are worked out here. Nothing here parses a number, makes a big
// one, or uses a regular expression, since each would be linked into every Scala.js program
// which writes a number.
private[anticipation] object Shortest:
  // The significant digits of a positive number, with no zero at either end, and where its
  // decimal point goes: the number is `0.digits × 10^point`. Two are in the order of their
  // points and then of their digits, since neither begins with a zero.
  private final class Decimal(val digits: String, val point: Int):
    def compare(right: Decimal): Int =
      if point < right.point then -1 else if point > right.point then 1
      else Primitive.compareTo(digits, right.digits)

  private val zeros: String = "0000000"
  private val smallest: Double = java.lang.Double.MIN_VALUE

  @tailrec
  private def leading(string: String, index: Int): Int =
    if index < Primitive.length(string) - 1 && Primitive.startsWith(string, "0", index)
    then leading(string, index + 1)
    else index

  @tailrec
  private def trailing(string: String, start: Int, end: Int): Int =
    if end > start + 1 && Primitive.startsWith(string, "0", end - 1)
    then trailing(string, start, end - 1)
    else end

  private def power(string: String): Int =
    if Primitive.startsWith(string, "+") then Integer.parseInt(Primitive.substring(string, 1))
    else Integer.parseInt(string)

  // Reads what any platform writes for a positive, finite number which is not zero: `1234.5`,
  // `0.00012` and `1.5E-7` from Java, and `10`, `1e+21` and `5e-324` from JavaScript.
  private def decimal(string: String): Decimal =
    val mark = Math.max(Primitive.indexOf(string, 'e'), Primitive.indexOf(string, 'E'))
    val mantissa = if mark < 0 then string else Primitive.substring(string, 0, mark)
    val exponent = if mark < 0 then 0 else power(Primitive.substring(string, mark + 1))
    val dot = Primitive.indexOf(mantissa, '.')
    val whole = if dot < 0 then Primitive.length(mantissa) else dot

    val all =
      if dot < 0 then mantissa
      else Primitive.substring(mantissa, 0, dot)+Primitive.substring(mantissa, dot + 1)

    val start = leading(all, 0)

    val end = trailing(all, start, Primitive.length(all))
    Decimal(Primitive.substring(all, start, end), whole - start + exponent)

  // The decimal which is a whole number times a power of ten
  private def decimal(number: Long, exponent: Int): Decimal =
    val digits = String.valueOf(number).nn
    val length = Primitive.length(digits)
    Decimal(Primitive.substring(digits, 0, trailing(digits, 0, length)), length + exponent)

  private def layout(negative: Boolean, decimal: Decimal): String =
    val digits = decimal.digits
    val point = decimal.point
    val sign = if negative then "-" else ""

    if point < -2 || point > 7 then
      val rest = if Primitive.length(digits) < 2 then "0" else Primitive.substring(digits, 1)
      sign+Primitive.substring(digits, 0, 1)+"."+rest+"E"+(point - 1)
    else if point <= 0 then sign+"0."+Primitive.substring(zeros, 0, -point)+digits
    else if Primitive.length(digits) <= point
    then sign+digits+Primitive.substring(zeros, 0, point - Primitive.length(digits))+".0"
    else sign+Primitive.substring(digits, 0, point)+"."+Primitive.substring(digits, point)

  def double(value: Double): String =
    if java.lang.Double.isNaN(value) then "NaN" else
      val negative = value < 0.0 || 1.0/value < 0.0
      val magnitude = if negative then -value else value

      if magnitude > java.lang.Double.MAX_VALUE then (if negative then "-Infinity" else "Infinity")
      else if !(magnitude > 0.0) then (if negative then "-0.0" else "0.0")
      else
        val shortest = decimal(String.valueOf(magnitude).nn)

        // A number of one digit is nearest to that digit and a zero, of all those of two
        // digits, unless it is among the least subnormal numbers, which are so far apart that
        // another of two digits may be nearer: the least of all is `4.9E-324`, not `5.0E-324`.
        if Primitive.length(shortest.digits) < 2 && magnitude < 1.0e-320
        then layout(negative, subnormal(magnitude/smallest*4.9406564584124654, -324))
        else layout(negative, shortest)

  // The decimal of two digits nearest to a number, given in units of a power of ten
  @tailrec
  private def subnormal(units: Double, exponent: Int): Decimal =
    if units < 10.0 then subnormal(units*10.0, exponent - 1)
    else if units >= 100.0 then subnormal(units/10.0, exponent + 1)
    else decimal(Math.round(units), exponent)

  def float(value: Float): String =
    if java.lang.Float.isNaN(value) then "NaN" else
      val negative = value < 0.0f || 1.0f/value < 0.0f
      val magnitude: Float = if negative then -value else value

      if magnitude > java.lang.Float.MAX_VALUE then (if negative then "-Infinity" else "Infinity")
      else if !(magnitude > 0.0f) then (if negative then "-0.0" else "0.0")
      else layout(negative, shortest(magnitude))

  @tailrec
  private def fives(power: Int, product: Long): Long =
    if power < 1 then product else fives(power - 1, product*5L)

  private inline val Part = 0xffffffffL

  // A whole number of up to 192 bits, in six parts of thirty-two, the least first. It is all
  // the arithmetic that an exact comparison needs: a number below two to the thirty-first
  // times a power of five no greater than the fifty-fourth has fewer than 160 bits.
  private final class Wide
    ( val part0: Long, val part1: Long, val part2: Long, val part3: Long, val part4: Long,
      val part5: Long ):

    // The product with a factor below two to the thirty-first, so that no part overflows
    def times(factor: Long): Wide =
      val next0 = part0*factor
      val next1 = part1*factor + (next0 >>> 32)
      val next2 = part2*factor + (next1 >>> 32)
      val next3 = part3*factor + (next2 >>> 32)
      val next4 = part4*factor + (next3 >>> 32)
      val next5 = part5*factor + (next4 >>> 32)

      new Wide
        ( next0 & Part, next1 & Part, next2 & Part, next3 & Part, next4 & Part, next5 & Part )

    @tailrec
    def power(count: Int): Wide =
      if count < 13 then times(fives(count, 1L)) else times(1220703125L).power(count - 13)

    def small: Boolean = part1 + part2 + part3 + part4 + part5 == 0L

    def compare(right: Wide): Int =
      if part5 != right.part5 then (if part5 < right.part5 then -1 else 1)
      else if part4 != right.part4 then (if part4 < right.part4 then -1 else 1)
      else if part3 != right.part3 then (if part3 < right.part3 then -1 else 1)
      else if part2 != right.part2 then (if part2 < right.part2 then -1 else 1)
      else if part1 != right.part1 then (if part1 < right.part1 then -1 else 1)
      else if part0 != right.part0 then (if part0 < right.part0 then -1 else 1)
      else 0

  private object Wide:
    // A number below two to the thirty-second, times a power of two no greater than the 160th
    def apply(number: Long, shift: Int): Wide =
      val index = shift/32
      val low = number << shift%32 & Part
      val high = number >>> 32 - shift%32 & Part*(if shift%32 == 0 then 0L else 1L)

      def part(place: Int): Long =
        if place == index then low else if place == index + 1 then high else 0L

      new Wide(part(0), part(1), part(2), part(3), part(4), part(5))

  // Whether `left × 5^fives` is less than (negative), equal to (zero) or greater than
  // `right × 2^twos`, exactly, for two positive numbers below two to the thirty-first
  private def order(left: Long, fives: Int, right: Long, twos: Int): Int =
    val product = Wide(left, 0).power(fives)

    if twos > 160 then -1
    else if twos >= 0 then product.compare(Wide(right, twos))
    else if !product.small || twos < -31 then 1
    else
      val shifted: Long = product.part0 << -twos
      if shifted < right then -1 else if shifted > right then 1 else 0

  // Whether a whole number times a power of ten is less than, equal to or greater than a
  // bound, exactly. A bound is a float or midway between two, so is a number of twenty-six
  // bits or fewer times a power of two, and the comparison is one of whole numbers.
  private def order(number: Long, exponent: Int, bound: Double): Int =
    val bits: Long = java.lang.Double.doubleToRawLongBits(bound)
    val significand: Long = ((bits & 0xfffffffffffffL) | 0x10000000000000L) >>> 27
    val twos: Int = ((bits >>> 52) & 0x7ffL).toInt - 1048

    if exponent >= 0 then order(number, exponent, significand, twos - exponent)
    else -order(significand, -exponent, number, exponent - twos)

  // The decimals which round to a float are those between the two numbers midway to its
  // neighbours, and those two as well if its last bit is zero. Each of the two is a `Double`
  // exactly, and a decimal of nine digits or fewer which is not the text of such a `Double`
  // is on the side of it that it is on the side of that text, since no two such decimals are
  // near enough for the `Double` to lie between them. One which is that text is as near the
  // bound as a `Double` can tell, and only then is the order of the two worked out exactly.
  private def shortest(magnitude: Float): Decimal =
    val bits: Int = java.lang.Float.floatToRawIntBits(magnitude)
    val exact: Double = magnitude.toDouble
    val below: Double = java.lang.Float.intBitsToFloat(bits - 1).toDouble

    val above: Double =
      if bits == 0x7f7fffff then exact + (exact - below)
      else java.lang.Float.intBitsToFloat(bits + 1).toDouble

    val lower: Double = (exact + below)/2.0
    val upper: Double = exact + (above - exact)/2.0
    val even: Boolean = (bits & 1) == 0
    val precise: Decimal = decimal(String.valueOf(exact).nn)
    val least: Decimal = decimal(String.valueOf(lower).nn)
    val most: Decimal = decimal(String.valueOf(upper).nn)

    def rounds(number: Int, exponent: Int): Boolean =
      val candidate = decimal(number.toLong, exponent)
      val first = candidate.compare(least)
      val last = candidate.compare(most)

      def inward(bound: Double, side: Int): Boolean =
        val exact = order(number.toLong, exponent, bound)*side
        exact > 0 || exact == 0 && even

      (first > 0 || first == 0 && inward(lower, 1)) && (last < 0 || last == 0 && inward(upper, -1))

    @tailrec
    def search(count: Int): Decimal =
      if Primitive.length(precise.digits) <= count then precise else
        val number = Integer.parseInt(Primitive.substring(precise.digits, 0, count))
        val exponent = precise.point - count
        val down = rounds(number, exponent)
        val up = rounds(number + 1, exponent)

        if down && up then
          // The nearer of the two is told by the digits which follow, unless they are a five
          // alone: then the float is as near to midway as a `Double` can tell, and twice the
          // float is set against twice that, which is a whole number of the same unit.
          val rest = Primitive.compareTo(Primitive.substring(precise.digits, count), "5")
          val side = if rest != 0 then rest else -order(2L*number + 1L, exponent, 2.0*exact)

          if side < 0 || side == 0 && number%2 == 0 then decimal(number.toLong, exponent)
          else decimal(number.toLong + 1L, exponent)
        else if down then decimal(number.toLong, exponent)
        else if up then decimal(number.toLong + 1L, exponent)
        else search(count + 1)

    search(2)
