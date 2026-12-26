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

import scala.math

import soundness.*

object Tests extends Suite("arithmetic", m"Hypotenuse tests"):
  def run(): Unit =
    suite(m"Addition tests"):
      test(m"Construct an unsigned integer"):
        val left: U64 = 123

    suite(m"Bitmap tests"):
      test(m"Check first bit of 10"):
        B64(Data(0, 0, 0, 0, 0, 0, 0, 10)).bit(Prim)
      . assert(_ == false)

      test(m"Check second bit of 6"):
        B64(Data(0, 0, 0, 0, 0, 0, 0, 6)).bit(Sec)
      . assert(_ == true)

      test(m"Check third bit of 6"):
        B64(Data(0, 0, 0, 0, 0, 0, 0, 6)).bit(Ter)
      . assert(_ == true)

      test(m"Check fourth bit of 6"):
        B64(Data(0, 0, 0, 0, 0, 0, 0, 6)).bit(Quat)
      . assert(_ == false)

      test(m"Check first two bits of 6")(B64(Data(0, 0, 0, 0, 0, 0, 0, 6))(Prim thru Sec)).assert(_ == B64(2))
      test(m"Check first three bits of 6")(B64(Data(0, 0, 0, 0, 0, 0, 0, 6))(Prim thru Ter)).assert(_ == B64(6))
      test(m"Check first four bits of 6")(B64(Data(0, 0, 0, 0, 0, 0, 0, 6))(Prim thru Quat)).assert(_ == B64(6))
      test(m"Check middle two bits of 6")(B64(Data(0, 0, 0, 0, 0, 0, 0, 6))(Sec thru Ter)).assert(_ == B64(3))

      test(m"Check middle two bits as subsequent")(B64(Data(0, 0, 0, 0, 0, 0, 0, 6))(Prim.subsequent(2)))
      . assert(_ == B64(3))

      test(m"Check first two bits as preceding")(B64(Data(0, 0, 0, 0, 0, 0, 0, 6))(Ter.preceding(2)))
      . assert(_ == B64(2))


    suite(m"Median tests"):
      test(m"Simple median"):
        Iterable[Double](7, 25, 1, 24, 2, 3, 23, 4, 22, 5, 21).median
      . assert(_ == 7.0)

      test(m"Simple median, different pivot"):
        Iterable(25, 1, 24, 2, 3, 23, 4, 22, 5, 21, 7).median
      . assert(_ == 7.0)

      test(m"Simple median, even items"):
        Iterable(25, 1, 24, 2, 3, 23, 4, 22, 5, 21, 7, 8).median
      . assert(_ == 7.5)

      test(m"Simple median, even items, different order"):
        Iterable(8, 25, 1, 24, 2, 3, 23, 4, 22, 5, 21, 7).median
      . assert(_ == 7.5)

      test(m"Simple median, even items, different elements"):
        Iterable(10, 125, -1, 124, -2, -3, 123, -4, 122, -5, 121, 9).median
      . assert(_ == 9.5)

      test(m"Median of temperatures"):
        Iterable(Fahrenheit(10), Celsius(35), Celsius(40)).median
      . assert(_ == Celsius(35))

      test(m"Median of even number of temperatures"):
        Iterable(Fahrenheit(40), Celsius(35), Celsius(45), Celsius(80)).median
      . assert(_ == Celsius(40))

      test(m"Median of quantities"):
        Iterable(10*Metre/Second, 30*Metre/Second, 5*Metre/Second, 20*Metre/Second).median
      . assert(_ == 15*Metre/Second)

      // type Height = Quanta[(Feet[1], Inches[1])]

      // test(m"Median of quanta"):
      //   Iterable[Quanta[Height]](Quanta[Height](6, 11), Quanta[Height](5, 10), Quanta[Height](6, 2)).median
      // . assert(_ == Quanta[Height](6, 2))

    suite(m"Power tests"):
      test(m"Short ** beyond Short range does not truncate"):
        (200: Short) ** 2.0
      . assert(_.coincides(40000.0))

      test(m"Short ** preserves fractional results"):
        (1000: Short) ** 1.5
      . assert(_.coincides(math.pow(1000.0, 1.5)))

      test(m"Byte ** beyond Byte range does not truncate"):
        (50: Byte) ** 2.0
      . assert(_.coincides(2500.0))

      test(m"Int ** preserves fractional results"):
        2 ** 0.5
      . assert(_.coincides(math.sqrt(2.0)))

      test(m"Long ** preserves fractional results"):
        2L ** 0.5
      . assert(_.coincides(math.sqrt(2.0)))

    suite(m"Bit-pattern formatting"):
      test(m"Byte.hex of -1 is two characters"):
        (-1: Byte).hex
      . assert(_ == t"ff")

      test(m"Byte.hex of 0x80 is two characters"):
        (0x80.toByte).hex
      . assert(_ == t"80")

      test(m"Byte.binary of -1 is eight characters"):
        (-1: Byte).binary
      . assert(_ == t"11111111")

      test(m"Byte.octal of -1 is three characters"):
        (-1: Byte).octal
      . assert(_ == t"377")

      test(m"Short.hex of -1 is four characters"):
        (-1: Short).hex
      . assert(_ == t"ffff")

      test(m"Short.binary of -1 is sixteen characters"):
        (-1: Short).binary
      . assert(_ == t"1111111111111111")

      test(m"Short.octal of -1 is six characters"):
        (-1: Short).octal
      . assert(_ == t"177777")

      test(m"B8.binary shows eight bits"):
        (5: Byte).bits.binary
      . assert(_ == t"00000101")

      test(m"B8.binary shows a set top bit"):
        (0x80.toByte).bits.binary
      . assert(_ == t"10000000")

      test(m"B16.binary shows sixteen bits"):
        (0x0105: Short).bits.binary
      . assert(_ == t"0000000100000101")

      test(m"B32.binary shows thirty-two bits"):
        B32(5).binary
      . assert(_ == t"00000000000000000000000000000101")

      test(m"B64.binary shows sixty-four bits"):
        B64(-1L).binary
      . assert(_ == t"1"*64)

      test(m"U8.hex is hexadecimal"):
        U8((-1: Byte).bits).hex
      . assert(_ == t"ff")

      test(m"B8.ones counts only its own eight bits"):
        (0x80.toByte).bits.ones.int
      . assert(_ == 1)

      test(m"B8.zeros counts only its own eight bits"):
        (0x80.toByte).bits.zeros.int
      . assert(_ == 7)

      test(m"B16.ones counts only its own sixteen bits"):
        (-1: Short).bits.ones.int
      . assert(_ == 16)

      test(m"B64.zeros counts all sixty-four bits"):
        B64(-1L).zeros.int
      . assert(_ == 0)

      test(m"U16 at its maximum is not less than or equal to one"):
        U16((-1: Short).bits) <= U16((1: Short).bits)
      . assert(_ == false)

      test(m"U16 at its maximum is greater than or equal to one"):
        U16((-1: Short).bits) >= U16((1: Short).bits)
      . assert(_ == true)

      test(m"F32 from sign, exponent and mantissa is IEEE 754"):
        F32(false, (127: Short).bits, B32(0))
      . assert(_ == F32(1.0f))

      test(m"A negative F32 keeps its exponent and mantissa"):
        F32(true, (128: Short).bits, B32(0x400000))
      . assert(_ == F32(-3.0f))

      test(m"F64 from sign, exponent and mantissa is IEEE 754"):
        F64(false, (1023: Short).bits, B64(0L))
      . assert(_ == F64(1.0))

    suite(m"Fixed-width arithmetic"):
      import arithmeticOptions.uncheckedOverflow, arithmeticOptions.uncheckedDivision

      test(m"S32 addition wraps"):
        S32.Max + S32(1.bits)
      . assert(_ == S32.Min)

      test(m"U8 addition wraps"):
        U8.Max + U8(1.toByte.bits)
      . assert(_ == U8.Min)

      test(m"S64 subtraction"):
        S64(5L.bits) - S64(8L.bits)
      . assert(_ == S64((-3L).bits))

      test(m"U32 multiplication wraps"):
        U32(0x80000000.bits)*U32(2.bits)
      . assert(_ == U32.Min)

      test(m"S32 division truncates"):
        S32((-7).bits)/S32(2.bits)
      . assert(_ == S32((-3).bits))

      test(m"U64 division is unsigned"):
        U64.Max/U64(2L.bits)
      . assert(_ == U64(Long.MaxValue.bits))

      test(m"U32 division is unsigned"):
        U32.Max/U32(2.bits)
      . assert(_ == U32(Int.MaxValue.bits))

      test(m"an ascribed integer literal operand"):
        val count: U64 = 41
        count + (1: U64)
      . assert(_ == U64(42L.bits))

      test(m"F64 addition"):
        F64(1.5) + F64(2.0)
      . assert(_ == F64(3.5))

      test(m"F64 negation"):
        -F64(2.0)
      . assert(_ == F64(-2.0))

      test(m"F64 with a Double operand"):
        F64(1.5)*2.0
      . assert(_ == F64(3.0))

      test(m"F64 with an Int literal operand"):
        F64(1.5)*2
      . assert(_ == F64(3.0))

      test(m"F64 with an S32 operand"):
        F64(1.0) + S32(2.bits)
      . assert(_ == F64(3.0))

      test(m"F64 with a U8 operand above 127"):
        F64(0.5) + U8(200.toByte.bits)
      . assert(_ == F64(200.5))

      test(m"F32 division by a Float"):
        F32(1.5f)/2.0f
      . assert(_ == F32(0.75f))

      test(m"F32 negation"):
        -F32(2.0f)
      . assert(_ == F32(-2.0f))

      def twice[number: Addable by number to number](value: number): number = value + value

      test(m"S32 satisfies a generic Addable bound"):
        twice(S32(21.bits))
      . assert(_ == S32(42.bits))

      test(m"F64 satisfies a generic Addable bound"):
        val value: F64 = F64(1.25)
        twice(value)
      . assert(_ == F64(2.5))

    suite(m"Checked overflow"):
      import arithmeticOptions.checkedOverflow

      test(m"S64.Min + S64(-1) overflows"):
        safely(S64.Min + S64((-1L).bits))
      . assert(_.absent)

      test(m"S64.Min + S64.Min overflows"):
        safely(S64.Min + S64.Min)
      . assert(_.absent)

      test(m"S64.Max + S64(1) overflows"):
        safely(S64.Max + S64(1L.bits))
      . assert(_.absent)

      test(m"S64(5) + S64(3) does not overflow"):
        import strategies.throwUnsafely
        (S64(5L.bits) + S64(3L.bits)).long
      . assert(_ == 8L)

      test(m"S64(-5) + S64(-3) does not overflow"):
        import strategies.throwUnsafely
        (S64((-5L).bits) + S64((-3L).bits)).long
      . assert(_ == -8L)

      test(m"the checked sum satisfies a raises type"):
        def sum(left: S32, right: S32): S32 raises hypotenuse.Arithmetic.Error = left + right
        safely(sum(S32(2.bits), S32(3.bits)))
      . assert(_ == S32(5.bits))

      test(m"S32.Min + S32(-1) overflows"):
        safely(S32.Min + S32((-1).bits))
      . assert(_.absent)

      test(m"S32.Max + S32(1) overflows"):
        safely(S32.Max + S32(1.bits))
      . assert(_.absent)

      test(m"S16.Min + S16(-1) overflows"):
        safely(S16.Min + S16((-1: Short).bits))
      . assert(_.absent)

      test(m"S16.Max + S16(1) overflows"):
        safely(S16.Max + S16((1: Short).bits))
      . assert(_.absent)

      test(m"S8.Min + S8(-1) overflows"):
        safely(S8.Min + S8((-1: Byte).bits))
      . assert(_.absent)

      test(m"S8.Max + S8(1) overflows"):
        safely(S8.Max + S8((1: Byte).bits))
      . assert(_.absent)

      test(m"U64.Max + U64(1) overflows"):
        safely(U64.Max + U64(1L.bits))
      . assert(_.absent)

      test(m"a large U64 sum with no carry does not overflow"):
        safely(U64(Long.MinValue.bits) + U64(1L.bits))
      . assert(_ == U64((Long.MinValue + 1).bits))

      test(m"U32.Max + U32(1) overflows"):
        safely(U32.Max + U32(1.bits))
      . assert(_.absent)

      test(m"U8(200) + U8(100) overflows"):
        safely(U8(200.toByte.bits) + U8(100.toByte.bits))
      . assert(_.absent)

      test(m"S32.Min - S32(1) overflows"):
        safely(S32.Min - S32(1.bits))
      . assert(_.absent)

      test(m"S32(3) - S32(5) does not overflow"):
        safely(S32(3.bits) - S32(5.bits))
      . assert(_ == S32((-2).bits))

      test(m"U32(0) - U32(1) overflows"):
        safely(U32.Min - U32(1.bits))
      . assert(_.absent)

      test(m"U64(5) - U64(3) does not overflow"):
        safely(U64(5L.bits) - U64(3L.bits))
      . assert(_ == U64(2L.bits))

      test(m"S64.Max * S64(2) overflows"):
        safely(S64.Max*S64(2L.bits))
      . assert(_.absent)

      test(m"S64.Min * S64(-1) overflows"):
        safely(S64.Min*S64((-1L).bits))
      . assert(_.absent)

      test(m"S64(-3) * S64(4) does not overflow"):
        safely(S64((-3L).bits)*S64(4L.bits))
      . assert(_ == S64((-12L).bits))

      test(m"S32.Max * S32(2) overflows"):
        safely(S32.Max*S32(2.bits))
      . assert(_.absent)

      test(m"S8(-128) * S8(-1) overflows"):
        safely(S8.Min*S8((-1: Byte).bits))
      . assert(_.absent)

      test(m"U64.Max * U64(2) overflows"):
        safely(U64.Max*U64(2L.bits))
      . assert(_.absent)

      test(m"a large U64 product that fits does not overflow"):
        safely(U64(0x100000000L.bits)*U64(0x80000000L.bits))
      . assert(_ == U64(Long.MinValue.bits))

      test(m"U16(256) * U16(256) overflows"):
        safely(U16(256.toShort.bits)*U16(256.toShort.bits))
      . assert(_.absent)

      test(m"U8(16) * U8(15) does not overflow"):
        safely(U8(16.toByte.bits)*U8(15.toByte.bits))
      . assert(_ == U8(240.toByte.bits))

    suite(m"Checked division"):
      import arithmeticOptions.checkedDivision

      test(m"S32 division by zero raises"):
        safely(S32(1.bits)/S32(0.bits))
      . assert(_.absent)

      test(m"U64 division by zero raises"):
        safely(U64(1L.bits)/U64(0L.bits))
      . assert(_.absent)

      test(m"U8 division by zero raises"):
        safely(U8(1.toByte.bits)/U8(0.toByte.bits))
      . assert(_.absent)

      test(m"U64 checked division is unsigned"):
        safely(U64.Max/U64(2L.bits))
      . assert(_ == U64(Long.MaxValue.bits))

      test(m"S32 checked division"):
        safely(S32(7.bits)/S32(2.bits))
      . assert(_ == S32(3.bits))

    suite(m"Floor-mod tests"):
      test(m"Float %% positive divisor with positive dividend"):
        7.0f %% 3.0f
      . assert(_.coincides(1.0f))

      test(m"Float %% positive divisor with negative dividend"):
        -7.0f %% 3.0f
      . assert(_.coincides(2.0f))

      test(m"Float %% negative divisor with positive dividend"):
        7.0f %% -3.0f
      . assert(_.coincides(-2.0f))

      test(m"Float %% negative divisor with negative dividend"):
        -7.0f %% -3.0f
      . assert(_.coincides(-1.0f))

      test(m"Float %% with exact zero remainder"):
        6.0f %% -3.0f
      . assert(_.coincides(0.0f))

      test(m"Double %% positive divisor with positive dividend"):
        7.0 %% 3.0
      . assert(_.coincides(1.0))

      test(m"Double %% positive divisor with negative dividend"):
        -7.0 %% 3.0
      . assert(_.coincides(2.0))

      test(m"Double %% negative divisor with positive dividend"):
        7.0 %% -3.0
      . assert(_.coincides(-2.0))

      test(m"Double %% negative divisor with negative dividend"):
        -7.0 %% -3.0
      . assert(_.coincides(-1.0))

      test(m"Double %% with exact zero remainder"):
        6.0 %% -3.0
      . assert(_.coincides(0.0))

    suite(m"Inequality tests"):
      test(m"1.2 < x < 1.4"):
        List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.2 < _ < 1.4)
      . assert(_ == List(1.3))

      test(m"1.2 < x <= 1.4"):
        List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.2 < _ <= 1.4)
      . assert(_ == List(1.3, 1.4))

      test(m"1.2 <= x < 1.4"):
        List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.2 <= _ < 1.4)
      . assert(_ == List(1.2, 1.3))

      test(m"1.2 <= x <= 1.4"):
        List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.2 <= _ <= 1.4)
      . assert(_ == List(1.2, 1.3, 1.4))

      test(m"2 < x < 4"):
        List(1, 2, 3, 4, 5).filter(2 < _ < 4)
      . assert(_ == List(3))

      test(m"2 < x <= 4"):
        List(1, 2, 3, 4, 5).filter(2 < _ <= 4)
      . assert(_ == List(3, 4))

      test(m"2 <= x < 4"):
        List(1, 2, 3, 4, 5).filter(2 <= _ < 4)
      . assert(_ == List(2, 3))

      test(m"2 <= x <= 4"):
        List(1, 2, 3, 4, 5).filter(2 <= _ <= 4)
      . assert(_ == List(2, 3, 4))

      test(m"2L < x < 4L"):
        List(1L, 2L, 3L, 4L, 5L).filter(2L < _ < 4L)
      . assert(_ == List(3L))

      test(m"2L < x <= 4L"):
        List(1L, 2L, 3L, 4L, 5L).filter(2L < _ <= 4L)
      . assert(_ == List(3L, 4L))

      test(m"2L <= x < 4L"):
        List(1L, 2L, 3L, 4L, 5L).filter(2L <= _ < 4L)
      . assert(_ == List(2L, 3L))

      test(m"2L <= x <= 4L"):
        List(1L, 2L, 3L, 4L, 5L).filter(2L <= _ <= 4L)
      . assert(_ == List(2L, 3L, 4L))

      test(m"2F < x < 4F"):
        List(1F, 2F, 3F, 4F, 5F).filter(2F < _ < 4F)
      . assert(_ == List(3F))

      test(m"2F < x <= 4F"):
        List(1F, 2F, 3F, 4F, 5F).filter(2F < _ <= 4F)
      . assert(_ == List(3F, 4F))

      test(m"2F <= x < 4F"):
        List(1F, 2F, 3F, 4F, 5F).filter(2F <= _ < 4F)
      . assert(_ == List(2F, 3F))

      test(m"2F <= x <= 4F"):
        List(1F, 2F, 3F, 4F, 5F).filter(2F <= _ <= 4F)
      . assert(_ == List(2F, 3F, 4F))

      test(m"'2' < x < '4'"):
        List('1', '2', '3', '4', '5').filter('2' < _ < '4')
      . assert(_ == List('3'))

      test(m"'2' < x <= '4'"):
        List('1', '2', '3', '4', '5').filter('2' < _ <= '4')
      . assert(_ == List('3', '4'))

      test(m"'2' <= x < '4'"):
        List('1', '2', '3', '4', '5').filter('2' <= _ < '4')
      . assert(_ == List('2', '3'))

      test(m"'2' <= x <= '4'"):
        List('1', '2', '3', '4', '5').filter('2' <= _ <= '4')
      . assert(_ == List('2', '3', '4'))

      test(m"2.toByte < x < 4.toByte"):
        List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(2.toByte < _ < 4.toByte)
      . assert(_ == List(3.toByte))

      test(m"2.toByte < x <= 4.toByte"):
        List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(2.toByte < _ <= 4.toByte)
      . assert(_ == List(3.toByte, 4.toByte))

      test(m"2.toByte <= x < 4.toByte"):
        List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(2.toByte <= _ < 4.toByte)
      . assert(_ == List(2.toByte, 3.toByte))

      test(m"2.toByte <= x <= 4.toByte"):
        List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(2.toByte <= _ <= 4.toByte)
      . assert(_ == List(2.toByte, 3.toByte, 4.toByte))

      test(m"2.toShort < x < 4.toShort"):
        List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(2.toShort < _ < 4.toShort)
      . assert(_ == List(3.toShort))

      test(m"2.toShort < x <= 4.toShort"):
        List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(2.toShort < _ <= 4.toShort)
      . assert(_ == List(3.toShort, 4.toShort))

      test(m"2.toShort <= x < 4.toShort"):
        List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(2.toShort <= _ < 4.toShort)
      . assert(_ == List(2.toShort, 3.toShort))

      test(m"2.toShort <= x <= 4.toShort"):
        List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(2.toShort <= _ <= 4.toShort)
      . assert(_ == List(2.toShort, 3.toShort, 4.toShort))



    //   test(m"1.2 > x > 1.4"):
    //     List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.4 > _ > 1.2)
    //   .assert(_ == List(1.3))

    //   test(m"1.2 >= x > 1.4"):
    //     List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.4 >= _ > 1.2)
    //   .assert(_ == List(1.3, 1.4))

    //   test(m"1.2 > x >= 1.4"):
    //     List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.4 > _ >= 1.2)
    //   .assert(_ == List(1.2, 1.3))

    //   test(m"1.2 >= x >= 1.4"):
    //     List(1.1, 1.2, 1.3, 1.4, 1.5).filter(1.4 >= _ >= 1.2)
    //   .assert(_ == List(1.2, 1.3, 1.4))

    //   test(m"2 > x > 4"):
    //     List(1, 2, 3, 4, 5).filter(4 > _ > 2)
    //   .assert(_ == List(3))

    //   test(m"2 >= x > 4"):
    //     List(1, 2, 3, 4, 5).filter(4 >= _ > 2)
    //   .assert(_ == List(3, 4))

    //   test(m"2 > x >= 4"):
    //     List(1, 2, 3, 4, 5).filter(4 > _ >= 2)
    //   .assert(_ == List(2, 3))

    //   test(m"2 >= x >= 4"):
    //     List(1, 2, 3, 4, 5).filter(4 >= _ >= 2)
    //   .assert(_ == List(2, 3, 4))

    //   test(m"2L > x > 4L"):
    //     List(1L, 2L, 3L, 4L, 5L).filter(4L > _ > 2L)
    //   .assert(_ == List(3L))

    //   test(m"2L >= x > 4L"):
    //     List(1L, 2L, 3L, 4L, 5L).filter(4L >= _ > 2L)
    //   .assert(_ == List(3L, 4L))

    //   test(m"2L > x >= 4L"):
    //     List(1L, 2L, 3L, 4L, 5L).filter(4L > _ >= 2L)
    //   .assert(_ == List(2L, 3L))

    //   test(m"2L >= x >= 4L"):
    //     List(1L, 2L, 3L, 4L, 5L).filter(4L >= _ >= 2L)
    //   .assert(_ == List(2L, 3L, 4L))

    //   test(m"2F > x > 4F"):
    //     List(1F, 2F, 3F, 4F, 5F).filter(4F > _ > 2F)
    //   .assert(_ == List(3F))

    //   test(m"2F >= x > 4F"):
    //     List(1F, 2F, 3F, 4F, 5F).filter(4F >= _ > 2F)
    //   .assert(_ == List(3F, 4F))

    //   test(m"2F > x >= 4F"):
    //     List(1F, 2F, 3F, 4F, 5F).filter(4F > _ >= 2F)
    //   .assert(_ == List(2F, 3F))

    //   test(m"2F >= x >= 4F"):
    //     List(1F, 2F, 3F, 4F, 5F).filter(4F >= _ >= 2F)
    //   .assert(_ == List(2F, 3F, 4F))

    //   test(m"'2' > x > '4'"):
    //     List('1', '2', '3', '4', '5').filter('4' > _ > '2')
    //   .assert(_ == List('3'))

    //   test(m"'2' >= x > '4'"):
    //     List('1', '2', '3', '4', '5').filter('4' >=_ > '2')
    //   .assert(_ == List('3', '4'))

    //   test(m"'2' > x >= '4'"):
    //     List('1', '2', '3', '4', '5').filter('4' > _ >= '2')
    //   .assert(_ == List('2', '3'))

    //   test(m"'2' >= x >= '4'"):
    //     List('1', '2', '3', '4', '5').filter('4' >= _ >= '2')
    //   .assert(_ == List('2', '3', '4'))

    //   test(m"2.toByte > x > 4.toByte"):
    //     List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(4.toByte > _ > 2.toByte)
    //   .assert(_ == List(3.toByte))

    //   test(m"2.toByte >= x > 4.toByte"):
    //     List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(4.toByte >= _ > 2.toByte)
    //   .assert(_ == List(3.toByte, 4.toByte))

    //   test(m"2.toByte > x >= 4.toByte"):
    //     List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(4.toByte > _ >= 2.toByte)
    //   .assert(_ == List(2.toByte, 3.toByte))

    //   test(m"2.toByte >= x >= 4.toByte"):
    //     List(1.toByte, 2.toByte, 3.toByte, 4.toByte, 5.toByte).filter(4.toByte >= _ >= 2.toByte)
    //   .assert(_ == List(2.toByte, 3.toByte, 4.toByte))

    //   test(m"2.toShort > x > 4.toShort"):
    //     List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(4.toShort > _ > 2.toShort)
    //   .assert(_ == List(3.toShort))

    //   test(m"2.toShort >= x > 4.toShort"):
    //     List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(4.toShort >= _ > 2.toShort)
    //   .assert(_ == List(3.toShort, 4.toShort))

    //   test(m"2.toShort > x >= 4.toShort"):
    //     List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(4.toShort > _ >= 2.toShort)
    //   .assert(_ == List(2.toShort, 3.toShort))

    //   test(m"2.toShort >= x >= 4.toShort"):
    //     List(1.toShort, 2.toShort, 3.toShort, 4.toShort, 5.toShort).filter(4.toShort >= _ >= 2.toShort)
    //   .assert(_ == List(2.toShort, 3.toShort, 4.toShort))

    suite(m"Decimal tests"):
      import errorDiagnostics.stackTracesDiagnostics
      import strategies.throwUnsafely
      import java.math as jm

      def reference(unscaled: Long, scale: Int): jm.BigDecimal =
        jm.BigDecimal(jm.BigInteger.valueOf(unscaled), scale).nn

      def plain(value: jm.BigDecimal): String =
        value.stripTrailingZeros.nn.toPlainString.nn

      test(m"zero renders as 0"):
        Decimal(0L).text
      . assert(_ == t"0")

      test(m"an integer renders without a point"):
        Decimal(1234567890123L).text
      . assert(_ == t"1234567890123")

      test(m"a negative scaled value renders plainly"):
        Decimal(-1234567, 4).text
      . assert(_ == t"-123.4567")

      test(m"a small fraction pads with leading zeros"):
        Decimal(7, 5).text
      . assert(_ == t"0.00007")

      test(m"a negative scale expands with trailing zeros"):
        Decimal(42, -3).text
      . assert(_ == t"42000")

      test(m"trailing zeros are canonically stripped"):
        Decimal(1100, 2).text
      . assert(_ == t"11")

      test(m"a Double converts by shortest representation, not binary expansion"):
        Decimal(0.1).text
      . assert(_ == t"0.1")

      test(m"a large Double converts through its exponent form"):
        Decimal(1.0e21).text
      . assert(_ == t"1000000000000000000000")

      test(m"a tiny Double converts through its negative exponent form"):
        Decimal(2.5e-7).text
      . assert(_ == t"0.00000025")

      test(m"a non-finite Double is refused"):
        capture[Decimal.Error](Decimal(Double.NaN))
      . assert(_ => true)

      test(m"parsing accepts exponents and signs"):
        Decimal.parse(t"-12.34e+2").text
      . assert(_ == t"-1234")

      test(m"parsing rejects malformed text"):
        capture[Decimal.Error](Decimal.parse(t"1.2.3"))
      . assert(_ => true)

      test(m"a numeric literal constructs a Decimal"):
        val price: Decimal = 12.99
        price.text
      . assert(_ == t"12.99")

      test(m"comparison agrees with ordering"):
        List(Decimal(1, 1) < Decimal(2, 1), Decimal(-3) < Decimal(2), Decimal(10) < Decimal(2))
      . assert(_ == List(true, true, false))

      test(m"negation and absolute value"):
        List((-Decimal(5, 1)).text, Decimal(-5, 1).abs.text)
      . assert(_ == List(t"-0.5", t"0.5"))

      test(m"addition carries across limbs"):
        (Decimal.parse(t"999999999999999999") + Decimal(1)).text
      . assert(_ == t"1000000000000000000")

      test(m"multiplication of many-digit values"):
        (Decimal.parse(t"123456789012345678901234567890")
            * Decimal.parse(t"987654321098765432109876543210")).text
      . assert(_ == t"121932631137021795226185032733622923332237463801111263526900")

      test(m"division to a scale with HalfEven"):
        Decimal(1).divide(Decimal(3), 10, Decimal.Rounding.HalfEven).text
      . assert(_ == t"0.3333333333")

      test(m"division by zero raises"):
        capture[hypotenuse.Arithmetic.Error](Decimal(1).divide(Decimal(0L), 2, Decimal.Rounding.HalfUp))
      . assert(_ => true)

      test(m"rounding modes match the JDK"):
        val modes = List
          ( Decimal.Rounding.Up -> jm.RoundingMode.UP,
            Decimal.Rounding.Down -> jm.RoundingMode.DOWN,
            Decimal.Rounding.Ceiling -> jm.RoundingMode.CEILING,
            Decimal.Rounding.Floor -> jm.RoundingMode.FLOOR,
            Decimal.Rounding.HalfUp -> jm.RoundingMode.HALF_UP,
            Decimal.Rounding.HalfDown -> jm.RoundingMode.HALF_DOWN,
            Decimal.Rounding.HalfEven -> jm.RoundingMode.HALF_EVEN )

        val cases = List((7L, 2L), (-7L, 2L), (5L, 2L), (-5L, 2L), (1L, 3L), (-1L, 3L), (25L, 4L))

        modes.flatMap: (mine, java) =>
          cases.map: (a, b) =>
            val ours = Decimal(a).divide(Decimal(b), 0, mine).text.s
            val theirs = plain(reference(a, 0).divide(reference(b, 0), 0, java).nn)
            ours == theirs

      . assert(_.all(identity))

      test(m"differential arithmetic against BigDecimal"):
        val random = scala.util.Random(742938473L)

        (0 until 400).map: _ =>
          val a = random.nextLong(2000000000000000L) - 1000000000000000L
          val b = random.nextLong(2000000000000000L) - 1000000000000000L
          val sa = random.nextInt(25) - 8
          val sb = random.nextInt(25) - 8
          val left = Decimal(a, sa)
          val right = Decimal(b, sb)
          val jleft = reference(a, sa)
          val jright = reference(b, sb)

          val sums = (left + right).text.s == plain(jleft.add(jright).nn)
          val differences = (left - right).text.s == plain(jleft.subtract(jright).nn)
          val products = (left*right).text.s == plain(jleft.multiply(jright).nn)

          val comparisons =
            Decimal.comparison(left, right).sign == jleft.compareTo(jright).sign

          val quotients = b == 0L ||
            ( left.divide(right, 12, Decimal.Rounding.HalfEven).text.s
                == plain(jleft.divide(jright, 12, jm.RoundingMode.HALF_EVEN).nn) )

          sums && differences && products && comparisons && quotients

      . assert(_.all(identity))

      test(m"differential many-limb arithmetic against BigDecimal"):
        val random = scala.util.Random(93842711L)

        def bigText(digits: Int): String =
          val builder = StringBuilder()
          builder.append(('1' + random.nextInt(9)).toChar)
          for _ <- 1 until digits do builder.append(('0' + random.nextInt(10)).toChar)
          Universal.toString(builder)

        (0 until 60).map: _ =>
          val aText = bigText(30 + random.nextInt(40))
          val bText = bigText(10 + random.nextInt(25))
          val left = Decimal.parse(aText.tt)
          val right = Decimal.parse(bText.tt)
          val jleft = jm.BigDecimal(aText).nn
          val jright = jm.BigDecimal(bText).nn

          val products = (left*right).text.s == plain(jleft.multiply(jright).nn)

          val quotients =
            left.divide(right, 15, Decimal.Rounding.HalfEven).text.s
              == plain(jleft.divide(jright, 15, jm.RoundingMode.HALF_EVEN).nn)

          val sums = (left + right).text.s == plain(jleft.add(jright).nn)

          products && quotients && sums

      . assert(_.all(identity))

      test(m"parse round-trips its own rendering"):
        val random = scala.util.Random(555000111L)

        (0 until 200).map: _ =>
          val value = Decimal(random.nextLong(), random.nextInt(30) - 10)
          Decimal.comparison(Decimal.parse(value.text), value) == 0

      . assert(_.all(identity))

    suite(m"Q64 tests"):
      import strategies.throwUnsafely

      def gcd(a: Long, b: Long): Long = if b == 0L then a else gcd(b, a%b)

      test(m"one half renders as 1/2"):
        Q64(1, 2).text
      . assert(_ == t"1/2")

      test(m"whole values render without a denominator"):
        Q64(7, 1).text
      . assert(_ == t"7")

      test(m"negative values render with a leading minus"):
        Q64(-5, 3).text
      . assert(_ == t"-5/3")

      test(m"zero renders as 0"):
        Q64(0).text
      . assert(_ == t"0")

      test(m"encoding is canonical, so equal values are bit-equal"):
        Q64(6, 4)
      . assert(_ == Q64(3, 2))

      test(m"a negative denominator moves the sign"):
        Q64(5, -3)
      . assert(_ == Q64(-5, 3))

      test(m"the backslash operator constructs a fraction"):
        1 \ 3
      . assert(_ == Q64(1, 3))

      test(m"backslash binds tighter than addition"):
        1 \ 3 + 1 \ 6
      . assert(_ == Q64(1, 2))

      test(m"backslash binds tighter than multiplication"):
        2 \ 3*3 \ 4
      . assert(_ == Q64(1, 2))

      test(m"backslash carries a negative numerator"):
        -5 \ 3
      . assert(_ == Q64(-5, 3))

      test(m"backslash with a zero denominator is NaR"):
        (1 \ 0).nar
      . assert(identity)

      test(m"backslash works on `Long`s"):
        3L \ 4L
      . assert(_ == Q64(3, 4))

      test(m"a rational scales by an `Int`"):
        1 \ 3*3
      . assert(_ == Q64(1))

      test(m"a rational scales by a `Long`"):
        1 \ 3*3L
      . assert(_ == Q64(1))

      test(m"a rational divides by an `Int`"):
        2 \ 3/2
      . assert(_ == Q64(1, 3))

      test(m"a rational divides by a `Long`"):
        2 \ 3/2L
      . assert(_ == Q64(1, 3))

      test(m"dividing a rational by zero is NaR"):
        (2 \ 3/0).nar
      . assert(identity)

      test(m"a rational destructures into numerator and denominator"):
        Q64(3, 4) match
          case numerator /: denominator => (numerator, denominator)
      . assert(_ == (3L, 4L))

      test(m"division by zero is NaR"):
        Q64(1, 0).nar
      . assert(identity)

      test(m"355/113 round-trips through its encoding"):
        (Q64(355, 113).numerator, Q64(355, 113).denominator)
      . assert(_ == (355L, 113L))

      test(m"the largest integer is 2³¹−2"):
        Q64(2147483646L).numerator
      . assert(_ == 2147483646L)

      test(m"the smallest positive fraction is 1/(2³¹−1)"):
        Q64(1, 2147483647L).denominator
      . assert(_ == 2147483647L)

      test(m"Long.MaxValue saturates to the largest integer"):
        Q64(Long.MaxValue)
      . assert(_ == Q64(2147483646L))

      test(m"integer literals convert"):
        val value: Q64 = 42
        value
      . assert(_ == Q64(42))

      test(m"decimal literals convert exactly"):
        val value: Q64 = 3.14
        (value.numerator, value.denominator)
      . assert(_ == (157L, 50L))

      test(m"differential arithmetic against exact fractions"):
        val random = scala.util.Random(19283746L)

        (0 until 500).map: _ =>
          val a = random.nextLong(4097L) - 2048L
          val b = random.nextLong(2048L) + 1L
          val c = random.nextLong(4097L) - 2048L
          val d = random.nextLong(2048L) + 1L
          val left = Q64(a, b)
          val right = Q64(c, d)

          val sums = left + right == Q64(a*d + c*b, b*d)
          val differences = left - right == Q64(a*d - c*b, b*d)
          val products = left*right == Q64(a*c, b*d)
          val quotients = c == 0L || left/right == Q64(a*d, b*c)

          val comparisons =
            Q64.comparison(left, right).sign == java.lang.Long.compare(a*d, c*b).sign

          sums && differences && products && quotients && comparisons

      . assert(_.all(identity))

      test(m"an unrepresentable result rounds to a semiconvergent"):
        Q64(2000000011L, 2000000010L)
      . assert(_ == Q64(1073741824L, 1073741823L))

      test(m"NaR propagates through addition"):
        (Q64.Nar + Q64(1)).nar
      . assert(identity)

      test(m"NaR propagates through multiplication"):
        (Q64.Nar*Q64(2)).nar
      . assert(identity)

      test(m"NaR comparisons are all false"):
        !(Q64.Nar < Q64(1)) && !(Q64.Nar > Q64(1)) && !(Q64.Nar <= Q64(1))
          && !(Q64.Nar >= Q64(1))
      . assert(identity)

      test(m"square roots of perfect squares are exact"):
        Q64(9).sqrt
      . assert(_ == Q64(3))

      test(m"square roots of square fractions are exact"):
        Q64(9, 4).sqrt
      . assert(_ == Q64(3, 2))

      test(m"the square root of two approximates √2 to full depth"):
        val root = Q64(2).sqrt
        (math.abs(root.double - math.sqrt(2.0)) < 1e-13, root.denominator > 1000000L)
      . assert(_ == (true, true))

      test(m"the square root of a negative value is NaR"):
        Q64(-1).sqrt.nar
      . assert(identity)

      test(m"mean of rationals is exact"):
        List(Q64(1, 2), Q64(1, 3), Q64(1, 6)).mean
      . assert(_.lay(false)(_ == Q64(1, 3)))

      test(m"median of rationals"):
        List(Q64(1, 2), Q64(1, 3), Q64(1, 6)).median
      . assert(_.lay(false)(_ == Q64(1, 3)))

      test(m"variance of rationals is exact"):
        List(Q64(1), Q64(2), Q64(3)).variance
      . assert(_.lay(false)(_ == Q64(2, 3)))

      test(m"std resolves with the rationalDivision import"):
        import arithmeticOptions.q64RationalDivision
        List(Q64(1), Q64(2), Q64(3)).std
      . assert(_.lay(false) { value => math.abs(value.double - math.sqrt(2.0/3.0)) < 1e-12 })

      test(m"rationals destructure into numerator and denominator"):
        Q64(3, 4) match
          case n /: d => (n, d)
          case _      => (0L, 0L)
      . assert(_ == (3L, 4L))

      test(m"floor of a negative fraction"):
        Q64(-3, 2).floor
      . assert(_ == Q64(-2))

      test(m"ceiling of a fraction"):
        Q64(3, 2).ceiling
      . assert(_ == Q64(2))

      test(m"rounding is half-up"):
        (Q64(5, 2).round, Q64(-5, 2).round)
      . assert(_ == (3L, -2L))

      test(m"reciprocal of zero is NaR"):
        Q64.Zero.reciprocal.nar
      . assert(identity)

      test(m"reciprocal swaps numerator and denominator"):
        Q64(-3, 4).reciprocal
      . assert(_ == Q64(-4, 3))

      test(m"double conversion is exact for representables"):
        Q64(1, 2).double
      . assert(_.coincides(0.5))

      test(m"doubles convert to exact rationals when possible"):
        Q64(0.375)
      . assert(_ == Q64(3, 8))

      test(m"parse reads fraction notation"):
        Q64.parse(t"-5/3")
      . assert(_ == Q64(-5, 3))

      test(m"parse reads NaR"):
        Q64.parse(t"NaR").nar
      . assert(identity)

      test(m"text round-trips through parse"):
        val random = scala.util.Random(87654321L)

        (0 until 200).map: _ =>
          val value = Q64(random.nextLong(4097L) - 2048L, random.nextLong(2048L) + 1L)
          Q64.parse(value.text) == value

      . assert(_.all(identity))

      test(m"random encodings decode to the reduced fraction"):
        val random = scala.util.Random(1029384756L)

        (0 until 300).map: _ =>
          val a = random.nextLong(4096L) + 1L
          val b = random.nextLong(4096L) + 1L
          val divisor = gcd(a, b)
          val value = Q64(a, b)
          value.numerator == a/divisor && value.denominator == b/divisor

      . assert(_.all(identity))

    suite(m"Q32 tests"):

      test(m"encoding is canonical, so equal values are bit-equal"):
        Q32(6, 4)
      . assert(_ == Q32(3, 2))

      test(m"a rational scales by an `Int`"):
        Q32(1, 3)*3
      . assert(_ == Q32(1))

      test(m"a rational scales by a `Long`"):
        Q32(1, 3)*3L
      . assert(_ == Q32(1))

      test(m"a rational divides by an `Int`"):
        Q32(2, 3)/2
      . assert(_ == Q32(1, 3))

      test(m"a rational divides by a `Long`"):
        Q32(2, 3)/2L
      . assert(_ == Q32(1, 3))

      test(m"a rational destructures into numerator and denominator"):
        Q32(3, 4) match
          case numerator /: denominator => (numerator, denominator)
      . assert(_ == (3L, 4L))

      test(m"division by zero is NaR"):
        Q32(1, 0).nar
      . assert(identity)

      test(m"the largest integer is 2¹⁵−2"):
        Q32(32766).numerator
      . assert(_ == 32766L)

      test(m"32767 saturates to the largest integer"):
        Q32(32767)
      . assert(_ == Q32(32766))

      test(m"the smallest positive fraction is 1/(2¹⁵−1)"):
        Q32(1, 32767).denominator
      . assert(_ == 32767L)

      test(m"differential arithmetic against exact fractions"):
        val random = scala.util.Random(56473829L)

        (0 until 500).map: _ =>
          val a = random.nextLong(65L) - 32L
          val b = random.nextLong(32L) + 1L
          val c = random.nextLong(65L) - 32L
          val d = random.nextLong(32L) + 1L
          val left = Q32(a, b)
          val right = Q32(c, d)

          val sums = left + right == Q32(a*d + c*b, b*d)
          val differences = left - right == Q32(a*d - c*b, b*d)
          val products = left*right == Q32(a*c, b*d)
          val quotients = c == 0L || left/right == Q32(a*d, b*c)

          val comparisons =
            Q32.comparison(left, right).sign == java.lang.Long.compare(a*d, c*b).sign

          sums && differences && products && quotients && comparisons

      . assert(_.all(identity))

      test(m"square roots of square fractions are exact"):
        Q32(9, 4).sqrt
      . assert(_ == Q32(3, 2))

      test(m"mean of rationals is exact"):
        List(Q32(1, 2), Q32(1, 3), Q32(1, 6)).mean
      . assert(_.lay(false)(_ == Q32(1, 3)))

      test(m"widening to Q64 is exact"):
        Q32(3, 4).q64
      . assert(_ == Q64(3, 4))

      test(m"narrowing a representable value is exact"):
        Q64(3, 4).q32
      . assert(_ == Q32(3, 4))

      test(m"narrowing saturates large integers"):
        Q64(2147483645L).q32
      . assert(_ == Q32(32766))

      test(m"NaR survives narrowing and widening"):
        (Q64.Nar.q32.nar, Q32.Nar.q64.nar)
      . assert(_ == (true, true))

    suite(m"F16 tests"):
      // How many of the numbers from `start`, at every `step`, fail a check.
      def failures(start: Long, end: Long, step: Long)(check: Long => Boolean): Int =
        def recur(next: Long, count: Int): Int =
          if next > end then count else recur(next + step, if check(next) then count else count + 1)

        recur(start, 0)

      def raw(float: Float): Int = java.lang.Float.floatToRawIntBits(float)
      def float(bits: Int): Float = java.lang.Float.intBitsToFloat(bits)

      // The conversions `F16` uses on this platform, which are Java's on the JVM: nothing but
      // the JVM has `java.lang.Float`'s own and has them right
      def widened(bits: Short): Float = Binary16Float.widen(bits)
      def narrowed(float: Float): Short = Binary16Float.narrow(float)

      // Whether sixteen bits are a NaN. Which NaN a conversion gives of a NaN is not the
      // same on every processor, so a NaN is only checked to have been made a NaN.
      def nan(bits: Short): Boolean = (bits & 0x7fff) > 0x7c00

      test(m"Every binary16 number is the float which Java makes of it"):
        failures(0L, 65535L, 1L): bits =>
          val ours: Float = Binary16.widen(bits.toShort)
          val theirs: Float = widened(bits.toShort)
          if nan(bits.toShort) then ours.nan && theirs.nan else raw(ours) == raw(theirs)
      . assert(_ == 0)

      test(m"Floats across their whole range are narrowed as Java narrows them"):
        failures(Int.MinValue.toLong, Int.MaxValue.toLong, 4099L): bits =>
          val single: Float = float(bits.toInt)
          val ours: Short = Binary16.narrow(single)
          if single.nan then nan(ours) && nan(narrowed(single)) else ours == narrowed(single)
      . assert(_ == 0)

      test(m"The floats about every binary16 number are narrowed as Java narrows them"):
        failures(0L, 65535L, 1L): bits =>
          val exact: Float = widened(bits.toShort)
          val above: Float = Math.nextUp(exact)
          val below: Float = Math.nextDown(exact)
          val midway: Float = (exact + widened((bits + 1).toShort))/2

          // Any of the four may be a NaN, which is only checked to have been made a NaN
          def agree(float: Float): Boolean =
            val ours: Short = Binary16.narrow(float)
            if float.nan then nan(ours) && nan(narrowed(float)) else ours == narrowed(float)

          agree(exact) && agree(above) && agree(below) && agree(midway)
      . assert(_ == 0)

      test(m"A double which is a float is narrowed as that float is"):
        failures(Int.MinValue.toLong, Int.MaxValue.toLong, 8191L): bits =>
          val single: Float = float(bits.toInt)
          single.nan || Binary16.narrow(single.toDouble) == narrowed(single)
      . assert(_ == 0)

      test(m"A double just above halfway is rounded up, though as a float it would not be"):
        val above: Double = 1.0 + math.pow(2.0, -11.0) + math.pow(2.0, -40.0)
        (F16(above).float, F16(above.toFloat).float)
      . assert(_ == (1.0f + math.pow(2.0, -10.0).toFloat, 1.0f))

      test(m"F16 from sign, exponent and mantissa is IEEE 754"):
        F16(false, (15: Byte).bits, (0: Short).bits)
      . assert(_ == F16(1.0f))

      test(m"A negative F16 keeps its exponent and mantissa"):
        F16(true, (16: Byte).bits, (0x200: Short).bits)
      . assert(_ == F16(-3.0f))

      test(m"The greatest and the most negative F16"):
        (F16.Max.float, F16.Min.float)
      . assert(_ == (65504.0f, -65504.0f))

      test(m"A float just short of the next F16 beyond the greatest is the greatest"):
        (F16(65519.0f), F16(65520.0f).infinite)
      . assert(_ == (F16.Max, true))

      test(m"F16 addition"):
        F16(1.5f) + F16(2.25f)
      . assert(_ == F16(3.75f))

      test(m"F16 addition rounds to the nearest F16"):
        (F16(2048.0f) + F16(1.0f), F16(2048.0f) + F16(3.0f))
      . assert(_ == (F16(2048.0f), F16(2052.0f)))

      test(m"F16 subtraction, multiplication and division"):
        (F16(1.5f) - F16(2.25f), F16(1.5f)*F16(2.5f), F16(1.0f)/F16(3.0f))
      . assert(_ == (F16(-0.75f), F16(3.75f), F16(1.0f/3.0f)))

      test(m"F16 arithmetic with a Byte"):
        F16(1.5f) + (2: Byte)
      . assert(_ == F16(3.5f))

      test(m"F16 negation"):
        (-F16(2.0f), -F16(0.0f))
      . assert(_ == (F16(-2.0f), F16(-0.0f)))

      test(m"F16 is ordered as the numbers are"):
        (F16(-1.0f) < F16(1.0f), F16(0.0f) >= F16(-0.0f), F16(Float.NaN) <= F16(1.0f))
      . assert(_ == (true, true, false))

      test(m"F16 is equal by its bits"):
        (F16(0.0f) == F16(-0.0f), F16(Float.NaN) == F16(Float.NaN))
      . assert(_ == (false, true))

      test(m"The successor and predecessor of an F16"):
        ( F16(1.0f).successor.float, F16(0.0f).successor.float, F16(0.0f).predecessor.float,
          F16.Max.successor.infinite, F16(-1.0f).successor.float )
      . assert:
          _ ==
            ( 1.0f + math.pow(2.0, -10.0).toFloat, math.pow(2.0, -24.0).toFloat,
              -math.pow(2.0, -24.0).toFloat, true, -1.0f + math.pow(2.0, -11.0).toFloat )

      test(m"The unit in the last place of an F16"):
        (F16(1.0f).ulp.float, F16.Max.ulp.float, F16(0.0f).ulp.float, F16(0.001f).ulp.float)
      . assert:
          _ ==
            ( math.pow(2.0, -10.0).toFloat, 32.0f, math.pow(2.0, -24.0).toFloat,
              math.pow(2.0, -20.0).toFloat )

      test(m"The exponent of an F16"):
        ( F16(1.0f).exponent, F16(0.0f).exponent, F16(Float.PositiveInfinity).exponent,
          F16(1000.0f).exponent )
      . assert(_ == (0, -15, 16, 9))

      test(m"The square root, magnitude, floor and ceiling of an F16"):
        (F16(2.25f).sqrt, F16(-2.5f).abs, F16(-2.5f).floor, F16(-2.5f).ceiling)
      . assert(_ == (F16(1.5f), F16(2.5f), F16(-3.0f), F16(-2.0f)))

      test(m"What kind of number an F16 is"):
        ( F16(1.0f).finite, F16(Float.NaN).nan, F16(Float.NegativeInfinity).infinite,
          F16(Float.NaN).finite, F16(-3.0f).signum, F16(2.5f).round )
      . assert(_ == (true, true, true, false, -1.0f, 3L))

