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

import soundness.*

// The tests which need the JVM: `Shortest`, which makes the text of a number on Scala.js, is
// held to the text the JDK makes of the same number, and only the JDK has that to compare.
// Every platform compiles `Shortest`, so it is the code Scala.js runs which is checked here.
// Android has the class to compare with, but it writes a number by the rule Java had before
// Java 19, which is not always the fewest digits, so nothing is held to it there.
object JvmTests extends Suite("typeclasses-jvm", m"Anticipation tests against the JDK"):
  private def jdk: Boolean = java.lang.System.getProperty("java.vm.name", "").nn.tt != t"Dalvik"

  def run(): Unit = if jdk then
    suite(m"Numbers as the JDK writes them"):
      // How many of the numbers from `start`, at every `step`, fail a check.
      def failures(start: Long, end: Long, step: Long)(check: Long => Boolean): Int =
        def recur(next: Long, count: Int): Int =
          if next > end then count else recur(next + step, if check(next) then count else count + 1)

        recur(start, 0)

      def float(bits: Long): Boolean =
        val value: Float = java.lang.Float.intBitsToFloat(bits.toInt)
        Shortest.float(value).tt == String.valueOf(value).nn.tt

      def double(bits: Long): Boolean =
        val value: Double = java.lang.Double.longBitsToDouble(bits)
        Shortest.double(value).tt == String.valueOf(value).nn.tt

      test(m"Floats across their whole range are written as the JDK writes them"):
        failures(0L, 0xffffffffL, 4099L)(float(_))
      . assert(_ == 0)

      test(m"The least floats are written as the JDK writes them"):
        failures(0L, 0x10000L, 1L)(float(_))
      . assert(_ == 0)

      // A float which is a power of two is nearer the float below it than the one above
      test(m"The floats about every power of two are written as the JDK writes them"):
        failures(1L, 254L, 1L): exponent =>
          val bits: Long = exponent << 23
          float(bits - 2L) && float(bits - 1L) && float(bits) && float(bits + 1L) && float(bits + 2L)
      . assert(_ == 0)

      test(m"Doubles across their whole range are written as the JDK writes them"):
        failures(0L, 0x7ff0000000000000L, 0x7ff0000000000000L/400000L)(double(_)) +
          failures(Long.MinValue, Long.MinValue + 0x7ff0000000000000L, 0x7ff0000000000000L/400000L):
            double(_)
      . assert(_ == 0)

      test(m"The least doubles are written as the JDK writes them"):
        failures(0L, 0x10000L, 1L)(double(_))
      . assert(_ == 0)
