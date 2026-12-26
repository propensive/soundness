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
package distillate

import soundness.*

// The tests which need the JVM: a double is read as the JDK reads it, and only the JDK is the
// measure of that. Scala Native's `parseDouble` reads `0x1` as a number, which Java does not.
object JvmTests extends Suite("decode-jvm", m"Distillate tests against the JDK"):
  def run(): Unit =
    suite(m"Numerals against the JDK"):
      // Every string up to a given length over an alphabet, for comparison with the JDK.
      // The stdlib `List`, for its concatenation; the corpus never leaves the test.
      def strings(alphabet: String, length: Int): scala.List[String] =
        if length == 0 then scala.List("")
        else
          val shorter = strings(alphabet, length - 1)
          val longest = shorter.filter(_.length == length - 1)
          shorter ++ longest.flatMap { string => alphabet.map(string + _) }

      def jdkDouble(string: String): Optional[Double] =
        try java.lang.Double.parseDouble(string) catch case _: NumberFormatException => Unset

      // NaN is unequal to itself, so parsed doubles are compared by a rendering.
      def rendered(double: Optional[Double]): String = double.let(Text(_).s).or("unset")

      test(m"Doubles agree with the JDK over short strings"):
        strings("01.eE-+xpaNfd ", 4).filter: string =>
          rendered(Numerals.double(string.tt)(Unset)) != rendered(jdkDouble(string))
      . assert(_ == scala.Nil)

      test(m"Doubles agree with the JDK on special forms"):
        List
          ( "NaN", "-NaN", "Infinity", "-Infinity", "+Infinity", "Infinityx", "nan", "0x1p3",
            "0x.8p1", "0X1.8P-1f", "0x1.8", "0xp1", "0x.p1", " 1.5 ", "1e", "1.", ".", ".5",
            "1e+", "1e+5d", "1.5F", "1.5fd", "\t2\n", "1e5e5", "--1", "0x1p", "1,5" )
        . filter: string =>
            rendered(Numerals.double(string.tt)(Unset)) != rendered(jdkDouble(string))
      . assert(_ == Nil)
