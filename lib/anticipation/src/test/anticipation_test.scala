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

object Tests extends Suite("typeclasses", m"Anticipation Tests"):
  def run(): Unit =
    // The bare-`Long` time givens are named for their unit, and the names are the only thing
    // standing between a call site and a duration a million times too short (issue #1920). These
    // pin each name to its factor. They are referenced rather than imported, because the three
    // duration givens deliberately share a type and cannot coexist in one scope.
    suite(m"Bare-Long durations"):
      test(m"Nanosecond durations are the generic representation"):
        abstractables.nanosecondsAbstractable.genericize(5L)
      . assert(_ == 5L)

      test(m"Microsecond durations scale by a thousand"):
        abstractables.microsecondsAbstractable.genericize(5L)
      . assert(_ == 5_000L)

      test(m"Millisecond durations scale by a million"):
        abstractables.millisecondsAbstractable.genericize(5L)
      . assert(_ == 5_000_000L)

      test(m"Nanosecond durations are instantiated unchanged"):
        instantiables.nanosecondsInstantiable(5L)
      . assert(_ == 5L)

      test(m"Microsecond durations are instantiated by dividing"):
        instantiables.microsecondsInstantiable(5_000L)
      . assert(_ == 5L)

      test(m"Millisecond durations are instantiated by dividing"):
        instantiables.millisecondsInstantiable(5_000_000L)
      . assert(_ == 5L)

    suite(m"Bare-Long instants"):
      test(m"Instants are epoch milliseconds, not nanoseconds"):
        abstractables.epochMillisecondsAbstractable.genericize(5L)
      . assert(_ == 5L)

      test(m"Epoch milliseconds are instantiated unchanged"):
        instantiables.epochMillisecondsInstantiable(5L)
      . assert(_ == 5L)

    // A number is the text which Java makes of it, whatever the platform: left to itself
    // Scala.js writes `10` and `1e+21`, and a float as the double it is held in.
    suite(m"Numbers as text"):
      // Android writes a number by the rule Java had before Java 19: one digit will do, and
      // more than the fewest may be written. Its text is its own, and is not held to this.
      val former: Boolean = java.lang.System.getProperty("java.vm.name", "").nn.tt == t"Dalvik"

      test(m"A whole double keeps a digit after its point"):
        Text(10.0)
      . assert(_ == t"10.0")

      test(m"A double is written with the fewest digits which read back"):
        Text(0.1 + 0.2)
      . assert(_ == t"0.30000000000000004")

      test(m"A double below ten million is written in full"):
        (Text(9999999.0), Text(123456.75))
      . assert(_ == (t"9999999.0", t"123456.75"))

      test(m"A double of ten million or more has an exponent"):
        (Text(1.0e7), Text(123456789.0), Text(1.0e21))
      . assert(_ == (t"1.0E7", t"1.23456789E8", t"1.0E21"))

      test(m"A double of a thousandth or more is written in full"):
        (Text(0.001), Text(0.0625))
      . assert(_ == (t"0.001", t"0.0625"))

      test(m"A double below a thousandth has an exponent"):
        (Text(0.0001), Text(2.5e-7))
      . assert(_ == (t"1.0E-4", t"2.5E-7"))

      test(m"A negative double has its sign first"):
        (Text(-10.0), Text(-2.5e-7), Text(-0.0))
      . assert(_ == (t"-10.0", t"-2.5E-7", t"-0.0"))

      test(m"The greatest double has seventeen digits"):
        Text(java.lang.Double.MAX_VALUE)
      . assert(_ == t"1.7976931348623157E308")

      // One digit would do for each of these, but Java writes the nearest of two
      test(m"The least doubles are written with two digits"):
        val least: Double = java.lang.Double.MIN_VALUE
        (Text(least), Text(2.0*least), Text(3.0*least), Text(4.0*least))
      . assert(former || _ == (t"4.9E-324", t"9.9E-324", t"1.5E-323", t"2.0E-323"))

      test(m"A double which is not a number, or not finite, is named"):
        val zero: Double = 0.0
        (Text(zero/zero), Text(1.0/zero), Text(-1.0/zero))
      . assert(_ == (t"NaN", t"Infinity", t"-Infinity"))

      test(m"A float is written with the fewest digits which read back as it"):
        (Text(3.1f), Text(0.1f), Text(1.0f/3.0f))
      . assert(_ == (t"3.1", t"0.1", t"0.33333334"))

      test(m"A whole float keeps a digit after its point"):
        (Text(10.0f), Text(16777216.0f), Text(1.0e10f))
      . assert(_ == (t"10.0", t"1.6777216E7", t"1.0E10"))

      test(m"A small float is written as a small double is"):
        (Text(0.0085f), Text(1.0e-5f), Text(-0.0f))
      . assert(_ == (t"0.0085", t"1.0E-5", t"-0.0"))

      test(m"The greatest and the least floats"):
        val least: Float = java.lang.Float.MIN_VALUE
        (Text(java.lang.Float.MAX_VALUE), Text(least), Text(2.0f*least), Text(3.0f*least))
      . assert(_ == (t"3.4028235E38", t"1.4E-45", t"2.8E-45", t"4.2E-45"))

      // Midway between two floats, and read as the one whose last bit is zero, which this is
      test(m"A float may be written as a number midway to its neighbour"):
        Text(134217792.0f)
      . assert(former || _ == t"1.342178E8")

      test(m"A float which is not a number, or not finite, is named"):
        val zero: Float = 0.0f
        (Text(zero/zero), Text(1.0f/zero), Text(-1.0f/zero))
      . assert(_ == (t"NaN", t"Infinity", t"-Infinity"))

    // The compiler would otherwise write a lookup of the tag wherever one is wanted (#2919)
    suite(m"The tag of a text"):
      test(m"The tag a text's companion holds is that of a string"):
        Text.classTag.runtimeClass
      . assert(_ == scala.Predef.classOf[String])

      test(m"An array made with the tag of a text is an array of strings"):
        runtimeClass(summon[ClassTag[Text]].newArray(1))
      . assert(_ == scala.Predef.classOf[scala.Array[String]])
