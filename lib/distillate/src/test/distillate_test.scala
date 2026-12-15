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

import strategies.throwUnsafely
import errorDiagnostics.emptyDiagnostics

// Few enough cases that a name is looked up in a map.
enum Humour:
  case Blood, Phlegm, Choler, Melancholy

// Enough that it is found by a perfect hash of the names.
enum Tragedy:
  case Hamlet, Macbeth, Othello, Lear, Coriolanus, Timon, Titus, Cymbeline

// A type with an `Extractable` of its own at the top level, built on the one for `Int`.
case class Percent(value: Int)

given percentExtractable: (Text is Extractable to Int) => Text is Extractable to Percent =
  case As[Int](number) if number >= 0 && number <= 100 => Percent(number)
  case _                                               => Unset

// And one whose instance is in its companion.
object Act:
  given extractable: Text is Extractable to Act =
    case t"I"   => Act(1)
    case t"II"  => Act(2)
    case t"III" => Act(3)
    case _      => Unset

case class Act(number: Int)

object Tests extends Suite("decode", m"Distillate Tests"):
  def run(): Unit =
    test(m"A top-level Extractable is found by As"):
      t"42" match
        case As[Percent](percent) => percent.value
        case _                    => -1
    . assert(_ == 42)

    test(m"A top-level Extractable declines a value out of range"):
      t"142" match
        case As[Percent](percent) => percent.value
        case _                    => -1
    . assert(_ == -1)

    test(m"An Extractable in a companion is found by As"):
      t"III" match
        case As[Act](act) => act.number
        case _            => -1
    . assert(_ == 3)

    test(m"Extract an int"):
      t"123" match
        case As[Int](n) => n
        case _          => 0
    . assert(_ == 123)

    test(m"Extract three ints from inside a regex"):
      t"12:13:14" match
        case r"${As[Int](first)}(\d+):${As[Int](second)}(\d+):${As[Int](third)}(\d+)" =>
          List(first, second, third)

        case _ =>
          List(0, 0, 0)
    . assert(_ == List(12, 13, 14))

    test(m"Extract three listed ints"):
      List(t"12", t"13", t"14") match
        case As[Int](first) :: As[Int](second) :: As[Int](third) :: Nil => (first, second, third)
        case _                                                          => (0, 0, 0)
    . assert(_ == (12, 13, 14))

    test(m"Extract an email address"):
      t"hamlet@example.com" match
        case As[EmailAddress](email) => email
        case _                       => email"something@else.com"

    . assert(_ == email"hamlet@example.com")

    test(m"Do not extract an invalid email address"):
      t"hamletexample.com" match
        case As[EmailAddress](email) => email
        case _                       => email"something@else.com"

    . assert(_ == email"something@else.com")

    test(m"Optional-decoding policies default to lenient absence"):
      summon[Decodable.Absence in Text].strict
    . assert(_ == false)

    test(m"Optional-decoding policies default to lenient nulls"):
      summon[Decodable.Nullity in Text].strict
    . assert(_ == false)

    test(m"Optional-decoding policies default to strict faults"):
      summon[Decodable.Fault in Text].strict
    . assert(_ == true)

    test(m"A lexically-scoped policy outranks the companion default"):
      given Decodable.Absence in Text = Decodable.Absence(true)
      summon[Decodable.Absence in Text].strict
    . assert(_ == true)

    suite(m"Numerals"):
      // Every string up to a given length over an alphabet, for comparison with the JDK.
      // The stdlib `List`, for its concatenation; the corpus never leaves the test.
      def strings(alphabet: String, length: Int): scala.List[String] =
        if length == 0 then scala.List("")
        else
          val shorter = strings(alphabet, length - 1)
          val longest = shorter.filter(_.length == length - 1)
          shorter ++ longest.flatMap { string => alphabet.map(string + _) }

      def jdkInt(string: String, radix: Int): Optional[Int] =
        try Integer.parseInt(string, radix) catch case _: NumberFormatException => Unset

      def jdkLong(string: String): Optional[Long] =
        try java.lang.Long.parseLong(string) catch case _: NumberFormatException => Unset

      def jdkDouble(string: String): Optional[Double] =
        try java.lang.Double.parseDouble(string) catch case _: NumberFormatException => Unset

      // NaN is unequal to itself, so parsed doubles are compared by a rendering.
      def rendered(double: Optional[Double]): String = double.let(Text(_).s).or("unset")

      val bounds = scala.List
        ( "2147483647", "2147483648", "-2147483648", "-2147483649", "9223372036854775807",
          "9223372036854775808", "-9223372036854775808", "-9223372036854775809", "+0", "-0",
          "007", "", "-", "+", "+-1", "1_000" )

      test(m"Ints agree with the JDK over short strings and the bounds"):
        (strings("019-+a ", 4) ++ bounds).filter: string =>
          Numerals.int(string.tt)(Unset) != jdkInt(string, 10)
      . assert(_ == scala.Nil)

      test(m"Longs agree with the JDK over short strings and the bounds"):
        (strings("019-+", 4) ++ bounds).filter: string =>
          Numerals.long(string.tt)(Unset) != jdkLong(string)
      . assert(_ == scala.Nil)

      test(m"Hexadecimal ints agree with the JDK"):
        (strings("0fF-g", 4) ++ scala.List("7fffffff", "80000000", "-80000000", "-80000001")).filter:
          string => Numerals.int(string.tt, 16)(Unset) != jdkInt(string, 16)
      . assert(_ == scala.Nil)

      test(m"A short out of range falls back"):
        ( Numerals.short(t"32767")(0.toShort), Numerals.short(t"32768")(0.toShort),
          Numerals.short(t"-32768")(0.toShort) )
      . assert(_ == (32767.toShort, 0.toShort, (-32768).toShort))

      test(m"A byte out of range falls back"):
        ( Numerals.byte(t"127")(0.toByte), Numerals.byte(t"128")(0.toByte),
          Numerals.byte(t"-129")(0.toByte) )
      . assert(_ == (127.toByte, 0.toByte, 0.toByte))

      test(m"Digits from another script are not read"):
        Numerals.int("\u0661\u0662\u0663".tt)(Unset)
      . assert(_ == Unset)

      test(m"An Int fallback is used in place of an unparseable Int"):
        Numerals.int(t"twelve")(-1)
      . assert(_ == -1)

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

    suite(m"Integer decoding errors"):
      test(m"An Int too large to represent is out of range"):
        capture[Number.Error](t"3000000000".as[Int]).reason
      . assert(_ == Number.Error.Reason.OutOfRange)

      test(m"A Long too large to represent is out of range"):
        capture[Number.Error](t"10000000000000000000".as[Long]).reason
      . assert(_ == Number.Error.Reason.OutOfRange)

      test(m"Text which is not an integer is unparseable as an Int"):
        capture[Number.Error](t"twelve".as[Int]).reason
      . assert(_ == Number.Error.Reason.Unparseable)

      test(m"A Byte far beyond an Int is still out of range"):
        capture[Number.Error](t"3000000000".as[Byte]).reason
      . assert(_ == Number.Error.Reason.OutOfRange)

    suite(m"Memory decoding"):
      test(m"A plain number of bytes is decoded as Memory"):
        t"1024".as[Memory].long
      . assert(_ == 1024L)

      test(m"Text which is not a number is not a quantity of Memory"):
        capture[Number.Error](t"1024 bytes".as[Memory]).reason
      . assert(_ == Number.Error.Reason.Unparseable)

    suite(m"Character decoding"):
      test(m"A single character decodes as a Char"):
        t"x".as[Char]
      . assert(_ == 'x')

      test(m"Empty text is not a Char"):
        capture(t"".as[Char])
      . assert(_ == Character.Error(t""))

      test(m"Text of several characters is not a Char"):
        capture(t"abc".as[Char])
      . assert(_ == Character.Error(t"abc"))

    suite(m"Boolean decoding"):
      test(m"true decodes as a Boolean"):
        t"true".as[Boolean]
      . assert(_ == true)

      test(m"The spelling is matched in any case, with space around it"):
        t" FALSE ".as[Boolean]
      . assert(_ == false)

      test(m"A spelling not in scope is an error"):
        capture(t"yes".as[Boolean])
      . assert(_ == Truth.Error(t"yes"))

      test(m"An imported spelling is accepted beside true and false"):
        import truths.yesNoTruth
        (t"yes".as[Boolean], t"no".as[Boolean], t"true".as[Boolean])
      . assert(_ == (true, false, true))

      test(m"Several imported spellings compose"):
        import truths.{onOffTruth, oneZeroTruth}
        List(t"on", t"OFF", t"1", t"0").map(_.as[Boolean])
      . assert(_ == List(true, false, true, false))

      test(m"Nonsense is an error"):
        capture(t"maybe".as[Boolean])
      . assert(_ == Truth.Error(t"maybe"))

    suite(m"Enumerations by name"):
      test(m"a value of a small enumeration is found by name"):
        val humours = summon[Humour is Enumerable]
        (humours.value(t"Choler"), humours.value(t"Bile"))
      . assert(_ == (Humour.Choler, Unset))

      test(m"every value of a large enumeration is found by name"):
        val tragedies = summon[Tragedy is Enumerable]
        val all = tragedies.values.to[List]
        all.map { tragedy => tragedies.value(tragedies.name(tragedy)) } == all
      . assert(_ == true)

      test(m"a name that is no value of a large enumeration is not found"):
        val tragedies = summon[Tragedy is Enumerable]

        ( tragedies.value(t"Pericles"), tragedies.value(t"hamlet"), tragedies.value(t""),
          tragedies.value(t"Hamlets") )
      . assert(_ == (Unset, Unset, Unset, Unset))

      test(m"a value of a large enumeration is found by its position too"):
        val tragedies = summon[Tragedy is Enumerable]
        (tragedies.value(Prim), tragedies.value(t"Macbeth").let(tragedies.index(_)))
      . assert(_ == (Tragedy.Hamlet, 1))
