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

import scala.caps
import scala.deriving.*
import scala.reflect.*

import anticipation.*
import contingency.*
import fulminate.Hazard
import prepositional.*
import vacuous.*

// `As[result]` asks for an instance on the singleton type of the value it is matching, and the
// instances here are written for every subtype of their subject (`[text <: Text]`) so that it
// finds them. An instance written in the plain way, `Text is Extractable to Percent`, is one
// for `Text` alone; this gives it to a singleton of that type too. It is in a parent of the
// companion, so that an instance for the singleton itself is always preferred.
trait Extractable2:
  given singleton: [value, singleton <: value & Singleton, result]
  =>  ( extractable: value is Extractable to result )
  =>  singleton is Extractable to result =

    value => extractable.extract(value)

object Extractable extends Extractable2:
  given decodable: [text <: Text, result]
  =>  ( decodable: Tactic[Hazard]^ ?=> result is Decodable in Text )
  =>  ( (text is Extractable to result)^{decodable} ) =

    // Captures the context function it decodes with; `safely` supplies its tactic.
    value => safely(decodable.decoded(value))

  given optional: [result: Extractable]
  =>  Optional[result] is Extractable to result.Result =

    value => value.let(result.extract(_))

  given irrefutable: [result] => (irrefutable: Text is Irrefutable to result)
  =>  String is Irrefutable to result =

    value => irrefutable.unapply(value)

  given textChar: [text <: Text] => text is Extractable to Char =
  // The `(x: Text)` ascriptions below widen the singleton-bounded parameter to `Text`:
  // under capture checking the singleton otherwise boxes as a pure-value capture (the
  // case-2 class); one note here covers every occurrence in this file.
    text => if Primitive.length(text: Text) == 1 then (text: Text).stdlib.head else Unset

  given textByte: [text <: Text] => text is Extractable to Byte =
    text => Numerals.byte(text)(Unset)

  given textShort: [text <: Text] => text is Extractable to Short =
    text => Numerals.short(text)(Unset)

  given textInt: [text <: Text] => text is Extractable to Int =
    text => Numerals.int(text)(Unset)

  given textLong: [text <: Text] => text is Extractable to Long =
    text => Numerals.long(text)(Unset)

  given textFloat: [text <: Text] => text is Extractable to Float = text =>
    Numerals.float(text)(Unset)

  given textDouble: [text <: Text] => text is Extractable to Double = text =>
    Numerals.double(text)(Unset)

  given textBoolean: [text <: Text] => text is Extractable to Boolean = v =>
    if (v: Text) == "true" then true else if (v: Text) == "false" then false else Unset

  given shortByte: [short <: Short] => short is Extractable to Byte =
    short => short.toByte.unless(_.toInt != short)

  given intByte: [int <: Int] => int is Extractable to Byte =
    int => int.toByte.unless(_.toInt != int)

  given intShort: [int <: Int] => int is Extractable to Short =
    int => int.toShort.unless(_.toInt != int)

  given intFloat: [int <: Int] => int is Extractable to Float =
    int => int.toFloat.unless(_.toInt != int)

  given longByte: [long <: Long] => long is Extractable to Byte =
    long => long.toByte.unless(_.toLong != long)

  given longShort: [long <: Long] => long is Extractable to Short =
    long => long.toShort.unless(_.toLong != long)

  given longInt: [long <: Long] => long is Extractable to Int =
    long => long.toInt.unless(_.toLong != long)

  given longFloat: [long <: Long] => long is Extractable to Float =
    long => long.toFloat.unless(_.toLong != long)

  given longDouble: [long <: Long] => long is Extractable to Double =
    long => long.toDouble.unless(_.toLong != long)

  given floatByte: [float <: Float] => float is Extractable to Byte =
    float => float.toByte.unless(!_.toFloat.coincides(float))

  given floatShort: [float <: Float] => float is Extractable to Short =
    float => float.toShort.unless(!_.toFloat.coincides(float))

  given floatInt: [float <: Float] => float is Extractable to Int =
    float => float.toInt.unless(!_.toFloat.coincides(float))

  given floatLong: [float <: Float] => float is Extractable to Long =
    float => float.toLong.unless(!_.toFloat.coincides(float))

  given doubleByte: [double <: Double] => double is Extractable to Byte =
    double => double.toByte.unless(!_.toDouble.coincides(double))

  given doubleShort: [double <: Double] => double is Extractable to Short =
    double => double.toShort.unless(!_.toDouble.coincides(double))

  given doubleInt: [double <: Double] => double is Extractable to Int =
    double => double.toInt.unless(!_.toDouble.coincides(double))

  given doubleLong: [double <: Double] => double is Extractable to Long =
    double => double.toLong.unless(!_.toDouble.coincides(double))

  given doubleFloat: [double <: Double] => double is Extractable to Float =
    double => double.toFloat.unless(!_.toDouble.coincides(double))

  given valueOf: [enumeration <: Enum: Mirror.SumOf as mirror, text <: Text]
  =>  text is Extractable to enumeration =

    text =>
      import Selectable.reflectiveSelectable

      mirror.absolve match
        case mirror: { def valueOf(name: String): enumeration } @unchecked =>
          try mirror.valueOf((text: Text)) catch case error: Exception => Unset

  given fromOrdinal: [enumeration <: Enum: Mirror.SumOf as mirror, int <: Int]
  =>  int is Extractable to enumeration =

    ordinal =>
      import Selectable.reflectiveSelectable

      mirror.absolve match
        case mirror: { def fromOrdinal(ordinal: Int): enumeration } @unchecked =>
          try mirror.fromOrdinal(ordinal) catch case error: Exception => Unset

trait Extractable extends Typeclass, Resultant:
  def extract(value: Self): Optional[Result]
  def unapply(value: Self): Option[Result] = extract(value).option
