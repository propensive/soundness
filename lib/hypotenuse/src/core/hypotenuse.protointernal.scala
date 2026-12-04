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

import java.lang.{Integer as JInt, Long as JLong}

import scala.language.experimental.genericNumberLiterals
import scala.quoted.{Expr, Quotes}

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*
import vacuous.*

object protointernal:
  def bin(context: Term of StringContext)(using Quotes): Term of AnyVal =
    val bits = context.value.or(halt(m"the binary value is not a literal")).parts.head

    bits.indexWhere { ch => ch != '0' && ch != '1' && ch != ' ' }.match
      case -1 => ()

      case index =>
        val start = context.position.start + index
        val position = context.position.span(start, start + 1)

        halt(27, 2, m"a binary value can only contain characters '0' or '1'", position)

    val bits2 = bits.filter(_ != ' ')
    val long: Long = java.lang.Long.parseUnsignedLong(bits2, 2)

    bits2.length match
      case 8  => Term(long.toByte)
      case 16 => Term(long.toShort)
      case 32 => Term(long.toInt)
      case 64 => Term(long)
      case _  => halt(27, 5, m"a binary literal must be 8, 16, 32 or 64 bits long")

  // The result stays an `Expr`: its type has a capture set, which a `Term`'s invariant `Topic`
  // cannot carry through the capture checker.
  def hex(context: Term of StringContext): Macro[Array[Byte]^{}] =
    val nibbles = context.value.or(halt(m"the hexadecimal value is not a literal")).parts.head
    val nibbles2 = nibbles.map(_.toLower)

    nibbles2.indexWhere: char =>
      !(char >= '0' && char <= '9') && !(char >= 'a' && char <= 'f') && char != ' ' && char != '\n'

    . match
      case -1 => ()

        case index =>
          val start = context.position.start + index
          val position = context.position.span(start, start + 1)

          halt(27, 4, m"${nibbles(index)} is not a valid hexadecimal character", position)

    val nibbles3 = nibbles2.filterNot: ch => ch == ' ' || ch == '\n'

    if nibbles3.length%2 != 0
    then halt
      ( 27, 3,
        m"a hexadecimal value must have an even number of digits",
        Position.expansion )

    val bytes = nibbles3.grouped(2).map(Integer.parseInt(_, 16).toByte).to(List)

    // The cast happens on the `Expr`, outside the quote: any frozen-array-typed term inside
    // the quote picks up a fresh `any.rd` capability that cannot flow into `^{}`.
    // [quote-wall] a frozen literal built inside the quote re-minted at the splice
    '{Array.from(${Term(bytes.stdlib)})}
    . asInstanceOf[Expr[Array[Byte]^{}]]

  def parseU64(digits: Term of String)(using Quotes): Term of Long = digits.value.absolve match
    case Unset          => '{JLong.parseUnsignedLong($digits)}
    case digits: String => Term(JLong.parseUnsignedLong(digits))

  def parseS64(digits: Term of String)(using Quotes): Term of Long = digits.value.absolve match
    case Unset          => '{JLong.parseLong($digits)}
    case digits: String => Term(JLong.parseLong(digits))

  def parseU32(digits: Term of String)(using Quotes): Term of Int = digits.value.absolve match
    case Unset          => '{JInt.parseUnsignedInt($digits)}
    case digits: String => Term(JInt.parseUnsignedInt(digits))

  def parseS32(digits: Term of String)(using Quotes): Term of Int = digits.value.absolve match
    case Unset          => '{JInt.parseInt($digits)}
    case digits: String => Term(JInt.parseInt(digits))

  def parseU16(digits: Term of String)(using Quotes): Term of Short = digits.value.absolve match
    case Unset => '{JInt.parseInt($digits).toShort}

    case digits: String =>
      val int = JInt.parseInt(digits)
      if int < 0 then halt(27, 12, m"a U16 may not be less than ${0}")
      if int > 0xffff then halt(27, 14, m"a U16 may not be greater than ${0xffff}")

      Term(int.toShort)

  def parseS16(digits: Term of String)(using Quotes): Term of Short = digits.value.absolve match
    case Unset => '{JInt.parseInt($digits).toShort}

    case digits: String =>
      val int = JInt.parseInt(digits)

      if int < Short.MinValue then
        halt(27, 1, m"an S16 may not be less than ${Short.MinValue.toInt}")

      if int > Short.MaxValue
      then halt(27, 7, m"an S16 may not be greater than ${Short.MaxValue.toInt}")

      Term(int.toShort)

  def parseU8(digits: Term of String)(using Quotes): Term of Byte = digits.value.absolve match
    case Unset => '{JInt.parseInt($digits).toByte}

    case digits: String =>
      val int = JInt.parseInt(digits)
      if int < 0 then halt(27, 8, m"a U8 may not be less than ${0}")
      if int > 0xff then halt(27, 9, m"a U8 may not be greater than ${0xff}")

      Term(int.toByte)

  def parseS8(digits: Term of String)(using Quotes): Term of Byte = digits.value.absolve match
    case Unset => '{JInt.parseInt($digits).toByte}

    case digits: String =>
      val int = JInt.parseInt(digits)
      if int < Byte.MinValue then halt(27, 6, m"an S8 may not be less than ${Byte.MinValue.toInt}")

      if int > Byte.MaxValue then
        halt(27, 13, m"an S8 may not be greater than ${Byte.MaxValue.toInt}")

      Term(int.toByte)


  def commensurable
    ( expr:        Term of Boolean,
      bound:       Term of (Int | Double | Char | Byte | Short | Long | Float),
      strict:      Term of Boolean,
      greaterThan: Term of Boolean )
    ( using Quotes )
  :   Term of Boolean =

    val errorMessage = m"this cannot be written as a range expression"
    val greater: Boolean = greaterThan.value.or(halt(27, 16, errorMessage))
    val strictly: Boolean = strict.value.or(halt(27, 16, errorMessage))

    val value =
      if greater then expr match
        case '{($bound: Int) > ($value: Int)}        => value
        case '{($bound: Int) >= ($value: Int)}       => value
        case '{($bound: Double) > ($value: Double)}  => value
        case '{($bound: Double) >= ($value: Double)} => value
        case '{($bound: Char) > ($value: Char)}      => value
        case '{($bound: Char) >= ($value: Char)}     => value
        case '{($bound: Byte) > ($value: Byte)}      => value
        case '{($bound: Byte) >= ($value: Byte)}     => value
        case '{($bound: Short) > ($value: Short)}    => value
        case '{($bound: Short) >= ($value: Short)}   => value
        case '{($bound: Long) > ($value: Long)}      => value
        case '{($bound: Long) >= ($value: Long)}     => value
        case '{($bound: Float) > ($value: Float)}    => value
        case '{($bound: Float) >= ($value: Float)}   => value
        case _                                       => halt(27, 16, errorMessage)

      else expr match
        case '{($bound: Int) < ($value: Int)}        => value
        case '{($bound: Int) <= ($value: Int)}       => value
        case '{($bound: Double) < ($value: Double)}  => value
        case '{($bound: Double) <= ($value: Double)} => value
        case '{($bound: Char) < ($value: Char)}      => value
        case '{($bound: Char) <= ($value: Char)}     => value
        case '{($bound: Byte) < ($value: Byte)}      => value
        case '{($bound: Byte) <= ($value: Byte)}     => value
        case '{($bound: Short) < ($value: Short)}    => value
        case '{($bound: Short) <= ($value: Short)}   => value
        case '{($bound: Long) < ($value: Long)}      => value
        case '{($bound: Long) <= ($value: Long)}     => value
        case '{($bound: Float) < ($value: Float)}    => value
        case '{($bound: Float) <= ($value: Float)}   => value
        case _                                       => halt(27, 16, errorMessage)

    val (lessStrict, less) =
      (if greater then (bound.expr, value) else (value, bound.expr)) match
        case ('{$left: Int}, '{$right: Int})       => ('{$left < $right}, '{$left <= $right})
        case ('{$left: Float}, '{$right: Float})   => ('{$left < $right}, '{$left <= $right})
        case ('{$left: Double}, '{$right: Double}) => ('{$left < $right}, '{$left <= $right})
        case ('{$left: Long}, '{$right: Long})     => ('{$left < $right}, '{$left <= $right})
        case ('{$left: Char}, '{$right: Char})     => ('{$left < $right}, '{$left <= $right})
        case ('{$left: Byte}, '{$right: Byte})     => ('{$left < $right}, '{$left <= $right})
        case ('{$left: Short}, '{$right: Short})   => ('{$left < $right}, '{$left <= $right})
        case _                                     => halt(27, 16, errorMessage)

    '{$expr && ${if strictly then lessStrict else less}}
