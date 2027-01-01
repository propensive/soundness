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
package monotonous

import scala.caps

import anticipation.*
import contingency.*
import denominative.*
import gossamer.*
import hypotenuse.*
import prepositional.*
import vacuous.*

object Deserializable:
  def base[base <: Serialization](base: Int)(using alphabet: Alphabet[base])
  :   Deserializable in base =

    new:
      override protected val atomicity = 8.lcm(base)/base

      def deserialize(previous: Text, text: Text, index0: Int, last: Boolean)
      :   Data raises Serialization.Error =

        val padding: Char = if alphabet.padding then alphabet(1 << base) else '\u0000'

        val length =
          if last then text.pinpoint(_ != padding, bidi = Rtl).let(_.n1).or(text.length)*base/8
          else ((text.length - index0)/atomicity)*atomicity*base/8

        // Hex with nothing carried over from a previous chunk: every byte is one pair of
        // characters, so there is no bit accumulator to thread through the loop.
        // The decoding table is read once, and both characters of a pair are checked with one
        // test: an invalid character has no entry, or an entry of -1, which makes the `|` of
        // the pair negative. Only then is `invert` asked, for the error it raises.
        if base == 4 && index0 >= 0 then Array.build[Byte](length): array =>
          val chars = text
          val table = alphabet.inversions
          val size = table.length

          @scala.annotation.tailrec
          def pairs(count: Int, index: Int): Unit = if count < length then
            val first = Primitive.charAt(chars, index)
            val second = Primitive.charAt(chars, index + 1)

            // Both characters are below `size`, the length of `table`, by the test before.
            val value =
              if first < size && second < size
              then (table.readUnchecked(first) << 4) | table.readUnchecked(second)
              else -1

            if value >= 0 then
              array(count) = value.toByte
              pairs(count + 1, index + 2)
            else
              alphabet.invert(index, first)
              alphabet.invert(index + 1, second)

          pairs(0, index0)

        else Array.build[Byte](length): array =>
          var source = if index0 < 0 then previous else text

          def recur(buffer: Int = 0, bits: Int = 0, count: Int = 0, index0: Int = 0): Unit =
            val index = if index0 >= 0 then index0 else index0 + source.length
            if index == 0 then source = text

            if count < length then
              val value: Int = alphabet.invert(index, Primitive.charAt(source, index))
              val next: Int = (buffer << base) | value

              if bits + base >= 8 then
                array(count) = ((next >>> (bits + base - 8)) & 0xff).toByte
                recur(next, bits + base - 8, count + 1, index0 + 1)
              else
                recur(next, bits + base, count, index0 + 1)

          // Base64 with nothing carried over: four characters are three bytes, so whole groups
          // are decoded from the table without the bit accumulator, as hex pairs are above. A
          // value outside `0..63` in any of the four (no entry, -1, or the padding character's
          // 64) shows in their `|`, and the group is left to `recur`, which raises the error or
          // reads the padding.
          val decoded =
            if base != 6 || index0 < 0 then 0 else
              val chars = text
              val table = alphabet.inversions
              val size = table.length

              @scala.annotation.tailrec
              def groups(count: Int, index: Int): Int =
                if count + 3 > length then count else
                  val first = Primitive.charAt(chars, index)
                  val second = Primitive.charAt(chars, index + 1)
                  val third = Primitive.charAt(chars, index + 2)
                  val fourth = Primitive.charAt(chars, index + 3)

                  // All four characters are below `size`, the length of `table`, by this test.
                  if first < size && second < size && third < size && fourth < size then
                    val a = table.readUnchecked(first)
                    val b = table.readUnchecked(second)
                    val c = table.readUnchecked(third)
                    val d = table.readUnchecked(fourth)

                    if (a | b | c | d) >>> 6 == 0 then
                      val group = (a << 18) | (b << 12) | (c << 6) | d
                      array(count) = (group >>> 16).toByte
                      array(count + 1) = (group >>> 8).toByte
                      array(count + 2) = group.toByte
                      groups(count + 3, index + 4)
                    else
                      count
                  else
                    count

              groups(0, index0)

          recur(count = decoded, index0 = index0 + decoded/3*4)

  given base64: Alphabet[Base64] => Deserializable in Base64 = base(6)
  given base32: Alphabet[Base32] => Deserializable in Base32 = base(5)
  given hex: Alphabet[Hex] => Deserializable in Hex = base(4)
  given octal: Alphabet[Octal] => Deserializable in Octal = base(3)
  given quaternary: Alphabet[Quaternary] => Deserializable in Quaternary = base(2)
  given binary: Alphabet[Binary] => Deserializable in Binary = base(1)

// `caps.Pure` directly (not `Typeclass.Pure`) because `Deserializable` has no `Self`: it is
// selected by its `Form` member alone. Error handling is per-call (`raises`/`Tactic` method
// parameters), so instances themselves capture nothing.
trait Deserializable extends caps.Pure:
  type Form <: Serialization

  protected val atomicity: Int = 1

  def deserialize(previous: Text, current: Text, index0: Int, last: Boolean)
  :   Data raises Serialization.Error

  def deserialize(value: Text)(using Tactic[Serialization.Error]): Data =
    deserialize("", value, 0, true)
