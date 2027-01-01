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
package gossamer

// The Jaro similarity of two texts: how many of their characters match one within reach of the
// same place in the other, and how many of those matches are out of order.
private[gossamer] object Jaro:
  def similarity(left: String, right: String, sensitivity: CaseSensitivity): Double =
    if left == right then 1.0 else
      val m = left.length
      val n = right.length
      val folding = sensitivity.folding

      inline def same(inline leftChar: Char, inline rightChar: Char): Boolean = folding match
        case CaseSensitivity.Folding.Exact     => leftChar == rightChar

        case CaseSensitivity.Folding.Majuscule =>
          Character.toUpperCase(leftChar) == Character.toUpperCase(rightChar)

        case CaseSensitivity.Folding.Bespoke   => sensitivity.compare(leftChar, rightChar)

      // How far from its own place a character may match.
      val reach = (if m > n then m else n)/2 - 1
      val leftFound: Array[Boolean]^ = Array.allocate[Boolean](m)
      val rightFound: Array[Boolean]^ = Array.allocate[Boolean](n)
      var matches = 0
      var i = 0

      while i < m do
        val char = Primitive.charAt(left, i)
        val end = if i + reach + 1 < n then i + reach + 1 else n
        var j = if i > reach then i - reach else 0
        var seeking = true

        while seeking && j < end do
          if !rightFound(j) && same(char, Primitive.charAt(right, j)) then
            leftFound(i) = true
            rightFound(j) = true
            matches += 1
            seeking = false

          j += 1

        i += 1

      if matches == 0 then 0.0 else
        // The matched characters of each text, taken in order, are paired; a pair which is not
        // of the same character is out of order. Each text has `matches` of them, so `j` stops
        // at a match for every match that `i` finds.
        var count = 0
        var j = 0
        i = 0

        while i < m do
          if leftFound(i) then
            while !rightFound(j) do j += 1
            if !same(Primitive.charAt(left, i), Primitive.charAt(right, j)) then count += 1
            j += 1

          i += 1

        (matches.toDouble/m + matches.toDouble/n + (matches - count/2.0)/matches)/3
