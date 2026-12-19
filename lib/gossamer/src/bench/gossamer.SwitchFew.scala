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
┃    Soundness, version 0.63.0.                                                                    ┃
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

import anticipation.*
import proscenium.*

// How few texts are worth a hash: the first two, three, four and six of six plays' names,
// chosen by a `switch` which is always hashed, however few its cases, and by a `match`. The
// subjects are fresh texts, each name as often as any other. It is what the cost of a text in
// `TextSwitchable` was set from.
object SwitchFew:
  inline val size = 1024

  extension [value](inline subject: value)
    inline def hashed[result](inline cases: PartialFunction[value, result]): result =
      ${Switchable.always[value, result]('subject, 'cases)}

  private val names: Array[Text]^{} =
    Array(t"Hamlet", t"Macbeth", t"Othello", t"Cymbeline", t"Pericles", t"Coriolanus")

  private def subjects(count: Int): Array[Text]^{} =
    val random = new java.util.Random(2718281828L)
    Array.tabulate(size) { index => new String(names(random.nextInt(count)).s).tt }

  val two: Array[Text]^{} = subjects(2)

  def twoHashedOne(label: Text): Int = label.hashed:
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case _ => 0

  def twoHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += twoHashedOne(two(index)) }
    sum

  def twoMatchedOne(label: Text): Int = label match
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case _ => 0

  def twoMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += twoMatchedOne(two(index)) }
    sum

  val three: Array[Text]^{} = subjects(3)

  def threeHashedOne(label: Text): Int = label.hashed:
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case t"Othello" => 3
    case _ => 0

  def threeHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += threeHashedOne(three(index)) }
    sum

  def threeMatchedOne(label: Text): Int = label match
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case t"Othello" => 3
    case _ => 0

  def threeMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += threeMatchedOne(three(index)) }
    sum

  val four: Array[Text]^{} = subjects(4)

  def fourHashedOne(label: Text): Int = label.hashed:
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case t"Othello" => 3
    case t"Cymbeline" => 4
    case _ => 0

  def fourHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += fourHashedOne(four(index)) }
    sum

  def fourMatchedOne(label: Text): Int = label match
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case t"Othello" => 3
    case t"Cymbeline" => 4
    case _ => 0

  def fourMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += fourMatchedOne(four(index)) }
    sum

  val six: Array[Text]^{} = subjects(6)

  def sixHashedOne(label: Text): Int = label.hashed:
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case t"Othello" => 3
    case t"Cymbeline" => 4
    case t"Pericles" => 5
    case t"Coriolanus" => 6
    case _ => 0

  def sixHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += sixHashedOne(six(index)) }
    sum

  def sixMatchedOne(label: Text): Int = label match
    case t"Hamlet" => 1
    case t"Macbeth" => 2
    case t"Othello" => 3
    case t"Cymbeline" => 4
    case t"Pericles" => 5
    case t"Coriolanus" => 6
    case _ => 0

  def sixMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += sixMatchedOne(six(index)) }
    sum

  // Subjects which are none of the names, as often as those which are: a `match` tests such a
  // subject against every case.
  private def strangers(count: Int): Array[Text]^{} =
    val random = new java.util.Random(2718281828L)
    val others: Array[Text]^{} = Array(t"Timon", t"Troilus", t"Pandarus")

    Array.tabulate(size): index =>
      val from = if random.nextBoolean() then names(random.nextInt(count)) else
        others(random.nextInt(others.length))

      new String(from.s).tt

  val twoStrange: Array[Text]^{} = strangers(2)

  def twoStrangeHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += twoHashedOne(twoStrange(index)) }
    sum

  def twoStrangeMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += twoMatchedOne(twoStrange(index)) }
    sum

  val threeStrange: Array[Text]^{} = strangers(3)

  def threeStrangeHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += threeHashedOne(threeStrange(index)) }
    sum

  def threeStrangeMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += threeMatchedOne(threeStrange(index)) }
    sum

  val fourStrange: Array[Text]^{} = strangers(4)

  def fourStrangeHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += fourHashedOne(fourStrange(index)) }
    sum

  def fourStrangeMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += fourMatchedOne(fourStrange(index)) }
    sum

  val sixStrange: Array[Text]^{} = strangers(6)

  def sixStrangeHashed(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += sixHashedOne(sixStrange(index)) }
    sum

  def sixStrangeMatched(): Int =
    var sum = 0
    (0 until size).foreach { index => sum += sixMatchedOne(sixStrange(index)) }
    sum
