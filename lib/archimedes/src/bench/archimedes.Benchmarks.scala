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
package archimedes

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import prepositional.*
import probably.*
import probably.Baseline.Compare.Min
import proscenium.*
import quantitative.*
import sedentary.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// What reaching a MathML element's decoder by a hash of its name saves against comparing the
// name with each of the forty-three in turn: the names of `Mathml.Parser.decodeNode`, in its
// order, chosen both ways. The elements of real mathematics are mostly identifiers, operators
// and numbers, which a `match` reaches first, so they are chosen as they occur as well as
// evenly.
enum Naming:
  case Switched, Matched

object Benchmarks extends Suite("mathml-bench", m"Archimedes benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  inline val size = 1024

  val names: Array[Text]^{} =
    Array
      (
        "mi", "mn", "mo", "mtext", "ms", "mspace", "mglyph", "mrow", "msqrt",
        "mstyle", "merror", "mpadded", "mphantom", "menclose", "mfenced", "mfrac",
        "mroot", "msub", "msup", "msubsup", "munder", "mover", "munderover",
        "mmultiscripts", "mprescripts", "mnone", "mtable", "mtr", "mlabeledtr", "mtd",
        "maligngroup", "malignmark", "mstack", "mlongdiv", "msgroup", "msrow",
        "mscarries", "mscarry", "msline", "maction", "semantics", "annotation",
        "annotation-xml" )

  // A hundred elements in the proportions a page of mathematics has them.
  val common: Array[Text]^{} =
    Array
      (
        "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi",
        "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi",
        "mi", "mi", "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo",
        "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo", "mo",
        "mo", "mo", "mn", "mn", "mn", "mn", "mn", "mn", "mn", "mn", "mn", "mn",
        "mn", "mn", "mn", "mn", "mrow", "mrow", "mrow", "mrow", "mrow", "mrow",
        "mrow", "mrow", "mrow", "mrow", "mrow", "mrow", "mrow", "mrow", "msup",
        "msup", "msup", "msup", "msup", "msup", "mfrac", "mfrac", "mfrac", "mfrac",
        "mfrac", "msub", "msub", "msub", "msub", "msqrt", "msqrt", "msqrt", "mtext",
        "mtext", "mtd", "mtr" )

  // A fresh text for each subject, equal to a name and never the name itself, so that a
  // comparison of references settles nothing.
  private def subjects(from: Array[Text]^{}): Array[Text]^{} =
    val random = new java.util.Random(2718281828L)
    Array.tabulate(size) { index => new String(from(random.nextInt(from.length))) }

  val even: Array[Text]^{} = subjects(names)
  val usual: Array[Text]^{} = subjects(common)

  def switched(label: Text): Int = label.switch:
    case "mi" => 1
    case "mn" => 2
    case "mo" => 3
    case "mtext" => 4
    case "ms" => 5
    case "mspace" => 6
    case "mglyph" => 7
    case "mrow" => 8
    case "msqrt" => 9
    case "mstyle" => 10
    case "merror" => 11
    case "mpadded" => 12
    case "mphantom" => 13
    case "menclose" => 14
    case "mfenced" => 15
    case "mfrac" => 16
    case "mroot" => 17
    case "msub" => 18
    case "msup" => 19
    case "msubsup" => 20
    case "munder" => 21
    case "mover" => 22
    case "munderover" => 23
    case "mmultiscripts" => 24
    case "mprescripts" => 25
    case "mnone" => 26
    case "mtable" => 27
    case "mtr" => 28
    case "mlabeledtr" => 29
    case "mtd" => 30
    case "maligngroup" => 31
    case "malignmark" => 32
    case "mstack" => 33
    case "mlongdiv" => 34
    case "msgroup" => 35
    case "msrow" => 36
    case "mscarries" => 37
    case "mscarry" => 38
    case "msline" => 39
    case "maction" => 40
    case "semantics" => 41
    case "annotation" => 42
    case "annotation-xml" => 43
    case _ => 0

  def matched(label: Text): Int = label match
    case "mi" => 1
    case "mn" => 2
    case "mo" => 3
    case "mtext" => 4
    case "ms" => 5
    case "mspace" => 6
    case "mglyph" => 7
    case "mrow" => 8
    case "msqrt" => 9
    case "mstyle" => 10
    case "merror" => 11
    case "mpadded" => 12
    case "mphantom" => 13
    case "menclose" => 14
    case "mfenced" => 15
    case "mfrac" => 16
    case "mroot" => 17
    case "msub" => 18
    case "msup" => 19
    case "msubsup" => 20
    case "munder" => 21
    case "mover" => 22
    case "munderover" => 23
    case "mmultiscripts" => 24
    case "mprescripts" => 25
    case "mnone" => 26
    case "mtable" => 27
    case "mtr" => 28
    case "mlabeledtr" => 29
    case "mtd" => 30
    case "maligngroup" => 31
    case "malignmark" => 32
    case "mstack" => 33
    case "mlongdiv" => 34
    case "msgroup" => 35
    case "msrow" => 36
    case "mscarries" => 37
    case "mscarry" => 38
    case "msline" => 39
    case "maction" => 40
    case "semantics" => 41
    case "annotation" => 42
    case "annotation-xml" => 43
    case _ => 0

  def evenSwitched(): Int =
    var sum = 0
    var index = 0

    // Bounded by the subjects.
    while index < size do
      sum += switched(even(index))
      index += 1

    sum

  def evenMatched(): Int =
    var sum = 0
    var index = 0

    // Bounded by the subjects.
    while index < size do
      sum += matched(even(index))
      index += 1

    sum

  def usualSwitched(): Int =
    var sum = 0
    var index = 0

    // Bounded by the subjects.
    while index < size do
      sum += switched(usual(index))
      index += 1

    sum

  def usualMatched(): Int =
    var sum = 0
    var index = 0

    // Bounded by the subjects.
    while index < size do
      sum += matched(usual(index))
      index += 1

    sum

  def run(): Unit =
    assert(evenSwitched() == evenMatched(), "the switch disagrees over every name")
    assert(usualSwitched() == usualMatched(), "the switch disagrees over the usual names")

    val bench = Bench()

    bench(m"Name 1024 MathML elements, each name as often as any other")
      ( target = 1*Second,
        baseline = Naming.Matched,
        comparison = Baseline(compare = Min) )

    . over(Naming):
        case Naming.Switched => '{ archimedes.Benchmarks.evenSwitched() }
        case Naming.Matched  => '{ archimedes.Benchmarks.evenMatched() }

    bench(m"Name 1024 MathML elements, as often as mathematics has them")
      ( target = 1*Second,
        baseline = Naming.Matched,
        comparison = Baseline(compare = Min) )

    . over(Naming):
        case Naming.Switched => '{ archimedes.Benchmarks.usualSwitched() }
        case Naming.Matched  => '{ archimedes.Benchmarks.usualMatched() }
