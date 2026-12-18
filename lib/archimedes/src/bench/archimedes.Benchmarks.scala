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
import superlunary.embeddings.automaticEmbedding
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*
import xylophone.*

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
        t"mi", t"mn", t"mo", t"mtext", t"ms", t"mspace", t"mglyph", t"mrow", t"msqrt",
        t"mstyle", t"merror", t"mpadded", t"mphantom", t"menclose", t"mfenced", t"mfrac",
        t"mroot", t"msub", t"msup", t"msubsup", t"munder", t"mover", t"munderover",
        t"mmultiscripts", t"mprescripts", t"mnone", t"mtable", t"mtr", t"mlabeledtr", t"mtd",
        t"maligngroup", t"malignmark", t"mstack", t"mlongdiv", t"msgroup", t"msrow",
        t"mscarries", t"mscarry", t"msline", t"maction", t"semantics", t"annotation",
        t"annotation-xml" )

  // A hundred elements in the proportions a page of mathematics has them.
  val common: Array[Text]^{} =
    Array
      (
        t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi",
        t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi", t"mi",
        t"mi", t"mi", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo",
        t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo", t"mo",
        t"mo", t"mo", t"mn", t"mn", t"mn", t"mn", t"mn", t"mn", t"mn", t"mn", t"mn", t"mn",
        t"mn", t"mn", t"mn", t"mn", t"mrow", t"mrow", t"mrow", t"mrow", t"mrow", t"mrow",
        t"mrow", t"mrow", t"mrow", t"mrow", t"mrow", t"mrow", t"mrow", t"mrow", t"msup",
        t"msup", t"msup", t"msup", t"msup", t"msup", t"mfrac", t"mfrac", t"mfrac", t"mfrac",
        t"mfrac", t"msub", t"msub", t"msub", t"msub", t"msqrt", t"msqrt", t"msqrt", t"mtext",
        t"mtext", t"mtd", t"mtr" )

  // A fresh text for each subject, equal to a name and never the name itself, so that a
  // comparison of references settles nothing.
  private def subjects(from: Array[Text]^{}): Array[Text]^{} =
    val random = new java.util.Random(2718281828L)
    Array.tabulate(size) { index => new String(from(random.nextInt(from.length)).s).tt }

  val even: Array[Text]^{} = subjects(names)
  val usual: Array[Text]^{} = subjects(common)

  def switched(label: Text): Int = label.switch:
    case t"mi" => 1
    case t"mn" => 2
    case t"mo" => 3
    case t"mtext" => 4
    case t"ms" => 5
    case t"mspace" => 6
    case t"mglyph" => 7
    case t"mrow" => 8
    case t"msqrt" => 9
    case t"mstyle" => 10
    case t"merror" => 11
    case t"mpadded" => 12
    case t"mphantom" => 13
    case t"menclose" => 14
    case t"mfenced" => 15
    case t"mfrac" => 16
    case t"mroot" => 17
    case t"msub" => 18
    case t"msup" => 19
    case t"msubsup" => 20
    case t"munder" => 21
    case t"mover" => 22
    case t"munderover" => 23
    case t"mmultiscripts" => 24
    case t"mprescripts" => 25
    case t"mnone" => 26
    case t"mtable" => 27
    case t"mtr" => 28
    case t"mlabeledtr" => 29
    case t"mtd" => 30
    case t"maligngroup" => 31
    case t"malignmark" => 32
    case t"mstack" => 33
    case t"mlongdiv" => 34
    case t"msgroup" => 35
    case t"msrow" => 36
    case t"mscarries" => 37
    case t"mscarry" => 38
    case t"msline" => 39
    case t"maction" => 40
    case t"semantics" => 41
    case t"annotation" => 42
    case t"annotation-xml" => 43
    case _ => 0

  def matched(label: Text): Int = label match
    case t"mi" => 1
    case t"mn" => 2
    case t"mo" => 3
    case t"mtext" => 4
    case t"ms" => 5
    case t"mspace" => 6
    case t"mglyph" => 7
    case t"mrow" => 8
    case t"msqrt" => 9
    case t"mstyle" => 10
    case t"merror" => 11
    case t"mpadded" => 12
    case t"mphantom" => 13
    case t"menclose" => 14
    case t"mfenced" => 15
    case t"mfrac" => 16
    case t"mroot" => 17
    case t"msub" => 18
    case t"msup" => 19
    case t"msubsup" => 20
    case t"munder" => 21
    case t"mover" => 22
    case t"munderover" => 23
    case t"mmultiscripts" => 24
    case t"mprescripts" => 25
    case t"mnone" => 26
    case t"mtable" => 27
    case t"mtr" => 28
    case t"mlabeledtr" => 29
    case t"mtd" => 30
    case t"maligngroup" => 31
    case t"malignmark" => 32
    case t"mstack" => 33
    case t"mlongdiv" => 34
    case t"msgroup" => 35
    case t"msrow" => 36
    case t"mscarries" => 37
    case t"mscarry" => 38
    case t"msline" => 39
    case t"maction" => 40
    case t"semantics" => 41
    case t"annotation" => 42
    case t"annotation-xml" => 43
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
