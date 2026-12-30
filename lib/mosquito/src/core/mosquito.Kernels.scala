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
package mosquito

import phalanx.*
import zephyrine.Region

// The loops which `performanceTuning.simdLinearAlgebra` selects, over arrays of doubles: each
// is a sum of products, which a loop that takes one element at a time cannot be turned into
// vector instructions by the JVM, since that would add the products in another order. They
// are ordinary methods, and not inline, so that each loop is compiled once, here.
//
// A sum made a vector at a time can differ in its last digits from one made an element at a
// time, which is why an operation is handed to one of these only where the permit for that,
// `simdPermits.permitReassociation`, is in scope where the operation is written.
private[mosquito] object Kernels:
  import simdBackends.adaptiveSimd
  import simdPermits.permitReassociation

  // The fewest elements for which a sum is handed to one of these. Below it there is hardly a
  // whole vector to add, and the loop which takes an element at a time is as fast or faster:
  // a product of a 4×4 matrix and a vector took half as long again when it was handed over.
  val least: Int = 16

  def dot(left: Array[Double]^{}, right: Array[Double]^{}): Double =
    left.simd { x => right.simd { y => (x*y).total } }

  def norm(elements: Array[Double]^{}): Double =
    Math.sqrt(elements.simd { x => (x*x).total })

  // Each element of the result is the sum of the products of a row of the matrix, which is
  // a stretch of its array, with the vector.
  def apply(elements: Array[Double]^{}, rows: Int, columns: Int, vector: Array[Double]^{})
  :   Array[Double]^{} =

    Array.tabulate[Double](rows): row =>
      Region.spanning[Double, Double](elements, row*columns, row*columns + columns): region =>
        range => region.simd(range) { x => vector.simd { y => (x*y).total } }
