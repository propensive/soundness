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

import proscenium.*

// The loops anyone would write over arrays, which the JIT compiler vectorizes where it can:
// the least that each operation which `Benchmarks` measures can cost. They read frozen arrays,
// as Mosquito's own loops do, allocate their result, and give one number of it.
object Plain:
  def add(left: Array[Double]^{}, right: Array[Double]^{}): Double =
    val result = new scala.Array[Double](left.length)
    var index = 0

    while index < left.length do
      result(index) = left(index) + right(index)
      index += 1

    result(result.length - 1)

  def scale(left: Array[Double]^{}, right: Double): Double =
    val result = new scala.Array[Double](left.length)
    var index = 0

    while index < left.length do
      result(index) = left(index)*right
      index += 1

    result(result.length - 1)

  def dot(left: Array[Double]^{}, right: Array[Double]^{}): Double =
    var total = 0.0
    var index = 0

    while index < left.length do
      total += left(index)*right(index)
      index += 1

    total

  def norm(left: Array[Double]^{}): Double = math.sqrt(dot(left, left))

  def unitary(left: Array[Double]^{}): Double =
    val result = new scala.Array[Double](left.length)
    val length = norm(left)
    var index = 0

    while index < left.length do
      result(index) = left(index)/length
      index += 1

    result(result.length - 1)

  def cross(left: Array[Double]^{}, right: Array[Double]^{}): Double =
    val result = new scala.Array[Double](3)
    result(0) = left(1)*right(2) - left(2)*right(1)
    result(1) = left(2)*right(0) - left(0)*right(2)
    result(2) = left(0)*right(1) - left(1)*right(0)
    result(2)

  def transpose(size: Int, left: Array[Double]^{}): Double =
    val result = new scala.Array[Double](size*size)
    var row = 0

    while row < size do
      var column = 0

      while column < size do
        result(size*column + row) = left(size*row + column)
        column += 1

      row += 1

    result(size*(size - 1))

  // The product as it is best written without blocks: each row of the result is a sum of
  // multiples of rows of the right operand, so that every inner loop runs along a row.
  def multiply(size: Int, left: Array[Double]^{}, right: Array[Double]^{}): Double =
    val result = new scala.Array[Double](size*size)
    var row = 0

    while row < size do
      var inner = 0

      while inner < size do
        val factor = left(size*row + inner)
        var column = 0

        while column < size do
          result(size*row + column) += factor*right(size*inner + column)
          column += 1

        inner += 1

      row += 1

    result(result.length - 1)

  def multiplyInts(size: Int, left: Array[Int]^{}, right: Array[Int]^{}): Int =
    val result = new scala.Array[Int](size*size)
    var row = 0

    while row < size do
      var inner = 0

      while inner < size do
        val factor = left(size*row + inner)
        var column = 0

        while column < size do
          result(size*row + column) += factor*right(size*inner + column)
          column += 1

        inner += 1

      row += 1

    result(result.length - 1)

  def multiplyFloats(size: Int, left: Array[Float]^{}, right: Array[Float]^{}): Float =
    val result = new scala.Array[Float](size*size)
    var row = 0

    while row < size do
      var inner = 0

      while inner < size do
        val factor = left(size*row + inner)
        var column = 0

        while column < size do
          result(size*row + column) += factor*right(size*inner + column)
          column += 1

        inner += 1

      row += 1

    result(result.length - 1)

  def apply(size: Int, left: Array[Double]^{}, right: Array[Double]^{}): Double =
    val result = new scala.Array[Double](size)
    var row = 0

    while row < size do
      var total = 0.0
      var column = 0

      while column < size do
        total += left(size*row + column)*right(column)
        column += 1

      result(row) = total
      row += 1

    result(size - 1)

  // Gaussian elimination with partial pivoting, on copies of the matrix and the right-hand
  // side: what `Matrix#solve` does, over doubles.
  def solve(size: Int, matrix: Array[Double]^{}, rhs: Array[Double]^{}): Double =
    val work: Array[Double]^ = Array.thaw(matrix)
    val result: Array[Double]^ = Array.thaw(rhs)
    var column = 0

    while column < size do
      var pivot = column
      var row = column + 1

      while row < size do
        if math.abs(work(size*row + column)) > math.abs(work(size*pivot + column)) then pivot = row
        row += 1

      if pivot != column then
        var index = 0

        while index < size do
          val swap = work(size*column + index)
          work(size*column + index) = work(size*pivot + index)
          work(size*pivot + index) = swap
          index += 1

        val swap = result(column)
        result(column) = result(pivot)
        result(pivot) = swap

      row = column + 1

      while row < size do
        val factor = work(size*row + column)/work(size*column + column)
        var index = column

        while index < size do
          work(size*row + index) = work(size*row + index) - factor*work(size*column + index)
          index += 1

        result(row) = result(row) - factor*result(column)
        row += 1

      column += 1

    var row = size - 1

    while row >= 0 do
      var total = result(row)
      var index = row + 1

      while index < size do
        total -= work(size*row + index)*result(index)
        index += 1

      result(row) = total/work(size*row + row)
      row -= 1

    result(size - 1)

  // The determinant by the same elimination: the product of the pivots, negated for each
  // exchange of rows.
  def determinant(size: Int, matrix: Array[Double]^{}): Double =
    val work: Array[Double]^ = Array.thaw(matrix)
    var result = 1.0
    var column = 0

    while column < size do
      var pivot = column
      var row = column + 1

      while row < size do
        if math.abs(work(size*row + column)) > math.abs(work(size*pivot + column)) then pivot = row
        row += 1

      if pivot != column then
        var index = 0

        while index < size do
          val swap = work(size*column + index)
          work(size*column + index) = work(size*pivot + index)
          work(size*pivot + index) = swap
          index += 1

        result = -result

      result *= work(size*column + column)
      row = column + 1

      while row < size do
        val factor = work(size*row + column)/work(size*column + column)
        var index = column

        while index < size do
          work(size*row + index) = work(size*row + index) - factor*work(size*column + index)
          index += 1

        row += 1

      column += 1

    result
