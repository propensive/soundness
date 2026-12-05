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

import scala.compiletime.*
import scala.compiletime.ops.int.-
import scala.math

import anticipation.*
import denominative.*
import gossamer.*
import hieroglyph.*
import mosquito.internal.Vector
import prepositional.*
import rudiments.*
import spectacular.*
import symbolism.*
import vacuous.*

object Matrix:
  // The `Showable` sets a matrix as a multi-line grid inside stretched brackets, which inspection
  // (always one line) cannot use: rows are separated by `⫽` and elements within a row by `∣`,
  // between the corner brackets which stand in for the tall ones. Elements are visited with an
  // index loop over `elements`, as `toString` is, so that no derivation over the frozen `Array`
  // leaks its capture set into this instance's `text`.
  given inspectable: [element: Inspectable, matrix <: Matrix[element, ?, ?]]
  =>  matrix is Inspectable = matrix =>

    val builder: TextBuilder = TextBuilder().append(t"⌈")
    var row = 0

    while row < matrix.rows do
      if row > 0 then builder.append(t" ⫽ ")
      var column = 0

      while column < matrix.columns do
        if column > 0 then builder.append(t" ∣ ")
        builder.append(element.text(matrix.elements.readUnchecked(matrix.columns*row + column)))
        column += 1

      row += 1

    builder.append(t"⌋")()

  given showable: [element: Showable] => Text is Measurable => Matrix[element, ?, ?] is Showable =
    matrix =>
      val textElements = matrix.elements.remap(_.show)
      val sizes = textElements.remap(_.length)

      // `Array.from`, not `Array.from()`: the conversion route mints a fresh `any.rd` which
      // cannot meet the declared `^{}`; `from` is the capture-precise constructor.
      val columnWidths: Array[Int]^{} =
        Array.from:
          (0 until matrix.columns).map: column =>
            sizes.readUnchecked:
              column + matrix.columns*(0 until matrix.rows).maxBy: row =>
                sizes.readUnchecked(matrix.columns*row + column)

      (0 until matrix.rows).map: row =>
        val before = if row == 0 then t"⎡ " else if row == matrix.rows - 1 then t"⎣ " else t"⎪ "
        val after = if row == 0 then t" ⎤" else if row == matrix.rows - 1 then t" ⎦" else t" ⎪"

        (0 until matrix.columns).map: column =>
          textElements.readUnchecked(matrix.columns*row + column)
          . pad(columnWidths.readUnchecked(column), Rtl)

        . join(before, t" ", after)

      . join(t"\n")

  // The arithmetic instances are inline and summon the element's instance inside the inline
  // body: see `Vector.addable` for why — a parameter's type is the trait's, through which the
  // operation boxes every element, while the instance found at the expansion site inlines to
  // one instruction. So `m + n` on two `Matrix[Double, 2, 2]`s is a loop of `dadd`s.
  inline given addable
  :   [ a,
        rows <: Int,
        columns <: Int,
        left <: Matrix[a, rows, columns],
        b,
        right <: Matrix[b, rows, columns],
        result ]
  =>  ( addable: a is Addable by b to result, classTag: ClassTag[result] )
  =>  left is Addable:

    type Operand = right
    type Result = Matrix[result, rows, columns]

    inline def add(left: left, right: right): Matrix[result, rows, columns] =
      val length = left.elements.length

      val arr = Array.build[result](length): array =>
        var i = 0

        while i < length do
          array(i) =
            mosquito.internal.plus[a, b, result]
              ( left.elements.readUnchecked(i), right.elements.readUnchecked(i) )

          i += 1

      new Matrix[result, rows, columns](left.rows, left.columns, arr)

  inline given subtractable
  :   [ a,
        rows <: Int,
        columns <: Int,
        left <: Matrix[a, rows, columns],
        b,
        right <: Matrix[b, rows, columns],
        result ]
  =>  ( subtractable: a is Subtractable by b to result, classTag: ClassTag[result] )
  =>  left is Subtractable:

    type Operand = right
    type Result = Matrix[result, rows, columns]

    inline def subtract(left: left, right: right): Matrix[result, rows, columns] =
      val length = left.elements.length

      val arr = Array.build[result](length): array =>
        var i = 0

        while i < length do
          array(i) =
            mosquito.internal.minus[a, b, result]
              ( left.elements.readUnchecked(i), right.elements.readUnchecked(i) )

          i += 1

      new Matrix[result, rows, columns](left.rows, left.columns, arr)

  inline given negatable
  :   [ element, rows <: Int, columns <: Int, matrix <: Matrix[element, rows, columns], result ]
  =>  ( negatable: element is Negatable to result, classTag: ClassTag[result] )
  =>  matrix is Negatable:

    type Result = Matrix[result, rows, columns]

    inline def negate(operand: matrix): Matrix[result, rows, columns] =
      val length = operand.elements.length

      val arr = Array.build[result](length): array =>
        var i = 0

        while i < length do
          array(i) = mosquito.internal.negated[element, result](operand.elements.readUnchecked(i))
          i += 1

      new Matrix[result, rows, columns](operand.rows, operand.columns, arr)

  // The three shapes of multiplication — by scalar, by matrix and by vector — are separate
  // instances distinguished by `Operand`; the scalar instance's operand is unconstrained, but
  // it applies only where the elements themselves multiply by it (issue #687).
  inline given scalarMultiplicable
  :   [ element, rows <: Int, columns <: Int, left <: Matrix[element, rows, columns], scalar,
        result ]
  =>  ( multiplication: element is Multiplicable by scalar to result, classTag: ClassTag[result] )
  =>  left is Multiplicable:

    type Operand = scalar
    type Result = Matrix[result, rows, columns]

    inline def multiply(left: left, right: scalar): Matrix[result, rows, columns] =
      val length = left.elements.length

      // A loop, not `indices.each`: the closure's fresh capability leaks from the expansion.
      val elements2 = Array.build[result](length): array =>
        var index = 0

        while index < length do
          array(index) =
            mosquito.internal.times[element, scalar, result]
              ( left.elements.readUnchecked(index), right )

          index += 1

      new Matrix(left.rows, left.columns, elements2)

  inline given scalarDivisible
  :   [ element, rows <: Int, columns <: Int, left <: Matrix[element, rows, columns], scalar,
        result ]
  =>  ( division: element is Divisible by scalar to result, classTag: ClassTag[result] )
  =>  left is Divisible:

    type Operand = scalar
    type Result = Matrix[result, rows, columns]

    inline def divide(left: left, right: scalar): Matrix[result, rows, columns] =
      val length = left.elements.length

      val elements2 = Array.build[result](length): array =>
        var index = 0

        while index < length do
          array(index) =
            mosquito.internal.over[element, scalar, result]
              ( left.elements.readUnchecked(index), right )

          index += 1

      new Matrix(left.rows, left.columns, elements2)

  inline given matrixMultiplicable
  :   [ element, rows <: Int, columns <: Int, left <: Matrix[element, rows, columns],
        rightElement, rightColumns <: Int, result ]
  =>  ( multiplication: element is Multiplicable by rightElement to result,
        addition:       result is Addable by result to result,
        columnValue:    ValueOf[columns],
        rightColumnsValue: ValueOf[rightColumns],
        classTag:       ClassTag[result] )
  =>  left is Multiplicable:

    type Operand = Matrix[rightElement, columns, rightColumns]
    type Result = Matrix[result, rows, rightColumns]

    inline def multiply(left: left, right: Matrix[rightElement, columns, rightColumns])
    :   Matrix[result, rows, rightColumns] =

      val columns2 = valueOf[rightColumns]
      val inner = valueOf[columns]
      val rowCount = left.rows
      // Read through the typed arrays, not `apply`, whose generic result boxes a primitive.
      val lefts = left.elements
      val rights = right.elements

      val elements = Array.build[result](rowCount*columns2): array =>
        var row = 0

        while row < rowCount do
          var column = 0

          while column < columns2 do
            var sum: result =
              mosquito.internal.times[element, rightElement, result]
                ( lefts.readUnchecked(inner*row), rights.readUnchecked(column) )

            var k = 1

            while k < inner do
              sum =
                mosquito.internal.plus[result, result, result]
                  ( sum,
                    mosquito.internal.times[element, rightElement, result]
                      ( lefts.readUnchecked(inner*row + k),
                        rights.readUnchecked(columns2*k + column) ) )

              k += 1

            array(columns2*row + column) = sum
            column += 1

          row += 1

      new Matrix(rowCount, columns2, elements)

  inline given vectorMultiplicable
  :   [ element, rows <: Int, columns <: Int, left <: Matrix[element, rows, columns],
        rightElement, result ]
  =>  ( multiplication: element is Multiplicable by rightElement to result,
        addition:       result is Addable by result to result,
        columnValue:    ValueOf[columns],
        classTag:       ClassTag[result] )
  =>  left is Multiplicable:

    type Operand = Vector[rightElement, columns]
    type Result = Vector[result, rows]

    inline def multiply(left: left, right: Vector[rightElement, columns]): Vector[result, rows] =
      val inner = valueOf[columns]
      val rowCount = left.rows
      val lefts = left.elements

      val arr = Array.build[result](rowCount): array =>
        var row = 0

        while row < rowCount do
          var sum: result =
            mosquito.internal.times[element, rightElement, result]
              ( lefts.readUnchecked(inner*row), right.data.readUnchecked(0) )

          var k = 1

          while k < inner do
            sum =
              mosquito.internal.plus[result, result, result]
                ( sum,
                  mosquito.internal.times[element, rightElement, result]
                    ( lefts.readUnchecked(inner*row + k), right.data.readUnchecked(k) ) )

            k += 1

          array(row) = sum
          row += 1

      new Vector[result, rows](arr)

  // The constructors are inline so that the element writes are typed array stores at a call
  // site with a concrete element: inside an ordinary generic method they are boxing
  // `ScalaRunTime.array_update`s.
  inline def identity[element, dimension <: Int]
    ( using unital:        element is Unital,
            zeroic:        element is Zeroic,
            classTag:      ClassTag[element],
            dimensionSize: ValueOf[dimension] )
  :   Matrix[element, dimension, dimension] =

    val size = dimensionSize.value
    val one = unital.one
    val zero = zeroic.zero

    val arr = Array.build[element](size*size): array =>
      var i = 0

      while i < size do
        var j = 0

        while j < size do
          array(size*i + j) = if i == j then one else zero
          j += 1

        i += 1

    new Matrix[element, dimension, dimension](size, size, arr)


  inline def zero[element, rowCount <: Int, columnCount <: Int]
    ( using zeroic:   element is Zeroic,
            classTag: ClassTag[element],
            rowValue: ValueOf[rowCount],
            colValue: ValueOf[columnCount] )
  :   Matrix[element, rowCount, columnCount] =

    val rowsValue = valueOf[rowCount]
    val colsValue = valueOf[columnCount]
    val zero = zeroic.zero

    val arr = Array.build[element](rowsValue*colsValue): array =>
      var i = 0

      while i < rowsValue*colsValue do
        array(i) = zero
        i += 1

    new Matrix[element, rowCount, columnCount](rowsValue, colsValue, arr)


  private type Constraint[rows <: Tuple, element] =
    Tuple.Union
      [ Tuple.Fold[rows, Zero, [left, right] =>> Tuple.Concat[left & Tuple, right & Tuple]] &
        Tuple ] <:<
      element

  private type ColumnConstraint[rows <: Tuple] =
    Tuple.Union[Tuple.Map[rows, [tuple] =>> Tuple.Size[tuple & Tuple]]]


  transparent inline def apply
    [ Rows <: Int: ValueOf, Columns <: Int: ValueOf ]
    ( using erased void: Void )
    [ element ]
    ( rows: Tuple )
    ( using Constraint[rows.type, element],
            Columns =:= ColumnConstraint[rows.type],
            Rows =:= Tuple.Size[rows.type],
            ClassTag[element] )
  :   Any =

    val rowCount: Int = valueOf[Rows]
    val columnCount = valueOf[Columns]

    new Matrix[element, Rows, Columns]
      ( rowCount,
        columnCount,
        Array.build[element](columnCount*rowCount): array =>
          for
            row    <- 0 until rowCount
            column <- 0 until columnCount
          do rows.productElement(row).asMatchable.absolve match
            case tuple: Tuple =>
              array(columnCount*row + column) =
                tuple.productElement(column).asInstanceOf[element] )


  private def laplaceExpansion[element]
    ( elements:      Array[element]^{},
      dimension:     Int,
      rowMask:       Long,
      columnMask:    Long,
      submatrixSize: Int )
    ( using multiplication: element is Multiplicable by element to element,
            addition:       element is Addable by element to element,
            subtraction:    element is Subtractable by element to element )
  :   element =

    if submatrixSize == 1 then
      val row = java.lang.Long.numberOfTrailingZeros(rowMask)
      val column = java.lang.Long.numberOfTrailingZeros(columnMask)
      elements.readUnchecked(dimension*row + column)
    else if submatrixSize == 2 then
      val firstRow = java.lang.Long.numberOfTrailingZeros(rowMask)
      val secondRow = java.lang.Long.numberOfTrailingZeros(rowMask & (rowMask - 1L))
      val firstColumn = java.lang.Long.numberOfTrailingZeros(columnMask)
      val secondColumn = java.lang.Long.numberOfTrailingZeros(columnMask & (columnMask - 1L))

      elements.readUnchecked(dimension*firstRow + firstColumn) *
        elements.readUnchecked(dimension*secondRow + secondColumn) -
        elements.readUnchecked(dimension*firstRow + secondColumn) *
        elements.readUnchecked(dimension*secondRow + firstColumn)
    else
      val expansionRow = java.lang.Long.numberOfTrailingZeros(rowMask)
      val remainingRows = rowMask & ~(1L << expansionRow)
      val firstColumn = java.lang.Long.numberOfTrailingZeros(columnMask)
      val firstColumnsRemoved = columnMask & ~(1L << firstColumn)

      val firstMinor =
        laplaceExpansion(elements, dimension, remainingRows, firstColumnsRemoved, submatrixSize - 1)

      var result: element = elements.readUnchecked(dimension*expansionRow + firstColumn)*firstMinor
      var remainingColumns = firstColumnsRemoved
      var position = 1

      while remainingColumns != 0L do
        val column = java.lang.Long.numberOfTrailingZeros(remainingColumns)
        val columnsRemoved = columnMask & ~(1L << column)

        val minor =
          laplaceExpansion(elements, dimension, remainingRows, columnsRemoved, submatrixSize - 1)

        val term: element = elements.readUnchecked(dimension*expansionRow + column)*minor
        result = if position % 2 == 1 then result - term else result + term
        remainingColumns = remainingColumns & ~(1L << column)
        position += 1

      result


  extension [element, n <: Int](matrix: Matrix[element, n, n])
    def determinant
      ( using multiplication: element is Multiplicable by element to element,
              addition:       element is Addable by element to element,
              subtraction:    element is Subtractable by element to element )
    :   element =

      val dimension = matrix.rows
      val fullMask: Long = (1L << dimension) - 1L
      laplaceExpansion(matrix.elements, dimension, fullMask, fullMask, dimension)


    // Inline, with the addition resolved at the call site as the instances' is.
    inline def trace(using addition: element is Addable by element to element): element =
      val dimension = matrix.rows
      val elements = matrix.elements
      var sum: element = elements.readUnchecked(0)
      var i = 1

      while i < dimension do
        sum =
          mosquito.internal.plus[element, element, element]
            ( sum, elements.readUnchecked(dimension*i + i) )

        i += 1

      sum


    def minor(row: Int, column: Int)
      ( using multiplication: element is Multiplicable by element to element,
              addition:       element is Addable by element to element,
              subtraction:    element is Subtractable by element to element )
    :   element =

      val dimension = matrix.rows
      val fullMask: Long = (1L << dimension) - 1L
      val rowMask = fullMask & ~(1L << row)
      val columnMask = fullMask & ~(1L << column)
      laplaceExpansion(matrix.elements, dimension, rowMask, columnMask, dimension - 1)


    def cofactor(row: Int, column: Int)
      ( using multiplication: element is Multiplicable by element to element,
              addition:       element is Addable by element to element,
              subtraction:    element is Subtractable by element to element,
              zeroic:         element is Zeroic )
    :   element =

      val minorValue = matrix.minor(row, column)
      if (row + column) % 2 == 0 then minorValue else zeroic.zero - minorValue


    def solve(rhs: Vector[element, n])
      ( using zeroic:         element is Zeroic,
              subtraction:    element is Subtractable by element to element,
              multiplication: element is Multiplicable by element to element,
              divisible:      element is Divisible by element to element,
              classTag:       ClassTag[element] )
    :   Optional[Vector[element, n]] =

      val size = matrix.rows
      val zero = zeroic.zero
      val a: scala.Array[element]^ = Array.unsafeJvm(matrix.elements).clone()
      val b: scala.Array[element]^ = new scala.Array[element](size)
      var copyIndex = 0

      while copyIndex < size do
        b(copyIndex) = rhs.data.readUnchecked(copyIndex).asInstanceOf[element]
        copyIndex += 1

      var col = 0
      var singular = false

      while col < size && !singular do
        var pivotRow = -1
        var search = col

        while search < size && pivotRow < 0 do
          if a(size*search + col) != zero then pivotRow = search
          search += 1

        if pivotRow < 0 then singular = true
        else
          if pivotRow != col then
            var swap = col

            while swap < size do
              val tmp = a(size*col + swap)
              a(size*col + swap) = a(size*pivotRow + swap)
              a(size*pivotRow + swap) = tmp
              swap += 1

            val rhsTmp = b(col)
            b(col) = b(pivotRow)
            b(pivotRow) = rhsTmp

          val pivotValue = a(size*col + col)
          var rowIdx = col + 1

          while rowIdx < size do
            val factor = a(size*rowIdx + col)/pivotValue
            var elim = col

            while elim < size do
              a(size*rowIdx + elim) = a(size*rowIdx + elim) - factor*a(size*col + elim)
              elim += 1

            b(rowIdx) = b(rowIdx) - factor*b(col)
            rowIdx += 1

        col += 1

      if singular then Unset
      else
        val x: scala.Array[element]^ = new scala.Array[element](size)
        var i = size - 1

        while i >= 0 do
          var sum: element = b(i)
          var j = i + 1

          while j < size do
            sum = sum - a(size*i + j)*x(j)
            j += 1

          x(i) = sum/a(size*i + i)
          i -= 1

        val vectorData = Array.build[element](size): array =>
          var k = 0

          while k < size do
            array(k) = x(k)
            k += 1

        new Vector[element, n](vectorData)


    def adjugate
      ( using multiplication: element is Multiplicable by element to element,
              addition:       element is Addable by element to element,
              subtraction:    element is Subtractable by element to element,
              zeroic:         element is Zeroic,
              unital:         element is Unital,
              classTag:       ClassTag[element] )
    :   Matrix[element, n, n] =

      val dimension = matrix.rows
      val elements = matrix.elements

      if dimension == 1 then new Matrix[element, n, n](1, 1, Array(unital.one))
      else
        val fullMask: Long = (1L << dimension) - 1L

        val resultElements = Array.build[element](dimension*dimension): array =>
          var outputRow = 0

          while outputRow < dimension do
            var outputColumn = 0

            while outputColumn < dimension do
              val rowMask = fullMask & ~(1L << outputColumn)
              val columnMask = fullMask & ~(1L << outputRow)

              val minorDeterminant =
                laplaceExpansion(elements, dimension, rowMask, columnMask, dimension - 1)

              val signedMinor =
                if (outputRow + outputColumn) % 2 == 0 then minorDeterminant
                else zeroic.zero - minorDeterminant

              array(dimension*outputRow + outputColumn) = signedMinor
              outputColumn += 1

            outputRow += 1

        new Matrix[element, n, n](dimension, dimension, resultElements)


    def inverse
      ( using multiplication: element is Multiplicable by element to element,
              addition:       element is Addable by element to element,
              subtraction:    element is Subtractable by element to element,
              divisible:      element is Divisible by element to element,
              zeroic:         element is Zeroic,
              classTag:       ClassTag[element] )
    :   Optional[Matrix[element, n, n]] =

      val dimension = matrix.rows
      val elements = matrix.elements
      val fullMask: Long = (1L << dimension) - 1L
      val determinantValue = laplaceExpansion(elements, dimension, fullMask, fullMask, dimension)

      if determinantValue == zeroic.zero then Unset
      else if dimension == 1 then
        val one: element = elements.readUnchecked(0)/elements.readUnchecked(0)
        new Matrix[element, n, n](1, 1, Array(one/elements.readUnchecked(0)))
      else
        val resultElements = Array.build[element](dimension*dimension): array =>
          var outputRow = 0

          while outputRow < dimension do
            var outputColumn = 0

            while outputColumn < dimension do
              val rowMask = fullMask & ~(1L << outputColumn)
              val columnMask = fullMask & ~(1L << outputRow)

              val minorDeterminant =
                laplaceExpansion(elements, dimension, rowMask, columnMask, dimension - 1)

              val signedMinor =
                if (outputRow + outputColumn) % 2 == 0 then minorDeterminant
                else zeroic.zero - minorDeterminant

              array(dimension*outputRow + outputColumn) = signedMinor/determinantValue
              outputColumn += 1

            outputRow += 1

        new Matrix[element, n, n](dimension, dimension, resultElements)


  extension [n <: Int](matrix: Matrix[Double, n, n])
    def eigensystem(using ValueOf[n])
    :   Optional[(Vector[Double, n], Matrix[Double, n, n])] =

      val dimension = matrix.rows
      val tolerance = 1.0e-12
      val maxIterations = 100*dimension*dimension

      var symmetric = true
      var checkRow = 0

      while checkRow < dimension && symmetric do
        var checkCol = checkRow + 1

        while checkCol < dimension && symmetric do
          if math.abs(matrix(checkRow, checkCol) - matrix(checkCol, checkRow)) > tolerance
          then symmetric = false

          checkCol += 1

        checkRow += 1

      if !symmetric then Unset
      else
        val mat: scala.Array[Double]^ = Array.unsafeJvm(matrix.elements).clone()
        val vec: scala.Array[Double]^ = new scala.Array[Double](dimension*dimension)
        var diagIndex = 0

        while diagIndex < dimension do
          vec(dimension*diagIndex + diagIndex) = 1.0
          diagIndex += 1

        var iteration = 0
        var converged = false

        while !converged && iteration < maxIterations do
          var maxAbs = 0.0
          var p = 0
          var q = 0
          var i = 0

          while i < dimension do
            var j = i + 1

            while j < dimension do
              val absValue = math.abs(mat(dimension*i + j))

              if absValue > maxAbs then
                maxAbs = absValue
                p = i
                q = j

              j += 1

            i += 1

          if maxAbs < tolerance then converged = true
          else
            val mpp = mat(dimension*p + p)
            val mqq = mat(dimension*q + q)
            val mpq = mat(dimension*p + q)

            val theta = (mqq - mpp)/(2.0*mpq)

            val tan =
              if theta >= 0.0 then 1.0/(theta + math.sqrt(theta*theta + 1.0))
              else 1.0/(theta - math.sqrt(theta*theta + 1.0))

            val cos = 1.0/math.sqrt(1.0 + tan*tan)
            val sin = tan*cos

            val newMpp = cos*cos*mpp - 2.0*cos*sin*mpq + sin*sin*mqq
            val newMqq = sin*sin*mpp + 2.0*cos*sin*mpq + cos*cos*mqq

            mat(dimension*p + p) = newMpp
            mat(dimension*q + q) = newMqq
            mat(dimension*p + q) = 0.0
            mat(dimension*q + p) = 0.0

            var rotateIndex = 0

            while rotateIndex < dimension do
              if rotateIndex != p && rotateIndex != q then
                val mip = mat(dimension*rotateIndex + p)
                val miq = mat(dimension*rotateIndex + q)
                val updatedMip = cos*mip - sin*miq
                val updatedMiq = sin*mip + cos*miq
                mat(dimension*rotateIndex + p) = updatedMip
                mat(dimension*rotateIndex + q) = updatedMiq
                mat(dimension*p + rotateIndex) = updatedMip
                mat(dimension*q + rotateIndex) = updatedMiq

              rotateIndex += 1

            var vecIndex = 0

            while vecIndex < dimension do
              val vkp = vec(dimension*vecIndex + p)
              val vkq = vec(dimension*vecIndex + q)
              vec(dimension*vecIndex + p) = cos*vkp - sin*vkq
              vec(dimension*vecIndex + q) = sin*vkp + cos*vkq
              vecIndex += 1

          iteration += 1

        if !converged then Unset
        else
          val eigvalArr = Array.build[Double](dimension): array =>
            var i = 0

            while i < dimension do
              array(i) = mat(dimension*i + i)
              i += 1

          val eigvecArr = Array.build[Double](dimension*dimension): array =>
            var i = 0

            while i < dimension*dimension do
              array(i) = vec(i)
              i += 1

          val eigvals = new Vector[Double, n](eigvalArr)
          val eigvecs = new Matrix[Double, n, n](dimension, dimension, eigvecArr)
          (eigvals, eigvecs)


    def eigenvalues(using ValueOf[n]): Optional[Vector[Double, n]] =
      matrix.eigensystem.let(_(0))

    def eigenvectors(using ValueOf[n]): Optional[Matrix[Double, n, n]] =
      matrix.eigensystem.let(_(1))

class Matrix[element, rows <: Int, columns <: Int]
  ( val rows: Int, val columns: Int, val elements: Array[element]^{} ):

  // Inline, so that a read from a `Matrix[Double, m, n]` is a `daload`, not a boxing generic
  // array access: `elements`' element type is only concrete at the call site.
  inline def apply(row: Int, column: Int): element = elements.readUnchecked(columns*row + column)

  // A row or column is a vector over the same element array class as the matrix, which the
  // matrix's own storage supplies: no `ClassTag` is asked of the caller. Where one is in
  // scope anyway (the element is concrete at the call site), the inline `row` and `column`
  // take it and copy with typed array access instead of this reflective, element-boxing walk.
  private[mosquito] def slice(from: Int, step: Int, count: Int): Array[element]^{} =
    val source = Array.unsafeJvm(elements)

    val target: scala.Array[element]^ =
      java.lang.reflect.Array.newInstance(runtimeClass(source).getComponentType.nn, count)
      . asInstanceOf[scala.Array[element]^]

    var i = 0

    while i < count do
      target(i) = source(from + step*i)
      i += 1

    Array.unsafeFrozen(target)

  inline def row(index: Int): Vector[element, columns] =
    new Vector[element, columns](strip(columns*index, 1, columns))

  inline def column(index: Int): Vector[element, rows] =
    new Vector[element, rows](strip(index, columns, rows))

  // The backticks keep `element` the class's parameter rather than a fresh pattern variable.
  private inline def strip(from: Int, step: Int, count: Int): Array[element]^{} = summonFrom:
    case classTag: ClassTag[`element`] =>
      val source = elements

      Array.build[element](count): array =>
        var i = 0

        while i < count do
          array(i) = source.readUnchecked(from + step*i)
          i += 1

    case _ =>
      slice(from, step, count)

  inline def transpose(using ClassTag[element]): Matrix[element, columns, rows] =
    val arr = Array.build[element](rows*columns): array =>
      var row = 0

      while row < rows do
        var col = 0

        while col < columns do
          array(rows*col + row) = elements.readUnchecked(columns*row + col)
          col += 1

        row += 1

    new Matrix[element, columns, rows](columns, rows, arr)


  inline def submatrix(droppedRow: Int, droppedColumn: Int)(using ClassTag[element])
  :   Matrix[element, rows - 1, columns - 1] =

    val newRows = rows - 1
    val newCols = columns - 1

    val arr = Array.build[element](newRows*newCols): array =>
      var r = 0

      while r < newRows do
        var c = 0

        while c < newCols do
          val origRow = if r < droppedRow then r else r + 1
          val origCol = if c < droppedColumn then c else c + 1
          array(newCols*r + c) = elements.readUnchecked(columns*origRow + origCol)
          c += 1

        r += 1

    new Matrix[element, rows - 1, columns - 1](newRows, newCols, arr)


  // Inline, with the element arithmetic resolved at the call site (`times` and `plus`), as
  // `Vector`'s `norm` is: a `Matrix[Double, m, n]` sums its squares without boxing.
  inline def frobeniusNorm
    ( using multiplicable: element is Multiplicable by element,
            addable:       multiplicable.Result is Addable by multiplicable.Result
                           to multiplicable.Result,
            rootable:      multiplicable.Result is Rootable[2] to element )
  :   element =

    val length = elements.length

    var sum: multiplicable.Result =
      mosquito.internal.times[element, element, multiplicable.Result]
        ( elements.readUnchecked(0), elements.readUnchecked(0) )

    var i = 1

    while i < length do
      val x = elements.readUnchecked(i)

      sum =
        mosquito.internal.plus[multiplicable.Result, multiplicable.Result, multiplicable.Result]
          ( sum, mosquito.internal.times[element, element, multiplicable.Result](x, x) )

      i += 1

    sum.sqrt


  def rank
    ( using zeroic:         element is Zeroic,
            subtraction:    element is Subtractable by element to element,
            multiplication: element is Multiplicable by element to element,
            divisible:      element is Divisible by element to element )
  :   Int =

    val r = rows
    val c = columns
    val zero = zeroic.zero
    val a: scala.Array[element]^ = Array.unsafeJvm(elements).clone()

    var rankCount = 0
    var col = 0

    while col < c && rankCount < r do
      var pivotRow = -1
      var i = rankCount

      while i < r && pivotRow < 0 do
        if a(c*i + col) != zero then pivotRow = i
        i += 1

      if pivotRow >= 0 then
        if pivotRow != rankCount then
          var k = 0

          while k < c do
            val tmp = a(c*rankCount + k)
            a(c*rankCount + k) = a(c*pivotRow + k)
            a(c*pivotRow + k) = tmp
            k += 1

        val pivotValue = a(c*rankCount + col)
        var rowIdx = rankCount + 1

        while rowIdx < r do
          val factor = a(c*rowIdx + col)/pivotValue
          var k = col

          while k < c do
            a(c*rowIdx + k) = a(c*rowIdx + k) - factor*a(c*rankCount + k)
            k += 1

          rowIdx += 1

        rankCount += 1

      col += 1

    rankCount

  override def equals(right: Any): Boolean = right.asMatchable match
    // The cast fixes the wildcard element type only: `sameElements` compares via `equals`,
    // which is safe across element types.
    case matrix: Matrix[?, ?, ?] =>
      elements.stdlib.sameElements(matrix.elements.asInstanceOf[Array[element]^{}].stdlib)

    case _                       => false

  override def hashCode: Int =
    // Inlined `MurmurHash3.arrayHash`: `arrayHash` demands a pure `Array`, which the
    // capture-checked frozen form cannot supply without an unsafe cast.
    var hash = scala.util.hashing.MurmurHash3.arraySeed

    elements.extent.each: index =>
      hash = scala.util.hashing.MurmurHash3.mix(hash, elements(index).##)

    scala.util.hashing.MurmurHash3.finalizeHash(hash, elements.length)

  // `elements.inspect` derives an `Inspectable` for `Array[element]^{}` element-wise; under capture
  // checking in the Scala.js pipeline the derivation leaks the element's capture into the
  // generated `text` override, so `toString` (debug output only) builds the string from the
  // elements' own `toString`.
  override def toString(): String =
    val builder = TextBuilder().append(t"[")
    var index = 0

    while index < elements.length do
      if index > 0 then builder.append(t", ")
      builder.append(String.valueOf(elements.readUnchecked(index)).nn.tt)
      index += 1

    builder.append(t"]")().s
