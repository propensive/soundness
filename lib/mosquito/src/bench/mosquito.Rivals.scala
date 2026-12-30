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

import org.apache.commons.math3.linear.{Array2DRowRealMatrix, ArrayRealVector, EigenDecomposition,
    LUDecomposition, SingularValueDecomposition}

import org.ejml.data.DMatrixRMaj
import org.ejml.dense.row.{CommonOps_DDRM, MatrixFeatures_DDRM, NormOps_DDRM}
import org.ejml.dense.row.factory.DecompositionFactory_DDRM
import org.ejml.dense.row.mult.VectorVectorMult_DDRM
import org.joml.{Matrix3d, Matrix4d, Vector3d, Vector4d}

// The rival implementations of each operation which `Benchmarks` measures, written as their
// own users would write them. Every arm gives a `Double` which stands for its result (the
// last element of a vector or a matrix), so that `Benchmarks.run()` can check that the arms
// agree before anything is timed.
//
// This file is the rivals' world: the standard library's arrays and Java's objects. Nothing of
// Soundness is used here except the package clause. Every arm allocates its result, as
// Mosquito's immutable values must, so EJML is given no matrix to write into.
object Rivals:
  // The data, which is the same for every arm: values between a half and one and a half, and
  // matrices which have their size added along the diagonal, so that none is nearly singular.
  def value(index: Int, seed: Int): Double = ((index*31 + seed*17)%97)/97.0 + 0.5

  def entry(size: Int, row: Int, column: Int, seed: Int): Double =
    value(size*row + column, seed) + (if row == column then size.toDouble else 0.0)

  def symmetric(size: Int, row: Int, column: Int, seed: Int): Double =
    entry(size, math.min(row, column), math.max(row, column), seed)

  // A matrix whose third row is its first again, and so has a rank one below its size. The row
  // is a copy, and not a sum of others, because Mosquito finds a rank by elimination which
  // takes anything but an exact zero for a pivot: it counts a row which is a sum of two others
  // as independent of them, for what rounding leaves of it.
  def deficient(size: Int, row: Int, column: Int, seed: Int): Double =
    entry(size, if row == 2 then 0 else row, column, seed)

  def vector(size: Int, seed: Int): Array[Double] = Array.tabulate(size)(value(_, seed))

  def matrix(size: Int, seed: Int): Array[Double] =
    Array.tabulate(size*size)(index => entry(size, index/size, index%size, seed))

  def symmetricMatrix(size: Int, seed: Int): Array[Double] =
    Array.tabulate(size*size)(index => symmetric(size, index/size, index%size, seed))

  def deficientMatrix(size: Int, seed: Int): Array[Double] =
    Array.tabulate(size*size)(index => deficient(size, index/size, index%size, seed))

  object Ejml:
    def wrap(size: Int, flat: Array[Double]): DMatrixRMaj = DMatrixRMaj.wrap(size, size, flat).nn
    def column(flat: Array[Double]): DMatrixRMaj = DMatrixRMaj.wrap(flat.length, 1, flat).nn
    private def last(matrix: DMatrixRMaj): Double = matrix.data.nn(matrix.getNumElements - 1)

    def add(left: DMatrixRMaj, right: DMatrixRMaj): Double =
      last(CommonOps_DDRM.add(left, right, null).nn)

    def scale(left: DMatrixRMaj, right: Double): Double =
      val result = DMatrixRMaj(left.getNumRows, left.getNumCols)
      CommonOps_DDRM.scale(right, left, result)
      last(result)

    def dot(left: DMatrixRMaj, right: DMatrixRMaj): Double =
      VectorVectorMult_DDRM.innerProd(left, right)

    def norm(left: DMatrixRMaj): Double = NormOps_DDRM.normF(left)

    def unitary(left: DMatrixRMaj): Double =
      last(CommonOps_DDRM.divide(left, NormOps_DDRM.normF(left), null).nn)

    def transpose(left: DMatrixRMaj): Double =
      val result = CommonOps_DDRM.transpose(left, null).nn
      result.get(result.getNumRows - 1, 0)

    def multiply(left: DMatrixRMaj, right: DMatrixRMaj): Double =
      last(CommonOps_DDRM.mult(left, right, null).nn)

    def solve(matrix: DMatrixRMaj, rhs: DMatrixRMaj): Double =
      val result = DMatrixRMaj(rhs.getNumRows, 1)
      if !CommonOps_DDRM.solve(matrix, rhs, result) then throw IllegalStateException("singular")
      last(result)

    def determinant(matrix: DMatrixRMaj): Double = CommonOps_DDRM.det(matrix)

    def inverse(matrix: DMatrixRMaj): Double =
      val result = DMatrixRMaj(matrix.getNumRows, matrix.getNumCols)
      if !CommonOps_DDRM.invert(matrix, result) then throw IllegalStateException("singular")
      last(result)

    // With a threshold: EJML's own is a hundred times the least difference between doubles
    // near one, whatever the size of the matrix, and a singular value which should be zero
    // is above it once the matrix is a few hundred across.
    def rank(matrix: DMatrixRMaj): Double = MatrixFeatures_DDRM.rank(matrix, 1.0e-9).toDouble

    // The greatest eigenvalue of a symmetric matrix; the decomposition may overwrite what it
    // is given, so it is given a copy.
    def eigenvalue(matrix: DMatrixRMaj): Double =
      val size = matrix.getNumRows
      val decomposition = DecompositionFactory_DDRM.eig(size, true, true).nn

      if !decomposition.decompose(matrix.copy()) then throw IllegalStateException("no eigenvalues")
      var greatest = Double.NegativeInfinity
      var index = 0

      while index < size do
        greatest = math.max(greatest, decomposition.getEigenvalue(index).nn.getReal)
        index += 1

      greatest

  object Commons:
    def vector(flat: Array[Double]): ArrayRealVector = ArrayRealVector(flat)

    def matrix(size: Int, flat: Array[Double]): Array2DRowRealMatrix =
      val result = Array2DRowRealMatrix(size, size)
      var index = 0

      while index < size*size do
        result.setEntry(index/size, index%size, flat(index))
        index += 1

      result

    def add(left: ArrayRealVector, right: ArrayRealVector): Double =
      left.add(right).nn.getEntry(left.getDimension - 1)

    def scale(left: ArrayRealVector, right: Double): Double =
      left.mapMultiply(right).nn.getEntry(left.getDimension - 1)

    def dot(left: ArrayRealVector, right: ArrayRealVector): Double = left.dotProduct(right)
    def norm(left: ArrayRealVector): Double = left.getNorm

    def unitary(left: ArrayRealVector): Double =
      left.unitVector().nn.getEntry(left.getDimension - 1)

    def add(left: Array2DRowRealMatrix, right: Array2DRowRealMatrix): Double =
      val size = left.getRowDimension
      left.add(right).nn.getEntry(size - 1, size - 1)

    def scale(left: Array2DRowRealMatrix, right: Double): Double =
      val size = left.getRowDimension
      left.scalarMultiply(right).nn.getEntry(size - 1, size - 1)

    def transpose(left: Array2DRowRealMatrix): Double =
      left.transpose().nn.getEntry(left.getRowDimension - 1, 0)

    def multiply(left: Array2DRowRealMatrix, right: Array2DRowRealMatrix): Double =
      val size = left.getRowDimension
      left.multiply(right).nn.getEntry(size - 1, size - 1)

    def apply(left: Array2DRowRealMatrix, right: ArrayRealVector): Double =
      left.operate(right).nn.getEntry(left.getRowDimension - 1)

    def solve(matrix: Array2DRowRealMatrix, rhs: ArrayRealVector): Double =
      LUDecomposition(matrix).getSolver.nn.solve(rhs).nn.getEntry(rhs.getDimension - 1)

    def determinant(matrix: Array2DRowRealMatrix): Double = LUDecomposition(matrix).getDeterminant

    def inverse(matrix: Array2DRowRealMatrix): Double =
      val size = matrix.getRowDimension
      LUDecomposition(matrix).getSolver.nn.getInverse.nn.getEntry(size - 1, size - 1)

    def rank(matrix: Array2DRowRealMatrix): Double =
      SingularValueDecomposition(matrix).getRank.toDouble

    def eigenvalue(matrix: Array2DRowRealMatrix): Double =
      val values = EigenDecomposition(matrix).getRealEigenvalues.nn
      var greatest = Double.NegativeInfinity
      var index = 0

      while index < values.length do
        greatest = math.max(greatest, values(index))
        index += 1

      greatest

  // JOML's matrices are of three or four dimensions, and are held column by column.
  object Joml:
    def vector3(flat: Array[Double]): Vector3d = Vector3d(flat(0), flat(1), flat(2))
    def vector4(flat: Array[Double]): Vector4d = Vector4d(flat(0), flat(1), flat(2), flat(3))

    def matrix3(flat: Array[Double]): Matrix3d =
      Matrix3d().set(Array.tabulate(9)(index => flat(3*(index%3) + index/3))).nn

    def matrix4(flat: Array[Double]): Matrix4d =
      Matrix4d().set(Array.tabulate(16)(index => flat(4*(index%4) + index/4))).nn

    def add(left: Vector3d, right: Vector3d): Double = left.add(right, Vector3d()).nn.z
    def scale(left: Vector3d, right: Double): Double = left.mul(right, Vector3d()).nn.z
    def dot(left: Vector3d, right: Vector3d): Double = left.dot(right)
    def norm(left: Vector3d): Double = left.length()
    def unitary(left: Vector3d): Double = left.normalize(Vector3d()).nn.z
    def cross(left: Vector3d, right: Vector3d): Double = left.cross(right, Vector3d()).nn.z
    def add(left: Matrix4d, right: Matrix4d): Double = left.add(right, Matrix4d()).nn.m33
    def transpose(left: Matrix4d): Double = left.transpose(Matrix4d()).nn.m03
    def multiply(left: Matrix4d, right: Matrix4d): Double = left.mul(right, Matrix4d()).nn.m33
    def apply(left: Matrix4d, right: Vector4d): Double = left.transform(right, Vector4d()).nn.w
    def determinant(matrix: Matrix3d): Double = matrix.determinant()
    def determinant(matrix: Matrix4d): Double = matrix.determinant()
    def inverse(matrix: Matrix3d): Double = matrix.invert(Matrix3d()).nn.m22
    def inverse(matrix: Matrix4d): Double = matrix.invert(Matrix4d()).nn.m33
