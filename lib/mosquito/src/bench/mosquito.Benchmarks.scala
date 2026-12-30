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

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import hellenism.*, classloaders.threadContextClassloader
import hypotenuse.*
import prepositional.*
import probably.*
import probably.Baseline.Compare.Min
import proscenium.*
import quantitative.*
import sedentary.*
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// Whether Mosquito's vectors and matrices cost what the arithmetic costs. Each row runs one
// operation on the same numbers as Mosquito has it; as the plain loop over arrays of doubles
// which anyone would write, which is the least it can cost; and as the Java libraries have
// it: EJML and Commons Math at every size, and JOML, whose types are of a fixed size, at
// three and four dimensions.
//
// Every arm allocates its result and gives one number of it, which `run` checks is the same
// for all of them before anything is timed. A size is written out for each row, since a
// Mosquito value has its size in its type.
enum Contender:
  case Mosquito, Tuned, Plain, Ejml, Commons, Joml, Units

object Benchmarks extends Suite("mosquito-bench", m"Mosquito benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  // The vectors: two of each size, from the same numbers for every arm.
  val u3: Vector[Double, 3] = new Vector(Array.tabulate(3)(Rivals.value(_, 1)))
  val v3: Vector[Double, 3] = new Vector(Array.tabulate(3)(Rivals.value(_, 2)))
  val plainU3: Array[Double]^{} = Array.tabulate(3)(Rivals.value(_, 1))
  val plainV3: Array[Double]^{} = Array.tabulate(3)(Rivals.value(_, 2))
  val ejmlU3: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(3, 1))
  val ejmlV3: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(3, 2))
  val commonsU3: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(3, 1))

  val commonsV3: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(3, 2))

  val u4: Vector[Double, 4] = new Vector(Array.tabulate(4)(Rivals.value(_, 1)))
  val v4: Vector[Double, 4] = new Vector(Array.tabulate(4)(Rivals.value(_, 2)))
  val plainU4: Array[Double]^{} = Array.tabulate(4)(Rivals.value(_, 1))
  val plainV4: Array[Double]^{} = Array.tabulate(4)(Rivals.value(_, 2))
  val ejmlU4: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(4, 1))
  val ejmlV4: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(4, 2))
  val commonsU4: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(4, 1))

  val commonsV4: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(4, 2))

  val u32: Vector[Double, 32] = new Vector(Array.tabulate(32)(Rivals.value(_, 1)))
  val v32: Vector[Double, 32] = new Vector(Array.tabulate(32)(Rivals.value(_, 2)))
  val plainU32: Array[Double]^{} = Array.tabulate(32)(Rivals.value(_, 1))
  val plainV32: Array[Double]^{} = Array.tabulate(32)(Rivals.value(_, 2))
  val ejmlU32: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(32, 1))
  val ejmlV32: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(32, 2))
  val commonsU32: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(32, 1))

  val commonsV32: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(32, 2))

  val u64: Vector[Double, 64] = new Vector(Array.tabulate(64)(Rivals.value(_, 1)))
  val v64: Vector[Double, 64] = new Vector(Array.tabulate(64)(Rivals.value(_, 2)))
  val plainU64: Array[Double]^{} = Array.tabulate(64)(Rivals.value(_, 1))
  val plainV64: Array[Double]^{} = Array.tabulate(64)(Rivals.value(_, 2))
  val ejmlU64: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(64, 1))
  val ejmlV64: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(64, 2))
  val commonsU64: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(64, 1))

  val commonsV64: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(64, 2))

  val u256: Vector[Double, 256] = new Vector(Array.tabulate(256)(Rivals.value(_, 1)))
  val v256: Vector[Double, 256] = new Vector(Array.tabulate(256)(Rivals.value(_, 2)))
  val plainU256: Array[Double]^{} = Array.tabulate(256)(Rivals.value(_, 1))
  val plainV256: Array[Double]^{} = Array.tabulate(256)(Rivals.value(_, 2))
  val ejmlU256: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(256, 1))
  val ejmlV256: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(256, 2))
  val commonsU256: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(256, 1))

  val commonsV256: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(256, 2))

  val u512: Vector[Double, 512] = new Vector(Array.tabulate(512)(Rivals.value(_, 1)))
  val v512: Vector[Double, 512] = new Vector(Array.tabulate(512)(Rivals.value(_, 2)))
  val plainU512: Array[Double]^{} = Array.tabulate(512)(Rivals.value(_, 1))
  val plainV512: Array[Double]^{} = Array.tabulate(512)(Rivals.value(_, 2))
  val ejmlU512: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(512, 1))
  val ejmlV512: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(512, 2))
  val commonsU512: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(512, 1))

  val commonsV512: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(512, 2))

  val u1000: Vector[Double, 1000] = new Vector(Array.tabulate(1000)(Rivals.value(_, 1)))
  val v1000: Vector[Double, 1000] = new Vector(Array.tabulate(1000)(Rivals.value(_, 2)))
  val plainU1000: Array[Double]^{} = Array.tabulate(1000)(Rivals.value(_, 1))
  val plainV1000: Array[Double]^{} = Array.tabulate(1000)(Rivals.value(_, 2))
  val ejmlU1000: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(1000, 1))
  val ejmlV1000: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(1000, 2))
  val commonsU1000: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(1000, 1))

  val commonsV1000: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(1000, 2))

  val u1000000: Vector[Double, 1000000] = new Vector(Array.tabulate(1000000)(Rivals.value(_, 1)))
  val v1000000: Vector[Double, 1000000] = new Vector(Array.tabulate(1000000)(Rivals.value(_, 2)))
  val plainU1000000: Array[Double]^{} = Array.tabulate(1000000)(Rivals.value(_, 1))
  val plainV1000000: Array[Double]^{} = Array.tabulate(1000000)(Rivals.value(_, 2))
  val ejmlU1000000: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(1000000, 1))
  val ejmlV1000000: org.ejml.data.DMatrixRMaj = Rivals.Ejml.column(Rivals.vector(1000000, 2))
  val commonsU1000000: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(1000000, 1))

  val commonsV1000000: org.apache.commons.math3.linear.ArrayRealVector =
    Rivals.Commons.vector(Rivals.vector(1000000, 2))

  val jomlU3: org.joml.Vector3d = Rivals.Joml.vector3(Rivals.vector(3, 1))
  val jomlV3: org.joml.Vector3d = Rivals.Joml.vector3(Rivals.vector(3, 2))
  val jomlU4: org.joml.Vector4d = Rivals.Joml.vector4(Rivals.vector(4, 1))

  // The matrices: two of each size, with a heavy diagonal.
  val a3: Matrix[Double, 3, 3] =
    new Matrix(3, 3, Array.tabulate(9)(index => Rivals.entry(3, index/3, index%3, 3)))

  val plainA3: Array[Double]^{} =
    Array.tabulate(9)(index => Rivals.entry(3, index/3, index%3, 3))

  val ejmlA3: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(3, Rivals.matrix(3, 3))
  val commonsA3: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(3, Rivals.matrix(3, 3))

  val b3: Matrix[Double, 3, 3] =
    new Matrix(3, 3, Array.tabulate(9)(index => Rivals.entry(3, index/3, index%3, 4)))

  val plainB3: Array[Double]^{} =
    Array.tabulate(9)(index => Rivals.entry(3, index/3, index%3, 4))

  val ejmlB3: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(3, Rivals.matrix(3, 4))
  val commonsB3: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(3, Rivals.matrix(3, 4))

  val a4: Matrix[Double, 4, 4] =
    new Matrix(4, 4, Array.tabulate(16)(index => Rivals.entry(4, index/4, index%4, 3)))

  val plainA4: Array[Double]^{} =
    Array.tabulate(16)(index => Rivals.entry(4, index/4, index%4, 3))

  val ejmlA4: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(4, Rivals.matrix(4, 3))
  val commonsA4: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(4, Rivals.matrix(4, 3))

  val b4: Matrix[Double, 4, 4] =
    new Matrix(4, 4, Array.tabulate(16)(index => Rivals.entry(4, index/4, index%4, 4)))

  val plainB4: Array[Double]^{} =
    Array.tabulate(16)(index => Rivals.entry(4, index/4, index%4, 4))

  val ejmlB4: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(4, Rivals.matrix(4, 4))
  val commonsB4: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(4, Rivals.matrix(4, 4))

  val a8: Matrix[Double, 8, 8] =
    new Matrix(8, 8, Array.tabulate(64)(index => Rivals.entry(8, index/8, index%8, 3)))

  val plainA8: Array[Double]^{} =
    Array.tabulate(64)(index => Rivals.entry(8, index/8, index%8, 3))

  val ejmlA8: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(8, Rivals.matrix(8, 3))
  val commonsA8: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(8, Rivals.matrix(8, 3))

  val b8: Matrix[Double, 8, 8] =
    new Matrix(8, 8, Array.tabulate(64)(index => Rivals.entry(8, index/8, index%8, 4)))

  val plainB8: Array[Double]^{} =
    Array.tabulate(64)(index => Rivals.entry(8, index/8, index%8, 4))

  val ejmlB8: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(8, Rivals.matrix(8, 4))
  val commonsB8: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(8, Rivals.matrix(8, 4))

  val a10: Matrix[Double, 10, 10] =
    new Matrix(10, 10, Array.tabulate(100)(index => Rivals.entry(10, index/10, index%10, 3)))

  val plainA10: Array[Double]^{} =
    Array.tabulate(100)(index => Rivals.entry(10, index/10, index%10, 3))

  val ejmlA10: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(10, Rivals.matrix(10, 3))
  val commonsA10: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(10, Rivals.matrix(10, 3))

  val b10: Matrix[Double, 10, 10] =
    new Matrix(10, 10, Array.tabulate(100)(index => Rivals.entry(10, index/10, index%10, 4)))

  val plainB10: Array[Double]^{} =
    Array.tabulate(100)(index => Rivals.entry(10, index/10, index%10, 4))

  val ejmlB10: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(10, Rivals.matrix(10, 4))
  val commonsB10: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(10, Rivals.matrix(10, 4))

  val a32: Matrix[Double, 32, 32] =
    new Matrix(32, 32, Array.tabulate(1024)(index => Rivals.entry(32, index/32, index%32, 3)))

  val plainA32: Array[Double]^{} =
    Array.tabulate(1024)(index => Rivals.entry(32, index/32, index%32, 3))

  val ejmlA32: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(32, Rivals.matrix(32, 3))
  val commonsA32: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(32, Rivals.matrix(32, 3))

  val b32: Matrix[Double, 32, 32] =
    new Matrix(32, 32, Array.tabulate(1024)(index => Rivals.entry(32, index/32, index%32, 4)))

  val plainB32: Array[Double]^{} =
    Array.tabulate(1024)(index => Rivals.entry(32, index/32, index%32, 4))

  val ejmlB32: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(32, Rivals.matrix(32, 4))
  val commonsB32: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(32, Rivals.matrix(32, 4))

  val a64: Matrix[Double, 64, 64] =
    new Matrix(64, 64, Array.tabulate(4096)(index => Rivals.entry(64, index/64, index%64, 3)))

  val plainA64: Array[Double]^{} =
    Array.tabulate(4096)(index => Rivals.entry(64, index/64, index%64, 3))

  val ejmlA64: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(64, Rivals.matrix(64, 3))
  val commonsA64: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(64, Rivals.matrix(64, 3))

  val b64: Matrix[Double, 64, 64] =
    new Matrix(64, 64, Array.tabulate(4096)(index => Rivals.entry(64, index/64, index%64, 4)))

  val plainB64: Array[Double]^{} =
    Array.tabulate(4096)(index => Rivals.entry(64, index/64, index%64, 4))

  val ejmlB64: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(64, Rivals.matrix(64, 4))
  val commonsB64: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(64, Rivals.matrix(64, 4))

  val a256: Matrix[Double, 256, 256] =
    new Matrix(256, 256, Array.tabulate(65536)(index => Rivals.entry(256, index/256, index%256, 3)))

  val plainA256: Array[Double]^{} =
    Array.tabulate(65536)(index => Rivals.entry(256, index/256, index%256, 3))

  val ejmlA256: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(256, Rivals.matrix(256, 3))
  val commonsA256: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(256, Rivals.matrix(256, 3))

  val b256: Matrix[Double, 256, 256] =
    new Matrix(256, 256, Array.tabulate(65536)(index => Rivals.entry(256, index/256, index%256, 4)))

  val plainB256: Array[Double]^{} =
    Array.tabulate(65536)(index => Rivals.entry(256, index/256, index%256, 4))

  val ejmlB256: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(256, Rivals.matrix(256, 4))
  val commonsB256: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(256, Rivals.matrix(256, 4))

  val a512: Matrix[Double, 512, 512] =
    new Matrix
      ( 512, 512, Array.tabulate(262144)(index => Rivals.entry(512, index/512, index%512, 3)) )

  val plainA512: Array[Double]^{} =
    Array.tabulate(262144)(index => Rivals.entry(512, index/512, index%512, 3))

  val ejmlA512: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(512, Rivals.matrix(512, 3))
  val commonsA512: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(512, Rivals.matrix(512, 3))

  val b512: Matrix[Double, 512, 512] =
    new Matrix
      ( 512, 512, Array.tabulate(262144)(index => Rivals.entry(512, index/512, index%512, 4)) )

  val plainB512: Array[Double]^{} =
    Array.tabulate(262144)(index => Rivals.entry(512, index/512, index%512, 4))

  val ejmlB512: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(512, Rivals.matrix(512, 4))
  val commonsB512: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(512, Rivals.matrix(512, 4))

  val jomlA3: org.joml.Matrix3d = Rivals.Joml.matrix3(Rivals.matrix(3, 3))
  val jomlA4: org.joml.Matrix4d = Rivals.Joml.matrix4(Rivals.matrix(4, 3))
  val jomlB4: org.joml.Matrix4d = Rivals.Joml.matrix4(Rivals.matrix(4, 4))

  // Symmetric matrices, which have real eigenvalues.
  val s4: Matrix[Double, 4, 4] =
    new Matrix(4, 4, Array.tabulate(16)(index => Rivals.symmetric(4, index/4, index%4, 5)))

  val ejmlS4: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(4, Rivals.symmetricMatrix(4, 5))
  val commonsS4: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(4, Rivals.symmetricMatrix(4, 5))

  val s32: Matrix[Double, 32, 32] =
    new Matrix(32, 32, Array.tabulate(1024)(index => Rivals.symmetric(32, index/32, index%32, 5)))

  val ejmlS32: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(32, Rivals.symmetricMatrix(32, 5))
  val commonsS32: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(32, Rivals.symmetricMatrix(32, 5))

  // Matrices one of whose rows is the sum of two others.
  val d4: Matrix[Double, 4, 4] =
    new Matrix(4, 4, Array.tabulate(16)(index => Rivals.deficient(4, index/4, index%4, 6)))

  val ejmlD4: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(4, Rivals.deficientMatrix(4, 6))
  val commonsD4: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(4, Rivals.deficientMatrix(4, 6))

  val d32: Matrix[Double, 32, 32] =
    new Matrix(32, 32, Array.tabulate(1024)(index => Rivals.deficient(32, index/32, index%32, 6)))

  val ejmlD32: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(32, Rivals.deficientMatrix(32, 6))
  val commonsD32: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(32, Rivals.deficientMatrix(32, 6))

  val d256: Matrix[Double, 256, 256] =
    new Matrix
      ( 256, 256, Array.tabulate(65536)(index => Rivals.deficient(256, index/256, index%256, 6)) )

  val ejmlD256: org.ejml.data.DMatrixRMaj = Rivals.Ejml.wrap(256, Rivals.deficientMatrix(256, 6))
  val commonsD256: org.apache.commons.math3.linear.Array2DRowRealMatrix =
    Rivals.Commons.matrix(256, Rivals.deficientMatrix(256, 6))

  // The same numbers as lengths, which are doubles underneath, and as ints and floats.
  val p1000: Vector[Quantity[Metres[1]], 1000] =
    new Vector(Array.tabulate(1000)(index => Rivals.value(index, 1)*Metre))

  val q1000: Vector[Quantity[Metres[1]], 1000] =
    new Vector(Array.tabulate(1000)(index => Rivals.value(index, 2)*Metre))

  val i64: Matrix[Int, 64, 64] = new Matrix(64, 64, Array.tabulate(4096)(index => (index*31)%7))
  val j64: Matrix[Int, 64, 64] = new Matrix(64, 64, Array.tabulate(4096)(index => (index*17)%5))
  val plainI64: Array[Int]^{} = Array.tabulate(4096)(index => (index*31)%7)
  val plainJ64: Array[Int]^{} = Array.tabulate(4096)(index => (index*17)%5)

  val f64: Matrix[Float, 64, 64] =
    new Matrix(64, 64, Array.tabulate(4096)(index => Rivals.value(index, 7).toFloat))

  val g64: Matrix[Float, 64, 64] =
    new Matrix(64, 64, Array.tabulate(4096)(index => Rivals.value(index, 8).toFloat))

  val plainF64: Array[Float]^{} = Array.tabulate(4096)(Rivals.value(_, 7).toFloat)
  val plainG64: Array[Float]^{} = Array.tabulate(4096)(Rivals.value(_, 8).toFloat)

  def greatest[size <: Int](values: Vector[Double, size], count: Int): Double =
    var result = Double.NegativeInfinity
    var index = 0

    while index < count do
      result = math.max(result, values.element(index))
      index += 1

    result

  // Vectors.
  def addMosquito3(): Double = (u3 + v3).element(2)
  def addPlain3(): Double = Plain.add(plainU3, plainV3)
  def addEjml3(): Double = Rivals.Ejml.add(ejmlU3, ejmlV3)
  def addCommons3(): Double = Rivals.Commons.add(commonsU3, commonsV3)
  def addJoml3(): Double = Rivals.Joml.add(jomlU3, jomlV3)
  def addMosquito1000(): Double = (u1000 + v1000).element(999)
  def addPlain1000(): Double = Plain.add(plainU1000, plainV1000)
  def addEjml1000(): Double = Rivals.Ejml.add(ejmlU1000, ejmlV1000)
  def addCommons1000(): Double = Rivals.Commons.add(commonsU1000, commonsV1000)
  def addMosquito1000000(): Double = (u1000000 + v1000000).element(999999)
  def addPlain1000000(): Double = Plain.add(plainU1000000, plainV1000000)
  def addEjml1000000(): Double = Rivals.Ejml.add(ejmlU1000000, ejmlV1000000)
  def addCommons1000000(): Double = Rivals.Commons.add(commonsU1000000, commonsV1000000)

  def scaleMosquito3(): Double = (u3*1.5).element(2)
  def scalePlain3(): Double = Plain.scale(plainU3, 1.5)
  def scaleEjml3(): Double = Rivals.Ejml.scale(ejmlU3, 1.5)
  def scaleCommons3(): Double = Rivals.Commons.scale(commonsU3, 1.5)
  def scaleJoml3(): Double = Rivals.Joml.scale(jomlU3, 1.5)
  def scaleMosquito1000(): Double = (u1000*1.5).element(999)
  def scalePlain1000(): Double = Plain.scale(plainU1000, 1.5)
  def scaleEjml1000(): Double = Rivals.Ejml.scale(ejmlU1000, 1.5)
  def scaleCommons1000(): Double = Rivals.Commons.scale(commonsU1000, 1.5)
  def scaleMosquito1000000(): Double = (u1000000*1.5).element(999999)
  def scalePlain1000000(): Double = Plain.scale(plainU1000000, 1.5)
  def scaleEjml1000000(): Double = Rivals.Ejml.scale(ejmlU1000000, 1.5)
  def scaleCommons1000000(): Double = Rivals.Commons.scale(commonsU1000000, 1.5)

  // The same operations where `performanceTuning.simdLinearAlgebra` has been imported, with
  // the permit which its sums need.
  object Tuned:
    import mosquito.performanceTuning.simdLinearAlgebra
    import phalanx.simdPermits.permitReassociation

    def dot3(): Double = u3.dot(v3)
    def dot1000(): Double = u1000.dot(v1000)
    def dot1000000(): Double = u1000000.dot(v1000000)
    def norm3(): Double = u3.norm
    def norm1000(): Double = u1000.norm
    def norm1000000(): Double = u1000000.norm
    def apply4(): Double = (a4*u4).element(3)
    def apply64(): Double = (a64*u64).element(63)
    def apply512(): Double = (a512*u512).element(511)

  def dotMosquito3(): Double = u3.dot(v3)
  def dotPlain3(): Double = Plain.dot(plainU3, plainV3)
  def dotEjml3(): Double = Rivals.Ejml.dot(ejmlU3, ejmlV3)
  def dotCommons3(): Double = Rivals.Commons.dot(commonsU3, commonsV3)
  def dotJoml3(): Double = Rivals.Joml.dot(jomlU3, jomlV3)
  def dotMosquito1000(): Double = u1000.dot(v1000)
  def dotPlain1000(): Double = Plain.dot(plainU1000, plainV1000)
  def dotEjml1000(): Double = Rivals.Ejml.dot(ejmlU1000, ejmlV1000)
  def dotCommons1000(): Double = Rivals.Commons.dot(commonsU1000, commonsV1000)
  def dotMosquito1000000(): Double = u1000000.dot(v1000000)
  def dotPlain1000000(): Double = Plain.dot(plainU1000000, plainV1000000)
  def dotEjml1000000(): Double = Rivals.Ejml.dot(ejmlU1000000, ejmlV1000000)
  def dotCommons1000000(): Double = Rivals.Commons.dot(commonsU1000000, commonsV1000000)

  def normMosquito3(): Double = u3.norm
  def normPlain3(): Double = Plain.norm(plainU3)
  def normEjml3(): Double = Rivals.Ejml.norm(ejmlU3)
  def normCommons3(): Double = Rivals.Commons.norm(commonsU3)
  def normJoml3(): Double = Rivals.Joml.norm(jomlU3)
  def normMosquito1000(): Double = u1000.norm
  def normPlain1000(): Double = Plain.norm(plainU1000)
  def normEjml1000(): Double = Rivals.Ejml.norm(ejmlU1000)
  def normCommons1000(): Double = Rivals.Commons.norm(commonsU1000)
  def normMosquito1000000(): Double = u1000000.norm
  def normPlain1000000(): Double = Plain.norm(plainU1000000)
  def normEjml1000000(): Double = Rivals.Ejml.norm(ejmlU1000000)
  def normCommons1000000(): Double = Rivals.Commons.norm(commonsU1000000)

  def unitaryMosquito3(): Double = u3.unitary.element(2)
  def unitaryPlain3(): Double = Plain.unitary(plainU3)
  def unitaryEjml3(): Double = Rivals.Ejml.unitary(ejmlU3)
  def unitaryCommons3(): Double = Rivals.Commons.unitary(commonsU3)
  def unitaryJoml3(): Double = Rivals.Joml.unitary(jomlU3)
  def unitaryMosquito1000(): Double = u1000.unitary.element(999)
  def unitaryPlain1000(): Double = Plain.unitary(plainU1000)
  def unitaryEjml1000(): Double = Rivals.Ejml.unitary(ejmlU1000)
  def unitaryCommons1000(): Double = Rivals.Commons.unitary(commonsU1000)
  def unitaryMosquito1000000(): Double = u1000000.unitary.element(999999)
  def unitaryPlain1000000(): Double = Plain.unitary(plainU1000000)
  def unitaryEjml1000000(): Double = Rivals.Ejml.unitary(ejmlU1000000)
  def unitaryCommons1000000(): Double = Rivals.Commons.unitary(commonsU1000000)

  def crossMosquito3(): Double = u3.cross(v3).element(2)
  def crossPlain3(): Double = Plain.cross(plainU3, plainV3)
  def crossJoml3(): Double = Rivals.Joml.cross(jomlU3, jomlV3)

  // Matrices.
  def sumMosquito4(): Double = (a4 + b4)(3, 3)
  def sumPlain4(): Double = Plain.add(plainA4, plainB4)
  def sumEjml4(): Double = Rivals.Ejml.add(ejmlA4, ejmlB4)
  def sumCommons4(): Double = Rivals.Commons.add(commonsA4, commonsB4)
  def sumJoml4(): Double = Rivals.Joml.add(jomlA4, jomlB4)
  def sumMosquito64(): Double = (a64 + b64)(63, 63)
  def sumPlain64(): Double = Plain.add(plainA64, plainB64)
  def sumEjml64(): Double = Rivals.Ejml.add(ejmlA64, ejmlB64)
  def sumCommons64(): Double = Rivals.Commons.add(commonsA64, commonsB64)
  def sumMosquito512(): Double = (a512 + b512)(511, 511)
  def sumPlain512(): Double = Plain.add(plainA512, plainB512)
  def sumEjml512(): Double = Rivals.Ejml.add(ejmlA512, ejmlB512)
  def sumCommons512(): Double = Rivals.Commons.add(commonsA512, commonsB512)

  def multipleMosquito4(): Double = (a4*1.5)(3, 3)
  def multiplePlain4(): Double = Plain.scale(plainA4, 1.5)
  def multipleEjml4(): Double = Rivals.Ejml.scale(ejmlA4, 1.5)
  def multipleCommons4(): Double = Rivals.Commons.scale(commonsA4, 1.5)
  def multipleMosquito64(): Double = (a64*1.5)(63, 63)
  def multiplePlain64(): Double = Plain.scale(plainA64, 1.5)
  def multipleEjml64(): Double = Rivals.Ejml.scale(ejmlA64, 1.5)
  def multipleCommons64(): Double = Rivals.Commons.scale(commonsA64, 1.5)
  def multipleMosquito512(): Double = (a512*1.5)(511, 511)
  def multiplePlain512(): Double = Plain.scale(plainA512, 1.5)
  def multipleEjml512(): Double = Rivals.Ejml.scale(ejmlA512, 1.5)
  def multipleCommons512(): Double = Rivals.Commons.scale(commonsA512, 1.5)

  def transposeMosquito4(): Double = a4.transpose(3, 0)
  def transposePlain4(): Double = Plain.transpose(4, plainA4)
  def transposeEjml4(): Double = Rivals.Ejml.transpose(ejmlA4)
  def transposeCommons4(): Double = Rivals.Commons.transpose(commonsA4)
  def transposeJoml4(): Double = Rivals.Joml.transpose(jomlA4)
  def transposeMosquito64(): Double = a64.transpose(63, 0)
  def transposePlain64(): Double = Plain.transpose(64, plainA64)
  def transposeEjml64(): Double = Rivals.Ejml.transpose(ejmlA64)
  def transposeCommons64(): Double = Rivals.Commons.transpose(commonsA64)
  def transposeMosquito512(): Double = a512.transpose(511, 0)
  def transposePlain512(): Double = Plain.transpose(512, plainA512)
  def transposeEjml512(): Double = Rivals.Ejml.transpose(ejmlA512)
  def transposeCommons512(): Double = Rivals.Commons.transpose(commonsA512)

  def productMosquito4(): Double = (a4*b4)(3, 3)
  def productPlain4(): Double = Plain.multiply(4, plainA4, plainB4)
  def productEjml4(): Double = Rivals.Ejml.multiply(ejmlA4, ejmlB4)
  def productCommons4(): Double = Rivals.Commons.multiply(commonsA4, commonsB4)
  def productJoml4(): Double = Rivals.Joml.multiply(jomlA4, jomlB4)
  def productMosquito64(): Double = (a64*b64)(63, 63)
  def productPlain64(): Double = Plain.multiply(64, plainA64, plainB64)
  def productEjml64(): Double = Rivals.Ejml.multiply(ejmlA64, ejmlB64)
  def productCommons64(): Double = Rivals.Commons.multiply(commonsA64, commonsB64)
  def productMosquito512(): Double = (a512*b512)(511, 511)
  def productPlain512(): Double = Plain.multiply(512, plainA512, plainB512)
  def productEjml512(): Double = Rivals.Ejml.multiply(ejmlA512, ejmlB512)
  def productCommons512(): Double = Rivals.Commons.multiply(commonsA512, commonsB512)

  def applyMosquito4(): Double = (a4*u4).element(3)
  def applyPlain4(): Double = Plain.apply(4, plainA4, plainU4)
  def applyEjml4(): Double = Rivals.Ejml.multiply(ejmlA4, ejmlU4)
  def applyCommons4(): Double = Rivals.Commons.apply(commonsA4, commonsU4)
  def applyJoml4(): Double = Rivals.Joml.apply(jomlA4, jomlU4)
  def applyMosquito64(): Double = (a64*u64).element(63)
  def applyPlain64(): Double = Plain.apply(64, plainA64, plainU64)
  def applyEjml64(): Double = Rivals.Ejml.multiply(ejmlA64, ejmlU64)
  def applyCommons64(): Double = Rivals.Commons.apply(commonsA64, commonsU64)
  def applyMosquito512(): Double = (a512*u512).element(511)
  def applyPlain512(): Double = Plain.apply(512, plainA512, plainU512)
  def applyEjml512(): Double = Rivals.Ejml.multiply(ejmlA512, ejmlU512)
  def applyCommons512(): Double = Rivals.Commons.apply(commonsA512, commonsU512)

  // Elimination.
  def solveMosquito4(): Double = a4.solve(u4).lay(Double.NaN)(_.element(3))
  def solvePlain4(): Double = Plain.solve(4, plainA4, plainU4)
  def solveEjml4(): Double = Rivals.Ejml.solve(ejmlA4, ejmlU4)
  def solveCommons4(): Double = Rivals.Commons.solve(commonsA4, commonsU4)
  def solveMosquito32(): Double = a32.solve(u32).lay(Double.NaN)(_.element(31))
  def solvePlain32(): Double = Plain.solve(32, plainA32, plainU32)
  def solveEjml32(): Double = Rivals.Ejml.solve(ejmlA32, ejmlU32)
  def solveCommons32(): Double = Rivals.Commons.solve(commonsA32, commonsU32)
  def solveMosquito256(): Double = a256.solve(u256).lay(Double.NaN)(_.element(255))
  def solvePlain256(): Double = Plain.solve(256, plainA256, plainU256)
  def solveEjml256(): Double = Rivals.Ejml.solve(ejmlA256, ejmlU256)
  def solveCommons256(): Double = Rivals.Commons.solve(commonsA256, commonsU256)

  def rankMosquito4(): Double = d4.rank.toDouble
  def rankEjml4(): Double = Rivals.Ejml.rank(ejmlD4)
  def rankCommons4(): Double = Rivals.Commons.rank(commonsD4)
  def rankMosquito32(): Double = d32.rank.toDouble
  def rankEjml32(): Double = Rivals.Ejml.rank(ejmlD32)
  def rankCommons32(): Double = Rivals.Commons.rank(commonsD32)
  def rankMosquito256(): Double = d256.rank.toDouble
  def rankEjml256(): Double = Rivals.Ejml.rank(ejmlD256)
  def rankCommons256(): Double = Rivals.Commons.rank(commonsD256)

  def determinantMosquito3(): Double = a3.determinant
  def determinantPlain3(): Double = Plain.determinant(3, plainA3)
  def determinantEjml3(): Double = Rivals.Ejml.determinant(ejmlA3)
  def determinantCommons3(): Double = Rivals.Commons.determinant(commonsA3)
  def determinantJoml3(): Double = Rivals.Joml.determinant(jomlA3)
  def determinantMosquito4(): Double = a4.determinant
  def determinantPlain4(): Double = Plain.determinant(4, plainA4)
  def determinantEjml4(): Double = Rivals.Ejml.determinant(ejmlA4)
  def determinantCommons4(): Double = Rivals.Commons.determinant(commonsA4)
  def determinantJoml4(): Double = Rivals.Joml.determinant(jomlA4)
  def determinantMosquito8(): Double = a8.determinant
  def determinantPlain8(): Double = Plain.determinant(8, plainA8)
  def determinantEjml8(): Double = Rivals.Ejml.determinant(ejmlA8)
  def determinantCommons8(): Double = Rivals.Commons.determinant(commonsA8)
  def determinantMosquito10(): Double = a10.determinant
  def determinantPlain10(): Double = Plain.determinant(10, plainA10)
  def determinantEjml10(): Double = Rivals.Ejml.determinant(ejmlA10)
  def determinantCommons10(): Double = Rivals.Commons.determinant(commonsA10)

  def inverseMosquito3(): Double = a3.inverse.lay(Double.NaN)(_(2, 2))
  def inverseEjml3(): Double = Rivals.Ejml.inverse(ejmlA3)
  def inverseCommons3(): Double = Rivals.Commons.inverse(commonsA3)
  def inverseJoml3(): Double = Rivals.Joml.inverse(jomlA3)
  def inverseMosquito4(): Double = a4.inverse.lay(Double.NaN)(_(3, 3))
  def inverseEjml4(): Double = Rivals.Ejml.inverse(ejmlA4)
  def inverseCommons4(): Double = Rivals.Commons.inverse(commonsA4)
  def inverseJoml4(): Double = Rivals.Joml.inverse(jomlA4)
  def inverseMosquito8(): Double = a8.inverse.lay(Double.NaN)(_(7, 7))
  def inverseEjml8(): Double = Rivals.Ejml.inverse(ejmlA8)
  def inverseCommons8(): Double = Rivals.Commons.inverse(commonsA8)

  def eigenvalueMosquito4(): Double = s4.eigenvalues.lay(Double.NaN)(greatest(_, 4))
  def eigenvalueEjml4(): Double = Rivals.Ejml.eigenvalue(ejmlS4)
  def eigenvalueCommons4(): Double = Rivals.Commons.eigenvalue(commonsS4)
  def eigenvalueMosquito32(): Double = s32.eigenvalues.lay(Double.NaN)(greatest(_, 32))
  def eigenvalueEjml32(): Double = Rivals.Ejml.eigenvalue(ejmlS32)
  def eigenvalueCommons32(): Double = Rivals.Commons.eigenvalue(commonsS32)

  // Other elements: lengths, which must cost what doubles do, and ints and floats.
  def addUnits1000(): Double = (p1000 + q1000).element(999).value
  def dotUnits1000(): Double = p1000.dot(q1000).value
  def productMosquitoInts64(): Double = (i64*j64)(63, 63).toDouble
  def productPlainInts64(): Double = Plain.multiplyInts(64, plainI64, plainJ64).toDouble
  def productMosquitoFloats64(): Double = (f64*g64)(63, 63).toDouble
  def productPlainFloats64(): Double = Plain.multiplyFloats(64, plainF64, plainG64).toDouble

  // Whether two arms gave the same number, to within what a different order of the same
  // arithmetic can change.
  def agree(name: String, expected: Double, found: Double): Unit =
    val scale = math.max(1.0, math.abs(expected))

    assert
      ( math.abs(expected - found) <= 1.0e-6*scale,
        "the arms disagree on "+name+": "+expected+" and "+found )

  def run(): Unit =
    agree("add 3", addMosquito3(), addPlain3())
    agree("add 3", addMosquito3(), addEjml3())
    agree("add 3", addMosquito3(), addCommons3())
    agree("add 3", addMosquito3(), addJoml3())
    agree("add 1000", addMosquito1000(), addPlain1000())
    agree("add 1000", addMosquito1000(), addEjml1000())
    agree("add 1000", addMosquito1000(), addCommons1000())
    agree("add 1000000", addMosquito1000000(), addPlain1000000())
    agree("add 1000000", addMosquito1000000(), addEjml1000000())
    agree("add 1000000", addMosquito1000000(), addCommons1000000())
    agree("scale 3", scaleMosquito3(), scalePlain3())
    agree("scale 3", scaleMosquito3(), scaleEjml3())
    agree("scale 3", scaleMosquito3(), scaleCommons3())
    agree("scale 3", scaleMosquito3(), scaleJoml3())
    agree("scale 1000", scaleMosquito1000(), scalePlain1000())
    agree("scale 1000", scaleMosquito1000(), scaleEjml1000())
    agree("scale 1000", scaleMosquito1000(), scaleCommons1000())
    agree("scale 1000000", scaleMosquito1000000(), scalePlain1000000())
    agree("scale 1000000", scaleMosquito1000000(), scaleEjml1000000())
    agree("scale 1000000", scaleMosquito1000000(), scaleCommons1000000())
    agree("dot 3", dotMosquito3(), dotPlain3())
    agree("dot 3", Tuned.dot3(), dotPlain3())
    agree("dot 3", dotMosquito3(), dotEjml3())
    agree("dot 3", dotMosquito3(), dotCommons3())
    agree("dot 3", dotMosquito3(), dotJoml3())
    agree("dot 1000", dotMosquito1000(), dotPlain1000())
    agree("dot 1000", Tuned.dot1000(), dotPlain1000())
    agree("dot 1000", dotMosquito1000(), dotEjml1000())
    agree("dot 1000", dotMosquito1000(), dotCommons1000())
    agree("dot 1000000", dotMosquito1000000(), dotPlain1000000())
    agree("dot 1000000", Tuned.dot1000000(), dotPlain1000000())
    agree("dot 1000000", dotMosquito1000000(), dotEjml1000000())
    agree("dot 1000000", dotMosquito1000000(), dotCommons1000000())
    agree("norm 3", normMosquito3(), normPlain3())
    agree("norm 3", Tuned.norm3(), normPlain3())
    agree("norm 3", normMosquito3(), normEjml3())
    agree("norm 3", normMosquito3(), normCommons3())
    agree("norm 3", normMosquito3(), normJoml3())
    agree("norm 1000", normMosquito1000(), normPlain1000())
    agree("norm 1000", Tuned.norm1000(), normPlain1000())
    agree("norm 1000", normMosquito1000(), normEjml1000())
    agree("norm 1000", normMosquito1000(), normCommons1000())
    agree("norm 1000000", normMosquito1000000(), normPlain1000000())
    agree("norm 1000000", Tuned.norm1000000(), normPlain1000000())
    agree("norm 1000000", normMosquito1000000(), normEjml1000000())
    agree("norm 1000000", normMosquito1000000(), normCommons1000000())
    agree("unitary 3", unitaryMosquito3(), unitaryPlain3())
    agree("unitary 3", unitaryMosquito3(), unitaryEjml3())
    agree("unitary 3", unitaryMosquito3(), unitaryCommons3())
    agree("unitary 3", unitaryMosquito3(), unitaryJoml3())
    agree("unitary 1000", unitaryMosquito1000(), unitaryPlain1000())
    agree("unitary 1000", unitaryMosquito1000(), unitaryEjml1000())
    agree("unitary 1000", unitaryMosquito1000(), unitaryCommons1000())
    agree("unitary 1000000", unitaryMosquito1000000(), unitaryPlain1000000())
    agree("unitary 1000000", unitaryMosquito1000000(), unitaryEjml1000000())
    agree("unitary 1000000", unitaryMosquito1000000(), unitaryCommons1000000())
    agree("cross 3", crossMosquito3(), crossPlain3())
    agree("cross 3", crossMosquito3(), crossJoml3())
    agree("sum 4", sumMosquito4(), sumPlain4())
    agree("sum 4", sumMosquito4(), sumEjml4())
    agree("sum 4", sumMosquito4(), sumCommons4())
    agree("sum 4", sumMosquito4(), sumJoml4())
    agree("sum 64", sumMosquito64(), sumPlain64())
    agree("sum 64", sumMosquito64(), sumEjml64())
    agree("sum 64", sumMosquito64(), sumCommons64())
    agree("sum 512", sumMosquito512(), sumPlain512())
    agree("sum 512", sumMosquito512(), sumEjml512())
    agree("sum 512", sumMosquito512(), sumCommons512())
    agree("multiple 4", multipleMosquito4(), multiplePlain4())
    agree("multiple 4", multipleMosquito4(), multipleEjml4())
    agree("multiple 4", multipleMosquito4(), multipleCommons4())
    agree("multiple 64", multipleMosquito64(), multiplePlain64())
    agree("multiple 64", multipleMosquito64(), multipleEjml64())
    agree("multiple 64", multipleMosquito64(), multipleCommons64())
    agree("multiple 512", multipleMosquito512(), multiplePlain512())
    agree("multiple 512", multipleMosquito512(), multipleEjml512())
    agree("multiple 512", multipleMosquito512(), multipleCommons512())
    agree("transpose 4", transposeMosquito4(), transposePlain4())
    agree("transpose 4", transposeMosquito4(), transposeEjml4())
    agree("transpose 4", transposeMosquito4(), transposeCommons4())
    agree("transpose 4", transposeMosquito4(), transposeJoml4())
    agree("transpose 64", transposeMosquito64(), transposePlain64())
    agree("transpose 64", transposeMosquito64(), transposeEjml64())
    agree("transpose 64", transposeMosquito64(), transposeCommons64())
    agree("transpose 512", transposeMosquito512(), transposePlain512())
    agree("transpose 512", transposeMosquito512(), transposeEjml512())
    agree("transpose 512", transposeMosquito512(), transposeCommons512())
    agree("product 4", productMosquito4(), productPlain4())
    agree("product 4", productMosquito4(), productEjml4())
    agree("product 4", productMosquito4(), productCommons4())
    agree("product 4", productMosquito4(), productJoml4())
    agree("product 64", productMosquito64(), productPlain64())
    agree("product 64", productMosquito64(), productEjml64())
    agree("product 64", productMosquito64(), productCommons64())
    agree("product 512", productMosquito512(), productPlain512())
    agree("product 512", productMosquito512(), productEjml512())
    agree("product 512", productMosquito512(), productCommons512())
    agree("apply 4", applyMosquito4(), applyPlain4())
    agree("apply 4", Tuned.apply4(), applyPlain4())
    agree("apply 4", applyMosquito4(), applyEjml4())
    agree("apply 4", applyMosquito4(), applyCommons4())
    agree("apply 4", applyMosquito4(), applyJoml4())
    agree("apply 64", applyMosquito64(), applyPlain64())
    agree("apply 64", Tuned.apply64(), applyPlain64())
    agree("apply 64", applyMosquito64(), applyEjml64())
    agree("apply 64", applyMosquito64(), applyCommons64())
    agree("apply 512", applyMosquito512(), applyPlain512())
    agree("apply 512", Tuned.apply512(), applyPlain512())
    agree("apply 512", applyMosquito512(), applyEjml512())
    agree("apply 512", applyMosquito512(), applyCommons512())
    agree("solve 4", solveMosquito4(), solvePlain4())
    agree("solve 4", solveMosquito4(), solveEjml4())
    agree("solve 4", solveMosquito4(), solveCommons4())
    agree("solve 32", solveMosquito32(), solvePlain32())
    agree("solve 32", solveMosquito32(), solveEjml32())
    agree("solve 32", solveMosquito32(), solveCommons32())
    agree("solve 256", solveMosquito256(), solvePlain256())
    agree("solve 256", solveMosquito256(), solveEjml256())
    agree("solve 256", solveMosquito256(), solveCommons256())
    agree("rank 4", rankMosquito4(), rankEjml4())
    agree("rank 4", rankMosquito4(), rankCommons4())
    agree("rank 32", rankMosquito32(), rankEjml32())
    agree("rank 32", rankMosquito32(), rankCommons32())
    agree("rank 256", rankMosquito256(), rankEjml256())
    agree("rank 256", rankMosquito256(), rankCommons256())
    agree("determinant 3", determinantMosquito3(), determinantPlain3())
    agree("determinant 3", determinantMosquito3(), determinantEjml3())
    agree("determinant 3", determinantMosquito3(), determinantCommons3())
    agree("determinant 3", determinantMosquito3(), determinantJoml3())
    agree("determinant 4", determinantMosquito4(), determinantPlain4())
    agree("determinant 4", determinantMosquito4(), determinantEjml4())
    agree("determinant 4", determinantMosquito4(), determinantCommons4())
    agree("determinant 4", determinantMosquito4(), determinantJoml4())
    agree("determinant 8", determinantMosquito8(), determinantPlain8())
    agree("determinant 8", determinantMosquito8(), determinantEjml8())
    agree("determinant 8", determinantMosquito8(), determinantCommons8())
    agree("determinant 10", determinantMosquito10(), determinantPlain10())
    agree("determinant 10", determinantMosquito10(), determinantEjml10())
    agree("determinant 10", determinantMosquito10(), determinantCommons10())
    agree("inverse 3", inverseMosquito3(), inverseEjml3())
    agree("inverse 3", inverseMosquito3(), inverseCommons3())
    agree("inverse 3", inverseMosquito3(), inverseJoml3())
    agree("inverse 4", inverseMosquito4(), inverseEjml4())
    agree("inverse 4", inverseMosquito4(), inverseCommons4())
    agree("inverse 4", inverseMosquito4(), inverseJoml4())
    agree("inverse 8", inverseMosquito8(), inverseEjml8())
    agree("inverse 8", inverseMosquito8(), inverseCommons8())
    agree("eigenvalue 4", eigenvalueMosquito4(), eigenvalueEjml4())
    agree("eigenvalue 4", eigenvalueMosquito4(), eigenvalueCommons4())
    agree("eigenvalue 32", eigenvalueMosquito32(), eigenvalueEjml32())
    agree("eigenvalue 32", eigenvalueMosquito32(), eigenvalueCommons32())
    agree("add units", addMosquito1000(), addUnits1000())
    agree("dot units", dotMosquito1000(), dotUnits1000())
    agree("product ints", productMosquitoInts64(), productPlainInts64())
    agree("product floats", productMosquitoFloats64(), productPlainFloats64())

    val bench = Bench()

    bench(m"Add two vectors of 3 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.addMosquito3() }
        case Contender.Plain    => '{ mosquito.Benchmarks.addPlain3() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.addEjml3() }
        case Contender.Commons  => '{ mosquito.Benchmarks.addCommons3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.addJoml3() }

    bench(m"Add two vectors of 1000 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.addMosquito1000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.addPlain1000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.addEjml1000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.addCommons1000() }

    bench(m"Add two vectors of a million doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.addMosquito1000000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.addPlain1000000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.addEjml1000000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.addCommons1000000() }

    bench(m"Multiply a vector of 3 doubles by a number")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.scaleMosquito3() }
        case Contender.Plain    => '{ mosquito.Benchmarks.scalePlain3() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.scaleEjml3() }
        case Contender.Commons  => '{ mosquito.Benchmarks.scaleCommons3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.scaleJoml3() }

    bench(m"Multiply a vector of 1000 doubles by a number")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.scaleMosquito1000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.scalePlain1000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.scaleEjml1000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.scaleCommons1000() }

    bench(m"Multiply a vector of a million doubles by a number")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.scaleMosquito1000000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.scalePlain1000000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.scaleEjml1000000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.scaleCommons1000000() }

    bench(m"The dot product of two vectors of 3 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.dotMosquito3() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.dot3() }
        case Contender.Plain    => '{ mosquito.Benchmarks.dotPlain3() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.dotEjml3() }
        case Contender.Commons  => '{ mosquito.Benchmarks.dotCommons3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.dotJoml3() }

    bench(m"The dot product of two vectors of 1000 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.dotMosquito1000() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.dot1000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.dotPlain1000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.dotEjml1000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.dotCommons1000() }

    bench(m"The dot product of two vectors of a million doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.dotMosquito1000000() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.dot1000000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.dotPlain1000000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.dotEjml1000000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.dotCommons1000000() }

    bench(m"The length of a vector of 3 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.normMosquito3() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.norm3() }
        case Contender.Plain    => '{ mosquito.Benchmarks.normPlain3() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.normEjml3() }
        case Contender.Commons  => '{ mosquito.Benchmarks.normCommons3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.normJoml3() }

    bench(m"The length of a vector of 1000 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.normMosquito1000() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.norm1000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.normPlain1000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.normEjml1000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.normCommons1000() }

    bench(m"The length of a vector of a million doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.normMosquito1000000() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.norm1000000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.normPlain1000000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.normEjml1000000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.normCommons1000000() }

    bench(m"The unit vector along a vector of 3 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.unitaryMosquito3() }
        case Contender.Plain    => '{ mosquito.Benchmarks.unitaryPlain3() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.unitaryEjml3() }
        case Contender.Commons  => '{ mosquito.Benchmarks.unitaryCommons3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.unitaryJoml3() }

    bench(m"The unit vector along a vector of 1000 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.unitaryMosquito1000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.unitaryPlain1000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.unitaryEjml1000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.unitaryCommons1000() }

    bench(m"The unit vector along a vector of a million doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.unitaryMosquito1000000() }
        case Contender.Plain    => '{ mosquito.Benchmarks.unitaryPlain1000000() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.unitaryEjml1000000() }
        case Contender.Commons  => '{ mosquito.Benchmarks.unitaryCommons1000000() }

    bench(m"The cross product of two vectors of 3 doubles")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.crossMosquito3() }
        case Contender.Plain    => '{ mosquito.Benchmarks.crossPlain3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.crossJoml3() }

    bench(m"Add two 4×4 matrices")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.sumMosquito4() }
        case Contender.Plain    => '{ mosquito.Benchmarks.sumPlain4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.sumEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.sumCommons4() }
        case Contender.Joml     => '{ mosquito.Benchmarks.sumJoml4() }

    bench(m"Add two 64×64 matrices")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.sumMosquito64() }
        case Contender.Plain    => '{ mosquito.Benchmarks.sumPlain64() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.sumEjml64() }
        case Contender.Commons  => '{ mosquito.Benchmarks.sumCommons64() }

    bench(m"Add two 512×512 matrices")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.sumMosquito512() }
        case Contender.Plain    => '{ mosquito.Benchmarks.sumPlain512() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.sumEjml512() }
        case Contender.Commons  => '{ mosquito.Benchmarks.sumCommons512() }

    bench(m"Multiply a 4×4 matrix by a number")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.multipleMosquito4() }
        case Contender.Plain    => '{ mosquito.Benchmarks.multiplePlain4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.multipleEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.multipleCommons4() }

    bench(m"Multiply a 64×64 matrix by a number")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.multipleMosquito64() }
        case Contender.Plain    => '{ mosquito.Benchmarks.multiplePlain64() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.multipleEjml64() }
        case Contender.Commons  => '{ mosquito.Benchmarks.multipleCommons64() }

    bench(m"Multiply a 512×512 matrix by a number")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.multipleMosquito512() }
        case Contender.Plain    => '{ mosquito.Benchmarks.multiplePlain512() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.multipleEjml512() }
        case Contender.Commons  => '{ mosquito.Benchmarks.multipleCommons512() }

    bench(m"Transpose a 4×4 matrix")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.transposeMosquito4() }
        case Contender.Plain    => '{ mosquito.Benchmarks.transposePlain4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.transposeEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.transposeCommons4() }
        case Contender.Joml     => '{ mosquito.Benchmarks.transposeJoml4() }

    bench(m"Transpose a 64×64 matrix")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.transposeMosquito64() }
        case Contender.Plain    => '{ mosquito.Benchmarks.transposePlain64() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.transposeEjml64() }
        case Contender.Commons  => '{ mosquito.Benchmarks.transposeCommons64() }

    bench(m"Transpose a 512×512 matrix")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.transposeMosquito512() }
        case Contender.Plain    => '{ mosquito.Benchmarks.transposePlain512() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.transposeEjml512() }
        case Contender.Commons  => '{ mosquito.Benchmarks.transposeCommons512() }

    bench(m"Multiply two 4×4 matrices")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.productMosquito4() }
        case Contender.Plain    => '{ mosquito.Benchmarks.productPlain4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.productEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.productCommons4() }
        case Contender.Joml     => '{ mosquito.Benchmarks.productJoml4() }

    bench(m"Multiply two 64×64 matrices")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.productMosquito64() }
        case Contender.Plain    => '{ mosquito.Benchmarks.productPlain64() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.productEjml64() }
        case Contender.Commons  => '{ mosquito.Benchmarks.productCommons64() }

    bench(m"Multiply two 512×512 matrices")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.productMosquito512() }
        case Contender.Plain    => '{ mosquito.Benchmarks.productPlain512() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.productEjml512() }
        case Contender.Commons  => '{ mosquito.Benchmarks.productCommons512() }

    bench(m"Multiply a 4×4 matrix by a vector")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.applyMosquito4() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.apply4() }
        case Contender.Plain    => '{ mosquito.Benchmarks.applyPlain4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.applyEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.applyCommons4() }
        case Contender.Joml     => '{ mosquito.Benchmarks.applyJoml4() }

    bench(m"Multiply a 64×64 matrix by a vector")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.applyMosquito64() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.apply64() }
        case Contender.Plain    => '{ mosquito.Benchmarks.applyPlain64() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.applyEjml64() }
        case Contender.Commons  => '{ mosquito.Benchmarks.applyCommons64() }

    bench(m"Multiply a 512×512 matrix by a vector")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.applyMosquito512() }
        case Contender.Tuned    => '{ mosquito.Benchmarks.Tuned.apply512() }
        case Contender.Plain    => '{ mosquito.Benchmarks.applyPlain512() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.applyEjml512() }
        case Contender.Commons  => '{ mosquito.Benchmarks.applyCommons512() }

    bench(m"Solve 4 linear equations")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.solveMosquito4() }
        case Contender.Plain    => '{ mosquito.Benchmarks.solvePlain4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.solveEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.solveCommons4() }

    bench(m"Solve 32 linear equations")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.solveMosquito32() }
        case Contender.Plain    => '{ mosquito.Benchmarks.solvePlain32() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.solveEjml32() }
        case Contender.Commons  => '{ mosquito.Benchmarks.solveCommons32() }

    bench(m"Solve 256 linear equations")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.solveMosquito256() }
        case Contender.Plain    => '{ mosquito.Benchmarks.solvePlain256() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.solveEjml256() }
        case Contender.Commons  => '{ mosquito.Benchmarks.solveCommons256() }

    bench(m"The rank of a 4×4 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.rankMosquito4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.rankEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.rankCommons4() }

    bench(m"The rank of a 32×32 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.rankMosquito32() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.rankEjml32() }
        case Contender.Commons  => '{ mosquito.Benchmarks.rankCommons32() }

    bench(m"The rank of a 256×256 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.rankMosquito256() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.rankEjml256() }
        case Contender.Commons  => '{ mosquito.Benchmarks.rankCommons256() }

    bench(m"The determinant of a 3×3 matrix")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.determinantMosquito3() }
        case Contender.Plain    => '{ mosquito.Benchmarks.determinantPlain3() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.determinantEjml3() }
        case Contender.Commons  => '{ mosquito.Benchmarks.determinantCommons3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.determinantJoml3() }

    bench(m"The determinant of a 4×4 matrix")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.determinantMosquito4() }
        case Contender.Plain    => '{ mosquito.Benchmarks.determinantPlain4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.determinantEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.determinantCommons4() }
        case Contender.Joml     => '{ mosquito.Benchmarks.determinantJoml4() }

    bench(m"The determinant of a 8×8 matrix")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.determinantMosquito8() }
        case Contender.Plain    => '{ mosquito.Benchmarks.determinantPlain8() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.determinantEjml8() }
        case Contender.Commons  => '{ mosquito.Benchmarks.determinantCommons8() }

    bench(m"The determinant of a 10×10 matrix")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.determinantMosquito10() }
        case Contender.Plain    => '{ mosquito.Benchmarks.determinantPlain10() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.determinantEjml10() }
        case Contender.Commons  => '{ mosquito.Benchmarks.determinantCommons10() }

    bench(m"Invert a 3×3 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.inverseMosquito3() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.inverseEjml3() }
        case Contender.Commons  => '{ mosquito.Benchmarks.inverseCommons3() }
        case Contender.Joml     => '{ mosquito.Benchmarks.inverseJoml3() }

    bench(m"Invert a 4×4 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.inverseMosquito4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.inverseEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.inverseCommons4() }
        case Contender.Joml     => '{ mosquito.Benchmarks.inverseJoml4() }

    bench(m"Invert a 8×8 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.inverseMosquito8() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.inverseEjml8() }
        case Contender.Commons  => '{ mosquito.Benchmarks.inverseCommons8() }

    bench(m"The eigenvalues of a symmetric 4×4 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.eigenvalueMosquito4() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.eigenvalueEjml4() }
        case Contender.Commons  => '{ mosquito.Benchmarks.eigenvalueCommons4() }

    bench(m"The eigenvalues of a symmetric 32×32 matrix")
      ( target = 1*Second,
        baseline = Contender.Ejml,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.eigenvalueMosquito32() }
        case Contender.Ejml     => '{ mosquito.Benchmarks.eigenvalueEjml32() }
        case Contender.Commons  => '{ mosquito.Benchmarks.eigenvalueCommons32() }

    bench(m"Add two vectors of 1000 lengths")
      ( target = 1*Second,
        baseline = Contender.Mosquito,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.addMosquito1000() }
        case Contender.Units    => '{ mosquito.Benchmarks.addUnits1000() }

    bench(m"The dot product of two vectors of 1000 lengths")
      ( target = 1*Second,
        baseline = Contender.Mosquito,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.dotMosquito1000() }
        case Contender.Units    => '{ mosquito.Benchmarks.dotUnits1000() }

    bench(m"Multiply two 64×64 matrices of ints")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.productMosquitoInts64() }
        case Contender.Plain    => '{ mosquito.Benchmarks.productPlainInts64() }

    bench(m"Multiply two 64×64 matrices of floats")
      ( target = 1*Second,
        baseline = Contender.Plain,
        comparison = Baseline(compare = Min) )

    . over(Contender):
        case Contender.Mosquito => '{ mosquito.Benchmarks.productMosquitoFloats64() }
        case Contender.Plain    => '{ mosquito.Benchmarks.productPlainFloats64() }
