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
package phalanx

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import hellenism.*, classloaders.threadContextClassloader
import prepositional.*
import probably.*
import probably.Baseline.Compare.Min
import proscenium.*
import quantitative.*
import sedentary.*
import simdBackends.adaptiveSimd
import simtBackends.openCl
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// Where a loop is worth sending to a device. Each row runs one loop two ways, over the same
// elements: on the device, by `simt`, over buffers which are there already, waiting until it
// has run; and here, by `simd`, over arrays. A loop on a device costs about as much to send
// whatever its length, so each is measured at four lengths, and the length at which the
// device overtakes is what the rows are for.
//
// The rows on the device need one, which OpenCL finds; without one, `run` says so and
// measures nothing. Those here run their vector kernels only in a JVM started with
// `--add-modules jdk.incubator.vector`, as those of `Benchmarks` do, on one thread.
enum Place:
  case Device, Here

// The arrays and the buffers of one length, and the device those buffers are on. They are
// made once, and each loop is measured over them call after call, which is how a program that
// keeps its data on a device uses it. Each has a session of its own, which is never closed,
// so that nothing is shared between one and the next.
final class Rig(val size: Int):
  val gpu: Gpu^ = Gpu.open()

  val left: Array[Float]^{} = Array.tabulate(size)(index => (index%1000)*0.25f)
  val right: Array[Float]^{} = Array.tabulate(size)(index => (index%777)*0.5f - 100.0f)
  val words: Array[Int]^{} = Array.tabulate(size)(index => index*0x9e3779b9)
  val salts: Array[Int]^{} = Array.tabulate(size)(index => (index + 7)*0x85ebca6b)

  val products: Array[Float]^ = Array.allocate[Float](size)
  val chained: Array[Int]^ = Array.thaw(words)
  val mixed: Array[Int]^ = Array.allocate[Int](size)

  val leftBuffer: Gpu.Buffer[Float]^{gpu} = Gpu.Buffer(left)(using gpu)
  val rightBuffer: Gpu.Buffer[Float]^{gpu} = Gpu.Buffer(right)(using gpu)
  val wordsBuffer: Gpu.Buffer[Int]^{gpu} = Gpu.Buffer(words)(using gpu)
  val saltsBuffer: Gpu.Buffer[Int]^{gpu} = Gpu.Buffer(salts)(using gpu)
  val productsBuffer: Gpu.Buffer[Float]^{gpu} = Gpu.Buffer[Float](size)(using gpu)
  val chainedBuffer: Gpu.Buffer[Int]^{gpu} = Gpu.Buffer(words)(using gpu)
  val mixedBuffer: Gpu.Buffer[Int]^{gpu} = Gpu.Buffer[Int](size)(using gpu)

  // One cheap loop: the least that a device can be asked to do for each element.
  def productsDevice(): Unit =
    leftBuffer.simt: x =>
      rightBuffer.simt: y =>
        productsBuffer.simt: z =>
          z() = x*y + 1.0f

    gpu.finish()

  def productsHere(): Unit =
    left.simd: x =>
      right.simd: y =>
        products.simd: z =>
          z() = x*y + 1.0f

  // Five cheap loops, one after another, over elements which stay where they are.
  def chainDevice(): Unit =
    chainedBuffer.simt(x => x() = x*3 + 1)
    chainedBuffer.simt(x => x() = x ^ x.rotateRight(7))
    chainedBuffer.simt(x => x() = x*5 + 7)
    chainedBuffer.simt(x => x() = x ^ x.rotateRight(13))
    chainedBuffer.simt(x => x() = x*9 + 3)
    gpu.finish()

  def chainHere(): Unit =
    chained.simd(x => x() = x*3 + 1)
    chained.simd(x => x() = x ^ x.rotateRight(7))
    chained.simd(x => x() = x*5 + 7)
    chained.simd(x => x() = x ^ x.rotateRight(13))
    chained.simd(x => x() = x*9 + 3)

  // One loop which does a great deal for each element: eight rounds of the mixing of a hash.
  def mixDevice(): Unit =
    wordsBuffer.simt: x =>
      saltsBuffer.simt: y =>
        mixedBuffer.simt: z =>
          val first = (x.rotateRight(7) ^ y)*0x9e3779b9 + x
          val second = (first.rotateRight(11) ^ y)*0x85ebca6b + first
          val third = (second.rotateRight(13) ^ y)*0xc2b2ae35 + second
          val fourth = (third.rotateRight(17) ^ y)*0x27d4eb2f + third
          val fifth = (fourth.rotateRight(7) ^ y)*0x9e3779b9 + fourth
          val sixth = (fifth.rotateRight(11) ^ y)*0x85ebca6b + fifth
          val seventh = (sixth.rotateRight(13) ^ y)*0xc2b2ae35 + sixth
          z() = (seventh.rotateRight(17) ^ y)*0x27d4eb2f + seventh

    gpu.finish()

  def mixHere(): Unit =
    words.simd: x =>
      salts.simd: y =>
        mixed.simd: z =>
          val first = (x.rotateRight(7) ^ y)*0x9e3779b9 + x
          val second = (first.rotateRight(11) ^ y)*0x85ebca6b + first
          val third = (second.rotateRight(13) ^ y)*0xc2b2ae35 + second
          val fourth = (third.rotateRight(17) ^ y)*0x27d4eb2f + third
          val fifth = (fourth.rotateRight(7) ^ y)*0x9e3779b9 + fourth
          val sixth = (fifth.rotateRight(11) ^ y)*0x85ebca6b + fifth
          val seventh = (sixth.rotateRight(13) ^ y)*0xc2b2ae35 + sixth
          z() = (seventh.rotateRight(17) ^ y)*0x27d4eb2f + seventh

  // A reduction, of which only the parts come back from the device.
  def totalDevice(): Int = wordsBuffer.simt(x => (x ^ x.rotateRight(7)).total)
  def totalHere(): Int = words.simd(x => (x ^ x.rotateRight(7)).total)

  // Whether the two ways of running each loop have made the same of it.
  def agreed(): Boolean =
    productsDevice()
    productsHere()
    chainDevice()
    chainHere()
    mixDevice()
    mixHere()

    val made: Int = productsBuffer.simt(_.maximum).lay(0.0f)(_.toFloat).toInt
    val expected: Int = products.simd(_.maximum).lay(0.0f)(_.toFloat).toInt

    made == expected && chainedBuffer.simt(_.total) == chained.simd(_.total)
    && mixedBuffer.simt(_.total) == mixed.simd(_.total) && totalDevice() == totalHere()

object DeviceBenchmarks extends Suite("simt-bench", m"Phalanx benchmarks of loops on a device"):
  given device: BenchmarkDevice = LocalhostDevice

  lazy val small: Rig^ = Rig(4096)
  lazy val medium: Rig^ = Rig(65536)
  lazy val large: Rig^ = Rig(1048576)
  lazy val huge: Rig^ = Rig(8388608)

  def run(): Unit =
    if safely(Gpu.session(true)).absent then
      java.lang.System.out.nn.println:
        "Phalanx: OpenCL has no device; the loops on one are not measured."
    else
      java.lang.System.out.nn.println:
        if Engine.vectorized then "Phalanx: the device is measured against the vector kernels."
        else "Phalanx: the device is measured against the sequential kernels."

      assert(small.agreed(), "the loops over 4,096 elements differ")
      assert(medium.agreed(), "the loops over 65,536 elements differ")
      assert(large.agreed(), "the loops over 1,048,576 elements differ")
      assert(huge.agreed(), "the loops over 8,388,608 elements differ")

      val bench = Bench()
      bench(m"Multiply and add 4,096 floats")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.small.productsDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.small.productsHere() }

      bench(m"Multiply and add 65,536 floats")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.medium.productsDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.medium.productsHere() }

      bench(m"Multiply and add 1,048,576 floats")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.large.productsDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.large.productsHere() }

      bench(m"Multiply and add 8,388,608 floats")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.huge.productsDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.huge.productsHere() }

      bench(m"Run five loops in turn over 4,096 ints")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.small.chainDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.small.chainHere() }

      bench(m"Run five loops in turn over 65,536 ints")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.medium.chainDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.medium.chainHere() }

      bench(m"Run five loops in turn over 1,048,576 ints")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.large.chainDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.large.chainHere() }

      bench(m"Run five loops in turn over 8,388,608 ints")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.huge.chainDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.huge.chainHere() }

      bench(m"Mix 4,096 ints through eight rounds of a hash")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.small.mixDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.small.mixHere() }

      bench(m"Mix 65,536 ints through eight rounds of a hash")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.medium.mixDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.medium.mixHere() }

      bench(m"Mix 1,048,576 ints through eight rounds of a hash")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.large.mixDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.large.mixHere() }

      bench(m"Mix 8,388,608 ints through eight rounds of a hash")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.huge.mixDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.huge.mixHere() }

      bench(m"Total 4,096 ints, each mixed")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.small.totalDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.small.totalHere() }

      bench(m"Total 65,536 ints, each mixed")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.medium.totalDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.medium.totalHere() }

      bench(m"Total 1,048,576 ints, each mixed")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.large.totalDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.large.totalHere() }

      bench(m"Total 8,388,608 ints, each mixed")
        ( target = 1*Second,
          baseline = Place.Here,
          comparison = Baseline(compare = Min) )

      . over(Place):
          case Place.Device => '{ phalanx.DeviceBenchmarks.huge.totalDevice() }
          case Place.Here   => '{ phalanx.DeviceBenchmarks.huge.totalHere() }
