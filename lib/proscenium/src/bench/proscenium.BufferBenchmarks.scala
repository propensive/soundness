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
package proscenium

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import fulminate.*
import hellenism.*, classloaders.threadContextClassloader
import prepositional.*
import probably.*
import probably.Baseline.Compare.Min
import quantitative.*
import sedentary.*
import superlunary.embeddings.automaticEmbedding
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*

// A `Buffer`, the standard library's `ArrayBuffer`, and an array with a count beside it.
enum Growable:
  case Buffer, ArrayBuffer, Flat

// What a parser asks of the buffer it keeps, at three sizes: one which never outgrows its
// first array, one which doubles once, and one of a thousand, which is a tree of one level in
// a buffer. The standard library's is the baseline of every row.
object BufferBenchmarks extends Suite("buffer-bench", m"Buffer benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  val tiny: BufferData = new BufferData(8)
  val small: BufferData = new BufferData(32)
  val few: BufferData = new BufferData(1024)

  def run(): Unit =
    assert(tiny.unsound.isEmpty, "the three ways of 8 elements disagree: "+tiny.unsound)
    assert(small.unsound.isEmpty, "the three ways of 32 elements disagree: "+small.unsound)
    assert(few.unsound.isEmpty, "the three ways of 1024 elements disagree: "+few.unsound)

    val bench = Bench()

    bench(m"Make a buffer and fill it with 8 integers")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.freshIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.freshIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.freshIntsFlat() }

    bench(m"Empty a buffer and fill it with 8 integers, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.refillIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.refillIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.refillIntsFlat() }

    bench(m"Read a buffer of 8 integers by index, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.readIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.readIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.readIntsFlat() }

    bench(m"Copy a buffer of 8 integers out to an array, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.copyIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.copyIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.copyIntsFlat() }

    bench(m"Make a buffer and fill it with 8 strings")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.freshTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.freshTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.freshTextsFlat() }

    bench(m"Empty a buffer and fill it with 8 strings, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.refillTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.refillTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.refillTextsFlat() }

    bench(m"Read a buffer of 8 strings by index, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.readTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.readTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.readTextsFlat() }

    bench(m"Copy a buffer of 8 strings out to an array, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.tiny.copyTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.tiny.copyTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.tiny.copyTextsFlat() }

    bench(m"Make a buffer and fill it with 32 integers")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.freshIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.freshIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.freshIntsFlat() }

    bench(m"Empty a buffer and fill it with 32 integers, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.refillIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.refillIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.refillIntsFlat() }

    bench(m"Read a buffer of 32 integers by index, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.readIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.readIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.readIntsFlat() }

    bench(m"Copy a buffer of 32 integers out to an array, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.copyIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.copyIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.copyIntsFlat() }

    bench(m"Make a buffer and fill it with 32 strings")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.freshTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.freshTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.freshTextsFlat() }

    bench(m"Empty a buffer and fill it with 32 strings, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.refillTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.refillTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.refillTextsFlat() }

    bench(m"Read a buffer of 32 strings by index, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.readTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.readTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.readTextsFlat() }

    bench(m"Copy a buffer of 32 strings out to an array, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.small.copyTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.small.copyTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.small.copyTextsFlat() }

    bench(m"Make a buffer and fill it with 1024 integers")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.freshIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.freshIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.freshIntsFlat() }

    bench(m"Empty a buffer and fill it with 1024 integers, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.refillIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.refillIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.refillIntsFlat() }

    bench(m"Read a buffer of 1024 integers by index, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.readIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.readIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.readIntsFlat() }

    bench(m"Copy a buffer of 1024 integers out to an array, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.copyIntsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.copyIntsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.copyIntsFlat() }

    bench(m"Make a buffer and fill it with 1024 strings")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.freshTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.freshTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.freshTextsFlat() }

    bench(m"Empty a buffer and fill it with 1024 strings, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.refillTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.refillTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.refillTextsFlat() }

    bench(m"Read a buffer of 1024 strings by index, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.readTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.readTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.readTextsFlat() }

    bench(m"Copy a buffer of 1024 strings out to an array, sixteen times")
      ( target = 1*Second,
        baseline = Growable.ArrayBuffer,
        comparison = Baseline(compare = Min) )

    . over(Growable):
        case Growable.Buffer => '{ proscenium.BufferBenchmarks.few.copyTextsBuffer() }
        case Growable.ArrayBuffer   => '{ proscenium.BufferBenchmarks.few.copyTextsArrayBuffer() }
        case Growable.Flat     => '{ proscenium.BufferBenchmarks.few.copyTextsFlat() }
