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

// A `Series` beside the standard library's `Vector`, which it was until it had a tree of its
// own: one whose leaves are arrays of `Int`, one of the same integers boxed, which is what
// code that knows its elements only as a type parameter makes, and the vector.
enum Sequential:
  case Unboxed, Boxed, Stdlib

// A `Sequence`, the series written in place, beside the standard library's growable buffer.
enum Buffered:
  case Sequence, Stdlib

// A series edited in many places: thawed, written in place and frozen, beside a vector
// updated as many times.
enum Edited:
  case Thawed, Stdlib

// Every operation the libraries ask of a series, at four sizes: one leaf which is not full,
// one which is, a tree of one level, and a tree of three. The rule is the roadmap's: no row
// of a series slower than the vector's, beyond the noise of the run.
object SeriesBenchmarks extends Suite("series-bench", m"Series benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  val tiny: SeriesData = new SeriesData(8)
  val small: SeriesData = new SeriesData(32)
  val few: SeriesData = new SeriesData(1024)
  val many: SeriesData = new SeriesData(1 << 20)

  def run(): Unit =
    assert(tiny.unsound.isEmpty, "the three ways of 8 integers disagree: "+tiny.unsound)
    assert(small.unsound.isEmpty, "the three ways of 32 integers disagree: "+small.unsound)
    assert(few.unsound.isEmpty, "the three ways of 1024 integers disagree: "+few.unsound)
    assert(many.unsound.isEmpty, "the three ways of a million integers disagree: "+many.unsound)
    assert(Series.unboxed(few.unboxed), "the series of integers is boxed")
    assert(!Series.unboxed(few.boxed), "the series of boxes is not")

    val bench = Bench()

    bench(m"Build a series of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.builtStdlib() }

    bench(m"Grow a series to 8 integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.appendStdlib() }

    bench(m"Grow a series to 8 integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.prependStdlib() }

    bench(m"Read 8 integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.scanStdlib() }

    bench(m"Read 8 integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.seekStdlib() }

    bench(m"Read 8 integers of a series grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.seekFrontedStdlib() }

    bench(m"Read the middle half of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.seekMiddleStdlib() }

    bench(m"Read two halves of 8 integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.defineStdlib() }

    bench(m"Visit 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.eachStdlib() }

    bench(m"Iterate over 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.iterateStdlib() }

    bench(m"Map 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.mapStdlib() }

    bench(m"Join two series of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.joinStdlib() }

    bench(m"Join five integers to the end of 8")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.extendStdlib() }

    bench(m"Put an integer into the middle of 8")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.insertStdlib() }

    bench(m"Take the middle half of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.sliceStdlib() }

    bench(m"Take the first of 8 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.tailsStdlib() }

    bench(m"Take the last of 8 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.leadsStdlib() }

    bench(m"Search 8 integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.hasStdlib() }

    bench(m"Compare two equal series of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.equalStdlib() }

    bench(m"Hash a series of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.hashStdlib() }

    bench(m"Reverse 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.tiny.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.tiny.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.tiny.invertStdlib() }

    bench(m"Fill a buffer with 8 integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.tiny.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.tiny.filledBuffer() }

    bench(m"Write and read 8 integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.tiny.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.tiny.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.tiny.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.tiny.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.tiny.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.tiny.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.tiny.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.tiny.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.tiny.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.tiny.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.tiny.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.tiny.sortBuffer() }

    bench(m"Replace one in sixteen of 8 integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SeriesBenchmarks.tiny.editSequence() }
        case Edited.Stdlib => '{ proscenium.SeriesBenchmarks.tiny.defineStdlib() }

    bench(m"Build a series of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.builtStdlib() }

    bench(m"Grow a series to 32 integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.appendStdlib() }

    bench(m"Grow a series to 32 integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.prependStdlib() }

    bench(m"Read 32 integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.scanStdlib() }

    bench(m"Read 32 integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.seekStdlib() }

    bench(m"Read 32 integers of a series grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.seekFrontedStdlib() }

    bench(m"Read the middle half of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.seekMiddleStdlib() }

    bench(m"Read two halves of 32 integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.defineStdlib() }

    bench(m"Visit 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.eachStdlib() }

    bench(m"Iterate over 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.iterateStdlib() }

    bench(m"Map 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.mapStdlib() }

    bench(m"Join two series of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.joinStdlib() }

    bench(m"Join five integers to the end of 32")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.extendStdlib() }

    bench(m"Put an integer into the middle of 32")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.insertStdlib() }

    bench(m"Take the middle half of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.sliceStdlib() }

    bench(m"Take the first of 32 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.tailsStdlib() }

    bench(m"Take the last of 32 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.leadsStdlib() }

    bench(m"Search 32 integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.hasStdlib() }

    bench(m"Compare two equal series of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.equalStdlib() }

    bench(m"Hash a series of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.hashStdlib() }

    bench(m"Reverse 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.small.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.small.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.small.invertStdlib() }

    bench(m"Fill a buffer with 32 integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.small.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.small.filledBuffer() }

    bench(m"Write and read 32 integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.small.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.small.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.small.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.small.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.small.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.small.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.small.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.small.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.small.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.small.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.small.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.small.sortBuffer() }

    bench(m"Replace one in sixteen of 32 integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SeriesBenchmarks.small.editSequence() }
        case Edited.Stdlib => '{ proscenium.SeriesBenchmarks.small.defineStdlib() }

    bench(m"Build a series of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.builtStdlib() }

    bench(m"Grow a series to 1024 integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.appendStdlib() }

    bench(m"Grow a series to 1024 integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.prependStdlib() }

    bench(m"Read 1024 integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.scanStdlib() }

    bench(m"Read 1024 integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.seekStdlib() }

    bench(m"Read 1024 integers of a series grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.seekFrontedStdlib() }

    bench(m"Read the middle half of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.seekMiddleStdlib() }

    bench(m"Read two halves of 1024 integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.defineStdlib() }

    bench(m"Visit 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.eachStdlib() }

    bench(m"Iterate over 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.iterateStdlib() }

    bench(m"Map 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.mapStdlib() }

    bench(m"Join two series of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.joinStdlib() }

    bench(m"Join five integers to the end of 1024")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.extendStdlib() }

    bench(m"Put an integer into the middle of 1024")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.insertStdlib() }

    bench(m"Take the middle half of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.sliceStdlib() }

    bench(m"Take the first of 1024 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.tailsStdlib() }

    bench(m"Take the last of 1024 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.leadsStdlib() }

    bench(m"Search 1024 integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.hasStdlib() }

    bench(m"Compare two equal series of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.equalStdlib() }

    bench(m"Hash a series of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.hashStdlib() }

    bench(m"Reverse 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.few.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.few.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.few.invertStdlib() }

    bench(m"Fill a buffer with 1024 integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.few.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.few.filledBuffer() }

    bench(m"Write and read 1024 integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.few.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.few.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.few.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.few.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.few.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.few.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.few.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.few.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.few.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.few.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.few.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.few.sortBuffer() }

    bench(m"Replace one in sixteen of 1024 integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SeriesBenchmarks.few.editSequence() }
        case Edited.Stdlib => '{ proscenium.SeriesBenchmarks.few.defineStdlib() }

    bench(m"Build a series of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.builtStdlib() }

    bench(m"Grow a series to a million integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.appendStdlib() }

    bench(m"Grow a series to a million integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.prependStdlib() }

    bench(m"Read a million integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.scanStdlib() }

    bench(m"Read a million integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.seekStdlib() }

    bench(m"Read a million integers of a series grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.seekFrontedStdlib() }

    bench(m"Read the middle half of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.seekMiddleStdlib() }

    bench(m"Read two halves of a million integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.defineStdlib() }

    bench(m"Visit a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.eachStdlib() }

    bench(m"Iterate over a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.iterateStdlib() }

    bench(m"Map a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.mapStdlib() }

    bench(m"Join two series of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.joinStdlib() }

    bench(m"Join five integers to the end of a million")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.extendStdlib() }

    bench(m"Put an integer into the middle of a million")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.insertStdlib() }

    bench(m"Take the middle half of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.sliceStdlib() }

    bench(m"Take the first of a million integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.tailsStdlib() }

    bench(m"Take the last of a million integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.leadsStdlib() }

    bench(m"Search a million integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.hasStdlib() }

    bench(m"Compare two equal series of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.equalStdlib() }

    bench(m"Hash a series of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.hashStdlib() }

    bench(m"Reverse a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SeriesBenchmarks.many.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SeriesBenchmarks.many.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SeriesBenchmarks.many.invertStdlib() }

    bench(m"Fill a buffer with a million integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.many.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.many.filledBuffer() }

    bench(m"Write and read a million integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.many.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.many.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.many.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.many.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.many.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.many.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.many.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.many.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.many.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.many.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Sequence => '{ proscenium.SeriesBenchmarks.many.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SeriesBenchmarks.many.sortBuffer() }

    bench(m"Replace one in sixteen of a million integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SeriesBenchmarks.many.editSequence() }
        case Edited.Stdlib => '{ proscenium.SeriesBenchmarks.many.defineStdlib() }
