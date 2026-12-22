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

// A `Sequence` beside the standard library's `Vector`, which it was until it had a tree of its
// own: one whose leaves are arrays of `Int`, one of the same integers boxed, which is what
// code that knows its elements only as a type parameter makes, and the vector.
enum Sequential:
  case Unboxed, Boxed, Stdlib

// A `Buffer`, the sequence written in place, beside the standard library's growable buffer.
enum Buffered:
  case Buffer, Stdlib

// A sequence edited in many places: thawed, written in place and frozen, beside a vector
// updated as many times.
enum Edited:
  case Thawed, Stdlib

// Every operation the libraries ask of a sequence, at four sizes: one leaf which is not full,
// one which is, a tree of one level, and a tree of three. The rule is the roadmap's: no row
// of a sequence slower than the vector's, beyond the noise of the run.
object SequenceBenchmarks extends Suite("sequence-bench", m"Sequence benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  val tiny: SequenceData = new SequenceData(8)
  val small: SequenceData = new SequenceData(32)
  val few: SequenceData = new SequenceData(1024)
  val many: SequenceData = new SequenceData(1 << 20)

  def run(): Unit =
    assert(tiny.unsound.isEmpty, "the three ways of 8 integers disagree: "+tiny.unsound)
    assert(small.unsound.isEmpty, "the three ways of 32 integers disagree: "+small.unsound)
    assert(few.unsound.isEmpty, "the three ways of 1024 integers disagree: "+few.unsound)
    assert(many.unsound.isEmpty, "the three ways of a million integers disagree: "+many.unsound)
    assert(Sequence.unboxed(few.unboxed), "the sequence of integers is boxed")
    assert(!Sequence.unboxed(few.boxed), "the sequence of boxes is not")

    val bench = Bench()

    bench(m"Build a sequence of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.builtStdlib() }

    bench(m"Grow a sequence to 8 integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.appendStdlib() }

    bench(m"Grow a sequence to 8 integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.prependStdlib() }

    bench(m"Read 8 integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.scanStdlib() }

    bench(m"Read 8 integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.seekStdlib() }

    bench(m"Read 8 integers of a sequence grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.seekFrontedStdlib() }

    bench(m"Read the middle half of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.seekMiddleStdlib() }

    bench(m"Read two halves of 8 integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.defineStdlib() }

    bench(m"Visit 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.eachStdlib() }

    bench(m"Iterate over 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.iterateStdlib() }

    bench(m"Map 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.mapStdlib() }

    bench(m"Join two sequence of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.joinStdlib() }

    bench(m"Join five integers to the end of 8")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.extendStdlib() }

    bench(m"Put an integer into the middle of 8")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.insertStdlib() }

    bench(m"Take the middle half of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.sliceStdlib() }

    bench(m"Take the first of 8 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.tailsStdlib() }

    bench(m"Take the last of 8 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.leadsStdlib() }

    bench(m"Search 8 integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.hasStdlib() }

    bench(m"Compare two equal sequence of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.equalStdlib() }

    bench(m"Hash a sequence of 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.hashStdlib() }

    bench(m"Reverse 8 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.tiny.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.tiny.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.tiny.invertStdlib() }

    bench(m"Fill a buffer with 8 integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.tiny.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.tiny.filledBuffer() }

    bench(m"Write and read 8 integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.tiny.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.tiny.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.tiny.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.tiny.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.tiny.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.tiny.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.tiny.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.tiny.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.tiny.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.tiny.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.tiny.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.tiny.sortBuffer() }

    bench(m"Replace one in sixteen of 8 integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SequenceBenchmarks.tiny.editSequence() }
        case Edited.Stdlib => '{ proscenium.SequenceBenchmarks.tiny.defineStdlib() }

    bench(m"Build a sequence of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.builtStdlib() }

    bench(m"Grow a sequence to 32 integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.appendStdlib() }

    bench(m"Grow a sequence to 32 integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.prependStdlib() }

    bench(m"Read 32 integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.scanStdlib() }

    bench(m"Read 32 integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.seekStdlib() }

    bench(m"Read 32 integers of a sequence grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.seekFrontedStdlib() }

    bench(m"Read the middle half of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.seekMiddleStdlib() }

    bench(m"Read two halves of 32 integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.defineStdlib() }

    bench(m"Visit 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.eachStdlib() }

    bench(m"Iterate over 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.iterateStdlib() }

    bench(m"Map 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.mapStdlib() }

    bench(m"Join two sequence of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.joinStdlib() }

    bench(m"Join five integers to the end of 32")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.extendStdlib() }

    bench(m"Put an integer into the middle of 32")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.insertStdlib() }

    bench(m"Take the middle half of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.sliceStdlib() }

    bench(m"Take the first of 32 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.tailsStdlib() }

    bench(m"Take the last of 32 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.leadsStdlib() }

    bench(m"Search 32 integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.hasStdlib() }

    bench(m"Compare two equal sequence of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.equalStdlib() }

    bench(m"Hash a sequence of 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.hashStdlib() }

    bench(m"Reverse 32 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.small.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.small.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.small.invertStdlib() }

    bench(m"Fill a buffer with 32 integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.small.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.small.filledBuffer() }

    bench(m"Write and read 32 integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.small.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.small.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.small.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.small.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.small.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.small.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.small.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.small.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.small.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.small.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.small.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.small.sortBuffer() }

    bench(m"Replace one in sixteen of 32 integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SequenceBenchmarks.small.editSequence() }
        case Edited.Stdlib => '{ proscenium.SequenceBenchmarks.small.defineStdlib() }

    bench(m"Build a sequence of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.builtStdlib() }

    bench(m"Grow a sequence to 1024 integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.appendStdlib() }

    bench(m"Grow a sequence to 1024 integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.prependStdlib() }

    bench(m"Read 1024 integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.scanStdlib() }

    bench(m"Read 1024 integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.seekStdlib() }

    bench(m"Read 1024 integers of a sequence grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.seekFrontedStdlib() }

    bench(m"Read the middle half of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.seekMiddleStdlib() }

    bench(m"Read two halves of 1024 integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.defineStdlib() }

    bench(m"Visit 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.eachStdlib() }

    bench(m"Iterate over 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.iterateStdlib() }

    bench(m"Map 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.mapStdlib() }

    bench(m"Join two sequence of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.joinStdlib() }

    bench(m"Join five integers to the end of 1024")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.extendStdlib() }

    bench(m"Put an integer into the middle of 1024")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.insertStdlib() }

    bench(m"Take the middle half of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.sliceStdlib() }

    bench(m"Take the first of 1024 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.tailsStdlib() }

    bench(m"Take the last of 1024 integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.leadsStdlib() }

    bench(m"Search 1024 integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.hasStdlib() }

    bench(m"Compare two equal sequence of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.equalStdlib() }

    bench(m"Hash a sequence of 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.hashStdlib() }

    bench(m"Reverse 1024 integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.few.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.few.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.few.invertStdlib() }

    bench(m"Fill a buffer with 1024 integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.few.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.few.filledBuffer() }

    bench(m"Write and read 1024 integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.few.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.few.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.few.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.few.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.few.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.few.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.few.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.few.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.few.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.few.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.few.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.few.sortBuffer() }

    bench(m"Replace one in sixteen of 1024 integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SequenceBenchmarks.few.editSequence() }
        case Edited.Stdlib => '{ proscenium.SequenceBenchmarks.few.defineStdlib() }

    bench(m"Build a sequence of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.builtUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.builtBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.builtStdlib() }

    bench(m"Grow a sequence to a million integers at its end")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.appendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.appendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.appendStdlib() }

    bench(m"Grow a sequence to a million integers at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.prependUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.prependBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.prependStdlib() }

    bench(m"Read a million integers in order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.scanUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.scanBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.scanStdlib() }

    bench(m"Read a million integers in a shuffled order")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.seekUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.seekBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.seekStdlib() }

    bench(m"Read a million integers of a sequence grown at its front")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.seekFrontedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.seekFrontedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.seekFrontedStdlib() }

    bench(m"Read the middle half of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.seekMiddleUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.seekMiddleBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.seekMiddleStdlib() }

    bench(m"Read two halves of a million integers joined")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.seekJoinedUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.seekJoinedBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.seekJoinedStdlib() }

    bench(m"Replace one in sixteen of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.defineUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.defineBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.defineStdlib() }

    bench(m"Visit a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.eachUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.eachBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.eachStdlib() }

    bench(m"Iterate over a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.iterateUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.iterateBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.iterateStdlib() }

    bench(m"Map a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.mapUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.mapBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.mapStdlib() }

    bench(m"Join two sequence of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.joinUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.joinBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.joinStdlib() }

    bench(m"Join five integers to the end of a million")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.extendUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.extendBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.extendStdlib() }

    bench(m"Put an integer into the middle of a million")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.insertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.insertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.insertStdlib() }

    bench(m"Take the middle half of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.sliceUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.sliceBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.sliceStdlib() }

    bench(m"Take the first of a million integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.tailsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.tailsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.tailsStdlib() }

    bench(m"Take the last of a million integers away until none is left")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.leadsUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.leadsBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.leadsStdlib() }

    bench(m"Search a million integers for one which is not there")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.hasUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.hasBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.hasStdlib() }

    bench(m"Compare two equal sequence of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.equalUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.equalBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.equalStdlib() }

    bench(m"Hash a sequence of a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.hashUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.hashBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.hashStdlib() }

    bench(m"Reverse a million integers")
      ( target = 1*Second,
        baseline = Sequential.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Sequential):
        case Sequential.Unboxed => '{ proscenium.SequenceBenchmarks.many.invertUnboxed() }
        case Sequential.Boxed   => '{ proscenium.SequenceBenchmarks.many.invertBoxed() }
        case Sequential.Stdlib  => '{ proscenium.SequenceBenchmarks.many.invertStdlib() }

    bench(m"Fill a buffer with a million integers")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.many.filledSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.many.filledBuffer() }

    bench(m"Write and read a million integers of a buffer, shuffled")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.many.writeSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.many.writeBuffer() }

    bench(m"Take every one of 8 integers from the end of a buffer")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.many.popSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.many.popBuffer() }

    bench(m"Empty a buffer of 8 integers and fill it again, four times")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.many.refillSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.many.refillBuffer() }

    bench(m"Copy a buffer of 8 integers out to an array")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.many.arraySequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.many.arrayBuffer() }

    bench(m"Fill a buffer from an array of 8 integers, twice")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.many.bulkSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.many.bulkBuffer() }

    bench(m"Sort a buffer of 8 integers in place")
      ( target = 1*Second,
        baseline = Buffered.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Buffered):
        case Buffered.Buffer => '{ proscenium.SequenceBenchmarks.many.sortSequence() }
        case Buffered.Stdlib   => '{ proscenium.SequenceBenchmarks.many.sortBuffer() }

    bench(m"Replace one in sixteen of a million integers in place")
      ( target = 1*Second,
        baseline = Edited.Stdlib,
        comparison = Baseline(compare = Min) )

    . over(Edited):
        case Edited.Thawed => '{ proscenium.SequenceBenchmarks.many.editSequence() }
        case Edited.Stdlib => '{ proscenium.SequenceBenchmarks.many.defineStdlib() }
