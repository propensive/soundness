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

// A queue of integers held unboxed, one of the same integers boxed, and the deque of the Java
// standard library.
enum Queued:
  case Unboxed, Boxed, Deque

// What a queue is used for, at three sizes: one which never outgrows its first array, one
// which doubles a few times, and one of a million. The rule is the roadmap's: no row of a
// queue slower than the deque's, beyond the noise of the run.
object QueueBenchmarks extends Suite("queue-bench", m"Queue benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  val tiny: QueueData = new QueueData(8)
  val few: QueueData = new QueueData(1024)
  val many: QueueData = new QueueData(1 << 20)

  def run(): Unit =
    assert(tiny.unsound.isEmpty, "the three ways of 8 integers disagree: "+tiny.unsound)
    assert(few.unsound.isEmpty, "the three ways of 1024 integers disagree: "+few.unsound)
    assert(many.unsound.isEmpty, "the three ways of a million integers disagree: "+many.unsound)

    val bench = Bench()

    bench(m"Pass 32 integers through a queue which holds 8")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.tiny.churnUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.tiny.churnBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.tiny.churnDeque() }

    bench(m"Fill a queue with 8 integers and empty it")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.tiny.drainUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.tiny.drainBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.tiny.drainDeque() }

    bench(m"Fill a queue of 8 integers at the front and empty it from the back")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.tiny.endsUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.tiny.endsBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.tiny.endsDeque() }

    bench(m"Pass 4096 integers through a queue which holds 1024")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.few.churnUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.few.churnBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.few.churnDeque() }

    bench(m"Fill a queue with 1024 integers and empty it")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.few.drainUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.few.drainBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.few.drainDeque() }

    bench(m"Fill a queue of 1024 integers at the front and empty it from the back")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.few.endsUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.few.endsBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.few.endsDeque() }

    bench(m"Pass four million integers through a queue which holds a million")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.many.churnUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.many.churnBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.many.churnDeque() }

    bench(m"Fill a queue with a million integers and empty it")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.many.drainUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.many.drainBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.many.drainDeque() }

    bench(m"Fill a queue of a million integers at the front and empty it from the back")
      ( target = 1*Second,
        baseline = Queued.Deque,
        comparison = Baseline(compare = Min) )

    . over(Queued):
        case Queued.Unboxed => '{ proscenium.QueueBenchmarks.many.endsUnboxed() }
        case Queued.Boxed   => '{ proscenium.QueueBenchmarks.many.endsBoxed() }
        case Queued.Deque   => '{ proscenium.QueueBenchmarks.many.endsDeque() }
