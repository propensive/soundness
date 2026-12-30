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
package parasite

// The module's other suites are not compiled with capture checking; this file opts in, and the
// import is part of the source text, so larceny's compilation of a `demilitarize` block sees it.
import scala.language.experimental.captureChecking

import soundness.*

import strategies.throwUnsafely

// `supervise` lends a `Monitor` to its block, and a task captures the monitor it was started
// under, so capture checking keeps every task within its supervisor.
object CaptureTests extends Suite("concurrency-capture", m"Task confinement tests") uses soundness.threads:
  def run(): Unit =
    test(m"a task cannot outlive its supervisor"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val task = supervise(async(6*7))
      . map(_.message)
    . assert(_.exists(_.contains("outlives its scope")))

    // The block's parameter is named in `supervise`'s signature, so the message names it and
    // not a synthetic `contextual$1` (#2565).
    test(m"the escape is reported as the monitor's"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val task = supervise(async(6*7))
      . map(_.message)
    . assert(_.exists(_.contains("Capability `monitor` outlives its scope")))

    test(m"a task awaited under its supervisor compiles"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val answer: Int = supervise(async(6*7).await())
    . assert(_ == Nil)

    // A collection may hold tasks, which capture their monitor (#2565).
    test(m"tasks in a list can each be awaited"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val answers: List[Int] = supervise(List(async(6), async(7)).map(_.await()))
    . assert(_ == Nil)

    // The handles of the combinators and of a daemon are tasks like any other: each captures
    // the monitor it was started under. `.sequence` on a list of tasks is parasite's own, not
    // mercator's: `Task` is no `Monad`, as a monad's type constructor is pure (#2698).
    test(m"a sequence of tasks cannot outlive its supervisor"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val task = supervise(List(async(6), async(7)).sequence)
      . map(_.message)
    . assert(_.exists(_.contains("capability `monitor` cannot flow into capture set")))

    test(m"a sequence awaited under its supervisor compiles"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val answers: List[Int] = supervise(List(async(6), async(7)).sequence.await())
    . assert(_ == Nil)

    test(m"a daemon cannot outlive its supervisor"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val handle = supervise(daemon(snooze(0.01*Second)))
      . map(_.message)
    . assert(_.exists(_.contains("outlives its scope")))

    test(m"a daemon attended under its supervisor compiles"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        supervise(daemon(snooze(0.01*Second)).attend())
    . assert(_ == Nil)

    test(m"tracked tasks in a list can be raced"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val winner: Int = supervise(List(async(6), async(7)).race())
      . map(_.message)
    . assert(_ == Nil)

    test(m"tracked tasks in a sequence can be raced"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val winner: Int = supervise(Sequence(async(6), async(7)).race())
      . map(_.message)
    . assert(_ == Nil)

    test(m"a task can be bound to a tracked task"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val answer: Int = supervise(async(6).bind(value => async(value*7)).await())
      . map(_.message)
    . assert(_ == Nil)

    // Cancellation is cooperative, so a task's handle is `Cancellable` only if its body is
    // `Relenting`: one which ends at a cancellation point, `relent` or `snooze` (#2458).
    test(m"a task whose body has no cancellation point has no cancel"):
      demilitarize:
        import probates.cancelProbate
        supervise(async(6*7).cancel())
      . map(_.message)
    . assert(_.exists(_.contains("cancel is not a member")))

    test(m"a task whose body ends in a relent can be cancelled"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        supervise(async(relent(6*7)).cancel())
    . assert(_ == Nil)

    test(m"a task whose body ends in a snooze can be cancelled"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        supervise(async(snooze(0.01*Second)).cancel())
    . assert(_ == Nil)

    test(m"a cancellable task is still a task of its result"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val answer: Int = supervise:
          val task: (Task[Int] & Cancellable)^ = async(relent(6*7))
          task.await()
    . assert(_ == Nil)

    test(m"a task of an ordinary body is a task of that body's type"):
      demilitarize:
        import threads.virtualThreads, probates.cancelProbate
        val answer: Int = supervise:
          val task: Task[Int]^ = async(6*7)
          task.await()
    . assert(_ == Nil)

    test(m"an ordinary value is not Relenting"):
      demilitarize:
        val forged: Relenting[Int] = 42
      . map(_.message)
    . assert(_.exists(_.contains("Relenting")))
