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
package vacuous

import scala.compiletime

import soundness.*

object Tests extends Suite("optional", m"Vacuous Tests"):
  def run(): Unit =
    test(m"String is concrete"):
      val x = summon[String is Concrete]
    . assert()

    test(m"Abstract method type is not concrete"):
      demilitarize:
        def abstractType[notConcrete]: Unit =
          summon[notConcrete is Concrete]
      . map(_.message)
    . assert(_ == List(t"[↯/s.20.5] type notConcrete is abstract"))

    test(m"Unexpanded inlined abstract method type is not concrete"):
      demilitarize:
        inline def abstractType[notConcrete]: Unit =
          summon[notConcrete is Concrete]
      . map(_.message)
    . assert(_ == Nil)

    test(m"Expanded inlined abstract method type is not concrete"):
      demilitarize:
        inline def abstractType[notConcrete]: Unit =
          summon[notConcrete is Concrete]

        val x = abstractType[Int]

      . map(_.message)
    . assert(_ == Nil)

    test(m"Int and String are distinct types"):
      demilitarize:
        val x = compiletime.summonInline[Int is Distinct from String]

      . map(_.message)
    . assert(_ == Nil)

    test(m"Int and (Int | String) are not distinct types"):
      demilitarize:
        val x = compiletime.summonInline[Int is Distinct from (Int | String)]

      . map(_.message)
    . assert(!_.nil)

    test(m"String is not distinct from itself"):
      demilitarize:
        val x = compiletime.summonInline[String is Distinct from String]

      . map(_.message)
    . assert(!_.nil)

    test(m"Abstract type not proven distinct from String"):
      demilitarize:
        def cue[T]: Unit = infer[T is Distinct from String].unit
        cue[String]

      . map(_.message)
    . assert(_.has("[↯/s.20.5] type T is abstract"))

    test(m"Abstract type is not proven distinct from anything, e.g. Int"):
      demilitarize:
        def cue[T]: Unit = infer[T is Distinct from String].unit
        cue[Int]

      . map(_.message)
    . assert(_.has("[↯/s.20.5] type T is abstract"))

    test(m"Inline abstract type not distinct from Int"):
      demilitarize:
        inline def cue[T]: Unit =
          val x = infer[T is Distinct from String]

        cue[Int]

      . map(_.message)
    . assert(_ == Nil)

    test(m"Inline abstract type not distinct from String"):
      demilitarize:
        inline def cue[T]: Unit =
          val x = infer[T is Distinct from String]

        cue[String]

      . map(_.message)
    . assert(!_.nil)

    test(m"String is not distinct from String | Int"):
      demilitarize:
        inline def cue[T]: Unit =
          val x = infer[T is Distinct from (String | Int)]

        cue[String]

      . map(_.message)
    . assert(!_.nil)

    test(m"String singleton is not distinct from String"):
      demilitarize:
        inline def cue[T]: Unit =
          val x = infer[T is Distinct from (String | Int)]

        cue[""]

      . map(_.message)
    . assert(!_.nil)


    test(m"String singleton not distinct from another"):
      demilitarize:
        inline def cue[T]: Unit =
          val x = infer[T is Distinct from "hamlet"]

        cue[""]

      . map(_.message)
    . assert(_ == Nil)

    // `or` takes its receiver inline, to splice a default into a receiver which ends in an
    // `optimizable` call. A receiver which is any other inline call, as `Optional(…)` is, must
    // still be evaluated once: its argument may be an effect.
    test(m"The receiver of `or` is evaluated once when it is present"):
      val count = java.util.concurrent.atomic.AtomicInteger(0)

      def ghost(): String | Null =
        count.incrementAndGet()
        "Hamlet"

      val value: String = Optional(ghost()).or("nobody")
      (value, count.get())
    . assert(_ == ("Hamlet", 1))

    test(m"The receiver of `or` is evaluated once when it is absent"):
      val count = java.util.concurrent.atomic.AtomicInteger(0)

      def ghost(): String | Null =
        count.incrementAndGet()
        null

      val value: String = Optional(ghost()).or("nobody")
      (value, count.get())
    . assert(_ == ("nobody", 1))

    test(m"An element polled from a queue is the one `or` gives"):
      val queue = java.util.concurrent.ConcurrentLinkedQueue[String]()
      queue.add("Yorick")
      val value: String = Optional(queue.poll()).or("nobody")
      (value, queue.size)
    . assert(_ == ("Yorick", 0))

    test(m"The default of `or` is not evaluated when the receiver is present"):
      val count = java.util.concurrent.atomic.AtomicInteger(0)
      val present: Optional[String] = "Hamlet"

      val value: String = present.or:
        count.incrementAndGet()
        "nobody"

      (value, count.get())
    . assert(_ == ("Hamlet", 0))

    test(m"The default of `or` is evaluated once when the receiver is absent"):
      val count = java.util.concurrent.atomic.AtomicInteger(0)
      val absent: Optional[String] = Unset

      val value: String = absent.or:
        count.incrementAndGet()
        "nobody"

      (value, count.get())
    . assert(_ == ("nobody", 1))

    test(m"A receiver of nested inline calls is evaluated once"):
      val count = java.util.concurrent.atomic.AtomicInteger(0)

      def ghost(): String | Null =
        count.incrementAndGet()
        "Hamlet"

      val value: String = Optional(Optional(ghost()).or("nobody")).or("nothing")
      (value, count.get())
    . assert(_ == ("Hamlet", 1))
