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
package praxinoscope

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

import praxinoscope.Motif.Ranges

// The tests which need the JVM: the table of scripts is held to `Character.UnicodeScript`,
// which neither Scala.js nor Scala Native has.
object JvmTests extends Suite("re2-jvm", m"Praxinoscope tests against the JDK"):
  def run(): Unit =
    suite(m"Unicode scripts against the JDK"):
      // The table of scripts is praxinoscope's own, since Scala.js has no
      // `Character.UnicodeScript`; it is held here to the JDK's, script by script over every
      // code point. A JDK on a later Unicode fails these: regenerate the table
      // (`etc/generate-scripts.py`) from that version.
      val jdkScripts: List[java.lang.Character.UnicodeScript] =
        val values = java.lang.Character.UnicodeScript.values.nn

        def recur(index: Int, done: List[java.lang.Character.UnicodeScript])
        :   List[java.lang.Character.UnicodeScript] =
          if index < 0 then done else recur(index - 1, values(index).nn :: done)

        recur(values.length - 1, Nil)

      test(m"The table names every script the JDK has"):
        jdkScripts.filter: script =>
          Ranges.unicode(script.name.nn).absent
        . map(_.name.nn.tt)
      . assert(_ == Nil)

      test(m"Every script has the code points the JDK gives it"):
        // The JDK's own runs of one script, found in a single pass over the code points and
        // held last first, each as its end, its start and its script.
        def runs(symbol: Int, start: Int, script: Int, done: List[Int]): List[Int] =
          if symbol > Ranges.maxSymbol then symbol - 1 :: start :: script :: done else
            val next = java.lang.Character.UnicodeScript.of(symbol).nn.ordinal

            if next == script then runs(symbol + 1, start, script, done)
            else runs(symbol + 1, symbol, next, symbol - 1 :: start :: script :: done)

        val all = runs(1, 0, java.lang.Character.UnicodeScript.of(0).nn.ordinal, Nil)

        def spans(todo: List[Int], script: Int, done: List[Int]): List[Int] = todo match
          case hi :: lo :: `script` :: tail => spans(tail, script, lo :: hi :: done)
          case _ :: _ :: _ :: tail          => spans(tail, script, done)
          case _                            => done

        jdkScripts.filter: script =>
          Ranges.unicode(script.name.nn).or(Ranges.empty).spans != spans(all, script.ordinal, Nil)
        . map(_.name.nn.tt)
      . assert(_ == Nil)
