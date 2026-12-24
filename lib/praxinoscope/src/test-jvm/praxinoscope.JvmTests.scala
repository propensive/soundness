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

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import praxinoscope.Motif.Ranges

// The tests which need the JVM: the table of scripts is held to `Character.UnicodeScript`,
// which neither Scala.js nor Scala Native has, and the engine to `java.util.regex`, which
// Scala.js makes of JavaScript's. Android has both classes, but they are ICU's, of another
// version of Unicode and with other rules, so nothing is measured against them there.
object JvmTests extends Suite("re2-jvm", m"Praxinoscope tests against the JDK"):
  private def jdk: Boolean = java.lang.System.getProperty("java.vm.name", "").nn.tt != t"Dalvik"

  def run(): Unit = if jdk then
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

    suite(m"Differential against java.util.regex"):
      test(m"Agree on a corpus of patterns and inputs"):
        val patterns = List
          ( t"a*b", t"(a|b)*c", t"[a-m]+", t"a{2,4}", t"(ab)+", t"a?b?c?", t"\\d+", t"\\w+",
            t"[^x]*x", t"a(b|c)d", t"(?:ab|cd)+", t"x[0-9]{2}y", t"a+b+c+", t"(a?)(a?)aa",
            // The RE2 syntax added later. Only the constructs `java.util.regex` spells the
            // same way are listed: RE2's POSIX classes (`[[:alpha:]]`) have no `java.util.regex`
            // equivalent — Java writes those `\\p{Alpha}` — and RE2's bare script names
            // (`\\p{Greek}`) are `\\p{IsGreek}` there, so including either would compare
            // two different languages rather than two implementations of one. Both are
            // covered directly in the "POSIX and Unicode classes" suite.
            t"\\p{Lu}+", t"\\p{L}+", t"\\P{L}+", t"[\\p{Lu}0-9]+", t"\\Qa.b\\E",
            t"\\Qa+\\Eb",
            t"(?i)abc", t"(?i)[a-m]+", t"(?i)\\p{Lu}+", t"a(?i)bc", t"(?i:ab)c", t"(?s).+",
            t"(?i)mix", t"(?i)WORDY1" )

        val inputs = List
          ( t"", t"a", t"b", t"ab", t"abc", t"aab", t"aaab", t"abab", t"abababc", t"aabb",
            t"123", t"x42y", t"xyz", t"aaaa", t"abcd", t"cdab", t"wordy1", t"mix", t"aax",
            t"ABC", t"AbC", t"MIX", t"Wordy1", t"A1B", t"a.b", t"axb", t"a+b", t"\u00c5",
            t"ABCdef", t"A", t"1", t"a\nb" )

        var failures: List[Text] = Nil

        patterns.each: pattern =>
          val motif = Motif.parse(pattern)
          val rival = java.util.regex.Pattern.compile(pattern.s).nn

          inputs.each: input =>
            if motif.matches(input) != rival.matcher(input.s).nn.matches
            then failures = (pattern.s+" on "+input.s).tt :: failures

        failures

      . assert(_ == Nil)
