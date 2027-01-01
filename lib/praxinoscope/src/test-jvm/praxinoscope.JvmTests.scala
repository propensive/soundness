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
  private def jdk: Boolean = java.lang.System.getProperty("java.vm.name", "").nn != "Dalvik"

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
        . map(_.name.nn)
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
        . map(_.name.nn)
      . assert(_ == Nil)

    suite(m"Differential against java.util.regex"):
      test(m"Agree on a corpus of patterns and inputs"):
        val patterns = List
          ( "a*b", "(a|b)*c", "[a-m]+", "a{2,4}", "(ab)+", "a?b?c?", "\\d+", "\\w+",
            "[^x]*x", "a(b|c)d", "(?:ab|cd)+", "x[0-9]{2}y", "a+b+c+", "(a?)(a?)aa",
            // The RE2 syntax added later. Only the constructs `java.util.regex` spells the
            // same way are listed: RE2's POSIX classes (`[[:alpha:]]`) have no `java.util.regex`
            // equivalent — Java writes those `\\p{Alpha}` — and RE2's bare script names
            // (`\\p{Greek}`) are `\\p{IsGreek}` there, so including either would compare
            // two different languages rather than two implementations of one. Both are
            // covered directly in the "POSIX and Unicode classes" suite.
            "\\p{Lu}+", "\\p{L}+", "\\P{L}+", "[\\p{Lu}0-9]+", "\\Qa.b\\E",
            "\\Qa+\\Eb",
            "(?i)abc", "(?i)[a-m]+", "(?i)\\p{Lu}+", "a(?i)bc", "(?i:ab)c", "(?s).+",
            "(?i)mix", "(?i)WORDY1" )

        val inputs = List
          ( "", "a", "b", "ab", "abc", "aab", "aaab", "abab", "abababc", "aabb",
            "123", "x42y", "xyz", "aaaa", "abcd", "cdab", "wordy1", "mix", "aax",
            "ABC", "AbC", "MIX", "Wordy1", "A1B", "a.b", "axb", "a+b", "\u00c5",
            "ABCdef", "A", "1", "a\nb" )

        var failures: List[Text] = Nil

        patterns.each: pattern =>
          val motif = Motif.parse(pattern)
          val rival = java.util.regex.Pattern.compile(pattern).nn

          inputs.each: input =>
            if motif.matches(input) != rival.matcher(input).nn.matches
            then failures = (pattern+" on "+input) :: failures

        failures

      . assert(_ == Nil)
