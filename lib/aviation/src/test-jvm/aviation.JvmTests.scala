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
package aviation

import soundness.*


import soundness.sortingAlgorithms.timsort
import languages.{de, en, es, fr}
import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import chronometries.unixChronometry
import proscenium.dysasymptotics.linearSize
import Rrule.Frequency

// The tests which need the JVM: those whose measure is `java.time`, which has its own copy of
// the Time Zone Database and its own code to read it with, and which nothing else has.
object JvmTests extends Suite("time-jvm", m"Aviation tests against java.time"):
  def run(): Unit =
    suite(m"The system timezone"):
      test(m"The system timezone is the platform's"):
        Timezone.system().name
      . assert(_ == java.time.ZoneId.systemDefault.nn.getId.nn.tt)

      test(m"The system timezone has the offset the platform has now"):
        val now = java.time.Instant.now().nn
        val theirs = java.time.ZoneId.systemDefault.nn.getRules.nn.getOffset(now).nn.getTotalSeconds
        Timezone.system().zone.at(now.getEpochSecond).offset == theirs
      . assert(_ == true)

    suite(m"The Time Zone Database against java.time"):
      def resource(path: String): Text =
        val stream = runtimeClass(JvmTests).getResourceAsStream(path).nn
        try scala.io.Source.fromInputStream(stream)(using scala.io.Codec.UTF8).mkString.tt
        finally stream.close()

      val database: Tzdb.Database = Tzdb.Database.bundled

      // Each zone of `tzdb.transitions`, with how many transitions the reference has for it,
      // and their digest.
      val reference: List[(Text, Int, Text)] =
        resource("/aviation/tzdb.transitions").cut(t"\n").filter: line =>
          !line.starts(t"#") && line.length > 0
        . map: line =>
            line.cut(t"\t").absolve match
              case name :: count :: hash :: _ => (name, count.as[Int], hash)

      def zone(name: Text): Tzdb.Zone = database.zone(name).or(Tzdb.Zone(name, Nil))

      // The JDK has its own copy of the database, and its own code to read it with. Wherever
      // the two releases say the same, what `Tzdb` works out and what `java.time` does must be
      // the same offset: at each transition from 1970 to 2025, and a second before it. The JDK
      // this was written with has release 2025b, and four zones have had their past changed
      // since: Baja California's 1970s (2025c), Moldova's changes since 2022 (2026a), and the
      // spring of 1992 in Colombia and of 1979 in Iran (2026d). An older JDK is not compared.
      test(m"java.time has the same offsets, but where the database has since changed"):
        val ids = java.time.ZoneId.getAvailableZoneIds.nn
        val release = java.time.zone.ZoneRulesProvider.getVersions("UTC").nn.lastKey.nn

        val revised: List[Text] =
          List(t"America/Bogota", t"America/Tijuana", t"Asia/Tehran", t"Europe/Chisinau")

        if release.compareTo("2025b") < 0 then Nil else reference.bind: (name, _, _) =>
          if !ids.contains(name.s) || revised.has(name) then Nil else
            val rules = java.time.ZoneId.of(name.s).nn.getRules.nn
            val ours: Tzdb.Zone = zone(name)

            def theirs(instant: Long): Int =
              rules.getOffset(java.time.Instant.ofEpochSecond(instant)).nn.getTotalSeconds

            def recur(todo: List[Long]): List[Text] = todo match
              case instant :: rest =>
                val offset: Int = ours.at(instant).offset
                if offset == theirs(instant) then recur(rest)
                else List(t"$name ${instant.show} ${offset.show} ${theirs(instant).show}")

              case _ =>
                Nil

            recur:
              ours.transitions(0L, 1767225600L)(1).bind: change =>
                List(change.instant - 1L, change.instant)
      . assert(_ == Nil)

      // The same, the other way about: a time on the clock, every 37 hours and 13 seconds of
      // the years 2000 to 2025, is a gap, an overlap or neither as `java.time` has it.
      test(m"java.time resolves times on the clock alike"):
        val release = java.time.zone.ZoneRulesProvider.getVersions("UTC").nn.lastKey.nn

        val names: List[Text] =
          List
            ( t"Europe/London", t"America/New_York", t"Australia/Lord_Howe", t"Asia/Kathmandu",
              t"Africa/Casablanca", t"Pacific/Apia", t"America/St_Johns", t"Antarctica/Troll",
              t"Europe/Dublin", t"America/Santiago", t"Pacific/Chatham", t"Asia/Gaza" )

        if release.compareTo("2025b") < 0 then Nil else names.filter: name =>
          val rules = java.time.ZoneId.of(name.s).nn.getRules.nn
          val ours: Tzdb.Zone = zone(name)

          def theirs(local: Long): Tzdb.Resolution =
            val time = java.time.LocalDateTime.ofEpochSecond(local, 0, java.time.ZoneOffset.UTC).nn

            rules.getTransition(time) match
              case null => Tzdb.Resolution.Unique(rules.getOffset(time).nn.getTotalSeconds)

              case transition =>
                val before: Int = transition.getOffsetBefore.nn.getTotalSeconds
                val after: Int = transition.getOffsetAfter.nn.getTotalSeconds

                if transition.isGap then Tzdb.Resolution.Gap(before, after)
                else Tzdb.Resolution.Overlap(before, after)

          def recur(local: Long): Boolean =
            if local >= 1767225600L then false
            else if ours.resolve(local) != theirs(local) then true
            else recur(local + 133213L)

          recur(946684800L)
      . assert(_ == Nil)
