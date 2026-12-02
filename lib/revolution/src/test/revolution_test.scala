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
package revolution

import soundness.*

object Tests extends Suite("manifest", m"Revolution Tests"):
  def run(): Unit =
    suite(m"Semantic version parsing tests"):
      val valid =
        List
          ( t"0.0.4",
            t"1.2.3",
            t"10.20.30",
            t"1.1.2-prerelease+meta",
            t"1.1.2+meta",
            t"1.1.2+meta-valid",
            t"1.0.0-alpha",
            t"1.0.0-beta",
            t"1.0.0-alpha.beta",
            t"1.0.0-alpha.beta.1",
            t"1.0.0-alpha.1",
            t"1.0.0-alpha0.valid",
            t"1.0.0-alpha.0valid",
            t"1.0.0-alpha-a.b-c-somethinglong+build.1-aef.1-its-okay",
            t"1.0.0-rc.1+build.1",
            t"2.0.0-rc.1+build.123",
            t"1.2.3-beta",
            t"10.2.3-DEV-SNAPSHOT",
            t"1.2.3-SNAPSHOT-123",
            t"1.0.0",
            t"2.0.0",
            t"1.1.7",
            t"2.0.0+build.1848",
            t"2.0.1-alpha.1227",
            t"1.0.0-alpha+beta",
            t"1.2.3----RC-SNAPSHOT.12.9.1--.12+788",
            t"1.2.3----R-S.12.9.1--.12+meta",
            t"1.2.3----RC-SNAPSHOT.12.9.1--.12",
            t"1.0.0+0.build.1-rc.10000aaa-kk-0.1",
            t"999999999999999999.999999999999999999.999999999999999999",
            t"1.0.0-0A.is.legal" )

      for version <- valid do
        test(m"Roundtrip $version"):
          import strategies.throwUnsafely
          version.as[Semver].encode
        . assert(_ == version)

      val invalid =
        List
          ( t"1",
            t"1.2",
            t"1.2.3-0123",
            t"1.2.3-0123.0123",
            t"1.1.2+.123",
            t"+invalid",
            t"-invalid",
            t"-invalid+invalid",
            t"-invalid.01",
            t"alpha",
            t"alpha.beta",
            t"alpha.beta.1",
            t"alpha.1",
            t"alpha+beta",
            t"alpha_beta",
            t"alpha.",
            t"alpha..",
            t"beta",
            t"1.0.0-alpha_beta",
            t"-alpha.",
            t"1.0.0-alpha..",
            t"1.0.0-alpha..1",
            t"1.0.0-alpha...1",
            t"1.0.0-alpha....1",
            t"1.0.0-alpha.....1",
            t"1.0.0-alpha......1",
            t"1.0.0-alpha.......1",
            t"01.1.1",
            t"1.01.1",
            t"1.1.01",
            t"1.2",
            t"1.2.3.DEV",
            t"1.2-SNAPSHOT",
            t"1.2.31.2.3----RC-SNAPSHOT.12.09.1--..12+788",
            t"1.2-RC-SNAPSHOT",
            t"-1.0.3-gamma+b7718",
            t"+justmeta",
            t"9.8.7+meta+meta",
            t"9.8.7-whatever+meta+meta",
            t"99999999999999999999999.999999999999999999.99999999999999999----RC-SNAPSHOT.12.09.1--------------------------------..12" )

      for version <- invalid do
        test(m"Parser rejects ${version.keep(20)}"):
          safely(version.as[Semver])
        . assert(_.absent)

    suite(m"Semantic version precedence"):
      test(m"Check that 1.0.0-alpha < 1.0.0-alpha.1"):
        v"1.0.0-alpha" < v"1.0.0-alpha.1"
      . assert(identity(_))

      test(m"Check that 1.0.0-alpha.1 < 1.0.0-alpha.beta"):
        v"1.0.0-alpha.1" < v"1.0.0-alpha.beta"
      . assert(identity(_))

      test(m"Check that 1.0.0-alpha.beta < 1.0.0-beta"):
        v"1.0.0-alpha.beta" < v"1.0.0-beta"
      . assert(identity(_))

      test(m"Check that 1.0.0-beta < 1.0.0-beta.2"):
        v"1.0.0-beta" < v"1.0.0-beta.2"
      . assert(identity(_))

      test(m"Check that 1.0.0-beta.2 < 1.0.0-beta.11"):
        v"1.0.0-beta.2" < v"1.0.0-beta.11"
      . assert(identity(_))

      test(m"Check that 1.0.0-beta.11 < 1.0.0-rc.1"):
        v"1.0.0-beta.11" < v"1.0.0-rc.1"
      . assert(identity(_))

      test(m"Check that 1.0.0-rc.1 < 1.0.0"):
        v"1.0.0-rc.1" < v"1.0.0"
      . assert(identity(_))

      test(m"Equal versions are not less than each other"):
        v"1.0.0" < v"1.0.0"
      . assert(_ == false)

      test(m"Equal prerelease versions are not less than each other"):
        v"1.0.0-alpha" < v"1.0.0-alpha"
      . assert(_ == false)

      test(m"Release is not less than its prerelease"):
        v"1.0.0" < v"1.0.0-alpha"
      . assert(_ == false)

      test(m"A version literal is the version it is written as"):
        v"1.2.3-rc.1+build.7"
      . assert(_ == safely(Semver(1, 2, 3, List(t"rc", 1L), List(t"build", 7L))))

      test(m"A version literal keeps its build metadata"):
        v"1.2.3-rc.1+build.7".build
      . assert(_ == List[Long | Text](t"build", 7L))

      test(m"A version with a number missing is reported where it is missing"):
        demilitarize(v"1.2").map: error =>
          (error.message, error.focus)
      . assert(_ == List((t"↯/s.97.1.1 the version is not valid: the string did not match the SemVer 2.0 grammar", "2")))

      test(m"A leading zero in a version is reported at the number"):
        demilitarize(v"1.02.3").map: error =>
          (error.message, error.focus)
      . assert(_ == List((t"↯/s.97.1.3 the version is not valid: a numeric identifier had a leading zero", "02")))

      test(m"An invalid character in a prerelease is reported at the character"):
        demilitarize(v"1.2.3-rc_1").map(_.focus)
      . assert(_ == List("_"))

    suite(m"Constructing a version"):
      test(m"A version of three numbers is constructed"):
        safely(Semver(1, 2, 3))
      . assert(_ == v"1.2.3")

      test(m"A constructed version needs a strategy for its error"):
        demilitarize(Semver(1, 2, 3))
      . assert(!_.nil)

      test(m"A negative number is refused"):
        safely(Semver(-1, 0, 0))
      . assert(_.absent)

      test(m"A negative number is refused for being negative"):
        import strategies.throwUnsafely
        import errorDiagnostics.emptyDiagnostics
        capture[Semver.Error](Semver(1, -2, 0)).reason
      . assert(_ == Semver.Error.Reason.Negative)

      test(m"An identifier with a character outside the grammar is refused"):
        safely(Semver(1, 0, 0, List(t"not valid!")))
      . assert(_.absent)

      test(m"An empty identifier is refused"):
        safely(Semver(1, 0, 0, List(t"")))
      . assert(_.absent)

      test(m"A numeric identifier with a leading zero is refused"):
        safely(Semver(1, 0, 0, Nil, List(t"007")))
      . assert(_.absent)

      test(m"A negative numeric identifier is refused"):
        safely(Semver(1, 0, 0, List(-1L)))
      . assert(_.absent)

    suite(m"Manifest attributes"):
      import manifestAttributes.*

      test(m"The manifest version is written without an argument"):
        Manifest(ManifestVersion()).entries
      . assert(_ == Map(t"Manifest-Version" -> t"1.0"))

      test(m"An implementation version is written from a version"):
        Manifest(ImplementationVersion(v"1.2.3")).entries
      . assert(_ == Map(t"Implementation-Version" -> t"1.2.3"))

      test(m"An implementation version is read as a version"):
        safely(Manifest(ImplementationVersion(v"1.2.3"))(ImplementationVersion))
      . assert(_ == v"1.2.3")

      test(m"A class path is written with spaces between its entries"):
        Manifest(ClassPath(List(t"lib/tempest.jar", t"lib/hamlet.jar"))).entries
      . assert(_ == Map(t"Class-Path" -> t"lib/tempest.jar lib/hamlet.jar"))

      test(m"A class path is read as its entries"):
        Manifest(Manifest.Entry(t"Class-Path", t"lib/tempest.jar  lib/hamlet.jar"))(ClassPath)
      . assert(_ == List(t"lib/tempest.jar", t"lib/hamlet.jar"))

      test(m"A sealed attribute is written and read as a boolean"):
        Manifest(Sealed(true))(Sealed)
      . assert(_ == true)

      test(m"A title is read as text"):
        Manifest(ImplementationTitle(t"The Tempest"))(ImplementationTitle)
      . assert(_ == t"The Tempest")

      test(m"A value of the wrong type is refused as the attribute's type"):
        demilitarize(MainClass(t"globe.Prompter")).map(_.message)
      . assert(_.exists(_.contains("Fqcn")))

      test(m"An attribute read as another type is refused as the attribute's"):
        demilitarize:
          val title: Optional[Int] =
            Manifest(ImplementationTitle(t"The Tempest"))(ImplementationTitle)
        . map(_.message)
      . assert(_.exists(_.contains("ImplementationTitle.Topic")))
