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
package galilei

import anticipation.*
import contingency.*
import denominative.*
import gossamer.*
import nomenclature.*
import prepositional.*
import rudiments.*
import serpentine.*
import vacuous.*

object Windows:
  type Rules =
    MustNotContain["\\"] & MustNotContain["/"] & MustNotContain[":"] &
      MustNotContain["*"] & MustNotContain["?"] & MustNotContain["\""] & MustNotContain["<"] &
      MustNotContain[">"] & MustNotContain["|"] & MustNotEnd["."] & MustNotEnd[" "] &
      MustNotEqual[""] &
      // The device names, reserved in any case and with any extension
      MustNotBeReserved["CON"] & MustNotBeReserved["PRN"] & MustNotBeReserved["AUX"] &
      MustNotBeReserved["NUL"] & MustNotBeReserved["COM0"] & MustNotBeReserved["COM1"] &
      MustNotBeReserved["COM2"] & MustNotBeReserved["COM3"] & MustNotBeReserved["COM4"] &
      MustNotBeReserved["COM5"] & MustNotBeReserved["COM6"] & MustNotBeReserved["COM7"] &
      MustNotBeReserved["COM8"] & MustNotBeReserved["COM9"] & MustNotBeReserved["LPT0"] &
      MustNotBeReserved["LPT1"] & MustNotBeReserved["LPT2"] & MustNotBeReserved["LPT3"] &
      MustNotBeReserved["LPT4"] & MustNotBeReserved["LPT5"] & MustNotBeReserved["LPT6"] &
      MustNotBeReserved["LPT7"] & MustNotBeReserved["LPT8"] & MustNotBeReserved["LPT9"]

  inline given Windows is Nominative under Rules = !!

  inline given pathOnWindows: (Path on Windows) is Representative of Paths = !!

  given filesystem: Windows is Filesystem:
    type UniqueRoot = false

    val name: Text = "Windows"
    val separator: Text = "\\"
    val self: Text = "."
    val parent: Text = ".."

  given radical: Drive is Radical:
    type Plane = Windows
    def encode(drive: Drive): Text = t"${drive.letter}:\\"

  given eradicable: (tactic: Tactic[Path.Error]) => ((Drive is Eradicable on Windows)^{tactic}) =
    new Eradicable:
      type Self = Drive
      type Plane = Windows

      def decode(text: Text): Drive =
        if text.length >= 3 && text(Sec) == ':' && text(Ter) == '\\'
        then text.head.let(Drive(_)).or(abort(Path.Error(_.InvalidRoot, text)))
        else abort(Path.Error(_.InvalidRoot, text))

      def length(text: Text): Int = 3

sealed trait Windows extends Platform
