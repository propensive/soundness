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
package zephyrine

// A contextual toggle shared by the soundness parsers (`jacinta`, `ypsiloid`,
// `stratiform`, …) that record source positions. The default given is `Off`,
// so the generic `read`/`load` entry points parse without tracking and pay no
// cost. Bringing the `parsing.trackPositions` given into scope (see
// `zephyrine_core`) overrides that default with `On`, so the same `read` call
// produces a value carrying a `PositionIndex` — locatable through `Positionable`
// (`value.locate(path)`). Mirrors the default-off / import-on shape of `Lineation`.
// (Named `PositionTracking` rather than `Tracking` to avoid clashing with
// `contingency.Tracking` under `import soundness.*`.)
object PositionTracking:
  given default: PositionTracking = Off

  object On extends PositionTracking:
    def enabled: Boolean = true

  object Off extends PositionTracking:
    def enabled: Boolean = false

  private val setting: PositionTracking is Discernible =
    Discernible.by[PositionTracking](_.enabled)

  given discernible: [tracking <: PositionTracking] => (tracking is Discernible) =
    scala.Universal.cast[tracking is Discernible](setting)

// Not an `enum`, and to be asked whether it is `enabled` and not matched against `On`. A Scala.js
// or Scala Native program links what it may reach, and one which never makes an `On`, since it
// never imports `trackPositions`, then has only one answer to that question: the linker works it
// out, and leaves out the parsers which record positions. An `enum` makes all its cases when
// any is used, as a pattern makes the case it names, and either one links them all (#2815). Nor is
// it `sealed`, since the companion of a sealed type is its `Mirror`, whose `ordinal` matches
// against every case; the constructor is private so that there are no others.
//
// Only a full link (`fullLinkJS`) does so: a fast one checks that the setting is not null as part
// of the question, and keeps both answers.
abstract class PositionTracking private[zephyrine] ():
  def enabled: Boolean
