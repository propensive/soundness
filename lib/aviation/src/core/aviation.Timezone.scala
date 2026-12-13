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

import java.time as jt
import java.util as ju

import anticipation.*
import beneficence.*
import contextual.*
import contingency.*
import distillate.*
import fulminate.*
import prepositional.*
import rudiments.*
import vacuous.*

object Timezone:
  private val ids: Set[Text] =
    (ju.TimeZone.getAvailableIDs.nn.iterator.map(_.nn).map(_.tt)).to(Set)

  def apply(name: Text): Timezone raises Timezone.Error = name.as[Timezone]

  // The zone the platform is set to, read each time since a program can change it. Its name is
  // the platform's own, so there is no name to check.
  def system(): Timezone = new Timezone(jt.ZoneId.systemDefault.nn.getId.nn.tt)

  // For the `tz"…"` and `ts"…"` macros, which have validated the name at expansion with the
  // same `ZoneId.of` check: the gate asserts that, and the generated code re-checks nothing.
  def unsafeFrom(name: Text)(using erased unsafe: Unsafe): Timezone = new Timezone(name)

  given decodable: Tactic[Timezone.Error] => Timezone is Decodable in Text = name =>
    try jt.ZoneId.of(name.s) yet new Timezone(name)
    catch case _: jt.zone.ZoneRulesException =>
      abort(Timezone.Error(name))

  given interpolable: Timezone is Interpolable:
    inline def interpolate[parts <: Tuple, origins <: Tuple]
      ( inline insertions: Any* )
    :   Timezone =

      ${aviation.internal.tzInterpolator[parts]('insertions)}

  // TimezoneError → Timezone.Error
  case class Error(name: Text)(using Diagnostics)
  extends fulminate.Error(73, 10, 0)(m"the name $name does not refer to a known timezone")

case class Timezone private(name: Text) extends Findable derives Discernible:
  def stdlib: jt.ZoneId = jt.ZoneId.of(name.s).nn
