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

import anticipation.*
import contextual.*
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import spectacular.*
import vacuous.*

object Timezone:
  // The zones of `tz"…"` literals which have been asked something, by name: a literal
  // constructs its zone, once.
  private val embedded: Registry.Shared[Text, Tzdb.Zone] = Registry.Shared()

  // A zone of the contextual database, by any name it has there, or a fixed offset from UT,
  // written as `Z`, `+01:00`, `-0330` or `UTC+2`. The database is the release Soundness was
  // built with, unless another is given.
  def apply(name: Text)(using Tzdb.Database): Timezone raises Timezone.Error = name.as[Timezone]

  // A zone whose specification is at hand: one written in code, or read from other data.
  def apply(zone: Tzdb.Zone): Timezone = new Timezone(zone.name, () => zone)

  // The zone the platform is set to, read each time since a program can change it. Its name is
  // the platform's own. Where the database does not have it — as the bundled one has nothing
  // under Scala.js — all that is known of it is how far its clocks are from UT now, and the
  // zone is that offset, fixed, under the platform's name.
  def system()(using database: Tzdb.Database): Timezone =
    val name: Text = TzdbResources.system().or("UTC")

    database.zone(name).lay(fixed(name, TzdbResources.offset()))(apply(_))

  // A zone which is always so many seconds ahead of UT.
  private def fixed(name: Text, seconds: Int): Timezone =
    new Timezone(name, () => Tzdb.Zone(name, List(Tzdb.Era(seconds, name))))

  // The seconds ahead of UT a name stands for, if it is the name of an offset: `Z`; or a
  // sign, with or without `UTC`, `GMT` or `UT` before it, and then `h`, `hh`, `hh:mm`,
  // `hhmm`, `hh:mm:ss` or `hhmmss`, of no more than eighteen hours.
  private[aviation] def offset(name: String): Optional[Int] =
    val start: Int =
      if Primitive.startsWith(name, "UTC") || Primitive.startsWith(name, "GMT") then 3
      else if Primitive.startsWith(name, "UT") then 2
      else 0

    def digit(index: Int): Int =
      val value: Int = Primitive.codePointAt(name, index) - '0'
      if value < 0 || value > 9 then -1 else value

    // The figures after the sign, with any colons between pairs of them left out.
    def figures(index: Int, count: Int, total: Int): Optional[(Int, Int)] =
      if index >= name.length then (count, total)
      else if Primitive.codePointAt(name, index) == ':' then
        if count%2 == 0 && count > 0 && index + 1 < name.length
        then figures(index + 1, count, total)
        else Unset
      else
        val value: Int = digit(index)
        if value < 0 || count >= 6 then Unset else figures(index + 1, count + 1, total*10 + value)

    if name == "Z" then 0
    else if start >= name.length then Unset
    else
      val sign: Int = Primitive.codePointAt(name, start)

      if sign != '+' && sign != '-' then Unset else figures(start + 1, 0, 0).let: (count, total) =>
        val hours: Int = if count <= 2 then total else if count == 4 then total/100 else total/10000
        val minutes: Int = if count == 4 then total%100 else if count == 6 then total/100%100 else 0
        val seconds: Int = if count == 6 then total%100 else 0
        val size: Int = hours*3600 + minutes*60 + seconds

        if count == 0 || count == 3 || count == 5 || minutes > 59 || seconds > 59 || size > 18*3600
        then Unset
        else if sign == '-' then -size
        else size

  // For the `ts"…"` macros, which have checked at expansion that the name is that of an
  // offset: the gate asserts that, and the generated code checks nothing again.
  def unsafeFrom(name: Text)(using erased unsafe: Unsafe): Timezone =
    fixed(name, offset(name).or(0))

  // For the `tz"…"` macro, which has found the zone in the database at expansion, and passes
  // the code which constructs it: what it makes needs no database where it runs, and reads
  // nothing, so a program links only the zones it names. The zone is constructed when it is
  // first asked anything, and once for all the literals of its name: the gate asserts that
  // the zone is the one the database has under that name, which is what lets them share it.
  def unsafeEmbedded(name: Text)(zone: => Tzdb.Zone)(using erased unsafe: Unsafe): Timezone =
    new Timezone
      ( name,
        () => embedded: registry =>
          if !registry.defines(name) then registry(name) = zone
          registry.fetch(name, zone) )

  // A time zone is inspected as the definition of its zone, in the database's own notation.
  given inspectable: Timezone is Inspectable = _.zone.inspect

  given discernible: Timezone is Discernible = Discernible.by[Timezone](_.name)

  given decodable: (tactic: Tactic[Timezone.Error], database: Tzdb.Database)
  =>  Timezone is Decodable in Text = name =>

    offset(name).let(fixed(name, _)).or:
      database.zone(name).let(apply(_)).or(abort(Timezone.Error(name)))

  given interpolable: Timezone is Interpolable:
    inline def interpolate[parts <: Tuple, origins <: Tuple]
      ( inline insertions: Any* )
    :   Timezone =

      ${aviation.internal.tzInterpolator[parts]('insertions)}

  // TimezoneError → Timezone.Error
  case class Error(name: Text)(using Diagnostics)
  extends fulminate.Error(73, 10, 0)(m"the name $name does not refer to a known timezone")

// A time zone: a name, and the specification of what its clocks have shown, and will, which
// is worked out from when it is first asked. Two zones of one name are the same zone.
final class Timezone private(val name: Text, specification: () => Tzdb.Zone):
  lazy val zone: Tzdb.Zone = specification()

  // The platform's own zone of this name, where the platform is one which has `java.time`.
  def stdlib: jt.ZoneId = jt.ZoneId.of(name).nn
