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

import java.io as ji

import scala.scalanative.posix.time as ctime
import scala.scalanative.posix.timeOps.*
import scala.scalanative.unsafe.*

import anticipation.*
import vacuous.*

// What `Tzdb` asks of the platform, where the platform is Scala Native: the files of the Time
// Zone Database are resources, embedded in the executable, as they are on the JVM; but there
// is no `java.time` to say which zone the machine is set to, so that is asked of the
// environment, the operating system and the C library. `core-jvm` has this object for the JVM.
private[aviation] object TzdbResources:
  // A file of the database, by its name there, if there is one.
  def read(name: Text): Optional[Text] =
    Optional(runtimeClass(this).getResourceAsStream("/aviation/tzdb/"+name)).let: stream =>
      try scala.io.Source.fromInputStream(stream)(using scala.io.Codec.UTF8).mkString
      finally stream.close()

  // The name of the zone the platform is set to, read each time, since a program can change it:
  // what `TZ` names, as the C library would read it, or else the zone whose file
  // `/etc/localtime` is a link to.
  def system(): Optional[Text] = Optional(System.getenv("TZ")).let(named(_)).or(linked())

  // `TZ` may begin with a colon, and names UTC when it is empty
  private def named(variable: String): Text =
    val name: String =
      if Primitive.startsWith(variable, ":") then Primitive.substring(variable, 1) else variable

    if Primitive.isEmpty(name) then "UTC" else name

  private def linked(): Optional[Text] =
    try
      val path: String = ji.File("/etc/localtime").getCanonicalPath.nn
      val index: Int = Primitive.indexOf(path, "/zoneinfo/")
      if index < 0 then Unset else Primitive.substring(path, index + 10)
    catch case _: ji.IOException => Unset

  // How far the machine's clocks are ahead of UT now, in seconds: the difference between the
  // local time and the universal time the C library makes of the same instant, which are
  // never more than a day apart.
  def offset(): Int =
    val now: Ptr[ctime.time_t] = stackalloc[ctime.time_t]()
    val local: Ptr[ctime.tm] = stackalloc[ctime.tm]()
    val universal: Ptr[ctime.tm] = stackalloc[ctime.tm]()
    ctime.time(now)
    ctime.localtime_r(now, local)
    ctime.gmtime_r(now, universal)

    val days: Int =
      if local.tm_year != universal.tm_year
      then (if local.tm_year > universal.tm_year then 1 else -1)
      else local.tm_yday - universal.tm_yday

    days*86400 + (local.tm_hour - universal.tm_hour)*3600 + (local.tm_min - universal.tm_min)*60
    + (local.tm_sec - universal.tm_sec)
