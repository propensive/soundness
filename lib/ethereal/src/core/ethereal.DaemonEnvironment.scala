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
package ethereal

import java.lang as jl
import java.nio.charset as jnc

import ambience.*
import anticipation.*
import contingency.*
import gossamer.*
import rudiments.*
import vacuous.*
import murmuration.to

// The environment of the invocation which started this daemon. The launcher starts a daemon
// with a sanitized environment of its own — so that the daemon's state does not depend on who
// happened to start it — and sends the environment it was itself started with on the daemon's
// standard input, as the `ethereal.environment` property (set to `stdin`) announces: each entry
// `NAME=value`, ended by a NUL byte. It is held in memory, never written anywhere. Without the
// property (an older launcher, or a JVM run directly) this is the JVM's own environment, which is
// then the launching one.
//
// Few things want this rather than the invocation's environment, which arrives with each
// invocation; it is chosen explicitly, through `environments.daemonEnvironment`.
object DaemonEnvironment extends Environment:
  private lazy val map: Map[Text, Text] =
    val sent: Boolean = jl.System.getProperty("ethereal.environment") == "stdin"

    val content: Optional[Text] =
      if !sent then Unset
      else safely(String(jl.System.in.nn.readAllBytes().nn, jnc.StandardCharsets.UTF_8).tt)

    content.lay(environments.javaBaseEnvironment.entries.or(Map())): content =>
      content.cut(t"\u0000").map(_.cut(t"=", 2)).sweep:
        case List(name, value) => (name, value)

      . to[Map]

  // Reads the environment the launcher sent, if it has not been read already; the daemon does
  // this as it starts, since the launcher sends it only then.
  def capture(): Unit = map

  def variable(name: Text): Optional[Text] = map.at(name)
  override def entries: Optional[Map[Text, Text]] = map
