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
package coaxial

// The module's other suites are not compiled with capture checking; this file opts in, and the
// import is part of the source text, so larceny's compilation of a `demilitarize` block sees it.
import scala.language.experimental.captureChecking

import soundness.*

import strategies.throwUnsafely

// A session lends its connection to a block, and capture checking confines the connection, and
// any stream which reads from it, to that block.
object CaptureTests extends Suite("sockets-capture", m"Socket session confinement tests") uses soundness.threads:
  def run(): Unit =
    // The `Connectable` for a TCP endpoint captures the `Online` permission, which a context
    // bound on the session instance did not admit (#2565).
    test(m"a TCP session compiles under capture checking"):
      demilitarize:
        import internetAccess.online, socketBackends.javaBaseSockets, codepages.utf8Codepage
        def reply(): Data =
          (ip"127.0.0.1" on Port[Tcp](8080)).session: connection ?=>
            connection.send(Stream(t"Who's there?".in[Data]))
            connection.source.memoize
    . assert(_ == Nil)

    test(m"a Unix domain socket session compiles under capture checking"):
      demilitarize:
        import socketBackends.javaBaseSockets, codepages.utf8Codepage
        def reply(): Data =
          Uds(t"/run/elsinore.sock").session: connection ?=>
            connection.send(Stream(t"Who's there?".in[Data]))
            connection.source.memoize
    . assert(_ == Nil)

    // The session instance of a TCP endpoint is resolved on each session's task: it retains
    // the `Online` permission and the logger, which a task may, and that task's own tactic.
    test(m"TCP sessions are managed under capture checking"):
      demilitarize:
        import internetAccess.online, socketBackends.javaBaseSockets, codepages.utf8Codepage
        import threads.virtualThreads, probates.awaitProbate

        def replies(): List[Data] = supervise:
          Manager[Endpoint[Tcp.Port]].scope: manager ?=>
            val castles = List(8080, 8081).map: port =>
              manager.open(ip"127.0.0.1" on Port[Tcp](port))

            castles.map: castle =>
              manager.request(castle): connection =>
                connection.send(Stream(t"Who's there?".in[Data]))
                connection.source.memoize
      . map(_.message.tt)
    . assert(_ == Nil)

    test(m"a connection's stream cannot leave its session"):
      demilitarize:
        import internetAccess.online, socketBackends.javaBaseSockets
        def reply() =
          (ip"127.0.0.1" on Port[Tcp](8080)).session: connection ?=>
            connection.source
      . map(_.message)
    . assert(_.exists(_.contains("outlives its scope")))
