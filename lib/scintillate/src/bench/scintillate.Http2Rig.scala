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
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package scintillate

import anticipation.*
import contingency.*, strategies.throwUnsafely
import coaxial.*
import eucalyptus.*, logging.silentLogging
import gossamer.*
import parasite.*, probates.awaitProbate
import proscenium.*
import rudiments.*
import telekinesis.*
import vacuous.*
import webserverErrorPages.minimalErrorPage

// One server, started alone, for an external load generator: the measurement of issue #2791,
// which the in-process stress rows cannot make, since their client shares the server's cores.
// It is run from the bench assembly, and held to two processors. The assembly begins with a
// launcher script, which `java -cp` does not read past, so the script's 471 bytes are cut off:
//
//     ./mill scintillate.bench.assembly
//     tail -c +472 out/scintillate/bench/assembly.dest/out.jar > /tmp/bench.jar
//     keytool -genkeypair -alias bench -keyalg EC -groupname secp256r1 -dname CN=localhost \
//         -validity 3650 -storetype PKCS12 -keystore /tmp/bench.p12 -storepass changeit
//     java -XX:ActiveProcessorCount=2 -Xmx2g -cp /tmp/bench.jar \
//         scintillate.Http2Rig reactive 18443 /tmp/bench.p12 changeit
//     h2load -t4 -c64 -m32 -D10 --tls13-ciphers=TLS_AES_128_GCM_SHA256 -H 'x-request-id: 42' \
//         https://127.0.0.1:18443/bench
//
// The server is `reactive`, `virtual` or `platform` (Scintillate's front-ends) or `vertx`; the
// paths are `/bench`, `/json` and `/user/12345`. Without a keystore the port is cleartext, for
// `h2load` in its prior-knowledge mode (the default for an `http://` address). A profile of the
// running server comes from `asprof -e cpu -d 10 -f /tmp/profile.html <pid>` (or `-e wall`,
// `-e alloc`).
object Http2Rig:
  def main(arguments: scala.Array[String]): Unit =
    val server = if arguments.length > 0 then arguments(0) else "reactive"
    val port = if arguments.length > 1 then arguments(1).toInt else 18443
    val keystore = if arguments.length > 2 then arguments(2) else ""
    val password = if arguments.length > 3 then arguments(3) else ""

    server match
      case "vertx"    => RivalVertx.serve(port, keystore, password)
      case "reactive" => serve(port, keystore, password, Frontend.Reactive, threads.virtualThreads)
      case "virtual"  => serve(port, keystore, password, Frontend.ThreadPerConnection, threads.virtualThreads)
      case "platform" => serve(port, keystore, password, Frontend.ThreadPerConnection, threads.platformThreads)
      case other      => throw new java.lang.IllegalArgumentException(s"no server named $other")

    java.lang.System.out.println(s"$server on port $port, pid ${ProcessHandle.current.pid}")
    Thread.sleep(Long.MaxValue)

  private def serve
    ( port: Int, keystore: String, password: String, frontend: Frontend, threading: Threading )
  :   Unit =

    given Frontend = frontend
    given Threading = threading

    val tls: Optional[Tls] =
      if keystore.isEmpty then Unset else
        val bytes = java.nio.file.Files.readAllBytes(java.nio.file.Path.of(keystore))
        Tls.keyed(bytes.snapshot, password.tt)

    Thread.ofPlatform.daemon(true).start: () =>
      supervise:
        val service = SocketServer(port, tls = tls).handle(RivalScintillate.handler)
        HttpRivals.forever.await()
        service.cancel()
