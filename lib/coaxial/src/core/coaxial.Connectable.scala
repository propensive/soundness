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

import scala.caps

import contingency.*
import gigantism.*
import prepositional.*
import urticose.*
import vacuous.*

// Opens a persistent, bidirectional `Duplex` connection to an endpoint. The
// counterpart to `Serviceable` for protocols that keep a connection open and read
// and write concurrently (e.g. HTTP/2), rather than the single request/response
// exchange `Serviceable` models. The backend opens channels in blocking mode so a
// read loop parks in `read` instead of busy-polling, and applies socket options
// (and, for TCP, a local interface bind) before connecting.
object Connectable:
  // An instance over a connection which cannot fail to open — an endpoint whose duplex is
  // already in hand, say — from a plain function: the trait's `connect` declares an error, so
  // a lambda does not convert to it.
  def apply[self](lambda: (self, Optional[MacAddress]) -> Duplex): self is Connectable =
    new Connectable:
      type Self = self

      def connect(endpoint: self, interface: Optional[MacAddress]): Duplex raises Socket.Error =
        lambda(endpoint, interface)

  given uds: (backend: Socket.Backend, options: Every[Socket.Option.Domain])
  =>  Uds is Connectable:
    // A Unix-domain socket has no network interface, so `interface` is not applicable here.
    def connect(uds: Uds, interface: Optional[MacAddress])
    :   Duplex raises Socket.Error =

      backend.duplexDomain(uds, options.values.to(List))

  // Honestly tracked: the instance is resolvable only with `Online` permission, so it is a
  // capability carrying that evidence in its capture set.
  // Over every endpoint whose port is a TCP port, since `Self` is invariant and a port
  // literal is refined further: `ip"10.0.16.4" on tcp"8080"` is an `Endpoint` of a
  // `Port over Tcp of 8080`.
  given tcpEndpoint: [endpoint <: Endpoint[Tcp.Port]] => (online: Online)
  =>  ( backend: Socket.Backend, options: Every[Socket.Option.Tcp] )
  =>  ( (endpoint is Connectable)^{online, caps.any} ) =

    new Connectable:
      type Self = endpoint

      def connect(endpoint: endpoint, interface: Optional[MacAddress])
      :   Duplex raises Socket.Error =

        backend.duplexTcp(endpoint, interface, options.values.to(List))

trait Connectable extends Typeclass:
  def connect(endpoint: Self, interface: Optional[MacAddress]): Duplex raises Socket.Error
