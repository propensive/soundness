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

import anticipation.*
import contingency.*
import gigantism.*
import prepositional.*
import turbulence.*
import urticose.*
import vacuous.*
import zephyrine.*

object Serviceable:
  given uds: (backend: Socket.Backend, tactic: Tactic[Truncation.Error])
  =>  ( options: Every[Socket.Option.Domain] )
  =>  ( (Uds is Serviceable)^{tactic, caps.any} ) = new Serviceable:
    type Self = Uds
    type Output = Data
    type Connection = backend.Exchange

    def connect(uds: Uds, interface: Optional[MacAddress])
    :   Connection raises Socket.Error =

      backend.dialDomain(uds, options.values.to(List))

    def transmit(connection: Connection, consume input: (Stream[Data] over Credit)^): Unit =
      backend.request(connection, input)

    def receive(connection: Connection): (Stream[Data] over Credit)^{this, caps.any} =
      backend.response(connection)

    def close(connection: Connection): Unit = backend.hangUp(connection)

  // This and `tcpPort` are over every refinement of a TCP port, which a port literal such as
  // `tcp"8080"` is, since `Self` is invariant.
  given tcpEndpoint: [endpoint <: Endpoint[Tcp.Port]] => Online
  =>  ( backend: Socket.Backend, tactic: Tactic[Truncation.Error] )
  =>  ( options: Every[Socket.Option.Tcp] )
  =>  ( (endpoint is Serviceable)^{tactic} ) = new Serviceable:
    type Self = endpoint
    type Output = Data
    type Connection = backend.Exchange

    def connect(endpoint: endpoint, interface: Optional[MacAddress])
    :   Connection raises Socket.Error =

      backend.dialTcp(endpoint, interface, options.values.to(List))

    def transmit(connection: Connection, consume input: (Stream[Data] over Credit)^): Unit =
      backend.request(connection, input)

    def close(connection: Connection): Unit = backend.hangUp(connection)

    def receive(connection: Connection): (Stream[Data] over Credit)^{this, caps.any} =
      backend.response(connection)

  given tcpPort: [port <: Tcp.Port]
  =>  ( backend: Socket.Backend, tactic: Tactic[Truncation.Error] )
  =>  ( options: Every[Socket.Option.Tcp] )
  =>  ( (port is Serviceable)^{tactic} ) = new Serviceable:
    type Self = port
    type Output = Data
    type Connection = backend.Exchange

    def connect(port: port, interface: Optional[MacAddress]): Connection raises Socket.Error =
      backend.dialTcpPort(port, interface, options.values.to(List))

    def close(connection: Connection): Unit = backend.hangUp(connection)

    def receive(connection: Connection): (Stream[Data] over Credit)^{this, caps.any} =
      backend.response(connection)

    def transmit(connection: Connection, consume input: (Stream[Data] over Credit)^): Unit =
      backend.request(connection, input)

trait Serviceable extends Routable:
  // A fresh pull endpoint over the connection's read side; single-use, like the
  // connection itself. The endpoint may retain this instance's capabilities (a
  // `Tactic[Truncation.Error]`), so the result is instance-relative rather than fresh.
  def receive(connection: Connection): (Stream[Data] over Credit)^{this, caps.any}
  def close(connection: Connection): Unit
