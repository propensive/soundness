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
package scintillate

import java.net as jn

import com.sun.net.httpserver as csnh

import anticipation.*
import anticipation.Log
import beneficence.*
import contingency.*
import digression.*
import fulminate.*
import parasite.*
import rudiments.*
import telekinesis.*
import turbulence.*
import urticose.*

object Httpd:
  trait ErrorPage extends Findable:
    def handle(throwable: Throwable, request: Http.Request^): Http.Response

  // HttpServerEvent → Httpd.Event
  object Event:
    given communicable: Event is Communicable =
      case Received(request)            => m"received the request $request"
      case Processed(request, duration) => m"processed the request $request in ${duration}ms"
      case BrokenStream(length)         => m"sending the response was aborted after $length"
      case ConnectionFailed(error)      => m"the connection handler failed: ${error.message}"

  enum Event:
    case Received(request: Http.Request) extends Event, Log.Network, Log.Protocol
    case Processed(request: Http.Request, duration: Long) extends Event, Log.Network
    case BrokenStream(length: Memory) extends Event, Log.Network
    // Qualified: the sibling `Httpd.Error` would otherwise capture this bare name,
    // since a member of the enclosing object outranks a wildcard import.
    case ConnectionFailed(error: fulminate.Error) extends Event, Log.Network

  // Httpd.Error → Httpd.Error
  case class Error(port: Int)(using Diagnostics)
  extends fulminate.Error(116, 1, 0)(m"could not start an HTTP server on port $port")

case class Httpd(port: Int, local: Boolean = true)(using errorPage: Httpd.ErrorPage)
extends RequestServable:
  // The `Frontend` given is accepted for `RequestServable` uniformity and ignored:
  // the JDK backend has one engine.
  def handle(handler: (connection: Http.Connection) ?=> Http.Response^{connection})
    ( using Monitor, Probate )
    ( using (Httpd.Event is Loggable)^, Tactic[Httpd.Error] )
    ( using Frontend )
  :   Service^ =

    def handle(exchange: csnh.HttpExchange | Null): Unit =
      try
        recover:
          case Truncation.Error(length) =>
            Log.warn(Httpd.Event.BrokenStream(length))

          case error @ Hostname.Error(_, _) =>
            Log.warn(Httpd.Event.ConnectionFailed(error))

            try
              exchange.nn.sendResponseHeaders(400, -1)
              exchange.nn.close()
            catch case NonFatal(_) => ()

        . protect:
            val connection = Connections(exchange.nn)

            connection.respond:
              try handler(using connection) catch case Survivable(throwable) =>
                errorPage.handle(throwable, connection)

      catch case NonFatal(exception) =>
        Log.fail(Httpd.Event.ConnectionFailed(fulminate.Error(exception)))

    def startServer()(using Tactic[Httpd.Error]): com.sun.net.httpserver.HttpServer =
      try
        val host = if local then "localhost" else "0.0.0.0"
        val httpServer = csnh.HttpServer.create(jn.InetSocketAddress(host, port), 0).nn
        httpServer.createContext("/").nn.setHandler(handle(_))
        httpServer.setExecutor(java.util.concurrent.Executors.newVirtualThreadPerTaskExecutor())
        httpServer.start()
        httpServer
      catch
        case error: jn.BindException => abort(Httpd.Error(port))

    val cancel: Promise[Unit] = Promise[Unit]()
    val server = startServer()
    val asyncTask = async(cancel.attend() yet server.stop(1))

    Service(() => safely(cancel.fulfill(())), server.getAddress.nn.getPort)
