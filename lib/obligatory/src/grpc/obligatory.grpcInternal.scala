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
package obligatory

import scala.quoted.{Expr, Quotes}

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gigantism.*
import locomotion.*
import murmuration.*
import parasite.*
import prepositional.*
import proscenium.*
import telekinesis.*
import vacuous.*

object grpcInternal:
  // Derive a client stub for a service interface of `@rpc`-annotated methods. Each
  // method takes a single request message and returns either a response message
  // (unary) or a `Chain` of them (server-streaming); the generated body delegates to
  // `Grpc.Channel`, with the `:path` built from `service` and the method's own name.
  // The protobuf codecs and the call's error capabilities are summoned at the call
  // site, so `remote` must be invoked where they are in scope.
  def remote[interface: Lucid](channel: Term of Grpc.Channel, service: Term of Text)
    ( using Quotes )
  :   Term of interface =

    val symbol = Type[interface].classSymbol.or:
      halt(m"${Type[interface].show} is not a trait or a class")

    val rpcMethods = symbol.ownMethods.filter: method =>
      List.concat(method.annotations, method.overridden.bind(_.annotations))
      . exists(_.tpe <:< Type[rpc])

    val implementation = Term.implementation(Type[interface], rpcMethods): (method, arguments) =>
      val name: Term of Text = Term(method.name)

      // The call's error capabilities are captured from the `remote` call site, so
      // the derived methods can have the interface's plain (raises-free) signatures. A
      // `Tactic` and a `Monitor` are capabilities, which a `Term` cannot be known exactly as.
      def tactic[error <: Hazard: Lucid]: Expr[Tactic[error]] =
        Expr.summon[Tactic[error]] match
          case Some(tactic) => tactic
          case _            => halt(m"a contextual ${Type[Tactic[error]].show} is required")

      // Summoned at the expansion site, outside the quote: a `given Monitor` declared inside
      // the quote would resolve to itself and recurse.
      def monitorExpr: Expr[Monitor] = Expr.summon[Monitor] match
        case Some(monitor) => monitor
        case _             => halt(m"a contextual `Monitor` instance is required")

      def encoder[request: Lucid]: Term of (request is Encodable in Protobuf) =
        Term.summon[request is Encodable in Protobuf].or:
          halt(m"no ${Type[request is Encodable in Protobuf].show} instance was found")

      def decoder[response: Lucid]: Term of (response is Decodable in Protobuf) =
        Term.summon[response is Decodable in Protobuf].or:
          halt(m"no ${Type[response is Decodable in Protobuf].show} instance was found")

      def unsuitable: Nothing =
        halt:
          m"""
            every `@rpc` method in ${Type[interface].show} must take exactly one request
            parameter
          """

      val (parameter, argument) = (method.info, arguments) match
        case (Type.Method(parameter :: types, _), argument :: terms)
        if List.nil(types) && List.nil(terms) =>
          (parameter, argument)

        case _ =>
          unsuitable

      val result = method.info match
        case Type.Method(_, result) => result
        case _                      => unsuitable

      parameter.absolve match
        case '[request] =>
          val enc = encoder[request]
          val req = argument.narrow[request]

          result.absolve match
            case '[Chain[response]] =>
              val dec = decoder[response]

              ' {
                  given Monitor = ${monitorExpr}
                  given grpcTactic: Tactic[Grpc.Error] = ${tactic[Grpc.Error]}
                  given http2Tactic: Tactic[Http2.Error] = ${tactic[Http2.Error]}
                  given asyncTactic: Tactic[Async.Error] = ${tactic[Async.Error]}
                  given protobufTactic: Tactic[Protobuf.Error] = ${tactic[Protobuf.Error]}

                  $channel.serverStreaming[request, response]
                    (Grpc.Method($service, $name), $req)(using $enc, $dec)
                }

            case '[response] =>
              val dec = decoder[response]

              ' {
                  given Monitor = ${monitorExpr}
                  given grpcTactic: Tactic[Grpc.Error] = ${tactic[Grpc.Error]}
                  given http2Tactic: Tactic[Http2.Error] = ${tactic[Http2.Error]}
                  given asyncTactic: Tactic[Async.Error] = ${tactic[Async.Error]}
                  given protobufTactic: Tactic[Protobuf.Error] = ${tactic[Protobuf.Error]}

                  $channel.unary[request, response]
                    (Grpc.Method($service, $name), $req)(using $enc, $dec)
                }

    implementation.narrow[interface]
