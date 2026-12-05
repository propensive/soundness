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

import scala.annotation.*
import scala.quoted.{Expr, Quotes}

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gigantism.*
import jacinta.*
import parasite.*
import prepositional.*
import rudiments.*
import spectacular.*
import urticose.*
import vacuous.*

object internal:
  // The methods an interface declares which are annotated `@rpc`, or which override one
  // that is.
  private def rpcMethods[interface: Lucid](using Quotes): List[Symbol.Method] =
    val symbol = Type[interface].classSymbol.or:
      halt(m"${Type[interface].show} is not a trait or a class")

    symbol.ownMethods.filter: method =>
      List.concat(method.annotations, method.overridden.bind(_.annotations))
      . exists(_.tpe <:< Type[rpc])

  // The one clause of parameters which a remote method has.
  private def parametersOf(method: Symbol.Method)(using Quotes): List[Symbol.Field] =
    method.parameters match
      case clause :: more if List.nil(more) => clause

      case _ =>
        halt(112, 1, m"the method ${method.name} must have exactly one parameter list")

  private def resultOf(method: Symbol.Method)(using Quotes): Type = method.info match
    case Type.Method(_, result) => result

    case _ =>
      halt(m"the type of method ${method.name} has the unexpected type, ${method.info.show}")

  // The code which encodes an argument of a remote method as JSON.
  private def encoded(method: Symbol.Method, parameter: Symbol.Field, argument: Term)
    ( using Quotes )
  :   Term of Json =

    parameter.info.absolve match
      case '[param] =>
        val encoder = Term.summon[param is Encodable in Json].or:
          halt:
            m"""
              could not find a contextual ${Type[param is Encodable in Json].show} instance for
              parameter ${parameter.name} of ${method.name}
            """

        '{$encoder.encoded(${argument.narrow[param]})}

  def methodNames[interface: Lucid](using Quotes): Term of List[Text] =
    val names: List[Term of String] = rpcMethods[interface].map { method => Term(method.name.s) }

    // The names are quoted as plain strings and converted at runtime: quoting `Text` values
    // directly gives the expansion a result type whose opaque `Text` freshens against a
    // capture-checked expansion site.
    '{List(${Term.varargs[String](names)}*).map(_.tt)}

  // The dispatcher is a function, whose type captures, so it is an `Expr` and not a `Term`.
  def dispatcher[interface: Lucid](target: Term of interface)(using Quotes)
  :   Expr[Json => Optional[Json]] =

    val rpcMethods = this.rpcMethods[interface]

    ' {
        json =>
          import dynamicAccess.dynamicJson
          // Minted per dispatch, on the thread that runs it: the dispatcher is retained by a
          // task, so it may hold no tactic of its own, and a decode failure is caught by the
          // serving loop as an error response.
          given tactic: (Tactic[Json.Error]^) = ThrowTactic()

          (safely(json.method.as[Text]): @scala.unchecked) match
            case Unset =>
              JsonRpc.answer(json)
              Unset

            case method: Text =>
              val request = json.as[JsonRpc.Request]

              $ {
                  val cases: List[Term.Case] = rpcMethods.map: method =>
                    val arguments: List[Term] = List.head(method.parameters).map: parameter =>
                      // A `@bare` parameter is decoded from the whole `params` value; every other
                      // parameter is decoded from the like-named field of a `params` object.
                      val bare = parameter.annotations.exists(_.tpe <:< Type[bare])

                      parameter.info.absolve match
                        // Summon the schema-carrying `Json.Decodable` rather than a
                        // plain `Decodable in Json`: for a `Json`-typed parameter the
                        // latter is ambiguous between jacinta's carrier and
                        // distillate's universal `generic` identity decoder.
                        // The decoder is summoned inside the dispatcher, under its per-call
                        // tactic: one derived at expansion would retain whatever tactic the
                        // expansion site had, and the dispatcher may retain none.
                        case '[param] =>
                          val source =
                            if bare then '{request.params}
                            else '{request.params(${Term(parameter.name.s)})}

                          val argument: Term =
                            ' {
                                scala.compiletime.summonInline[param is Json.Decodable]
                                . decoded($source)
                              }

                          argument

                    val application = Term.Apply(target.select(method), arguments*)

                    val rhs: Term = resultOf(method).absolve match
                      case '[Unit]   => '{${application.narrow[Any]} yet Unset}

                      case '[result] =>
                        val encoder = Term.summon[result is Encodable in Json].or:
                          halt:
                            m"""
                              could not find a contextual
                              ${Type[result is Encodable in Json].show} instance for the
                              return type of ${method.name}
                            """

                        ' {
                            JsonRpc.Response
                              ( "2.0",
                                $encoder.encode(${application.narrow[result]}),
                                request.id )

                            . in[Json]
                          }

                    Term.Case(Pattern.Value(Term(method.name.s)), rhs)

                  // An unknown method is a fault the serving loop reports as an error response;
                  // the tactic is minted here, as the decoders' is, since the dispatcher may
                  // retain none.
                  val wildcard =
                    val rhs: Term =
                      ' {
                          abort(JsonRpc.Error(JsonRpc.Error.Reason.UnknownMethod))
                            ( using ThrowTactic() )
                        }

                    Term.Case(Pattern.Wildcard(), rhs)

                  Term.Match('method.term, List.append(cases, wildcard)).narrow[Optional[Json]]
                }
      }

  def remote[interface: Lucid](url: Term of HttpUrl)(using Quotes): Term of interface =
    val implementation = Term.implementation(Type[interface], rpcMethods[interface]):
      (method, arguments) =>
        val parameters = parametersOf(method)

        val entries: List[Term of (String, Json)] =
          arguments.zip(parameters).map: (argument, parameter) =>
            val entry: Term of (String, Json) =
              '{${Term(parameter.name.s)} -> ${encoded(method, parameter, argument)}}

            entry

        val result = resultOf(method)
        val notification = result =:= Type[Unit]
        val methodName: Term of Text = Term(method.name)

        // `Monitor`, `Probate` and `Online` are capabilities, which a `Term` cannot be known
        // exactly as
        Expr.summon[Monitor] match
          case Some(monitor) => Expr.summon[Probate] match
            case Some(probate) => Expr.summon[Online] match
              case Some(online) =>
                if notification then
                  ' {
                      val json = Map(${Term.varargs[(String, Json)](entries)}*).in[Json]

                      safely[Async.Error]:
                        JsonRpc.notification($url, $methodName, json)
                          ( using $monitor, $probate, $online )

                        . await()(using $monitor)

                      . yet (())
                    }
                else result.absolve match
                  case '[result] =>
                    val decoder = Term.summon[result is Json.Decodable].or:
                      halt:
                        m"""
                          a contextual ${Type[result is Decodable in Json].show} was not
                          found
                        """

                    ' {
                        val json = Map(${Term.varargs[(String, Json)](entries)}*).in[Json]

                        // An explicit throwing tactic rather than `unsafely`, as in
                        // `client` below: the await's failure throws in place for the
                        // caller of the generated method, which declares no tactic.
                        val tactic: ThrowTactic[Async.Error]^ = ThrowTactic()

                        val response =
                          JsonRpc.request($url, $methodName, json)
                            ( using $monitor, $probate, $online )

                          . await()(using $monitor)(using tactic)

                        $decoder.decoded(response)
                      }

              case _ => halt(112, 6, m"a contextual `Online` instance is required")

            case _ => halt(112, 3, m"a contextual `Probate` instance is required")

          case _ => halt(112, 4, m"a contextual `Monitor` instance is required")

    implementation.narrow[interface]

  def client[interface: Lucid](rpc: Term of JsonRpc)(using Quotes): Term of interface =
    val implementation = Term.implementation(Type[interface], rpcMethods[interface]):
      (method, arguments) =>
        val parameters = parametersOf(method)

        // A `@bare` parameter is sent as the whole `params` value, mirroring the dispatcher's
        // treatment of it; anything else is a member of a `params` object.
        val values: List[Term of Json] =
          arguments.zip(parameters).filter(_(1).annotations.exists(_.tpe <:< Type[bare])).map:
            (argument, parameter) => encoded(method, parameter, argument)

        val payload: Term of Json = values match
          case value :: more =>
            if List.nil(more) then value
            else halt(m"the method ${method.name} declares more than one `@bare` parameter")

          case _ =>
            val entries: List[Term of (String, Json)] =
              arguments.zip(parameters).map: (argument, parameter) =>
                val entry: Term of (String, Json) =
                  '{${Term(parameter.name.s)} -> ${encoded(method, parameter, argument)}}

                entry

            '{Map(${Term.varargs[(String, Json)](entries)}*).in[Json]}

        val result = resultOf(method)
        val methodName: Term of Text = Term(method.name)

        if result =:= Type[Unit] then '{JsonRpc.notification($rpc, $methodName, $payload)}
        else result.absolve match
          case '[result] => Expr.summon[Monitor] match
            case Some(monitor) =>
              // The tactics are constructed and passed explicitly rather than through
              // `unsafely: …`, whose block is a context function; each generated method would
              // re-elaborate that context-function type, and the fresh root capabilities minted
              // for its `ThrowTactic^`/`CanThrow` parameters are memoized from the first
              // method's expansion, so a later method's block fails to conform (upstream
              // #26547). A `ThrowTactic` throws in place — exactly `unsafely`'s behaviour for
              // a throwing tactic — so the semantics are unchanged. The result's decoder is
              // summoned here, under the call's own tactic: one derived at expansion would
              // retain the expansion site's, which a shared connection may not hold.
              ' {
                  val tactic: ThrowTactic[JsonRpc.Error]^ = ThrowTactic()
                  given decoding: (Tactic[Json.Error]^) = ThrowTactic()

                  val response =
                    JsonRpc.outcome(JsonRpc.call($rpc, $methodName, $payload))
                      ( using $monitor, tactic )

                  scala.compiletime.summonInline[result is Json.Decodable].decoded(response)
                }

            case None =>
              halt(m"a contextual `Monitor` instance is required")

    implementation.narrow[interface]
