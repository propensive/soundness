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
package superlunary

import anticipation.*
import austronesian.*
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import jacinta.*
import prepositional.*
import spectacular.*

import errorDiagnostics.stackTracesDiagnostics
import strategies.mitigation

object Stageable:
  // The failure of the marshalling boundary, and not of the staged code: a value could not be
  // read out of the form it crossed in. It is raised on both sides of the boundary, so it is
  // defined where a staged program can link it, on whichever platform that program runs; a
  // rig reports it as an error of its own.
  object Error:
    enum Reason(val number: Int) extends Clarification:
      case Form  extends Reason(1)
      case Value extends Reason(2)

    given Reason is Showable =
      case Reason.Form  => t"the form it crossed in could not be read"
      case Reason.Value => t"a value could not be read out of its transport"

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(121, 2, reason.number)
    ( m"a value could not cross to or from staged code because $reason" )

  given json: Stageable:
    type Transport = Json
    type Form = Text

    inline def deserialize(text: Text | Null): scala.Array[Object] =
      provide[Tactic[Stageable.Error]]:
        given jsonRemote: Stageable.Error mitigates Json.Error =
          error => Stageable.Error(Stageable.Error.Reason.Form)

        given parseRemote: Stageable.Error mitigates zephyrine.Parse.Error =
          error => Stageable.Error(Stageable.Error.Reason.Form)

        // `Json.decodable` is named explicitly rather than left to `provide`'s deferred
        // search: this inline body expands inside staged programs, where the search is
        // sensitive to sibling expansions and can land on an inapplicable derivation.
        scala.Array.from(text.nn.as[Json](using Json.decodable).as[List[Json]].stdlib)

    inline def serialize(value: scala.Array[Object]): Text =
      val roots = Array.from(value.iterator.map { obj => Json.unseal(Universal.cast[Json](obj)) })
      Json.ast(Json.Ast.arr(Universal.cast[Array[Any]](roots))).encode

    inline def embed[entity](value: entity): Json =
      provide[entity is Encodable in Json](value.in[Json])

    inline def extract[entity](json: Json): entity = provide[Tactic[Stageable.Error]]:
      given jsonRemote: Stageable.Error mitigates Json.Error =
        error => Stageable.Error(Stageable.Error.Reason.Value)

      provide[entity is Decodable in Json](json.as[entity])

  given pojo: Stageable:
    type Transport = Pojo
    type Form = scala.Array[Pojo]

    inline def deserialize(value: scala.Array[Pojo] | Null): scala.Array[Object] =
      Universal.cast[scala.Array[Object]](value)

    inline def serialize(value: scala.Array[Object]): scala.Array[Pojo] =
      Universal.cast[scala.Array[Pojo]](value)

    inline def embed[entity](value: entity): Pojo =
      infer[entity is Encodable in Pojo].encoded(value)

    inline def extract[entity](pojo: Pojo): entity =
      infer[entity is Decodable in Pojo].decoded(pojo)

trait Stageable extends Transportive, Formal:
  type Transport <: Object

  inline def embed[entity](value: entity): Transport
  inline def serialize(values: scala.Array[Object]): Form
  inline def deserialize(value: Form | Null): scala.Array[Object]
  inline def extract[entity](value: Transport): entity
