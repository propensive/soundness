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

import scala.caps

import anticipation.*
import contingency.*
import fulminate.*
import gesticulate.*
import gossamer.*
import prepositional.*
import rudiments.*
import telekinesis.*
import turbulence.*
import vacuous.*
import errorDiagnostics.stackTracesDiagnostics

object Acceptable:
  // Honestly tracked: the instance retains its resolution-scoped tactic.
  given multipart: (tactic: Tactic[Multipart.Error])
  =>  ( (Multipart is Acceptable)^{tactic, caps.any} ) = request =>
    mitigate:
      case _: MediaType.Error  => Multipart.Error(Multipart.Error.Reason.MediaType)
      case _: Truncation.Error => Multipart.Error(Multipart.Error.Reason.Truncated)

    . protect:
        val contentType = request.headers.contentType.head.or:
          abort(Multipart.Error(Multipart.Error.Reason.MediaType))

        if contentType.base == media"multipart/form-data" then
          val boundary = contentType.at(t"boundary").or:
            abort(Multipart.Error(Multipart.Error.Reason.MediaType))

          // The parts are lent from the request body as it arrives: a handler reads each
          // part's body before moving on to the next (see `gesticulate.Part`).
          // A handler's `Http.Request` is a pure view of the request (as `Http.Response` is,
          // where `Response.Protoresponse` seals a served response's body): the seal only
          // discharges the capture-polymorphic declared type of its `body` field.
          // [field-fresh-param] body field's capture-polymorphic declared type
          Multipart.parse(caps.unsafe.unsafeAssumePure(request.body), boundary)
        else
          abort(Multipart.Error(Multipart.Error.Reason.MediaType))

trait Acceptable extends Typeclass:
  def accept(request: Http.Request): Self
