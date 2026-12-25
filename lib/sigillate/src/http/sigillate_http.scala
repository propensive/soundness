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
package sigillate

import anticipation.*
import contingency.*
import fulminate.*
import gesticulate.*
import gossamer.*
import hieroglyph.*
import jacinta.*
import prepositional.*
import spectacular.*
import telekinesis.*
import urticose.*
import vacuous.*
import zephyrine.*

// A JWS in its flattened JSON serialization is posted as `application/jose+json`, which is what
// ACME (RFC 8555 §6.2) requires of every request. It is at the top level, under a name of its
// own, because neither companion can hold it: `Jws.Flattened` is defined in `core`, which knows
// nothing of HTTP, and `Postable` in telekinesis, which knows nothing of JOSE.
given flattenedJwsPostable: (encoder: Codepage, formatting: Json.Formatting)
=>  Jws.Flattened is Postable =
  Postable(media"application/jose+json", value => value.in[Json].show.in[Data].stream)

// A key set from the URL its owner publishes it at — an identity provider's `jwks_uri`, or
// the `jku` of a header one has decided to trust. The request goes through whichever
// `Http.Client` is in scope; anything but a `200` carrying a key set is `Unavailable`.
extension (jwks: Jwks.type)
  def retrieve(url: HttpUrl)
    ( using Online, (Http.Event is Loggable)^, Http.Client onto Origin["http" | "https"] )
    ( using Tactic[Jose.Error], Diagnostics )
  :   Jwks =

    def unavailable(detail: Text): Jose.Error = Jose.Error(Jose.Error.Reason.Unavailable(detail))

    // A given, where a `protect` would have to return the response out of its block: the
    // response captures the connection it is read from.
    given connection: (Tactic[Connect.Error]^) = summon[Tactic[Jose.Error]].contramap:
      case Connect.Error(reason) => unavailable(t"the connection to $url failed")

    val response: Http.Response^ = url.fetch()

    response.status match
      case Http.Ok =>
        mitigate:
          case Parse.Error(_, _, _)  => unavailable(t"the response from $url was not JSON")
          case Truncation.Error(_)   => unavailable(t"the response from $url was cut short")
          case Json.Error(_)         => unavailable(t"the response from $url was not a key set")
          case Http.Error(status, _) => unavailable(t"$url answered with the status $status")

        . protect(response.receive[Json].as[Jwks])

      case status =>
        abort(unavailable(t"$url answered with the status $status"))
