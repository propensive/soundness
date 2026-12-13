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
package orthodoxy

import anticipation.*
import fulminate.*
import telekinesis.*
import urticose.*

object OAuth:
  // OAuthError → OAuth.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case Connection(url: HttpUrl, reason: Connect.Error.Reason) extends Reason(1)
      case InvalidJsonResponse                                   extends Reason(2)
      case UnexpectedHttpStatus(status: Http.Status)             extends Reason(3)
      case InsufficientPrivileges(scope: Text)                   extends Reason(4)
      case Unauthorized                                          extends Reason(5)
      case Other                                                 extends Reason(6)
      case Misconfigured(detail: Text)                           extends Reason(7)
      case Identity(detail: Text)                                extends Reason(8)

    import Reason.*

    given Reason is Communicable =
      case InvalidJsonResponse           => m"the token response was not valid JSON"
      case UnexpectedHttpStatus(status)  => m"the provider returned an unexpected status: $status"
      case InsufficientPrivileges(scope) => m"the user has not granted access to $scope"
      case Unauthorized                  => m"authorization was not granted"
      case Other                         => m"an unexpected error occurred"
      case Misconfigured(detail)         => m"the issuer is not configured for this: $detail"
      case Identity(detail)              => m"the ID token was not acceptable: $detail"

      case Connection(url, reason) =>
        m"could not connect to the OAuth provider at $url because $reason"

  case class Error(reason: OAuth.Error.Reason)(using Diagnostics)
  extends fulminate.Error(117, 1, reason.number)(m"OAuth failed because $reason")

  case class Scope(names: Text*):
    import anticipation.*
    import contingency.*
    import prepositional.*
    import rudiments.*

    def apply()(using authorization: Authorization of (? >: this.type))
    :   Authorization of this.type raises OAuth.Error =

      names.each: name =>
        if !authorization.scopes.has(name)
        then raise(OAuth.Error(OAuth.Error.Reason.InsufficientPrivileges(name)))

      authorization.of[this.type]


    type Check = Authorization of (? >: this.type)
