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
package cosmopolite

import anticipation.*
import beneficence.*
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import spectacular.*
import vacuous.*

object Locale:
  // The text named a language which is not one of those a `Locale` was to be decoded as.
  case class Error(code: Text, supported: List[Text])(using Diagnostics)
  extends fulminate.Error(45, 1, 0)
    ( m"the language $code is not one of the supported languages: ${supported.join(t", ")}" )

  given encodable: [language] => Locale[language] is Encodable in Text = _.language.code

  given inspectable: [language, locale <: Locale[language]] => locale is Inspectable =
    locale => ("Locale("+locale.language.code.s+")").tt

  // A locale of any set of languages, each written as a type in `languages`, or as one which
  // has a value of the same name beside it. The languages are found from the type as the code
  // compiles.
  inline given decodable: [languages] => (tactic: Tactic[Error])
  =>  ( (Locale[languages] is Decodable in Text)^{tactic} ) =

    ${cosmopolite.internal.decodable[languages]('tactic)}

  // The decoder for a list of languages: the text is a BCP 47 language tag, of which only the
  // language is read, in any case. A language which is not in the list is an error, and is
  // then read as the first.
  def decoder[languages]
    ( first: Language { type Code >: languages }, more: List[Language { type Code >: languages }] )
    ( using tactic: Tactic[Error] )
  :   (Locale[languages] is Decodable in Text)^{tactic} =

    text =>
      val code = text.s.toLowerCase(java.util.Locale.ROOT).nn.replaceAll("[-_].*", "").nn.tt
      val supported = first :: more

      def unsupported: Locale[languages] =
        raise(Error(code, supported.map(_.code))) yet Locale(first)

      supported.find(_.code == code).lay(unsupported)(Locale(_))

case class Locale[-language](language: Language { type Code >: language }) extends Findable
