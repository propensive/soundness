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
┃    Soundness, version 0.63.0.                                                                    ┃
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
package denominative

import prepositional.*
import vacuous.*

// The bounding ordinals of any `Countable` value: `limit` is the exclusive upper bound (the ordinal
// one past the last element), and `ult`/`pen`/`ant` are the ultimate/penultimate/antepenultimate
// element ordinals (`Unset` when the value is too short). These are `Ordinal`-valued, so they live
// with denominative rather than rudiments. Each is *confined* to this value
// (`Ordinal in value.type`, like `within` and `extent`): the presence check is the range proof,
// so a subsequent deindexing returns a bare result. Sound for immutable receivers on stable
// paths; a mutable countable that shrinks after the brand is minted invalidates it.
extension [countable: Countable](inline value: countable)
  inline def limit: Ordinal = countable.size(value).z

// The receiver is not `inline`: an inline parameter is not an immutable path, so it cannot
// brand `Ordinal in value.type` (the same constraint as `confine` and `within`).
// `ult` adapts to what the receiver's type proves, like rudiments' `last`: on a `Populated`
// receiver the element exists, so the ordinal is minted without the check or the `Optional`.
extension [countable: Countable](value: countable)
  transparent inline def ult: Optional[Ordinal in value.type] =
    scala.compiletime.summonFrom:
      case _: (`countable` <:< Populated) =>
        Universal.cast[Ordinal in value.type]((countable.size(value) - 1).z)

      case _ =>
        if countable.size(value) >= 1
        then Universal.cast[Ordinal in value.type]((countable.size(value) - 1).z)
        else Unset

  inline def pen: Optional[Ordinal in value.type] =
    if countable.size(value) >= 2
    then Universal.cast[Ordinal in value.type]((countable.size(value) - 2).z)
    else Unset

  inline def ant: Optional[Ordinal in value.type] =
    if countable.size(value) >= 3
    then Universal.cast[Ordinal in value.type]((countable.size(value) - 3).z)
    else Unset
