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
package exoskeleton

import scala.quoted.Quotes

import anticipation.*
import fulminate.*
import gigantism.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*

object internal:
  // Reify a union of `Status` singleton types as the list of their values. Each member of the
  // union is a `TermRef` — the singleton type of the stable value the application declared —
  // so the status values are recovered by referring to those terms again. `Nothing`, the
  // instantiation when a block returns no status at all, contributes nothing.
  def admissible[result: Lucid](using Quotes): Term of (result is Status.Admissible) =
    def decompose(tpe: Type): List[Type] = tpe.dealias match
      case Type.Union(left, right) => decompose(left) + decompose(right)
      case other                   => List(other)

    // A status declared as `object CannotConnect extends Status(…)` appears in the union as a
    // `TypeRef` to its module class, and one referred to by a stable path as a `TermRef`; both
    // yield the term to refer to again. Any other `Termination` — `Exit` and its cases, or
    // `Nothing` when a block never returns normally — sets an exit code without a meaning to
    // document, and so contributes nothing. A non-singleton `Status` member has no value to
    // recover: it means the union has been widened (soundness#1811), so the error is raised
    // here rather than letting the statuses silently vanish from the documentation.
    val values: List[Term of Status] =
      decompose(Type[result]).distinct.bind: tpe =>
        if tpe =:= Type[Nothing] then Nil
        else if tpe <:< Type[Status] then
          val term = tpe.term.or:
            halt
              ( m"""
                  every status an execute block returns must be a singleton object extending
                  Status, but the result type includes ${tpe.show}, which is not a singleton.
                  Declare each status as a top-level object; if this type is Status itself, the
                  union of statuses has been widened (soundness#1811).
                """ )

          List(term.narrow[Status])

        else if tpe <:< Type[rudiments.Termination] then Nil
        else
          halt
            ( m"""
                an execute block must return a Termination, such as an Exit or a Status, but the
                result type includes ${tpe.show}, which is neither.
              """ )

    ' {
        new Status.Admissible:
          type Self = result
          def statuses: List[Status] = ${Term.list(values)}
      }
