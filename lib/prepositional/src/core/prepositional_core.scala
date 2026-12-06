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
package prepositional

object Prepositional

// Domainal
infix type across [refined <: { type Domain }, domain] = refined { type Domain = domain }

// Operable
infix type by [refined <: { type Operand }, operand] = refined { type Operand = operand }

// Original
infix type from [refined <: { type Origin }, origin] = refined { type Origin = origin }

// Formal. The `form` parameter admits any kind, so a `Form` member declared `<: AnyKind` (as in
// `Convertible`) can be refined with an unapplied constructor: `self is Convertible in Map`.
infix type in [refined, form <: AnyKind] = refined { type Form = form }

// Resultant
infix type to [refined <: { type Result }, result] = refined { type Result = result }

// Topical. As with `in`, the `topic` parameter admits any kind, so a `Topic` member declared
// `<: AnyKind` can be refined with an unapplied constructor: `Type of List`. The bound refines
// `Any`, and not `AnyRef` as a bare `{ type Topic }` would, so that an opaque type which is not
// known to be a reference — Gigantism's `Term` — can be given a bound that has the member and is
// not an intersection.
infix type of [refined <: Any { type Topic <: AnyKind }, topic <: AnyKind] =
  refined { type Topic = topic }

// Planar
infix type on [refined <: { type Plane }, plane] = refined { type Plane = plane }

// Targetable
infix type onto [refined <: { type Target }, target] = refined { type Target = target }

// Transportive
infix type over [refined, transport] = refined { type Transport = transport }

// Contrastive
infix type against [refined <: { type Contrast }, contrast] = refined { type Contrast = contrast }

// Limited
infix type under [refined <: { type Limit }, limit] = refined { type Limit = limit }

// Locative
infix type at [refined <: { type Locus }, locus] = refined { type Locus = locus }
