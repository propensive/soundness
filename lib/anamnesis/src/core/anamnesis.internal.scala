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
package anamnesis

import anticipation.*
import distillate.*
import prepositional.*

object internal:
  trait Dereferenceable extends Topical:
    type Form <: Database

  opaque type Ref <: Dereferenceable = Int & Dereferenceable
  opaque type Reference[+entity <: Entity] = Any

  object Reference:
    given encodable: [entity <: Entity: Referenceable] => (entity.Operand is Encodable in Text)

    =>  Reference[entity] is Encodable in Text =

      reference => Universal.cast[entity.Operand](reference.expose).encode

    given decodable: [entity <: Entity: Referenceable] => (entity.Operand is Decodable in Text)
    =>  Reference[entity] is Decodable in Text =

      _.as

    def apply[entity <: Entity](entity: Entity): Reference[entity] = entity.ref

  extension [entity <: Entity](reference: Reference[entity])
    def expose(using referenceable: entity is Referenceable): referenceable.Operand =

      Universal.cast[referenceable.Operand](reference)

    def apply[entity0 >: entity: Referenceable](): entity0 =
      entity0.lookup(Universal.cast[entity0.Operand](reference))

  object Ref:
    // For every refinement of `Ref`, since a reference is always held as a `Ref of entity in
    // database`, which `Ref is Discernible` alone does not match: a set of references could be
    // mapped, but not filtered, compared or used as keys.
    given discernible: [ref <: Ref] => (ref is Discernible) =
      Universal.cast[ref is Discernible](summon[Int is Discernible])

    def apply[ref](db: Database): Ref of ref in db.type = db.allocate[ref]()

  extension [ref, database <: Database](ref: Ref of ref in database)
    def apply()(using db: database): ref = db.dereference(ref)
