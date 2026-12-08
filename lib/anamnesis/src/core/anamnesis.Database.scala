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

import beneficence.*
import contingency.*
import fulminate.*
import prepositional.*
import rudiments.*
import vacuous.*

object Database:
  sealed trait Relation[left, right]

  transparent inline def apply[relations <: Tuple](): Database of relations =
    val size = valueOf[Tuple.Size[relations]]
    Universal.cast[Database of relations](new Database(size))

  // DataError → Database.Error
  object Error:
    enum Reason(val number: Int) extends Clarification:
      case UnknownReference extends Reason(1)

    given communicable: Reason is Communicable =
      case Reason.UnknownReference => m"the value has not been stored in the database"

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(26, 1, reason.number)(m"the database operation failed because $reason")

class Database(size: Int) extends Findable:
  import Database.Relation

  // [synchronized] id counter var in non-Stateful Database class
  @scala.caps.unsafe.untrackedCaptures
  private var nextId: Int = 1

  def allocate[ref](): Ref of ref in this.type =
    Universal.cast[Ref of ref in this.type](nextId).also:
      nextId += 1

  type Topic <: Tuple
  type AllRelations = Tuple.Union[Topic]
  type Has[relation <: Relation[?, ?]] = relation <:< AllRelations

  private val mutex: Mutex = Mutex()
  // [synchronized] references map var in non-Stateful Database
  @scala.caps.unsafe.untrackedCaptures
  private var references: Map[Any, Ref] = Map()
  // [synchronized] dereferences map var in non-Stateful Database
  @scala.caps.unsafe.untrackedCaptures
  private var dereferences: Map[Ref, Any] = Map()

  // [synchronized] relations array field in non-Stateful Database
  @scala.caps.unsafe.untrackedCaptures
  private val relations: scala.Array[Map[Ref, Set[Ref]]] = scala.Array.fill(size)(Map())
  // [synchronized] corelations array field in non-Stateful Database
  @scala.caps.unsafe.untrackedCaptures
  private val corelations: scala.Array[Map[Ref, Ref]] = scala.Array.fill(size)(Map())

  def dereference[ref](ref: Ref of ref): ref = Universal.cast[ref](dereferences(ref))

  protected inline def relate[left, right]: Map[Ref, Set[Ref]] =
    relations(!![Topic].indexOf[left -< right])

  protected inline def corelate[left, right]: Map[Ref, Ref] =
    corelations(!![Topic].indexOf[left -< right])

  // The lookup, the allocation and the two writes happen under one lock: otherwise two threads
  // storing the same value could each find it absent and give it two references.
  inline def store[left](left: left): Ref of left in this.type =
    Universal.cast[Ref of left in this.type]:
      mutex:
        references(left).or:
          allocate[left]().tap: ref =>
            references = references.define(left, ref)
            dereferences = dereferences.define(ref, left)

  inline def ref[left](left: left): Ref of left in this.type raises Database.Error =
    Universal.cast[Ref of left in this.type]:
      references(left).lest(Database.Error(Database.Error.Reason.UnknownReference))


  inline def assign[left, right]
    ( left: Ref of left in this.type, right: Ref of right in this.type )
    ( using (left -< right) <:< Tuple.Union[Topic] )
  :   Unit raises Database.Error =

    val relationIndex = !![Topic].indexOf[left -< right]

    // A read-modify-write of a shared slot, so it holds the lock throughout.
    mutex:
      val relation = relate[left, right]
      val corelation = corelate[left, right]
      val relation2 = relation.define(left, relation(left).or(Set()) :+ right)
      val corelation2 = corelation.define(right, left)
      relations(relationIndex) = relation2
      corelations(relationIndex) = corelation2


  inline def lookup[left, right](left: Ref of left in this.type)
  :   Set[Ref of right in this.type] raises Database.Error =

    Universal.cast[Set[Ref of right in this.type]](relate[left, right](left).or(Set()))


  inline def unassign[left, right]
    ( left: Ref of left in this.type, right: Ref of right in this.type )
    ( using (left -< right) <:< Tuple.Union[Topic] )
  :   Unit raises Database.Error =

    val relationIndex = !![Topic].indexOf[left -< right]

    mutex:
      val relation = relate[left, right]
      val corelation = corelate[left, right]

      val relation2: Map[Ref, Set[Ref]] =
        relation.define(left, relation(left).let(_.except(Set(right))).or(Set()))

      val corelation2 = corelation.omit(right)
      relations(relationIndex) = relation2
      corelations(relationIndex) = corelation2
