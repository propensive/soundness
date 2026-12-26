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

  // An atomic cell: `store` allocates under the database's lock, but a `Ref` made directly
  // does not take it, and two of those must not be given one number.
  private val nextId: Atomic[Int] = Atomic(1)

  def allocate[ref](): Ref of ref in this.type =
    Universal.cast[Ref of ref in this.type](nextId.ere(_ + 1))

  type Topic <: Tuple
  type AllRelations = Tuple.Union[Topic]
  type Has[relation <: Relation[?, ?]] = relation <:< AllRelations

  private val mutex: Mutex = Mutex()
  // Every table is a registry behind its own lock, written only while `mutex` is held: a
  // database grows by one entry at a time, and an immutable map would be copied for each.
  //
  // Values of every type are stored together, so they are keyed by their own `equals`.
  private val references: Registry.Shared[Any, Ref] =
    given stored: (Any is Discernible) =
      scala.Universal.cast[Any is Discernible](proscenium.Equatable.Universal)

    Registry.Shared()

  private val dereferences: Registry.Shared[Ref, Any] = Registry.Shared()

  // [synchronized] relations array field in non-Stateful Database
  @scala.caps.unsafe.untrackedCaptures
  private val relations: scala.Array[Registry.Shared[Ref, Set[Ref]]] =
    scala.Array.fill(size)(Registry.Shared())

  // [synchronized] corelations array field in non-Stateful Database
  @scala.caps.unsafe.untrackedCaptures
  private val corelations: scala.Array[Registry.Shared[Ref, Ref]] =
    scala.Array.fill(size)(Registry.Shared())

  def dereference[ref](ref: Ref of ref): ref = Universal.cast[ref](dereferences(_.at(ref)))

  protected inline def relate[left, right]: Registry.Shared[Ref, Set[Ref]] =
    relations(scala.compiletime.erasedValue[Topic].indexOf[left -< right])

  protected inline def corelate[left, right]: Registry.Shared[Ref, Ref] =
    corelations(scala.compiletime.erasedValue[Topic].indexOf[left -< right])

  // The lookup, the allocation and the two writes happen under one lock: otherwise two threads
  // storing the same value could each find it absent and give it two references.
  inline def store[left](left: left): Ref of left in this.type =
    Universal.cast[Ref of left in this.type]:
      mutex:
        references(_.at(left)).or:
          allocate[left]().tap: ref =>
            references(_(left) = ref)
            dereferences(_(ref) = left)

  inline def ref[left](left: left): Ref of left in this.type raises Database.Error =
    Universal.cast[Ref of left in this.type]:
      references(_.at(left)).lest(Database.Error(Database.Error.Reason.UnknownReference))


  inline def assign[left, right]
    ( left: Ref of left in this.type, right: Ref of right in this.type )
    ( using (left -< right) <:< Tuple.Union[Topic] )
  :   Unit raises Database.Error =

    // A read-modify-write of a shared slot, so it holds the lock throughout.
    mutex:
      // One reference joins the set, which is copied to take it.
      import proscenium.dysasymptotics.linearEdit
      val relation = relate[left, right]
      val related: Set[Ref] = relation(_.at(left)).or(Set()) :+ right
      relation(_(left) = related)
      corelate[left, right](_(right) = left)


  inline def lookup[left, right](left: Ref of left in this.type)
  :   Set[Ref of right in this.type] raises Database.Error =

    Universal.cast[Set[Ref of right in this.type]](relate[left, right](_.at(left)).or(Set[Ref]()))


  inline def unassign[left, right]
    ( left: Ref of left in this.type, right: Ref of right in this.type )
    ( using (left -< right) <:< Tuple.Union[Topic] )
  :   Unit raises Database.Error =

    mutex:
      val relation = relate[left, right]
      val related: Set[Ref] = relation(_.at(left)).let(_.except(Set(right))).or(Set())
      relation(_(left) = related)
      corelate[left, right](_.remove(right))
