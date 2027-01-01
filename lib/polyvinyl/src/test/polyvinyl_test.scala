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
package polyvinyl

import soundness.*

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import proscenium.dysasymptotics.linearSize
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

case class Failures(reasons: List[Text])(using Diagnostics)
extends Error(m"${reasons.size} failures")

object Tests extends Suite("records", m"Polyvinyl tests"):
  // Every `TreeError` raised in `body`, in order, each under its own `venture`
  private inline def collect(inline body: Unit raises TreeError tracks Pointer): Failures =
    Validate[Failures, [r] =>> r raises TreeError, Pointer]
      ( Failures(Nil), { case TreeError(reason) => Failures(accrual.reasons :+ reason) } )
    . protect(body)

  val counts: Tree = Tree.Node(Map(
    "first"  -> Tree.Leaf("one"),
    "second" -> Tree.Leaf("2"),
    "third"  -> Tree.Items(List(Tree.Leaf("3"), Tree.Leaf("four"))),
    "kind"   -> Tree.Node(Map())))
  val percy: Tree = Tree.Node(Map(
    "name"   -> Tree.Leaf("Percy"),
    "size"   -> Tree.Leaf("12345"),
    "active" -> Tree.Leaf("yes"),
    "raw"    -> Tree.Leaf("x"),
    "extras" -> Tree.Leaf("")))

  val hal: Tree = Tree.Node(Map("name" -> Tree.Leaf("Hal")))

  val lear: Tree = Tree.Node(Map(
    "nickname" -> Tree.Leaf("Nuncle"),
    "aliases"  -> Tree.Items(List(Tree.Leaf("Lear"), Tree.Leaf("King"))),
    "partner"  -> Tree.Node(Map("name" -> Tree.Leaf("Cordelia"))),
    "pets"     -> Tree.Items(List(
      Tree.Node(Map("name" -> Tree.Leaf("Tray"))),
      Tree.Node(Map("name" -> Tree.Leaf("Blanch")))))))

  val estate: Tree = Tree.Node(Map(
    "owner" -> Tree.Node(Map(
      "name"    -> Tree.Leaf("Poins"),
      "address" -> Tree.Node(Map("city" -> Tree.Leaf("Messina"))))),
    "tags"  -> Tree.Items(List(
      Tree.Node(Map("label" -> Tree.Leaf("old"))),
      Tree.Node(Map("label" -> Tree.Leaf("large")))))))

  def run(): Unit =
    suite(m"Scalar fields"):
      test(m"a text field is read with its declared Text type"):
        PersonRecords.record(percy).name
      . assert(_ == "Percy")

      test(m"a field's result type may differ from its origin type"):
        val size: Int = PersonRecords.record(percy).size
        size
      . assert(_ == 5)

      test(m"a flag field is true when the field is present"):
        PersonRecords.record(percy).active
      . assert(_ == true)

      test(m"a flag field is false when the field is absent"):
        PersonRecords.record(hal).active
      . assert(_ == false)

      test(m"a field may return the raw origin value"):
        PersonRecords.record(percy).raw
      . assert(_ == Tree.Leaf("x"))

      test(m"a record retains its underlying data"):
        PersonRecords.record(percy).data
      . assert(_ == percy)

      test(m"selectDynamic dispatches on the field name"):
        Universal.cast[Text raises TreeError](PersonRecords.record(percy).selectDynamic("name"))
      . assert(_ == "Percy")

    suite(m"Member parameters"):
      test(m"a member's parameters reach the Intensional instance verbatim"):
        PersonRecords.record(percy).extras
      . assert(_ == List("alpha", "beta"))

      test(m"a record evaluates a field on every access"):
        val record = PersonRecords.record(percy)
        val before = TreeProvider.evaluations.get
        record.count
        record.count
        TreeProvider.evaluations.get - before
      . assert(_ == 2)

    suite(m"Nested records"):
      test(m"a nested member yields a nested record"):
        NestedRecords.record(estate).owner.name
      . assert(_ == "Poins")

      test(m"nested records nest again"):
        NestedRecords.record(estate).owner.address.city
      . assert(_ == "Messina")

      test(m"a repeated record member yields a list of records"):
        NestedRecords.record(estate).tags.map(_.label)
      . assert(_ == List("old", "large"))

      test(m"an absent list member yields an empty list"):
        NestedRecords.record(Tree.Node(Map())).tags
      . assert(_.nil)

    suite(m"Multiplicity"):
      test(m"an optional field is Unset when absent"):
        MultiplicityRecords.record(hal).nickname
      . assert(_ == Unset)

      test(m"an optional field is present when supplied"):
        MultiplicityRecords.record(lear).nickname
      . assert(_ == "Nuncle")

      test(m"an optional field has an Optional type"):
        val nickname: Optional[Text] = MultiplicityRecords.record(lear).nickname
        nickname
      . assert(_ == "Nuncle")

      test(m"a repeated scalar field is a list"):
        MultiplicityRecords.record(lear).aliases
      . assert(_ == List("Lear", "King"))

      test(m"an absent repeated field is an empty list"):
        MultiplicityRecords.record(hal).aliases
      . assert(_ == List())

      test(m"an optional record is Unset when absent"):
        MultiplicityRecords.record(hal).partner
      . assert(_.absent)

      test(m"an optional record is read when present"):
        MultiplicityRecords.record(lear).partner.let(_.name)
      . assert(_ == "Cordelia")

      test(m"a repeated record is a list of records"):
        MultiplicityRecords.record(lear).pets.map(_.name)
      . assert(_ == List("Tray", "Blanch"))

      test(m"a tuple carries optional and repeated elements"):
        val tuple = MultiplicityRecords.tuple(lear)
        (tuple.nickname, tuple.aliases, tuple.partner.let(_.name), tuple.pets.map(_.name))
      . assert(_ == ("Nuncle", List("Lear", "King"), "Cordelia", List("Tray", "Blanch")))

    suite(m"Unions and keyed members"):
      val shapes: Tree = Tree.Node(Map(
        "id"     -> Tree.Leaf("x1"),
        "tags"   -> Tree.Items(List(Tree.Leaf("a"), Tree.Leaf("b"))),
        "sizes"  -> Tree.Leaf("four"),
        "labels" -> Tree.Node(Map("k" -> Tree.Leaf("v"))),
        "owners" -> Tree.Node(Map("o" -> Tree.Node(Map("name" -> Tree.Leaf("Olga"))))),
        "rows"   -> Tree.Items(List(Tree.Items(List(Tree.Leaf("r1"))), Tree.Items(List())))))

      val shapes2: Tree = Tree.Node(Map(
        "id"   -> Tree.Node(Map("name" -> Tree.Leaf("n1"))),
        "tags" -> Tree.Leaf("solo")))

      test(m"a union reads the alternative matching the value's kind"):
        ShapeRecords.record(shapes).id match
          case text: Text => text
          case _: Record  => ""
      . assert(_ == "x1")

      test(m"a union's other alternative is a nested record"):
        ShapeRecords.record(shapes2).id match
          case text: Text => text
          case record: Record => Universal.cast[Text raises TreeError](record.selectDynamic("name"))
      . assert(_ == "n1")

      test(m"a union has the union of its alternatives' types"):
        val id: Text | Record = ShapeRecords.record(shapes).id
        id match
          case text: Text => text
          case _: Record  => ""
      . assert(_ == "x1")

      test(m"a repeated alternative reads as a list"):
        ShapeRecords.record(shapes).tags
      . assert(_ == List("a", "b"))

      test(m"a single alternative reads as one value"):
        ShapeRecords.record(shapes2).tags
      . assert(_ == "solo")

      test(m"an optional union reads Unset when absent"):
        ShapeRecords.record(shapes2).sizes
      . assert(_ == Unset)

      test(m"an optional union reads its alternative when present"):
        ShapeRecords.record(shapes).sizes
      . assert(_ == (4: Optional[Int | List[Int]]))

      test(m"a keyed value member reads as a map"):
        ShapeRecords.record(shapes).labels
      . assert(_ == Map("k" -> "v"))

      test(m"a keyed record member reads as a map of records"):
        ShapeRecords.record(shapes).owners.stdlib.map { (key, owner) => (key, owner.name) }
      . assert(_ == scala.collection.immutable.Map("o" -> "Olga"))

      test(m"an absent keyed member reads as an empty map"):
        ShapeRecords.record(shapes2).labels
      . assert(_.nil)

      test(m"a single-alternative union nests a multiplicity"):
        ShapeRecords.record(shapes).rows.map(_.join(","))
      . assert(_ == List("r1", ""))

      test(m"a tuple reads unions and maps too"):
        val tuple = ShapeRecords.tuple(shapes)
        val id = tuple.id match
          case text: Text => text
          case _          => ""
        (id, tuple.tags, tuple.labels)
      . assert(_ == ("x1", List("a", "b"), Map("k" -> "v")))

    suite(m"Independence"):
      test(m"records from the same specification are independent"):
        val a = PersonRecords.record(percy)
        val b = PersonRecords.record(hal)
        (a.name, b.name)
      . assert(_ == ("Percy", "Hal"))

      test(m"specifications coexist with distinct fields"):
        val title = TitleRecords.record(Tree.Node(Map("title" -> Tree.Leaf("Dr"))))
        (title.title, PersonRecords.record(percy).name)
      . assert(_ == ("Dr", "Percy"))

    suite(m"Named tuples"):
      test(m"a tuple has the specification's names and types, in order"):
        val tuple
        :   (name: Text, size: Int, active: Boolean, raw: Tree, extras: List[Text], count: Int) =
          PersonRecords.tuple(percy)

        tuple.name
      . assert(_ == "Percy")

      test(m"a tuple's elements are accessed by name"):
        PersonRecords.tuple(percy).size
      . assert(_ == 5)

      test(m"a tuple destructures positionally"):
        val (name, size, active, _, _, _) = PersonRecords.tuple(percy)
        (name, size, active)
      . assert(_ == ("Percy", 5, true))

      test(m"a tuple's underlying tuple is plain"):
        TitleRecords.tuple(Tree.Node(Map("title" -> Tree.Leaf("Dr")))).toTuple
      . assert(_ == Tuple1("Dr"))

      test(m"a nested node becomes a nested tuple"):
        NestedRecords.tuple(estate).owner.address.city
      . assert(_ == "Messina")

      test(m"a list member becomes a list of tuples"):
        NestedRecords.tuple(estate).tags.map(_.label)
      . assert(_ == List("old", "large"))

      test(m"a tuple evaluates each field once, when it is built"):
        val before = TreeProvider.evaluations.get
        val tuple = PersonRecords.tuple(percy)
        tuple.count
        tuple.count
        TreeProvider.evaluations.get - before
      . assert(_ == 1)

      test(m"an undeclared tuple element does not compile"):
        demilitarize(PersonRecords.tuple(Tree.Absent).nope)
      . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.NotAMember))

    suite(m"Failures through the caller's tactic"):
      test(m"a failing field raises through attempt, not by throwing"):
        attempt[TreeError](CountRecords.record(counts).first) match
          case Attempt.Failure(error) => error.reason
          case Attempt.Success(_)     => "read"
      . assert(_ == "not a number")

      test(m"a field which reads cleanly succeeds under attempt"):
        attempt[TreeError](CountRecords.record(counts).second) match
          case Attempt.Success(value) => value
          case Attempt.Failure(_)     => -1
      . assert(_ == 2)

      test(m"a union's unoffered kind raises through the tactic"):
        attempt[TreeError](CountRecords.record(counts).kind) match
          case Attempt.Failure(error) => error.reason
          case Attempt.Success(_)     => "read"
      . assert(_ == "its kind, node, is not one the union offers")

      test(m"every failing field of a record is collected"):
        val record = CountRecords.record(counts)

        collect:
          venture(record.first)
          venture(record.second)
          venture(record.third)
          venture(record.kind)
          ()
        . reasons
      . assert:
          _ == List
                ( "not a number",
                  "not a number",
                  "its kind, node, is not one the union offers" )

      test(m"a tuple's failing field raises through the tactic where it is built"):
        attempt[TreeError](CountRecords.tuple(counts)) match
          case Attempt.Failure(error) => error.reason
          case Attempt.Success(_)     => "built"
      . assert(_ == "not a number")

    suite(m"Compiletime checks"):
      test(m"an undeclared field does not compile"):
        demilitarize(PersonRecords.record(Tree.Absent).nope)
      . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.NotAMember))

      test(m"a field cannot be used at the wrong type"):
        demilitarize:
          val size: Text = PersonRecords.record(Tree.Absent).size
      . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.TypeMismatch))

      test(m"a missing Intensional instance is a compile error"):
        demilitarize(UnknownValueRecords.record(Tree.Absent))
      . assert(_.exists(_.message.contains("could not find an Intensional instance")))

      test(m"an instance is chosen by its exact label"):
        demilitarize(MiscasedRecords.record(Tree.Absent))
      . assert(_.exists(_.message.contains("with type Text")))

      test(m"an instance raising another error than the specification's is a compile error"):
        demilitarize(MismatchedRecords.record(Tree.Absent))
      . assert(_.exists(_.message.contains("not the specification's")))

      test(m"a nested record does not expose its parent's fields"):
        demilitarize(NestedRecords.record(Tree.Absent).owner.tags)
      . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.NotAMember))
