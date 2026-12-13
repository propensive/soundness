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
package jacinta


import soundness.*
import proscenium.dysasymptotics.linearAccess // the suite indexes small fixture lists


import codepages.utf8Codepage
import emailAddressInterfaces.soundnessEmailAddress
import errorDiagnostics.stackTracesDiagnostics
import strategies.throwUnsafely

object RecordsTests extends Suite("json-records", m"Jacinta records tests"):
  def run(): Unit =
    val record = test(m"Construct a new record"):

      val spec: Json =
        t"""{
          "name": "Jim",
          "active": true,
          "sub": { "date": "11/12/20" },
          "children": [
            {"height": 100, "weight": 0.8, "color": "green" },
            {"height": 9, "weight": 30.0, "color": "#ff0000"}
          ],
          "pattern": "a.b",
          "domain": "example.com",
          "email": "test@example.com",
          "tags": ["red", "green"],
          "address": { "city": "Tallinn" }
        }""".read[Json]

      RecordsExampleSchema.record(spec)
    .check()

    test(m"An array of strings is a list of Text"):
      record.tags
    . assert(_ == List(t"red", t"green"))

    test(m"An absent array is an empty list"):
      RecordsExampleSchema.record(t"""{"name": "Jo"}""".read[Json]).tags
    . assert(_ == List())

    test(m"A nested object is a record"):
      record.address.let(_.city)
    . assert(_ == t"Tallinn")

    test(m"An optional member of a nested object is Unset when absent"):
      record.address.let(_.postcode)
    . assert(_ == Unset)

    test(m"A record's data has the origin type"):
      val data: Json = record.data
      data(t"name").as[Text]
    . assert(_ == t"Jim")

    test(m"A field the schema does not declare does not compile"):
      demilitarize(RecordsExampleSchema.record(t"{}".read[Json]).nope)
    . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.NotAMember))

    test(m"A field cannot be read at the wrong type"):
      demilitarize:
        val name: Int = RecordsExampleSchema.record(t"{}".read[Json]).name
    . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.TypeMismatch))

    test(m"Get a text value"):
      record.name
    . assert(_ == t"Jim")

    test(m"Get an integer value"):
      record.age
    . assert(_ == Unset)

    test(m"Get an array value"):
      record.children
    . assert()

    test(m"Get the head of an array"):
      record.children.head
    . assert()

    test(m"Get a nested value"):
      record.children.head.let(_.weight)
    . assert(_ == (0.8: Optional[Double]))

    test(m"A bad pattern-checked value throws an exception"):
      capture[Json.Provider.Error]:
        // The blueprint error escapes `let`: the lambda runs eagerly on a present value.
        record.children.head.let(_.color)
    . assert
        ( _ == Json.Provider.Error
                  ( Json.Provider.Error.Reason.PatternMismatch(t"green", r"#[0-9a-f]{6}") ) )

    test(m"Get a color"):
      record.children.at(Sec).let(_.color)
    . assert(_ == t"#ff0000")

    test(m"Get a nested item value"):
      record.sub.date
    . assert(_ == t"11/12/20")

    test(m"Get a regex value"):
      record.pattern.matches(t"acb")
    . assert(identity)

    test(m"Get some values in a list"):
      capture:
        record.children.map { elem => elem.height }
    . assert(_ == Json.Provider.Error(Json.Provider.Error.Reason.IntOutOfRange(100, 1, 99)))

    test(m"Get a boolean value"):
      record.active
    . assert(_ == true)

    test(m"Get an absent optional boolean value"):
      record.verified
    . assert(_ == Unset)

    test(m"Get an absent optional string value"):
      record.nickname
    . assert(_ == Unset)

    test(m"Get an absent optional number value"):
      record.score
    . assert(_ == Unset)

    test(m"Get an email address"):
      record.email
    . assert(_ == email"test@example.com")

    test(m"Get an optional email address"):
      record.maybeEmail
    . assert(_ == Unset)

    val valid: Json =
      t"""{
        "name": "Jim",
        "active": true,
        "sub": { "date": "11/12/20" },
        "children": [{"height": 9, "weight": 30.0, "color": "#ff0000"}],
        "pattern": "a.b",
        "domain": "example.com",
        "email": "test@example.com"
      }""".read[Json]

    test(m"A tuple's elements follow the schema's order"):
      val (name, active, _, _, _, _, _, _, _, _, _, _, _, _) = RecordsExampleSchema.tuple(valid)
      (name, active)
    . assert(_ == (t"Jim", true))

    test(m"A nested array becomes a list of tuples"):
      RecordsExampleSchema.tuple(valid).children.head.let(_.color)
    . assert(_ == t"#ff0000")

    test(m"A fallible element has its successful type"):
      val email: EmailAddress = RecordsExampleSchema.tuple(valid).email
      email
    . assert(_ == email"test@example.com")

    test(m"An invalid element fails when the tuple is built"):
      val invalid: Json =
        t"""{
          "name": "Jim",
          "active": true,
          "sub": { "date": "11/12/20" },
          "children": [{"height": 100, "weight": 0.8, "color": "#ff0000"}],
          "pattern": "a.b",
          "domain": "example.com",
          "email": "test@example.com"
        }""".read[Json]

      capture[Json.Provider.Error](RecordsExampleSchema.tuple(invalid))
    . assert(_ == Json.Provider.Error(Json.Provider.Error.Reason.IntOutOfRange(100, 1, 99)))
