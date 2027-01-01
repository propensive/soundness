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
package stratiform

import anticipation.*
import gossamer.*
import vacuous.*

import Tels.{Field, Polarity, Reference, Scalar, Struct}

// Hand-built TEL schema for the Polyvinyl `Tel.Provider` tests:
// a `Contact` record with a required `name` (String scalar), an
// optional `email` (String scalar), and a required `age` (identifier).
object ContactSchemaFixture:
  val tels: Tels = Tels(
    name     = "contact",
    document = Struct(
      members = Array(
        Field(Polarity.Implicit, Polarity.Implicit, "name",  Scalar(Array("string")),     Unset),
        Field(Polarity.Loose,    Polarity.Implicit, "email", Scalar(Array("string")),     Unset),
        Field(Polarity.Implicit, Polarity.Implicit, "age",   Scalar(Array("identifier")), Unset)),
      validators = Array.empty),
    layers   = Array.empty,
    sigil    = Unset,
    records  = Array.empty,
    scalars  = Array.empty,
    selects  = Array.empty)

// User-defined Tel.Provider with the polyvinyl `record` inline-macro
// entry point. Lives in its own file so its macro can be expanded
// without a cyclic dependency from the call-site test file.
object ContactRecords extends Tel.Provider(ContactSchemaFixture.tels)

// A second schema with a Flag-typed field for the boolean records test.
object FeatureSchemaFixture:
  val tels: Tels = Tels(
    name     = "feature",
    document = Struct(
      members    = Array
                    (Field(Polarity.Loose, Polarity.Implicit, "enabled", Tels.Flag, Unset)),
      validators = Array.empty),
    layers   = Array.empty,
    sigil    = Unset,
    records  = Array.empty,
    scalars  = Array.empty,
    selects  = Array.empty)

object FeatureRecords extends Tel.Provider(FeatureSchemaFixture.tels)

// A layered schema for the layer-provenance records test: `name` in the base, `email` in the
// layer `with-email`, so `email` reads as optional although the layer declares it required.
object LayeredSchemaFixture:
  val tels: Tels = Tels(
    name     = "layered",
    document = Struct(
      members    = Array(Field(Polarity.Implicit, Polarity.Implicit, "name", Scalar(Array("string")), Unset)),
      validators = Array.empty),
    layers   = Array(
      Tels.Layer(
        "with-email",
        Struct(
          members    = Array(Field(Polarity.Implicit, Polarity.Implicit, "email", Scalar(Array("string")), Unset)),
          validators = Array.empty),
        Array.empty, Array.empty, Array.empty)),
    sigil    = Unset,
    records  = Array.empty,
    scalars  = Array.empty,
    selects  = Array.empty)

object LayeredRecords extends Tel.Provider(LayeredSchemaFixture.tels)


// Nested and repeatable members: a required `name`, a repeatable `tag` scalar, a required and an
// optional reference to the `Person` record, and a repeatable one.
object TroupeSchemaFixture:
  val person: Tels.RecordDefinition = Tels.RecordDefinition(
    "Person",
    Array(
      Field(Polarity.Implicit, Polarity.Implicit, "name", Scalar(Array("string")),     Unset),
      Field(Polarity.Loose,    Polarity.Implicit, "part", Scalar(Array("identifier")), Unset)),
    Array.empty)

  val tels: Tels = Tels(
    name     = "troupe",
    document = Struct(
      members = Array(
        Field(Polarity.Implicit, Polarity.Implicit, "name",     Scalar(Array("string")), Unset),
        Field(Polarity.Implicit, Polarity.Loose,    "tag",      Scalar(Array("string")), Unset),
        Field(Polarity.Implicit, Polarity.Implicit, "director", Reference("Person"),     Unset),
        Field(Polarity.Loose,    Polarity.Implicit, "prompter", Reference("Person"),     Unset),
        Field(Polarity.Implicit, Polarity.Loose,    "player",   Reference("Person"),     Unset)),
      validators = Array.empty),
    layers   = Array.empty,
    sigil    = Unset,
    records  = Array(person),
    scalars  = Array.empty,
    selects  = Array.empty)

object TroupeRecords extends Tel.Provider(TroupeSchemaFixture.tels)

// Kebab-case names, a custom validator, an inline struct, and a select member
object ProfileSchemaFixture:
  val bio: Struct =
    Struct
      ( Array(Field(Polarity.Implicit, Polarity.Loose, "line", Scalar(Array("string")), Unset)),
        Array.empty )

  val tels: Tels = Tels(
    name     = "profile",
    document = Struct(
      members = Array(
        Field(Polarity.Implicit, Polarity.Implicit, "first-name", Scalar(Array("string")), Unset),
        Field(Polarity.Implicit, Polarity.Implicit, "handle",     Scalar(Array("handle")), Unset),
        Field(Polarity.Loose,    Polarity.Implicit, "bio",        bio,                      Unset),
        Tels.SelectRef(Polarity.Loose, Polarity.Implicit, "Status")),
      validators = Array.empty),
    layers   = Array.empty,
    sigil    = Unset,
    records  = Array.empty,
    scalars  = Array.empty,
    selects  = Array(Tels.SelectDefinition(
      name       = "Status",
      variants   = Array(
        Tels.Variant("active",   Tels.Flag),
        Tels.Variant("archived", Tels.Flag),
        Tels.Variant("note",     Scalar(Array("string")))),
      validators = Array.empty)))

object ProfileRecords extends Tel.Provider(ProfileSchemaFixture.tels)

// A user type for the custom `handle` validator, read through a given at the call site
case class Handle(name: Text) derives Discernible

// A required sigil, read by the provider's `sigil` reader
object SigilSchemaFixture:
  val tels: Tels = Tels(
    name     = "marks",
    document = Struct(
      members = Array(
        Field(Polarity.Implicit, Polarity.Implicit, "mark", Scalar(Array("sigil")), Unset)),
      validators = Array.empty),
    layers   = Array.empty,
    sigil    = Unset,
    records  = Array.empty,
    scalars  = Array.empty,
    selects  = Array.empty)

object SigilRecords extends Tel.Provider(SigilSchemaFixture.tels)
