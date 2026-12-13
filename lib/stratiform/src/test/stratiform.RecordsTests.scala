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
import contingency.*
import fulminate.*
import gossamer.*
import hieroglyph.*
import larceny.*
import polyvinyl.*
import prepositional.*
import murmuration.*
import denominative.*
import probably.*
import rudiments.`:+`
import turbulence.*
import vacuous.*

import errorDiagnostics.stackTracesDiagnostics
import strategies.throwUnsafely
import proscenium.dysasymptotics.linearSize
import codepages.utf8Codepage
import proscenium.dysasymptotics.linearSize
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

case class TelViolations(reasons: List[Tel.Provider.Error.Reason])(using Diagnostics)
extends Error(m"${reasons.size} violations")

object RecordsTests extends Suite("tel-records", m"Stratiform Records tests"):
  // Every `Tel.Provider.Error` raised in `body`, in order, each under its own `venture`
  private inline def collect(inline body: Unit raises Tel.Provider.Error tracks Pointer)
  :   TelViolations =

    Validate[TelViolations, [r] =>> r raises Tel.Provider.Error, Pointer]
      ( TelViolations(Nil),
        { case error: Tel.Provider.Error => TelViolations(accrual.reasons :+ error.reason) } )
    . protect(body)

  def run(): Unit =
    suite(m"Tel.Provider field access"):
      test(m"required String field is accessed as Text"):
        val record = ContactRecords.record(t"name Percy\nage 30\n".read[Tel])
        record.name
      . assert(_ == t"Percy")

      test(m"second required field is accessed as Text"):
        val record = ContactRecords.record(t"name Percy\nage 30\n".read[Tel])
        record.age
      . assert(_ == t"30")

      test(m"optional field is absent when missing"):
        val record = ContactRecords.record(t"name Percy\nage 30\n".read[Tel])
        record.email
      . assert(_ == Unset)

      test(m"optional field is present when supplied"):
        val record = ContactRecords.record
                      (t"name Percy\nemail percy@example.com\nage 30\n".read[Tel])
        record.email
      . assert(_ == (t"percy@example.com": Optional[Text]))

      test(m"records derived from the same schema can be queried independently"):
        val a = ContactRecords.record(t"name Percy\nage 30\n".read[Tel])
        val b = ContactRecords.record(t"name Hal\nage 40\n".read[Tel])
        (a.name, b.name)
      . assert(_ == (t"Percy", t"Hal"))

    suite(m"Tel.Provider nested and repeatable fields"):
      val troupe: Tel =
        t"""name Athens
           |tag alpha
           |tag beta
           |director
           |  name Quince
           |  part prologue
           |player
           |  name Bottom
           |player
           |  name Flute
           |  part thisbe
           |""".s.stripMargin.tt.read[Tel]

      test(m"a repeatable scalar field reads as a list"):
        TroupeRecords.record(troupe).tag
      . assert(_ == List(t"alpha", t"beta"))

      test(m"an absent repeatable field reads as an empty list"):
        TroupeRecords.record(t"name Solo\ndirector\n  name Quince\n".read[Tel]).tag
      . assert(_ == List())

      test(m"a reference to a record reads as a nested record"):
        TroupeRecords.record(troupe).director.name
      . assert(_ == t"Quince")

      test(m"an optional member of a nested record is read"):
        TroupeRecords.record(troupe).director.part
      . assert(_ == (t"prologue": Optional[Text]))

      test(m"an optional nested record is Unset when absent"):
        TroupeRecords.record(troupe).prompter.let(_.name)
      . assert(_ == Unset)

      test(m"a repeatable reference reads as a list of records"):
        TroupeRecords.record(troupe).player.map(_.name)
      . assert(_ == List(t"Bottom", t"Flute"))

      test(m"each repeated record reads its own optional members"):
        TroupeRecords.record(troupe).player.map(_.part)
      . assert(_ == List(Unset, t"thisbe"))

      test(m"a tuple carries nested and repeated elements"):
        val tuple = TroupeRecords.tuple(troupe)
        (tuple.name, tuple.tag, tuple.director.name, tuple.player.map(_.name))
      . assert(_ == (t"Athens", List(t"alpha", t"beta"), t"Quince", List(t"Bottom", t"Flute")))

    suite(m"Tel.Provider names, structs, selects and validators"):
      given handle: ("handle" is Intensional in Tel.Provider from Tel to Handle) =
        Intensional { tel => Handle(tel.primaryAtom) }

      val profile: Tel =
        t"""first-name Hal
           |handle @hal
           |bio
           |  line one
           |  line two
           |note hello
           |""".s.stripMargin.tt.read[Tel]

      test(m"a kebab-case field is read through a backticked name"):
        ProfileRecords.record(profile).`first-name`
      . assert(_ == t"Hal")

      test(m"a custom validator reads through a given at the call site"):
        ProfileRecords.record(profile).handle
      . assert(_ == Handle(t"@hal"))

      test(m"an inline struct reads as a nested record"):
        ProfileRecords.record(profile).bio.let(_.line)
      . assert(_ == (List(t"one", t"two"): Optional[List[Text]]))

      test(m"a select's scalar variant reads when present"):
        ProfileRecords.record(profile).note
      . assert(_ == (t"hello": Optional[Text]))

      test(m"a select's flag variants read as booleans"):
        val record = ProfileRecords.record(t"first-name Nym\nhandle @nym\narchived\n".read[Tel])
        (record.active, record.archived, record.note)
      . assert(_ == (false, true, Unset))

      test(m"a missing required field fails when read"):
        capture[Tel.Provider.Error]:
          ProfileRecords.record(t"handle @x\n".read[Tel]).`first-name`
        . reason
      . assert(_ == Tel.Provider.Error.Reason.Absent(t"first-name"))

      test(m"a missing required nested record fails when read"):
        capture[Tel.Provider.Error](TroupeRecords.record(t"name Solo\n".read[Tel]).director).reason
      . assert(_ == Tel.Provider.Error.Reason.Absent(t"director"))

    suite(m"Tel.Provider errors through the caller's tactic"):
      given handle: ("handle" is Intensional in Tel.Provider from Tel to Handle) =
        Intensional { tel => Handle(tel.primaryAtom) }

      test(m"a missing required field fails through attempt"):
        attempt[Tel.Provider.Error](ProfileRecords.record(t"handle @x\n".read[Tel]).`first-name`)
        . absolve match
            case Attempt.Failure(error) => error.reason
      . assert(_ == Tel.Provider.Error.Reason.Absent(t"first-name"))

      test(m"an atom which is not a sigil fails through attempt"):
        attempt[Tel.Provider.Error](SigilRecords.record(t"mark ab\n".read[Tel]).mark).absolve match
          case Attempt.Failure(error) => error.reason
      . assert(_ == Tel.Provider.Error.Reason.NotSigil(t"ab"))

      test(m"a sigil reads as a character"):
        SigilRecords.record(t"mark #\n".read[Tel]).mark
      . assert(_ == '#')

      test(m"every missing field in a document is collected"):
        val record = ProfileRecords.record(t"note hello\n".read[Tel])

        collect:
          venture(record.`first-name`)
          venture(record.handle)
          ()
        . reasons
      . assert:
          _ == List
                ( Tel.Provider.Error.Reason.Absent(t"first-name"),
                  Tel.Provider.Error.Reason.Absent(t"handle") )

    suite(m"Tel.Provider compiletime checks"):
      test(m"a field the schema does not declare does not compile"):
        demilitarize(ContactRecords.record(Tel.empty).nope)
      . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.NotAMember))

      test(m"a field cannot be read at the wrong type"):
        demilitarize:
          val name: Int = ContactRecords.record(Tel.empty).name
      . assert(_.exists(_.reason == Subcompiler.Diagnostic.Reason.TypeMismatch))

      test(m"a tuple has the schema's names and types"):
        val tuple: (name: Text, email: Optional[Text], age: Text) =
          ContactRecords.tuple(t"name Percy\nage 30\n".read[Tel])

        tuple.age
      . assert(_ == t"30")

    suite(m"Tel.Provider flag fields"):
      test(m"present flag reads as true"):
        val record = FeatureRecords.record(t"enabled\n".read[Tel])
        record.enabled
      . assert(_ == true)

      test(m"absent flag reads as false"):
        val record = FeatureRecords.record(t"".read[Tel])
        record.enabled
      . assert(_ == false)

    suite(m"Tel.Provider layers"):
      test(m"a member a layer introduces reads as optional, absent without the layer"):
        LayeredRecords.record(t"name Percy\n".read[Tel]).email
      . assert(_ == Unset)

      test(m"and present with it"):
        LayeredRecords.record(t"name Percy\nemail percy@example.com\n".read[Tel]).email
      . assert(_ == (t"percy@example.com": Optional[Text]))

      test(m"the layers a document carries are named"):
        LayeredRecords.layersOf(t"name Percy\nemail percy@example.com\n".read[Tel])
      . assert(_ == List(t"with-email"))

      test(m"the acceptance requires the base and offers the layer"):
        val lineage = SchemaSignature.Lineage(LayeredSchemaFixture.tels)
        val acceptance = LayeredRecords.acceptance(lineage)
        acceptance.alternatives.map { alternative => (alternative.schema.count, alternative.components.size, alternative.selfContained) }
      . assert(_ == List((1, 1, false), (1, 0, true)))

      test(m"a document served with the layer is received with its member"):
        val lineage = SchemaSignature.Lineage(LayeredSchemaFixture.tels)
        val acceptance = LayeredRecords.acceptance(lineage)
        val composition = lineage.base :: lineage.layers.map(_.hash)
        val held = Tel.Type.assign(t"name Percy\nemail percy@example.com\n".read[Tel], lineage.compose(composition))

        Tel.Acceptance.serve(acceptance, lineage, composition, held).let: served =>
          LayeredRecords.receive(acceptance, SchemaSignature.Library(List(lineage)), served.document).let: tel =>
            LayeredRecords.record(tel).email
      . assert(_ == (t"percy@example.com": Optional[Text]))

