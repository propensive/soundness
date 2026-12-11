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
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package stratiform

import soundness.*

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import codepages.utf8Codepage
import denominative.dysasymptotics.linearSize
import denominative.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with

// The pragma as a compound (§8) and the inline schema its children may be
// (§8.4): the margin an indented pragma sets, the constraints on the pragma
// line, the pragma's children, and a document typed by, identified by, and
// written under the sigil of the schema it carries.
object InlineSchemaTests extends Suite("tel-inline-schema", m"Stratiform inline schema tests"):

  case class Defects(reasons: List[Tel.Error.Reason] = Nil, spans: List[Span] = Nil)
    ( using Diagnostics )
  extends Error(m"${reasons.size} defects"):
    def +(error: Tel.Error): Defects = Defects(reasons :+ error.reason, spans :+ error.span)

  // The recoverable defects of a document, in the order they were found.
  private def defects(text: Text): Defects =
    validate[Tel.Focus](Defects()):
      case error: Tel.Error => accrual + error
    . protect(text.read[Tel])

  // The same, for a document checked against `schema` once it is read.
  private def assigned(tel: Tel, schema: Tels): Defects =
    validate[Tel.Focus](Defects()):
      case error: Tel.Error => accrual + error
    . protect(Tel.Type.assign(tel, schema))

  case class Located(items: List[(Tel.Error.Reason, Span)] = Nil)(using Diagnostics)
  extends Error(m"${items.size} located defects"):
    def +(reason: Tel.Error.Reason, span: Span): Located = Located(items :+ (reason, span))

  private val schemaBody: Text = Text("""|name contact
    |
    |record Phone
    |  field number String
    |
    |document
    |  field name String
    |  field phone Phone optional repeatable
    |
    |layer
    |  name with-email
    |  overlay
    |    field email String optional
    |""".stripMargin)

  private val content: Text = t"name Portia\nphone 5550100\nemail portia@belmont.example\n"

  // Each non-blank line of `text` under two more spaces, as a child of the pragma.
  private def beneath(text: Text): Text =
    def indented(line: String): String = if line.isEmpty then line else "  "+line
    text.cut(t"\n").map { line => indented(line.s).tt }.join(t"\n")

  private def carrying(pragma: Text): Text = t"$pragma\n${beneath(schemaBody)}\n$content"

  private def standalone: Tel = t"tel 1.0\n\n$schemaBody".read[Tel]

  private def signature: Text =
    Base256.encode(SchemaSignature.fromDocument(standalone, Tels.Axiom.tels))

  // The signature of the same schema without its layer: that of another schema.
  private def baseSignature: Text =
    val (base, _) = SchemaSignature.componentHashes(standalone, Tels.Axiom.tels)
    Base256.encode(SchemaSignature.encode(List(base)))

  private def keywords(blocks: Array[Tel.Block]): List[Text] =
    blocks.to[List].flatMap(_.compounds.to[List].map(_.keyword))

  private def pragmaOf(text: Text): Tel.Pragma =
    text.read[Tel].document.let(_.pragma).or(Tel.Pragma((0, 0), Unset, List(), Unset, Unset))

  private def blocks(text: Text): Array[Tel.Block] =
    text.read[Tel].document.let(_.children).or(Array())

  // A parsed document, recovering from whatever recoverable defects it has.
  private def recovered(text: Text): Tel =
    val read = java.util.concurrent.atomic.AtomicReference[Tel](t"".read[Tel])

    validate[Tel.Focus](Defects()) { case error: Tel.Error => accrual + error }
    . protect(read.set(text.read[Tel]))

    read.get.nn

  // The reasons a document is not valid under the inline schema it carries.
  private def typed(text: Text): List[Tel.Error.Reason] =
    val tel = text.read[Tel]

    tel.schemaBody.lay(List[Tel.Error.Reason]()): body =>
      assigned(tel, SchemaResolver.inlineSchema(body).schema).reasons

  private val sigilSource: Text = Text("""|tel 1.0
    |  # about the schema
    |  name notes
    |  sigil %
    |  document
    |    field note String optional repeatable
    |
    |% about the content
    |note first  % a remark
    |note  # is ordinary content here
    |""".stripMargin)

  def run(): Unit =
    suite(m"The pragma sets the margin (§9)"):
      test(m"an indented pragma's leading spaces are the margin"):
        t"    tel 1.0\n    viola\n      cesario\n".read[Tel].document.let(_.margin)
      . assert(_ == 4)

      test(m"content at an indented pragma's margin is at indent 0"):
        defects(t"    tel 1.0\n    viola\n      cesario\n").reasons
      . assert(_ == Nil)

      test(m"the first line at the margin begins the document's content"):
        keywords(blocks(t"    tel 1.0\n    viola\n      cesario\n"))
      . assert(_ == List(t"viola"))

      test(m"content to the left of the pragma is E106"):
        defects(t"  tel 1.0\nviola\n").reasons
      . assert(_ == List(Tel.Error.Reason.LessThanMargin))

      test(m"after a directive an evenly indented pragma is E111"):
        defects(t"#!/usr/bin/env illyria\n  tel 1.0\n").reasons
      . assert(_ == List(Tel.Error.Reason.OverIndentation))

      test(m"after a directive an oddly indented pragma is E107"):
        defects(t"#!/usr/bin/env illyria\n tel 1.0\n").reasons
      . assert(_ == List(Tel.Error.Reason.OddIndentation))

      test(m"the indent run of a pragma after a directive is the span"):
        defects(t"#!/usr/bin/env illyria\n  tel 1.0\n").spans
      . assert(_ == List(Tel.Error.spanAt(2, 1, 2)))

      test(m"a defective line after the pragma and a blank is reported once"):
        defects(t"tel 1.0\n\n viola\n").reasons
      . assert(_ == List(Tel.Error.Reason.OddIndentation))

      test(m"the margin is zero after a directive, whatever the pragma's indent"):
        recovered(t"#!/usr/bin/env illyria\n  tel 1.0\nviola\n").document.let(_.margin)
      . assert(_ == 0)

    suite(m"Pragma line constraints (§8)"):
      test(m"a hard-space run on the pragma line is E125"):
        defects(t"tel 1.0  %\nviola\n").reasons
      . assert(_ == List(Tel.Error.Reason.PragmaHardSpace))

      test(m"the hard-space run is the span of E125"):
        defects(t"tel 1.0  %\nviola\n").spans
      . assert(_ == List(Tel.Error.spanAt(1, 8, 2)))

      test(m"a hard-space run reads as one separator"):
        recovered(t"tel 1.0  %\nviola\n").document.let(_.pragma).let(_.sigil)
      . assert(_ == '%')

      test(m"a single space after a hard space still separates phrases"):
        defects(t"tel 1.0  example.com/twelfth-night %\nviola\n").reasons
      . assert(_ == List(Tel.Error.Reason.PragmaHardSpace))

      test(m"trailing spaces on the pragma line are E108"):
        defects(t"tel 1.0 \nviola\n").reasons
      . assert(_ == List(Tel.Error.Reason.TrailingSpaces))

      test(m"the trailing spaces are the span of E108"):
        defects(t"tel 1.0 \nviola\n").spans
      . assert(_ == List(Tel.Error.spanAt(1, 8, 1)))

      test(m"a source atom attached to the pragma is E126"):
        defects(t"tel 1.0\n    If music be\n    the food of love\nviola\n").reasons
      . assert(_ == List(Tel.Error.Reason.PragmaAtom))

      test(m"the source atom's first line is the span of E126"):
        defects(t"tel 1.0\n    If music be\n    the food of love\nviola\n").spans
      . assert(_ == List(Tel.Error.spanAt(2, 1, 15)))

      test(m"a literal atom attached to the pragma is E126"):
        defects(t"tel 1.0\n      ---\n      play on\n      ---\nviola\n").reasons
      . assert(_ == List(Tel.Error.Reason.PragmaAtom))

      test(m"a discarded atom contributes nothing to the pragma"):
        val tel = recovered(t"tel 1.0\n    If music be\n    the food of love\nviola\n")
        val body = tel.document.let(_.pragma).let(_.children.length)
        (body, keywords(tel.document.let(_.children).or(Array())))
      . assert(_ == (0, List(t"viola")))

      test(m"a remark on the pragma line is still E121"):
        defects(t"tel 1.0 # remark\nviola\n").reasons.to[Set]
      . assert(_ == Set(Tel.Error.Reason.BadPragmaPhrase))

    suite(m"The pragma's children (§8)"):
      test(m"lines beneath the pragma are its children"):
        keywords(pragmaOf(t"tel 1.0\n  viola\n  olivia\norsino\n").children)
      . assert(_ == List(t"viola", t"olivia"))

      test(m"the pragma's children are not the document's"):
        keywords(blocks(t"tel 1.0\n  viola\n  olivia\norsino\n"))
      . assert(_ == List(t"orsino"))

      test(m"a pragma with no children has none"):
        pragmaOf(t"tel 1.0\n\norsino\n").children.length
      . assert(_ == 0)

      test(m"a blank line may come between the pragma and its children"):
        keywords(pragmaOf(t"tel 1.0\n\n  viola\norsino\n").children)
      . assert(_ == List(t"viola"))

      test(m"only the first block of the pragma's children is blank lines alone"):
        val tel = recovered(t"tel 1.0\n\n        feste\n\n  viola\norsino\n")
        tel.document.let(_.pragma).let(_.children.to[List].map(_.compounds.length))
      . assert(_ == List(0, 1))

      test(m"children still follow a discarded atom"):
        val tel = recovered(t"tel 1.0\n    play on\n  viola\norsino\n")
        keywords(tel.document.let(_.pragma).let(_.children).or(Array()))
      . assert(_ == List(t"viola"))

      test(m"a comment may directly follow the pragma line"):
        defects(t"tel 1.0\n# a comment\nviola\n").reasons
      . assert(_ == Nil)

      test(m"a comment may open the pragma's children"):
        defects(t"tel 1.0\n  # a comment\n  viola\norsino\n").reasons
      . assert(_ == Nil)

      test(m"a comment directly after the schema body is E109"):
        defects(t"tel 1.0\n  viola\n# a comment\norsino\n").reasons
      . assert(_ == List(Tel.Error.Reason.CommentNotPreceded))

      test(m"a blank line lets a comment follow the schema body"):
        defects(t"tel 1.0\n  viola\n\n# a comment\norsino\n").reasons
      . assert(_ == Nil)

      test(m"a pragma whose only children are comments has no schema body"):
        t"tel 1.0\n  # nothing\n\nviola\n".read[Tel].schemaBody.absent
      . assert(identity)

    suite(m"Inline schema (§8.4)"):
      test(m"a document with an inline schema parses without defects"):
        defects(carrying(t"tel 1.0")).reasons
      . assert(_ == Nil)

      test(m"the schema body is the schema document it would be alone"):
        carrying(t"tel 1.0").read[Tel].schemaBody.let(_.as[Tels].name)
      . assert(_ == t"contact")

      test(m"the document schema is composed with every declared layer"):
        carrying(t"tel 1.0").read[Tel].schemaBody.let: body =>
          SchemaResolver.inlineSchema(body).schema.document.members.to[List].map:
            case field: Tels.Field => field.keyword
            case _                 => t""
      . assert(_ == List(t"name", t"phone", t"email"))

      test(m"an inline schema has the signature of the standalone schema"):
        carrying(t"tel 1.0").read[Tel].schemaBody.let: body =>
          Base256.encode(SchemaResolver.inlineSchema(body).signature)
      . assert(_ == signature)

      test(m"the inline schema types its document"):
        typed(carrying(t"tel 1.0"))
      . assert(_ == Nil)

      test(m"a keyword the inline schema does not declare is E306"):
        typed(t"${carrying(t"tel 1.0")}fax 5550101\n")
      . assert(_ == List(Tel.Error.Reason.UnknownKeyword))

      test(m"resolution step 0 answers with the inline schema"):
        val resolved = SchemaResolver.resolve(pragmaOf(carrying(t"tel 1.0")))
        (resolved.schema.name, resolved.step)
      . assert(_ == (t"contact", Tels.Resolution.Step.Embedded))

      test(m"an invalid schema body is no parsing error"):
        defects(t"tel 1.0\n  name contact\n  colour red\n\nviola\n").reasons
      . assert(_ == Nil)

      test(m"an invalid schema body is not a schema"):
        t"tel 1.0\n  name contact\n  colour red\n\nviola\n".read[Tel].schemaBody.let: body =>
          capture[Tel.Error](SchemaResolver.inlineSchema(body)).reason.number/100
      . assert(_ == 3)

      test(m"an invalid schema is reported by its own schema error"):
        val body = t"  name contact\n  document\n    field name String\n    field name String\n"

        t"tel 1.0\n$body".read[Tel].schemaBody.let: body =>
          capture[Tel.Error](SchemaResolver.inlineSchema(body)).reason
      . assert(_ == Tel.Error.Reason.DuplicateKeywordInStruct)

      test(m"an error in the schema body is located in the document"):
        import parsing.trackPositions
        val tel = t"tel 1.0\n  name contact\n  colour red\n  document\n\nviola\n".read[Tel]

        tel.schemaBody.let: body =>
          validate[Tel.Focus](Located()):
            case error: Tel.Error => accrual + (error.reason, prior.lay(Span.empty)(_.span))
          . protect(Tel.Type.assign(body, Tels.Axiom.tels))
          . items
      . assert(_ == List((Tel.Error.Reason.UnknownKeyword, Tel.Error.spanAt(3, 3, 6))))

      test(m"positions in the content are unmoved by the schema body"):
        import parsing.trackPositions
        val tel = t"${carrying(t"tel 1.0")}fax 5550101\n".read[Tel]

        tel.schemaBody.let: body =>
          validate[Tel.Focus](Located()):
            case error: Tel.Error => accrual + (error.reason, prior.lay(Span.empty)(_.span))
          . protect(Tel.Type.assign(tel, SchemaResolver.inlineSchema(body).schema))
          . items
      . assert(_ == List((Tel.Error.Reason.UnknownKeyword, Tel.Error.spanAt(19, 1, 3))))

    suite(m"Pragma parameters beside an inline schema (§8.4)"):
      test(m"a carried signature equal to the computed one is accepted"):
        defects(carrying(t"tel 1.0 $signature")).reasons
      . assert(_ == Nil)

      test(m"a carried signature of another schema is E128"):
        defects(carrying(t"tel 1.0 $baseSignature")).reasons
      . assert(_ == List(Tel.Error.Reason.InlineSignatureMismatch))

      test(m"the signature phrase is the span of E128"):
        defects(carrying(t"tel 1.0 $baseSignature")).spans
      . assert(_ == List(Tel.Error.spanAt(1, 9, baseSignature.length)))

      test(m"a changed schema body under the old signature is E128"):
        val source = carrying(t"tel 1.0 $signature").s
        defects(source.replace("field name String", "field name String optional").nn.tt).reasons
      . assert(_ == List(Tel.Error.Reason.InlineSignatureMismatch))

      test(m"E128 is not raised for an invalid schema body"):
        defects(t"tel 1.0 $signature\n  name contact\n\nviola\n").reasons
      . assert(_ == Nil)

      test(m"resolution rejects a signature that is not the inline schema's"):
        capture[Tels.Resolution.Error]:
          recovered(carrying(t"tel 1.0 $baseSignature")).document.let(_.pragma).let: pragma =>
            SchemaResolver.resolve(pragma)
        . reason match
          case Tels.Resolution.Error.Reason.Unverified(_) => true
          case _                                          => false
      . assert(identity)

      test(m"a reference and a layer selection beside an inline schema are E127"):
        defects(carrying(t"tel 1.0 example.org/contact +with-email")).reasons
      . assert(_ == List.fill(2)(Tel.Error.Reason.IdentifiedInlineSchema))

      test(m"each such phrase is the span of its E127"):
        defects(carrying(t"tel 1.0 example.org/contact +with-email")).spans
      . assert(_ == List(Tel.Error.spanAt(1, 9, 19), Tel.Error.spanAt(1, 29, 11)))

      test(m"neither is an error without an inline schema"):
        defects(t"tel 1.0 example.org/contact +with-email\n").reasons
      . assert(_ == Nil)

      test(m"resolution ignores a reference beside an inline schema"):
        val tel = recovered(carrying(t"tel 1.0 example.org/elsewhere"))
        tel.document.let(_.pragma).let(SchemaResolver.resolve(_).schema.name)
      . assert(_ == t"contact")

    suite(m"The sigil of an inline schema (§8.3)"):
      test(m"the schema body is read under the default sigil"):
        pragmaOf(sigilSource).children.to[List].flatMap(_.comments.to[List].map(_.text))
      . assert(_ == List(t"about the schema"))

      test(m"the content is read under the sigil the schema declares"):
        defects(sigilSource).reasons
      . assert(_ == Nil)

      test(m"a comment in the content is written with the declared sigil"):
        blocks(sigilSource).to[List].flatMap(_.comments.to[List].map(_.text))
      . assert(_ == List(t"about the content"))

      test(m"a remark in the content is introduced by the declared sigil"):
        sigilSource.read[Tel].childCompounds.to[List].map(_.remark.or(t""))
      . assert(_ == List(t"a remark", t""))

      test(m"the resolved sigil is the one the inline schema declares"):
        sigilSource.read[Tel].document.let(_.sigil)
      . assert(_ == '%')

      test(m"the declared sigil makes the document separator"):
        t"${sigilSource}%%\nnot TEL at all\n".read[Tel].document.let(_.continuation)
      . assert(_ == 12)

      test(m"a separator directly after the schema body is of the declared sigil"):
        val body = t"  name notes\n  sigil %\n  document\n    field note String optional\n"
        val source = t"tel 1.0\n$body%%\n\tnot TEL\n"
        (defects(source).reasons, source.read[Tel].document.let(_.continuation))
      . assert(_ == (Nil, 7))

      test(m"a sigil in the pragma governs the body and the content"):
        val source =
          sigilSource.sub(t"tel 1.0", t"tel 1.0 ~").sub(t"# about", t"~ about")
          . sub(t"% about", t"~ about").sub(t"  % a remark", t"  ~ a remark")

        (defects(source).reasons, source.read[Tel].document.let(_.sigil))
      . assert(_ == (Nil, '~'))

      test(m"an invalid inline schema leaves the default sigil"):
        t"tel 1.0\n  name notes\n  sigil %\n\n# a comment\nnote 1\n".read[Tel].document.let(_.sigil)
      . assert(_ == '#')

    suite(m"Serialization of the pragma and its children"):
      def roundTrip(source: Text): Text = source.read[Tel].show

      test(m"an indented pragma and its document are written at the margin"):
        roundTrip(t"    tel 1.0\n\n    viola\n      cesario\n")
      . assert(_ == t"    tel 1.0\n\n    viola\n      cesario\n")

      test(m"a source atom is written past the margin"):
        roundTrip(t"  tel 1.0\n\n  song\n      O mistress mine\n\n      where are you roaming\n")
      . assert(_ == t"  tel 1.0\n\n  song\n      O mistress mine\n\n      where are you roaming\n")

      test(m"a literal atom's delimiters are written past the margin"):
        roundTrip(t"  song\n        ---\nverbatim\n        ---\n")
      . assert(_ == t"  song\n        ---\nverbatim\n        ---\n")

      test(m"one blank line is written between the pragma and the content"):
        (roundTrip(t"tel 1.0\nviola\n"), roundTrip(t"tel 1.0\n\n\n\nviola\n"))
      . assert(_ == (t"tel 1.0\n\nviola\n", t"tel 1.0\n\nviola\n"))

      test(m"blank lines after an interpreter directive are not recorded"):
        roundTrip(t"#!/usr/bin/env illyria\n\nviola\n")
      . assert(_ == t"#!/usr/bin/env illyria\nviola\n")

      test(m"blank lines before a separator end the block at indent 0"):
        blocks(t"viola\n  cesario\n\n##\nnot TEL\n").to[List].map(_.trailingBlankLines)
      . assert(_ == List(1))

      test(m"an inline schema is written beneath its pragma"):
        roundTrip(carrying(t"tel 1.0"))
      . assert(_ == carrying(t"tel 1.0"))

      test(m"an inline schema with a signature is written back"):
        roundTrip(carrying(t"tel 1.0 $signature"))
      . assert(_ == carrying(t"tel 1.0 $signature"))

      test(m"the schema body and the content keep their own sigils"):
        roundTrip(sigilSource)
      . assert(_ == sigilSource)

      test(m"a document which is only an inline schema is written back"):
        roundTrip(t"tel 1.0\n  name empty\n  document\n    field note String optional\n")
      . assert(_ == t"tel 1.0\n  name empty\n  document\n    field note String optional\n")

      test(m"an indented inline schema is written at the margin"):
        val body = t"    name empty\n    document\n      field note String optional\n"
        roundTrip(t"  tel 1.0\n$body\n  note 1\n") == t"  tel 1.0\n$body\n  note 1\n"
      . assert(identity)

      test(m"comment-only children of the pragma are written back"):
        roundTrip(t"tel 1.0\n  # nothing\n\nviola\n")
      . assert(_ == t"tel 1.0\n  # nothing\n\nviola\n")

      test(m"a written inline schema reads back to the same signature"):
        roundTrip(carrying(t"tel 1.0")).read[Tel].schemaBody.let: body =>
          Base256.encode(SchemaResolver.inlineSchema(body).signature)
      . assert(_ == signature)

    suite(m"Misplaced pragmas (§8)"):
      test(m"a `tel` line at the margin is a misplaced pragma, each time"):
        defects(t"  viola\n  tel 1.0\n  tel 1.0\n").reasons
      . assert(_ == List.fill(2)(Tel.Error.Reason.PragmaNotFirst))

      test(m"the `tel` keyword is the span of each E102"):
        defects(t"  viola\n  tel 1.0\n  tel 1.0\n").spans
      . assert(_ == List(Tel.Error.spanAt(2, 3, 3), Tel.Error.spanAt(3, 3, 3)))

      test(m"a second pragma is misplaced though the document has one"):
        defects(t"tel 1.0\n\nviola\ntel 1.0\n").reasons
      . assert(_ == List(Tel.Error.Reason.PragmaNotFirst))

      test(m"a `tel` keyword below the root is governed by its context"):
        defects(t"viola\n  tel 5550100\n").reasons
      . assert(_ == Nil)

      test(m"a `tel` keyword beneath the pragma is not a misplaced pragma"):
        defects(t"tel 1.0\n  tel 5550100\n\nviola\n").reasons
      . assert(_ == Nil)

      test(m"a misplaced pragma stays an ordinary compound, with its children"):
        recovered(t"viola\ntel 1.0\n  cesario\n").show
      . assert(_ == t"viola\ntel 1.0\n  cesario\n")

      test(m"a misplaced pragma does not become the document's pragma"):
        recovered(t"viola\ntel 1.0 %\n").document.let(_.pragma).absent
      . assert(identity)

    suite(m"Identity of a document with an inline schema (§8.4)"):
      // The same content, identifying the same schema by its signature instead.
      def bySignature: Tel = t"tel 1.0 $signature\n\n$content".read[Tel]

      test(m"the value hash is unaffected by the schema being inline"):
        val tel = carrying(t"tel 1.0").read[Tel]

        tel.schemaBody.let: body =>
          val schema = SchemaResolver.inlineSchema(body).schema
          val hash = Base256.encode(tel.valueHash(schema).data)
          hash == Base256.encode(bySignature.valueHash(schema).data)
      . assert(_ == true)

      test(m"its self-contained encoding is that of the standalone schema's"):
        val tel = carrying(t"tel 1.0").read[Tel]

        tel.schemaBody.let: body =>
          Base256.encode(Bintel.selfContained(tel, body))
      . assert(_ == Base256.encode(Bintel.selfContained(bySignature, standalone)))

    suite(m"Direct decoding past the pragma"):
      given Tests.Person is Tel.Parsable = Tel.Parsable.derived
      val person = t"  name person\n  document\n    field name String\n    field age String\n"

      test(m"a document with an inline schema decodes directly"):
        t"tel 1.0\n$person\nname Percy\nage 30\n".read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"content directly after the schema body decodes directly"):
        t"tel 1.0\n${person}name Percy\nage 30\n".read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"a document at an indented pragma's margin decodes directly"):
        t"  tel 1.0\n\n  name Percy\n  age 30\n".read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"direct decoding reads the content under the declared sigil"):
        val body = person.sub(t"  document", t"  sigil %\n  document")
        t"tel 1.0\n$body\n% the heir\nname Percy  % Hotspur\nage 30\n".read[Tests.Person in Tel]
      . assert(_ == Tests.Person(t"Percy", 30))

      test(m"direct decoding reports a misplaced pragma at the margin"):
        capture[Tel.Error](t"  name Percy\n  tel 1.0\n  age 30\n".read[Tests.Person in Tel]).span
      . assert(_ == Tel.Error.spanAt(2, 3, 3))

      test(m"direct decoding raises a defect of the pragma line"):
        capture[Tel.Error](t"tel 1.0  %\nname Percy\nage 30\n".read[Tests.Person in Tel]).reason
      . assert(_ == Tel.Error.Reason.PragmaHardSpace)
