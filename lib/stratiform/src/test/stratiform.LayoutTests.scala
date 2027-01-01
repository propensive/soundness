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

// The layout annotations of a derived schema (TEL §20): `@key`, `@index`, `@encoding`, `@width`
// and `@intern` on the fields of a case class declare, in the schema derived from it, what a
// schema written by hand declares with `key`, `index`, `encoding`, `width` and `intern`; and a
// RaTEL image of a value of the type is laid out, and looked up, accordingly.
object LayoutTests extends Suite("tel-layout", m"Stratiform derived layout tests"):
  case class Role
    ( @key name: Text, play: Text, @encoding("u32") lines: Optional[Int], @intern kind: Text )
    derives Discernible

  case class Cast(@index("/play") @index("/kind", "/play") role: List[Role]) derives Discernible

  // A type with no layout annotations, whose schema is what it was before there were any.
  case class Part(name: Text, lines: Optional[Int])
  case class Troupe(part: List[Part])

  case class Sealed(@encoding("base-256") @width(4) mark: Text)
  case class Tagged(@intern tags: List[Text]) derives Discernible

  case class Tally(name: Text, @encoding("u32") count: Int) derives Discernible
  case class Tallies(@encoding("u32") counts: List[Int]) derives Discernible

  // Declarations which the derivation refuses, each where its schema is asked for.
  case class Padded(@width(4) @intern mark: Text)
  case class Unencoded(@width(4) mark: Text)
  case class Interned(@intern role: Role)
  case class Misindexed(@index("/play") lead: Role)
  case class Unkeyed(@key name: Optional[Text])

  private val cast: Cast =
    Cast
      ( List
          ( Role("Hamlet", "Hamlet", 1506, "lead"),
            Role("Viola", "Twelfth Night", 337, "lead"),
            Role("Ophelia", "Hamlet", 173, "support"),
            Role("Yorick", "Hamlet", Unset, "support") ) )

  private def hex(data: Data): Text = data.fuse("")(state+"%02x".stdlib.format(next & 0xff))

  private def field(schema: Tels, record: Text, keyword: Text): Tels.Field =
    val members: List[Tels.Member] =
      schema.records.to[List].filter(_.name == record).bind(_.members.to[List])
      + schema.document.members.to[List]

    members.sweep { case field: Tels.Field if field.keyword == keyword => field }.head
    . or(throw IllegalArgumentException(keyword))

  // The schema as the document which declares it, which is what its signature is of.
  private def rendered(schema: Tels): Text =
    hex(Tels.Renderer.element(schema).bintel(Tels.Axiom.tels))

  private def written(text: Text): Text =
    rendered(Tels.Validation.validate(text.read[Tel].as[Tels]))

  def run(): Unit =
    suite(m"Deriving a schema's layout"):
      val schema: Tels = Tels.tels[Cast]("cast")

      test(m"a `@key` field is the key of its record"):
        field(schema, "Role", "name").key
      . assert(_ == true)

      test(m"a field with no `@key` is not a key"):
        field(schema, "Role", "play").key
      . assert(_ == false)

      test(m"each `@index` is an index over its paths, in the order they are written"):
        field(schema, "Role", "role").indexes.map(_.paths)
      . assert(_ == List(List("/play"), List("/kind", "/play")))

      test(m"an `@encoding` field refers to a scalar which declares the encoding"):
        field(schema, "Role", "lines").fieldType
      . assert(_ == Tels.Reference("U32"))

      test(m"an `@intern` field refers to a scalar which is interned"):
        field(schema, "Role", "kind").fieldType
      . assert(_ == Tels.Reference("TextInterned"))

      test(m"the scalars are defined once each, by what they declare"):
        schema.scalars.to[List].map { scalar => (scalar.name, scalar.encoding, scalar.intern) }
      . assert(_ == List(("U32", "u32", false), ("TextInterned", Unset, true)))

      test(m"a `@width` is declared with its encoding"):
        Tels.tels[Sealed]("sealed").scalars.to[List].map: scalar =>
          (scalar.name, scalar.encoding, scalar.width)
      . assert(_ == List(("Base256Of4", "base-256", 4)))

      test(m"the derived schema is the one which would be written by hand"):
        rendered(schema)
      . assert: bytes =>
          bytes == written:
            Text("""|tel 1.0 specification.tel/tels:2.1.0
                |
                |name cast
                |
                |record Role
                |  field name String key
                |  field play String
                |  field lines U32 optional
                |  field kind TextInterned
                |
                |scalar U32
                |  encoding u32
                |
                |scalar TextInterned
                |  intern
                |
                |document
                |  field role Role optional repeatable
                |    index /play
                |    index /kind /play
                |""".stripMargin)

      test(m"the schema of a type with no annotations defines no scalars"):
        Tels.tels[Troupe]("troupe").scalars.to[List].map(_.name)
      . assert(_ == Nil)

      test(m"the schema of a type with no annotations is unchanged"):
        rendered(Tels.tels[Troupe]("troupe"))
      . assert: bytes =>
          bytes == written:
            Text("""|tel 1.0 specification.tel/tels:2.1.0
                |
                |name troupe
                |
                |record Part
                |  field name String
                |  field lines String optional
                |
                |document
                |  field part Part optional repeatable
                |""".stripMargin)

    suite(m"Reading an image of a derived layout"):
      val image: Ratel = cast.ratel

      test(m"a value is written under the schema of its type, and read back"):
        image.open[Ratel](Ratel.Flag.Verify)(ratel.root.as[Cast])
      . assert(_ == cast)

      test(m"a record is found by its derived key"):
        image.open[Ratel]()((ratel.root / "role").find("Ophelia").let(_.as[Role]))
      . assert(_ == Role("Ophelia", "Hamlet", 173, "support"))

      test(m"records are found by a derived index"):
        image.open[Ratel]():
          (ratel.root / "role").where("/play", "Hamlet").map(_.text("name").or(""))

      . assert(_ == List("Hamlet", "Ophelia", "Yorick"))

      test(m"records are found by the first path of an index over two"):
        image.open[Ratel]():
          (ratel.root / "role").where("/kind", "lead").map(_.text("name").or(""))

      . assert(_ == List("Hamlet", "Viola"))

      test(m"a `u32` is stored within its row, as four bytes"):
        image.open[Ratel]()((ratel.root / "role").find("Hamlet").let(_.data("lines")).let(hex(_)))
      . assert(_ == "000005e2")

      test(m"an interned value is stored once"):
        val strings = image.data.u64(16 + 24).toInt
        hex(image.data.segment(strings.z till (strings + image.data.u64(24 + 24).toInt).z))
      . assert(_ == "040000006c65616407000000737570706f727400")

      test(m"a collection of interned values is written and read"):
        val tagged = Tagged(List("quarto", "folio", "quarto"))
        tagged.ratel.open[Ratel](Ratel.Flag.Verify)(ratel.root.as[Tagged])
      . assert(_ == Tagged(List("quarto", "folio", "quarto")))

      test(m"a value of another width than is declared is not written"):
        capture[Ratel.Error](Sealed(Base256.encode(Array[Byte](1, 2))).ratel).reason
      . assert(_ == Ratel.Error.Reason.WidthMismatch)

      test(m"a value of the declared width is written within its row"):
        val mark = Base256.encode(Array[Byte](1, 2, 3, 4))
        Sealed(mark).ratel.open[Ratel]()(hex(ratel.root.data("mark")))
      . assert(_ == "01020304")

    suite(m"Reading an encoded field directly"):
      given (Tally is Bintel.Parsable) = BintelInlinable.parsable[Tally]
      given (Tallies is Bintel.Parsable) = BintelInlinable.parsable[Tallies]

      // The standard codecs are bound by name, as they are for a RaTEL image by default.
      val codecs = Tel.Codec.Bindings.all
      def bytes[value: Tel.Encodable](value: value, schema: Tels): Data = value.encode.bintel(schema, codecs)

      test(m"an `@encoding` field is written to BinTEL as its codec's bytes"):
        hex(bytes(Tally("lines", 4024), Tels.tels[Tally]("root"))).contains("00000fb8")
      . assert(_ == true)

      test(m"the direct read of an `@encoding` field agrees with the read of the model"):
        val body = bytes(Tally("lines", 4024), Tels.tels[Tally]("root"))
        (Bintel.parse[Tally](body, codecs), Bintel.read[Tally](body, codecs))
      . assert(_ == (Tally("lines", 4024), Tally("lines", 4024)))

      test(m"the direct read of an encoded collection agrees with the read of the model"):
        val body = bytes(Tallies(List(1506, 337, 173)), Tels.tels[Tallies]("root"))
        (Bintel.parse[Tallies](body, codecs), Bintel.read[Tallies](body, codecs))
      . assert(_ == (Tallies(List(1506, 337, 173)), Tallies(List(1506, 337, 173))))

    suite(m"Refusing a layout"):
      test(m"a width with interning does not compile"):
        demilitarize(Tels.tels[Padded]("padded")).map(_.message)
      . assert(_.exists(_.contains("a scalar declares both a")))

      test(m"a width with no encoding does not compile"):
        demilitarize(Tels.tels[Unencoded]("unencoded")).map(_.message)
      . assert(_.exists(_.contains("a scalar declares a")))

      test(m"interning a field which is a record does not compile"):
        demilitarize(Tels.tels[Interned]("interned")).map(_.message)
      . assert(_.exists(_.contains("is not a scalar")))

      test(m"an index over a field which is not a collection is refused"):
        capture[Tel.Error](Tels.tels[Misindexed]("misindexed")).reason
      . assert(_ == Tel.Error.Reason.IndexNotApplicable)

      test(m"a key which is optional is refused"):
        capture[Tel.Error](Tels.tels[Unkeyed]("unkeyed")).reason
      . assert(_ == Tel.Error.Reason.KeyOnLooseMember)
