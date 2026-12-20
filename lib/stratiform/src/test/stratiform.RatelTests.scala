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

import soundness.*

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import codepages.utf8Codepage
import proscenium.dysasymptotics.linearSize // the suite reads list sizes; the cost is irrelevant here
import filesystemBackends.javaBaseFilesystem
import providers.javaBaseProvider

// RaTEL (spec/ratel.md): the layout of rows, the canonical writer's bytes for the worked
// example of §13, reading in place, the indexes, losslessness (P5) over the conformance
// corpus, and each of the reader's error conditions.
object RatelTests extends Suite("ratel", m"Stratiform RaTEL tests"):
  private def schemaOf(text: Text): Tels = Tels.Validation.validate(text.read[Tel].as[Tels])

  private def hex(data: Data): Text = data.fuse("")(state+"%02x".format(next & 0xff)).tt

  // A section of an image, by its position in the header's directory.
  private def section(image: Data, number: Int): Data =
    val offset = image.u64(16 + 24*number).toInt
    image.segment(offset.z till (offset + image.u64(24 + 24*number).toInt).z)

  // An entry of the header's directory: where a section is, how much of it is in use, and
  // how much it has room for.
  private def directory(image: Data, number: Int): (Long, Long, Long) =
    (image.u64(16 + 24*number), image.u64(24 + 24*number), image.u64(32 + 24*number))

  // Where the rows of a table begin, and where the pages of an index do.
  private def rows(image: Data, table: Int): Int = image.u64(start(image, 3) + 32*table).toInt
  private def pages(image: Data, index: Int): Int = image.u64(start(image, 4) + 32*index).toInt

  private def slice(image: Data, offset: Int, length: Int): Data =
    image.segment(offset.z till (offset + length).z)

  // An image with the bytes from `offset` replaced.
  private def patched(image: Data, offset: Int, bytes: List[Int]): Data =
    Array.tabulate[Byte](image.length): index =>
      if index < offset || index >= offset + bytes.size then image.u8(index).toByte
      else bytes.zip(List.range(offset, offset + bytes.size)).fuse(0.toByte):
        if next(1) == index then next(0).toByte else state

  // The bytes of a little-endian integer.
  private def little(value: Long, width: Int): List[Int] =
    List.range(0, width).map { index => ((value >>> 8*index) & 0xff).toInt }

  // Where a section begins.
  private def start(image: Data, number: Int): Int = image.u64(16 + 24*number).toInt

  // The condition a verifying reader reports for an image.
  private def reason(image: Data): Ratel.Error.Reason =
    capture[Ratel.Error](Ratel(image).open[Ratel](Ratel.Flag.Verify)(())).reason

  private def plain(document: Tel, schema: Tels): Data =
    val element = Tel.Type.assign(document, schema, Tel.Validator.Registry.builtins, Tel.Codec.Bindings.all)
    Ratel.encode(element, schema, digests = false).data

  private val catalogueSchema: Tels = schemaOf:
    Text("""|tel 1.0 specification.tel/tels:2.1.0
        |
        |name catalogue
        |
        |record Entry
        |  field name String key
        |  field info String optional
        |
        |document
        |  field entry Entry repeatable
        |""".stripMargin)

  private val catalogue: Tel =
    t"tel 1.0\n\nentry\n  name alpha\n  info  First letter\n\nentry\n  name beta\n".read[Tel]

  private val folioSchema: Tels = RatelFixture.folioSchema
  private val folio: Tel = RatelFixture.folio

  case class Author(name: Text, born: Int) derives Discernible

  // A record of the catalogue, as a value which is put into it.
  case class Entry(name: Text, info: Optional[Text] = Unset)

  // What an optional holds, where a test knows that it holds something.
  extension [value](optional: Optional[value])
    private def sure: value = optional.or(throw java.lang.IllegalStateException("absent"))

  // A stage of the folio, as a value which is put into it.
  case class Stage(theatre: Text, city: Optional[Text] = Unset)

  // A sonnet, whose second member has a keyword of two words.
  case class Sonnet(@key number: Text, firstLine: Text)
  case class Sonnets(sonnet: List[Sonnet])

  // A key of `length` bytes which sorts as its number does.
  private def key(number: Int, length: Int): Text = "%04d".format(number).repeat(length/4).nn.tt

  // A catalogue of the entries numbered by `numbers`, in that order.
  private def listing(numbers: List[Int], length: Int): Tel =
    numbers.fuse("tel 1.0\n")(state+"\nentry\n  name "+key(next, length).s+"\n").tt.read[Tel]

  // A catalogue of `count` entries, whose keys are not in order.
  private def entries(count: Int, length: Int): Tel =
    listing(List.range(0, count).map(_*7919%count), length)

  // The image of a document as its canonical writer seals it.
  private def canonical(document: Tel, schema: Tels): Text =
    hex(Ratel.encode(Tel.Type.assign(document, schema), schema).data)

  // The condition a verifying reader reports for a working image, or nothing.
  private def sound(holding: Holding): Unit = Ratel.open(holding).verify()

  // The image which a holding holds: its bytes as far as its committed length.
  private def committed(holding: Holding): Data = holding.read(0L, holding.u64(8L).toInt)

  // Whether two images are the same bytes.
  private def same(left: Data, right: Data): Boolean = RatelBytes.order(left, right) == 0

  // The image which the document of a holding seals to, written from its rows into another
  // holding, and written from its model.
  private def streamed(holding: Holding): Data =
    val target = Holding()
    holding.open[Ratel]()(ratel.seal(target))
    committed(target)

  private def modelled(holding: Holding): Data = holding.open[Ratel]()(ratel.seal().data)

  // The one declaration which a publisher and its observers share.
  case class Part(@key name: Text, play: Text) derives Discernible
  case class Playbill(@index(t"/play") part: List[Part]) derives Discernible
  case class Troupe(player: List[Text])

  def run(): Unit =
    suite(m"The worked example (§13)"):
      val image: Data = Ratel.encode(Tel.Type.assign(catalogue, catalogueSchema), catalogueSchema).data

      val schemaEnd: Long = 200L + directory(image, 0)(1)

      test(m"the image begins with the magic number, version and flags"):
        hex(image.segment(Prim till 8.z))
      . assert(_ == t"b1c4b5bb01000700")

      test(m"the committed length is the length of the image"):
        image.u64(8)
      . assert(_ == image.length.toLong)

      test(m"the schema section follows the header, and is a multiple of eight"):
        directory(image, 0)
      . assert { (offset, length, capacity) => offset == 200L && length == capacity && length%8 == 0 }

      test(m"the string table is empty"):
        directory(image, 1)
      . assert(_ == (schemaEnd, 0L, 0L))

      test(m"the variable region has no room to spare beyond its padding"):
        directory(image, 2)
      . assert(_ == (schemaEnd, 52L, 56L))

      test(m"the variable region holds the child list, then each value"):
        hex(section(image, 2))
      . assert: bytes =>
          bytes == List
            ( t"02000000020000000000000001000000",
              t"05000000616c706861000000",
              t"0c0000004669727374206c6574746572",
              t"0400000062657461" ).join

      test(m"the directories and the digests are where the extents before them end"):
        (directory(image, 3), directory(image, 4), directory(image, 5))
      . assert: directories =>
          directories ==
            ( (schemaEnd + 56, 64L, 64L), (schemaEnd + 184, 32L, 32L), (schemaEnd + 4312, 64L, 64L) )

      test(m"the table directory places each table's rows"):
        hex(section(image, 3))
      . assert: bytes =>
          bytes == List
            ( hex(Array.tabulate[Byte](8)(index => ((schemaEnd + 120) >>> 8*index).toByte)),
              t"010000000100000010000000ffffffff0000000000000000",
              hex(Array.tabulate[Byte](8)(index => ((schemaEnd + 136) >>> 8*index).toByte)),
              t"020000000200000018000000ffffffff0000000000000000" ).join

      test(m"the root's row has no parent, and refers to its child list"):
        hex(slice(image, rows(image, 0), 16))
      . assert(_ == t"ffffffffffff01000000000000000000")

      test(m"each record's row names its parent and link, then holds its slots"):
        hex(slice(image, rows(image, 1), 48))
      . assert: bytes =>
          bytes == List
            ( t"000000000000010001000000100000001c00000000000000",
              t"0000000000000100000000002c0000000000000000000000" ).join

      test(m"the index directory describes a tree of one leaf"):
        hex(section(image, 4))
      . assert: bytes =>
          bytes == List
            ( hex(Array.tabulate[Byte](8)(index => ((schemaEnd + 216) >>> 8*index).toByte)),
              t"010000000100000000000000ffffffff02000000000c0100" ).join

      test(m"the leaf's header and cell pointers are in key order"):
        hex(slice(image, pages(image, 0), 20))
      . assert(_ == t"01000200d80f0000ffffffff00000000ec0fd80f")

      test(m"the leaf's cells are placed from the end of the page downwards"):
        hex(slice(image, pages(image, 0) + 0xfd8, 40))
      . assert: bytes =>
          bytes == List
            ( t"0f00000000000162657461000000000001000000",
              t"10000000000001616c7068610000000000000000" ).join

      test(m"the rest of the leaf is zero"):
        hex(slice(image, pages(image, 0) + 20, 0xfd8 - 20)).s.forall(_ == '0')
      . assert(_ == true)

      test(m"the header carries the document's value hash"):
        hex(image.segment(168.z till 200.z))
      . assert(_ == hex(catalogue.valueHash(catalogueSchema).data))

      test(m"a sealed image says that it is"):
        Ratel(image).open[Ratel]()(ratel.state)
      . assert(_ == Ratel.State.Sealed)

      test(m"a record is found by its key"):
        Ratel(image).open[Ratel]():
          (ratel.root / t"entry").find(t"beta").let: row =>
            (row.index, row.text(t"name"), row.text(t"info"))

      . assert(_ == (1L, t"beta", Unset))

      test(m"a key which no record has finds nothing"):
        Ratel(image).open[Ratel]()((ratel.root / t"entry").find(t"gamma").absent)
      . assert(_ == true)

      test(m"an optional member which is present is read"):
        Ratel(image).open[Ratel]()((ratel.root / t"entry").find(t"alpha").let(_.text(t"info")))
      . assert(_ == t"First letter")

      test(m"the image passes verification"):
        Ratel.open(Offheap(image)).verify()
      . assert(_ == ())

    suite(m"Reading in place"):
      val element = Tel.Type.assign(folio, folioSchema, Tel.Validator.Registry.builtins, Tel.Codec.Bindings.all)
      val image: Ratel = folio.ratel(folioSchema)
      val reader: Ratel.Reader = Ratel.open(image.offheap)
      given reader.type = reader
      val plays = reader.root / t"play"
      def play(title: Text): Ratel.Row of reader.Topic =
        plays.find(title).or(throw IllegalArgumentException(title.s))

      test(m"the document materialises to the model which was written"):
        hex(reader.materialise().bintel(folioSchema, Tel.Codec.Bindings.all))
      . assert(_ == hex(element.bintel(folioSchema, Tel.Codec.Bindings.all)))

      test(m"the image passes verification"):
        reader.verify()
      . assert(_ == ())

      test(m"the reader has the schema which the image carries"):
        reader.schema.name
      . assert(_ == t"folio")

      test(m"a scalar of the root is read"):
        reader.root.text(t"name")
      . assert(_ == t"First Folio")

      test(m"a repeatable member has a size"):
        plays.size
      . assert(_ == 3L)

      test(m"a record is read by its position"):
        plays(Sec).text(t"title")
      . assert(_ == t"Twelfth Night")

      test(m"a position beyond the last record is refused"):
        capture[Ratel.Error](plays(Quat)).reason
      . assert(_ == Ratel.Error.Reason.BadRecordIndex)

      test(m"records are visited in the order they were written"):
        var titles: List[Text] = Nil
        plays.each { row => titles = row.text(t"title").or(t"") :: titles }
        titles.reverse
      . assert(_ == List(t"Hamlet", t"Twelfth Night", t"Cardenio"))

      test(m"the primary index orders records by key"):
        plays.sorted.map(_.text(t"title").or(t""))
      . assert(_ == List(t"Cardenio", t"Hamlet", t"Twelfth Night"))

      test(m"a fixed-width scalar is stored inline, as its codec's bytes"):
        hex(play(t"Hamlet").data(t"acts"))
      . assert(_ == t"00000005")

      test(m"an encoded scalar is read as its text"):
        (play(t"Hamlet").text(t"lines"), play(t"Hamlet").text(t"id"))
      . assert(_ == (t"4024", t"0192b1c2-3d4e-7f5a-8b6c-9d0e1f2a3b4c"))

      test(m"an absent optional scalar is unset"):
        (play(t"Cardenio").text(t"lines"), play(t"Cardenio").has(t"lines"))
      . assert(_ == (Unset, false))

      test(m"the bytes of an absent member cannot be read"):
        capture[Ratel.Error](play(t"Cardenio").data(t"lines")).reason
      . assert(_ == Ratel.Error.Reason.Absent(t"lines"))

      test(m"a required struct is read from its parent's row"):
        play(t"Cardenio").record(t"author").let { row => (row.text(t"name"), row.text(t"born")) }
      . assert(_ == (t"Nick Bottom", t"1579"))

      test(m"an optional struct is read from a row of its own"):
        play(t"Hamlet").record(t"stage").let(_.text(t"city"))
      . assert(_ == t"London")

      test(m"an absent optional struct is unset"):
        play(t"Twelfth Night").record(t"stage").absent
      . assert(_ == true)

      test(m"flags are read as present, absent or counted"):
        val hamlet = play(t"Hamlet")
        (hamlet.flag(t"canon"), hamlet.flag(t"lost"), hamlet.count(t"revised"), play(t"Cardenio").flag(t"lost"))
      . assert(_ == (true, false, 2L, true))

      test(m"the values of a repeatable text scalar are read in order"):
        play(t"Hamlet").texts(t"role")
      . assert(_ == List(t"Hamlet", t"Ophelia"))

      test(m"the values of a repeatable fixed-width scalar are read in order"):
        play(t"Hamlet").texts(t"year")
      . assert(_ == List(t"1603", t"1623"))

      test(m"an empty repeatable scalar has no values"):
        play(t"Cardenio").texts(t"role")
      . assert(_ == Nil)

      test(m"an indexed array is searched for a value"):
        val hamlet = play(t"Hamlet")
        (hamlet.holds(t"role", t"Ophelia"), hamlet.holds(t"role", t"Viola"), hamlet.holds(t"year", t"1623"),
            hamlet.holds(t"year", t"1600"), hamlet.holds(t"year", t"sixteen"))
      . assert(_ == (true, false, true, false, false))

      test(m"the variant a select chose is read by its keyword"):
        (play(t"Hamlet").flag(t"death"), play(t"Hamlet").text(t"marriage"),
            play(t"Twelfth Night").text(t"marriage"), play(t"Twelfth Night").flag(t"death"))
      . assert(_ == (true, Unset, t"Orsino", false))

      test(m"a struct variant is read from a row of its own"):
        play(t"Cardenio").record(t"staged").let(_.text(t"theatre"))
      . assert(_ == t"Whitehall")

      test(m"a secondary index finds records by its first path"):
        plays.where(t"/genre", t"tragedy").map(_.text(t"title").or(t""))
      . assert(_ == List(t"Cardenio", t"Hamlet"))

      test(m"a secondary index follows a path through an optional struct"):
        plays.where(t".stage.city", t"London").map(_.text(t"title").or(t""))
      . assert(_ == List(t"Hamlet"))

      test(m"a secondary index follows a path through a flattened struct"):
        plays.where(t"/author/born", t"1564").map(_.text(t"title").or(t""))
      . assert(_ == List(t"Hamlet"))

      test(m"a lookup with no index to answer it is refused"):
        capture[Ratel.Error](plays.where(t"/title", t"Hamlet")).reason
      . assert(_ == Ratel.Error.Reason.Unindexed)

      test(m"a member the record does not have is refused"):
        capture[Ratel.Error](play(t"Hamlet").text(t"epilogue")).reason
      . assert(_ == Ratel.Error.Reason.Unknown(t"epilogue"))

      test(m"a member of another kind is refused"):
        capture[Ratel.Error](play(t"Hamlet").text(t"author")).reason
      . assert(_ == Ratel.Error.Reason.Inapplicable(t"author"))

      test(m"interned values are stored once"):
        section(image.data, 1).length
      . assert(_ == 24)

      test(m"one record decodes to a value"):
        play(t"Hamlet").record(t"author").let(_.as[Author])
      . assert(_ == Author(t"William Shakespeare", 1564))

      test(m"one record materialises without the rest"):
        hex(play(t"Hamlet").record(t"stage").let(_.materialise()).let(_.bintel(folioSchema.copy(document = Tels.Struct(Array.empty, Array.empty)))).or(Array.empty[Byte])).length > 0
      . assert(_ == true)

    suite(m"Indexes as trees (§9)"):
      val deep: Data = plain(entries(1000, 400), catalogueSchema)
      val spilled: Data = plain(entries(100, 600), catalogueSchema)

      test(m"an index of many long keys is several levels deep"):
        deep.u8(start(deep, 4) + 30)
      . assert(_ >= 3)

      test(m"an image whose index is a deep tree passes verification"):
        Ratel.open(Offheap(deep)).verify()
      . assert(_ == ())

      test(m"a key is found by a descent through the branches"):
        Ratel(deep).open[Ratel]()((ratel.root / t"entry").find(key(613, 400)).let(_.text(t"name")))
      . assert(_ == key(613, 400))

      test(m"a key which no leaf holds finds nothing in a deep tree"):
        Ratel(deep).open[Ratel]()((ratel.root / t"entry").find(key(1000, 400)).absent)
      . assert(_ == true)

      test(m"the leaves are walked in the order of their keys"):
        Ratel(deep).open[Ratel]()((ratel.root / t"entry").sorted.map(_.text(t"name").or(t"")))
      . assert(_ == List.range(0, 1000).map(key(_, 400)))

      test(m"records keep the order they were written in, whatever their keys"):
        Ratel(deep).open[Ratel]()((ratel.root / t"entry")(Ter).text(t"name"))
      . assert(_ == key(2*7919%1000, 400))

      test(m"a deep tree materialises to the model which was written"):
        hex(Ratel.open(Offheap(deep)).materialise().bintel(catalogueSchema, Tel.Codec.Bindings.all))
      . assert: bytes =>
          val element = Tel.Type.assign(entries(1000, 400), catalogueSchema)
          bytes == hex(element.bintel(catalogueSchema, Tel.Codec.Bindings.all))

      test(m"an entry longer than an eighth of a page is spilled, and still found"):
        Ratel(spilled).open[Ratel]()((ratel.root / t"entry").find(key(61, 600)).let(_.text(t"name")))
      . assert(_ == key(61, 600))

      test(m"an image with spilled entries passes verification"):
        Ratel.open(Offheap(spilled)).verify()
      . assert(_ == ())

      test(m"spilled entries are walked in the order of their keys"):
        Ratel(spilled).open[Ratel]()((ratel.root / t"entry").sorted.map(_.text(t"name").or(t"")))
      . assert(_ == List.range(0, 100).map(key(_, 600)))

    suite(m"Opening an image"):
      val image: Ratel = folio.ratel(folioSchema)

      test(m"an image is opened where it lies in memory"):
        image.open[Ratel]()(ratel.root.text(t"name"))
      . assert(_ == t"First Folio")

      test(m"a provider types the root of an image by its schema"):
        image.open[Ratel]():
          val folio = FolioRecords()
          val name: Text = folio.name
          name
      . assert(_ == t"First Folio")

      test(m"a provider finds a record by its key, and reads its members"):
        image.open[Ratel]():
          val hamlet = FolioRecords().play(t"Hamlet")
          hamlet.let { play => (play.genre: Text, play.acts: Long, play.lines: Optional[Long]) }
      . assert(_ == (t"tragedy", 5L, 4024L))

      test(m"a provider reads a struct as a record of its own"):
        image.open[Ratel]():
          val cardenio = FolioRecords().play(t"Cardenio")
          cardenio.let { play => (play.author.name: Text, play.author.born: Optional[Long]) }
      . assert(_ == (t"Nick Bottom", 1579L))

      test(m"a provider reads an optional struct which is absent as unset"):
        image.open[Ratel]():
          FolioRecords().play(t"Twelfth Night").let(_.stage).absent
      . assert(_ == true)

      test(m"a provider reads flags, and repeatable flags and scalars"):
        image.open[Ratel]():
          FolioRecords().play(t"Hamlet").let: play =>
            (play.canon: Boolean, play.lost: Boolean, play.revised: Long, play.role: List[Text])
      . assert(_ == (true, false, 2L, List(t"Hamlet", t"Ophelia")))

      test(m"a provider reads each variant of a select as an optional member"):
        image.open[Ratel]():
          FolioRecords().play(t"Twelfth Night").let: play =>
            (play.marriage: Optional[Text], play.death: Boolean)
      . assert(_ == (t"Orsino", false))

      test(m"a provider's table is sized, ordered and searched"):
        image.open[Ratel]():
          val plays = FolioRecords().play
          (plays.size, plays.sorted.map(_.title: Text), plays.where(_.genre = t"comedy").size)
      . assert(_ == (3L, List(t"Cardenio", t"Hamlet", t"Twelfth Night"), 1))

      test(m"a table is searched by a path through a record"):
        image.open[Ratel]():
          FolioRecords().play.where(_.stage.city = t"London").map(_.title: Text)
      . assert(_ == List(t"Hamlet"))

      test(m"a table is searched for a value of the type its member has"):
        image.open[Ratel]():
          FolioRecords().play.where(_.author.born = 1564L).map(_.title: Text)
      . assert(_ == List(t"Hamlet"))

      test(m"a search by a member which is not indexed is refused"):
        capture[Ratel.Error]:
          image.open[Ratel]() { FolioRecords().play.where(_.title = t"Hamlet"); () }
        . reason
      . assert(_ == Ratel.Error.Reason.Unindexed)

      test(m"a search by a member the record does not have does not compile"):
        demilitarize:
          image.open[Ratel]() { FolioRecords().play.where(_.playwright = t"Fletcher"); () }
        . map(_.message.tt)
      . assert(_.exists(_.contains(t"the record has no member playwright")))

      test(m"a search for a value of another type does not compile"):
        demilitarize:
          image.open[Ratel]() { FolioRecords().play.where(_.author.born = t"1564"); () }
        . map(_.message.tt)
      . assert(_.exists(_.contains(t"the member born is read as")))

      test(m"a path does not go through a member which is not a record"):
        demilitarize:
          image.open[Ratel]() { FolioRecords().play.where(_.title.length = 6); () }
        . map(_.message.tt)
      . assert(_.exists(_.contains(t"the member title is not a record")))

      test(m"a scalar is read through an instance of the caller's own"):
        given ("u32" is Intensional in Ratel.Provider from Ratel.Cell to Text) = Intensional:
          case Ratel.Cell.Value(text) => t"$text acts"
          case _                      => t""

        image.open[Ratel]()(FolioRecords().play(t"Hamlet").let(_.acts: Text))
      . assert(_ == t"5 acts")

      test(m"a record which contains itself is read as far as its type goes"):
        val lineage: Ratel = LineageFixture.lineage.ratel(LineageFixture.schema)

        lineage.open[Ratel]():
          val root = LineageRecords()
          (root.house: Text, root.heir.let(_.name: Text), root.heir.let(_.heir: Optional[Ratel.Cell]).absent)
      . assert(_ == (t"Lancaster", t"Hal", false))

      test(m"a TEL record which contains itself is read as far as its type goes"):
        val root = LineageTelRecords.record(LineageFixture.lineage)
        (root.house: Text, root.heir.let(_.name: Text), root.heir.let(_.heir: Optional[Tel]).absent)
      . assert(_ == (t"Lancaster", t"Hal", false))

      test(m"a member the schema does not declare is not a member of the record"):
        demilitarize:
          image.open[Ratel]()(FolioRecords().playwright)
        . nil
      . assert(_ == false)

      test(m"a provider refuses an image written with another schema"):
        val other: Ratel = catalogue.ratel(catalogueSchema)
        capture[Ratel.Error](other.open[Ratel]() { FolioRecords(); () }).reason
      . assert(_ == Ratel.Error.Reason.Mismatched)

      test(m"a row may not be read through another reader"):
        demilitarize:
          val first = image.open[Ratel]()((ratel.root / t"play")(Prim))
          image.open[Ratel]()(first.text(t"title"))
        . map(_.message.tt)

      // The row's own reader is what is missing. `Ratel.Reader` gives a message of its own for
      // this (`@missingContext`), which the compiler on Scala's `main` line does not show here,
      // so the test is of the refusal and of the reader it names, not of that wording.
      . assert(_.exists(_.contains(t"Ratel.Reader of first.Topic")))

      test(m"a row is read through its own reader within another's block"):
        val other: Ratel = catalogue.ratel(catalogueSchema)

        image.open[Ratel](): outer ?=>
          val first = (outer.root / t"play")(Prim)
          other.open[Ratel]()(first.text(t"title"))
      . assert(_ == t"Hamlet")

      test(m"a record is read through its own reader within another's block"):
        val other: Ratel = catalogue.ratel(catalogueSchema)

        image.open[Ratel]():
          val hamlet = FolioRecords().play(t"Hamlet")
          other.open[Ratel]()(hamlet.let(_.title: Text))
      . assert(_ == t"Hamlet")

      test(m"the reader may be named in the block"):
        image.open[Ratel]() { reader ?=> (reader.root / t"play").size }
      . assert(_ == 3L)

      test(m"a view of an image is opened"):
        Offheap(image.data).open[Ratel]()(ratel.schema.name)
      . assert(_ == t"folio")

      test(m"an image is verified as it is opened"):
        image.open[Ratel](Ratel.Flag.Verify)(ratel.valueHash.present)
      . assert(_ == true)

      test(m"an image is not opened for writing"):
        capture[Ratel.Error](image.open[Ratel](Read & Write)(ratel.schema.name)).reason
      . assert(_ == Ratel.Error.Reason.Unwritable)

      test(m"a codec of the application's is bound as an image is opened"):
        val schema = schemaOf:
          Text("""|tel 1.0 specification.tel/tels:2.1.0
              |
              |name ledger
              |
              |scalar Amount
              |  encoding decimal-varint
              |
              |document
              |  field amount Amount
              |""".stripMargin)

        val codecs = CodecTests.bindings.orElse(Tel.Codec.Bindings.all)
        val ledger = t"tel 1.0\n\namount 300\n".read[Tel].ratel(schema, codecs)
        ledger.open[Ratel](Ratel.Flag.Codecs(CodecTests.bindings))(ratel.root.text(t"amount"))
      . assert(_ == t"300")

      test(m"an encoding with no codec bound to it is refused"):
        val schema = schemaOf:
          Text("""|tel 1.0 specification.tel/tels:2.1.0
              |
              |name ledger
              |
              |scalar Amount
              |  encoding decimal-varint
              |
              |document
              |  field amount Amount
              |""".stripMargin)

        val codecs = CodecTests.bindings.orElse(Tel.Codec.Bindings.all)
        val ledger = t"tel 1.0\n\namount 300\n".read[Tel].ratel(schema, codecs)
        capture[Ratel.Error](ledger.open[Ratel]()(ratel.root.text(t"amount"))).reason
      . assert(_ == Ratel.Error.Reason.CodecUnresolved)

    suite(m"Losslessness over the conformance corpus (P5)"):
      val codecs = CodecTests.bindings.orElse(Tel.Codec.Bindings.all)

      CorpusLoader.positive.each: testcase =>
        val pragma = testcase.source.utf8.load[Tel].metadata.pragma

        val schema: Optional[Tels] = pragma.let(CorpusLoader.referenceStem(_)).let: stem =>
          if stem == t"tels" then Tels.Axiom.tels
          else CorpusLoader.auxiliarySchema(t"pos", stem).let: auxiliary =>
            Tels.Validation.validate(auxiliary.read[Tel].as[Tels])

        schema.let: schema =>
          test(m"${testcase.stem} survives a round trip through RaTEL"):
            val element =
              Tel.Type.assign(testcase.source.read[Tel], schema, Tel.Validator.Registry.builtins, codecs)

            val reader = Ratel.open(Offheap(Ratel.encode(element, schema, codecs).data), codecs)
            reader.verify()
            hex(reader.materialise().bintel(schema, codecs)) == hex(element.bintel(schema, codecs))
          . assert(_ == true)

          test(m"${testcase.stem} is sealed from its rows as it is from its model"):
            val element =
              Tel.Type.assign(testcase.source.read[Tel], schema, Tel.Validator.Registry.builtins, codecs)

            val written = Ratel.encode(element, schema, codecs).data
            val target = Holding()
            Ratel.open(Offheap(written), codecs).seal(target)
            same(committed(target), written)
          . assert(_ == true)

    suite(m"Reader error conditions (§14)"):
      import Ratel.Error.Reason
      val image: Data = plain(catalogue, catalogueSchema)
      val variable = start(image, 2)
      val tables = start(image, 3)
      val indexes = start(image, 4)
      val root = rows(image, 0)
      val entries = rows(image, 1)
      val leaf = pages(image, 0)

      test(m"an untouched image is sound"):
        Ratel.open(Offheap(image)).verify()
      . assert(_ == ())

      test(m"↯/t.5.26: the slot of a member which is absent, if it is not zero, is reported"):
        reason(patched(image, entries + 24 + 16, List(4)))
      . assert(_ == Reason.NonzeroPadding)

      test(m"↯/t.5.26: padding after a value which is not zero is reported"):
        reason(patched(image, variable + 0x10 + 4 + 5, List(1)))
      . assert(_ == Reason.NonzeroPadding)

      test(m"↯/t.5.26: padding at the end of a row which is not zero is reported"):
        reason(patched(image, entries + 20, List(1)))
      . assert(_ == Reason.NonzeroPadding)

      test(m"↯/t.5.26: a bit of the presence bitmap which no slot has is reported if set"):
        reason(patched(image, entries + 8, List(3)))
      . assert(_ == Reason.NonzeroPadding)

      test(m"↯/t.5.26: what is not zero is not reported by a reader which does not verify"):
        Ratel(patched(image, entries + 20, List(1))).open[Ratel]():
          (ratel.root / t"entry").find(t"alpha").let(_.text(t"info"))
      . assert(_ == t"First letter")

      test(m"↯/t.5.1: another magic number is refused"):
        reason(patched(image, 0, List(0xb2)))
      . assert(_ == Reason.BadMagic)

      test(m"↯/t.5.2: another version is refused"):
        reason(patched(image, 4, List(2)))
      . assert(_ == Reason.UnsupportedVersion)

      test(m"↯/t.5.3: a reserved byte which is set is refused"):
        reason(patched(image, 5, List(1)))
      . assert(_ == Reason.ReservedSet)

      test(m"↯/t.5.3: a reserved flag which is set is refused"):
        reason(patched(image, 6, List(0x16)))
      . assert(_ == Reason.ReservedSet)

      test(m"↯/t.5.4: a file shorter than a header is refused"):
        reason(image.segment(Prim till 100.z))
      . assert(_ == Reason.BadLength)

      test(m"↯/t.5.4: a committed length beyond the file is refused"):
        reason(patched(image, 8, little(image.length + 8, 8)))
      . assert(_ == Reason.BadLength)

      test(m"↯/t.5.5: a misaligned section is refused"):
        reason(patched(image, 64, little(variable + 4, 8)))
      . assert(_ == Reason.BadDirectory)

      test(m"↯/t.5.5: a section beyond the committed length is refused"):
        reason(patched(image, 80, little(image.length, 8)))
      . assert(_ == Reason.BadDirectory)

      test(m"↯/t.5.5: a section which holds more than it has room for is refused"):
        reason(patched(image, 72, little(64, 8)))
      . assert(_ == Reason.BadDirectory)

      test(m"↯/t.5.5: a directory which is not as long as its capacity is refused"):
        reason(patched(image, 96, little(32, 8)))
      . assert(_ == Reason.BadDirectory)

      test(m"↯/t.5.6: sections which overlap are refused"):
        reason(patched(image, 88, little(variable, 8)))
      . assert(_ == Reason.ExtentsOverlap)

      test(m"↯/t.5.6: a table whose rows lie over a section is refused"):
        reason(patched(image, tables + 32, little(variable, 8)))
      . assert(_ == Reason.ExtentsOverlap)

      test(m"↯/t.5.7: a digests flag with no digests is refused"):
        reason(patched(image, 6, List(7)))
      . assert(_ == Reason.DigestMismatch)

      test(m"↯/t.5.7: a body which does not match its digest fails verification"):
        val digested = catalogue.ratel(catalogueSchema).data
        reason(patched(digested, start(digested, 2) + 0x14, List(0x62)))
      . assert(_ == Reason.DigestMismatch)

      test(m"↯/t.5.7: a header which does not match its digest fails verification"):
        val digested = catalogue.ratel(catalogueSchema).data
        reason(patched(digested, 168, List(digested.u8(168) ^ 1)))
      . assert(_ == Reason.DigestMismatch)

      test(m"↯/t.5.8: a signature which is not structurally one is refused"):
        reason(patched(image, 201, List(image.u8(201) ^ 1)))
      . assert(_ == Reason.BadSignature)

      test(m"↯/t.5.9: a schema which does not decode is refused"):
        reason(patched(image, 234, List(0)))
      . assert(_ == Reason.SchemaUndecodable)

      test(m"↯/t.5.10: a schema which does not have its signature is refused"):
        reason(patched(image, 201, List(image.u8(201) ^ 1, image.u8(202) ^ 1)))
      . assert(_ == Reason.SignatureMismatch)

      test(m"↯/t.5.11: a schema which interns a fixed-width scalar cannot be laid out"):
        val schema = schemaOf:
          Text("""|tel 1.0 specification.tel/tels:2.1.0
              |
              |name census
              |
              |scalar Count
              |  encoding u32
              |  intern
              |
              |document
              |  field players Count
              |""".stripMargin)

        capture[Ratel.Error](t"tel 1.0\n\nplayers 6\n".read[Tel].ratel(schema)).reason
      . assert(_ == Reason.SchemaUnlayoutable)

      test(m"↯/t.5.12: a table whose rows are not the size of its layout is refused"):
        reason(patched(image, tables + 48, little(32, 4)))
      . assert(_ == Reason.BadTableDirectory)

      test(m"↯/t.5.12: a table with more rows than it has room for is refused"):
        reason(patched(image, tables + 40, little(3, 4)))
      . assert(_ == Reason.BadTableDirectory)

      test(m"↯/t.5.12: a free list which begins beyond the table is refused"):
        reason(patched(image, tables + 52, little(9, 4)))
      . assert(_ == Reason.BadTableDirectory)

      test(m"↯/t.5.13: a root table of two rows is refused"):
        reason(patched(image, tables + 8, little(2, 4) + little(2, 4)))
      . assert(_ == Reason.BadRootTable)

      test(m"↯/t.5.13: a root row which is not live is refused"):
        reason(patched(image, root + 6, List(0)))
      . assert(_ == Reason.BadRootTable)

      test(m"↯/t.5.14: a ref which is not a multiple of four fails its access"):
        reason(patched(image, entries + 36, little(2, 4)))
      . assert(_ == Reason.BadRef)

      test(m"↯/t.5.14: an item which runs beyond its region fails its access"):
        reason(patched(image, variable + 0x1c, little(400, 4)))
      . assert(_ == Reason.BadRef)

      test(m"↯/t.5.14: a list which holds more than it has room for fails its access"):
        reason(patched(image, variable + 4, little(3, 4)))
      . assert(_ == Reason.BadRef)

      test(m"↯/t.5.15: a child beyond the end of its table fails its access"):
        reason(patched(image, variable + 12, little(5, 4)))
      . assert(_ == Reason.BadRecordIndex)

      test(m"↯/t.5.15: a child which is a free row fails its access"):
        reason(patched(image, entries + 30, List(0)))
      . assert(_ == Reason.BadRecordIndex)

      test(m"a lazy reader still serves the records which are sound"):
        val damaged = patched(image, entries + 36, little(2, 4))

        Ratel(damaged).open[Ratel]():
          val entries = ratel.root / t"entry"

          ( entries.find(t"alpha").let(_.text(t"info")),
            capture[Ratel.Error](entries(Sec).text(t"name")).reason )

      . assert(_ == (t"First letter", Reason.BadRef))

      test(m"↯/t.5.16: a row which is reached twice is refused"):
        val schema = schemaOf:
          Text("""|tel 1.0 specification.tel/tels:2.1.0
              |
              |name cast
              |
              |record Player
              |  field name String key
              |
              |document
              |  field player Player repeatable
              |  field lead Player optional
              |""".stripMargin)

        val cast = plain(t"tel 1.0\n\nplayer Bottom\nplayer Flute\nlead Snug\n".read[Tel], schema)
        reason(patched(cast, rows(cast, 0) + 16, little(0, 4)))
      . assert(_ == Reason.RowRevisited)

      val verdictSchema = schemaOf:
        Text("""|tel 1.0 specification.tel/tels:2.1.0
            |
            |name verdict
            |
            |select Ending
            |  variant death Flag
            |  variant marriage String
            |
            |document
            |  field title String
            |  select Ending
            |""".stripMargin)

      test(m"↯/t.5.17: a tag which is no variant's keyword index fails its access"):
        val verdict = plain(t"tel 1.0\n\ntitle Hamlet\ndeath\n".read[Tel], verdictSchema)
        reason(patched(verdict, rows(verdict, 0) + 12, little(7, 4)))
      . assert(_ == Reason.BadTag)

      test(m"↯/t.5.18: a text which is not UTF-8 fails its access"):
        reason(patched(image, variable + 0x14, List(0xff)))
      . assert(_ == Reason.BadUtf8)

      test(m"↯/t.5.19: an encoding with no codec bound to it is refused"):
        val folioImage = folio.ratel(folioSchema)
        capture[Ratel.Error](Ratel.open(folioImage.offheap, Tel.Codec.Bindings.none)).reason
      . assert(_ == Reason.CodecUnresolved)

      test(m"↯/t.5.20: bytes which a codec rejects fail their access"):
        val schema = schemaOf:
          Text("""|tel 1.0 specification.tel/tels:2.1.0
              |
              |name measure
              |
              |scalar Reading
              |  encoding f64
              |
              |document
              |  field reading Reading
              |""".stripMargin)

        val measure = plain(t"tel 1.0\n\nreading 0.5\n".read[Tel], schema)
        reason(patched(measure, rows(measure, 0) + 8, List(0xff, 0xf8, 0, 0, 0, 0, 0, 0)))
      . assert(_ == Reason.CodecDecodeFailed)

      test(m"↯/t.5.21: bytes which are not those their value encodes to are refused if asked"):
        val schema = schemaOf:
          Text("""|tel 1.0 specification.tel/tels:2.1.0
              |
              |name ledger
              |
              |scalar Amount
              |  encoding decimal-varint
              |
              |document
              |  field amount Amount
              |""".stripMargin)

        val codecs = CodecTests.bindings.orElse(Tel.Codec.Bindings.all)
        val ledger = t"tel 1.0\n\namount 300\n".read[Tel].ratel(schema, codecs).data

        // The varint of 300 gives way to an overlong one of zero, which the codec reads.
        val overlong = Ratel(patched(ledger, start(ledger, 2) + 4, List(0x80, 0x00)))
        val bound = Ratel.Flag.Codecs(CodecTests.bindings)

        ( overlong.open[Ratel](bound)(ratel.root.text(t"amount")),
          capture[Ratel.Error](overlong.open[Ratel](bound, Ratel.Flag.Canonical)(ratel.root.text(t"amount")))
          . reason )
      . assert(_ == (t"0", Reason.CodecNoncanonical))

      test(m"↯/t.5.22: a value which does not have its declared width is not written"):
        val schema = schemaOf:
          Text("""|tel 1.0 specification.tel/tels:2.1.0
              |
              |name seal
              |
              |scalar Mark
              |  encoding base-256
              |  width 4
              |
              |document
              |  field mark Mark
              |""".stripMargin)

        val mark = Base256.encode(Array[Byte](1, 2))
        capture[Ratel.Error](t"tel 1.0\n\nmark $mark\n".read[Tel].ratel(schema)).reason
      . assert(_ == Reason.WidthMismatch)

      test(m"↯/t.5.23: an index of a kind which is not known is refused"):
        reason(patched(image, indexes + 28, List(1)))
      . assert(_ == Reason.BadIndex)

      test(m"↯/t.5.23: an index whose root is beyond its pages is refused"):
        reason(patched(image, indexes + 16, little(4, 4)))
      . assert(_ == Reason.BadIndex)

      test(m"↯/t.5.23: a page of a type which is not known fails its lookup"):
        val damaged = patched(image, leaf, List(3))
        capture[Ratel.Error](Ratel(damaged).open[Ratel]()((ratel.root / t"entry").find(t"beta"))).reason
      . assert(_ == Reason.BadIndex)

      test(m"↯/t.5.23: a cell which begins outside the cell area fails verification"):
        reason(patched(image, leaf + 16, little(0x20, 2)))
      . assert(_ == Reason.BadIndex)

      test(m"↯/t.5.23: an entry which does not end where its key does fails verification"):
        reason(patched(image, leaf + 0xfd8 + 2 + 9, List(1)))
      . assert(_ == Reason.BadIndex)

      test(m"↯/t.5.24: entries which are out of order fail verification"):
        reason(patched(image, leaf + 16, little(0xfd8, 2) + little(0xfec, 2)))
      . assert(_ == Reason.BadTree)

      test(m"↯/t.5.24: a branch where a leaf should be fails its lookup"):
        val damaged = patched(image, leaf, List(2))
        capture[Ratel.Error](Ratel(damaged).open[Ratel]()((ratel.root / t"entry").find(t"beta"))).reason
      . assert(_ == Reason.BadTree)

      test(m"↯/t.5.24: a leaf which is chained to itself fails verification"):
        reason(patched(image, leaf + 8, little(0, 4)))
      . assert(_ == Reason.BadTree)

      test(m"↯/t.5.25: an entry which names the wrong child fails verification"):
        reason(patched(image, leaf + 0xfd8 + 2 + 14, List(0)))
      . assert(_ == Reason.IndexDisagrees)

      test(m"↯/t.5.25: an index with fewer entries than children fails verification"):
        val single = patched(patched(image, leaf + 2, little(1, 2)), indexes + 24, little(1, 4))
        reason(single)
      . assert(_ == Reason.IndexDisagrees)

      test(m"↯/t.5.27: a document which does not have its value hash fails verification"):
        reason(patched(image, 168, List(image.u8(168) ^ 1)))
      . assert(_ == Reason.ValueHashMismatch)

      test(m"↯/t.5.28: digests in a file which is not sealed are refused"):
        reason(patched(image, 6, List(3)))
      . assert(_ == Reason.InvalidState)

      test(m"↯/t.5.28: a file which is both sealed and dirty is refused"):
        reason(patched(image, 6, List(14)))
      . assert(_ == Reason.InvalidState)

      test(m"↯/t.5.28: a sealed file which counts garbage is refused"):
        reason(patched(image, 160, little(8, 8)))
      . assert(_ == Reason.InvalidState)

      test(m"↯/t.5.28: a sealed file with room beyond its last extent is refused"):
        val longer = Array.tabulate[Byte](image.length + 8): index =>
          if index < image.length then image.u8(index).toByte else 0.toByte

        reason(patched(longer, 8, little(image.length + 8, 8)))
      . assert(_ == Reason.InvalidState)

      test(m"↯/t.5.28: a sealed list with room to spare fails verification"):
        reason(patched(image, variable, little(2, 4) + little(1, 4)))
      . assert(_ == Reason.InvalidState)

      test(m"↯/t.5.29: a dirty file is refused"):
        reason(patched(image, 6, List(8)))
      . assert(_ == Reason.Dirty)

      test(m"↯/t.5.30: a row which names another parent fails verification"):
        reason(patched(image, entries, little(1, 4)))
      . assert(_ == Reason.BadRowHeader)

      test(m"↯/t.5.30: a row which names another link fails verification"):
        reason(patched(image, entries + 4, little(1, 2)))
      . assert(_ == Reason.BadRowHeader)

      test(m"↯/t.5.30: a row with a reserved flag set fails verification"):
        reason(patched(image, entries + 6, little(3, 2)))
      . assert(_ == Reason.BadRowHeader)

    suite(m"Sharing a published image between readers"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory

      // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
      // scratch directory, and `check` always runs inline, within it.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
        val directory: Path on Local = handle.stem
        val file: Path on Local = directory / "catalogue.ratel"

        val revised: Tel =
          t"tel 1.0\n\nentry\n  name alpha\n\nentry\n  name beta\n  info  Second letter\n".read[Tel]

        def info(view: Offheap, key: Text): Optional[Text] =
          view.open[Ratel]() { (ratel.root / t"entry").find(key).let(_.text(t"info")) }

        test(m"an image published under a name is read in place from the file"):
          unsafely:
            file.claim[Ratel](_.publish(catalogue.ratel(catalogueSchema)))
            file.open[Ratel]() { (ratel.root / t"entry").find(t"alpha").let(_.text(t"info")) }
        . check(_ == t"First letter")

        test(m"a file is verified as it is opened"):
          unsafely(file.open[Ratel](Ratel.Flag.Verify)((ratel.root / t"entry").size))
        . check(_ == 2L)

        test(m"a view of a mapped file is opened as it is"):
          unsafely(file.mapped(info(_, t"alpha")))
        . check(_ == t"First letter")

        test(m"a file which is not an image is refused as it is opened"):
          val other: Path on Local = directory / "prologue"

          unsafely:
            other.write(t"Two households, both alike in dignity")
            capture[Ratel.Error](other.open[Ratel]()(ratel.schema.name)).reason
        . check(_ == Ratel.Error.Reason.BadLength)

        test(m"a reader sees a new edition once it refreshes"):
          unsafely:
            file.observe[Ratel]: reader =>
              val before = reader.map(info(_, t"beta"))
              file.claim[Ratel](_.publish(revised.ratel(catalogueSchema)))
              val stale = reader.map(info(_, t"beta"))
              val moved = reader.refresh()
              (before, stale, moved, reader.map(info(_, t"beta")))
        . check(_ == (Unset, Unset, true, t"Second letter"))

        test(m"a view of an old edition outlives its replacement"):
          unsafely:
            file.observe[Ratel]: reader =>
              reader.map: view =>
                view.open[Ratel]():
                  val entries = ratel.root / t"entry"
                  file.claim[Ratel](_.publish(catalogue.ratel(catalogueSchema)))
                  reader.refresh()
                  entries.find(t"beta").let(_.text(t"info"))
        . check(_ == t"Second letter")

    suite(m"Sharing an image of a declared type"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory

      // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
      // scratch directory, and `check` always runs inline, within it.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
        val directory: Path on Local = handle.stem
        val file: Path on Local = directory / "playbill.ratel"

        val playbill = Playbill(List(Part(t"Hamlet", t"Hamlet"), Part(t"Viola", t"Twelfth Night")))
        val recast = Playbill(List(Part(t"Hamlet", t"Hamlet"), Part(t"Feste", t"Twelfth Night")))

        test(m"an image of a value is published under a name claimed for its type"):
          unsafely:
            file.claim[Ratel of Playbill](_.publish(playbill.ratel))
            file.open[Ratel of Playbill]()(ratel.root.as[Playbill])
        . check(_ == playbill)

        test(m"a name claimed for a type takes no image of another type"):
          demilitarize:
            unsafely(file.claim[Ratel of Playbill](_.publish(Troupe(List(t"Snug")).ratel)))
          . map(_.message.tt)
        . check(!_.nil)

        test(m"a name claimed for a type takes no image of no declared type"):
          demilitarize:
            unsafely(file.claim[Ratel of Playbill](_.publish(catalogue.ratel(catalogueSchema))))
          . map(_.message.tt)
        . check(!_.nil)

        test(m"an observer opens the image in one block, and finds a record by its key"):
          unsafely:
            file.observe[Ratel of Playbill]: observer =>
              observer.open()((ratel.root / t"part").find(t"Viola").let(_.as[Part]))
        . check(_ == Part(t"Viola", t"Twelfth Night"))

        test(m"an observer opens the image with flags, as a file is opened"):
          unsafely(file.observe[Ratel of Playbill](_.open(Ratel.Flag.Verify)((ratel.root / t"part").size)))
        . check(_ == 2L)

        test(m"an observer of any image opens it with no type declared"):
          unsafely:
            file.observe[Ratel]: observer =>
              observer.open()((ratel.root / t"part").where(t"/play", t"Hamlet").size)
        . check(_ == 1)

        test(m"a file which holds an image of another type is refused as it is opened"):
          unsafely(capture[Ratel.Error](file.open[Ratel of Troupe]()(ratel.root.as[Troupe])).reason)
        . check(_ == Ratel.Error.Reason.Mismatched)

        test(m"an observer refuses an image of another type"):
          unsafely:
            file.observe[Ratel of Troupe]: observer =>
              capture[Ratel.Error](observer.open()(ratel.root.as[Troupe])).reason
        . check(_ == Ratel.Error.Reason.Mismatched)

        test(m"an image of the declared type on the heap is opened as its type"):
          playbill.ratel.open[Ratel of Playbill]()(ratel.root.as[Playbill])
        . check(_ == playbill)

        test(m"an observer's block sees a new edition once the observer refreshes"):
          unsafely:
            file.observe[Ratel of Playbill]: observer =>
              def feste: Boolean = observer.open()((ratel.root / t"part").find(t"Feste").present)
              val before = feste
              file.claim[Ratel of Playbill](_.publish(recast.ratel))
              val stale = feste
              val moved = observer.refresh()
              (before, stale, moved, feste)
        . check(_ == (false, false, true, true))

        test(m"a block which is open across a refresh keeps its edition"):
          unsafely:
            file.observe[Ratel of Playbill]: observer =>
              observer.open():
                val parts = ratel.root / t"part"
                file.claim[Ratel of Playbill](_.publish(playbill.ratel))
                observer.refresh()
                parts.find(t"Feste").present
        . check(_ == true)

        test(m"a publisher and an observer on another thread share the one declaration"):
          val ready = java.util.concurrent.CountDownLatch(1)
          val published = java.util.concurrent.CountDownLatch(1)
          val seen = java.util.concurrent.atomic.AtomicReference[List[Text]](Nil)

          val observing: Runnable = () =>
            unsafely:
              file.observe[Ratel of Playbill]: observer =>
                ready.countDown()
                published.await()
                observer.refresh()
                seen.set(observer.open()((ratel.root / t"part").sorted.map(_.text(t"name").or(t""))))

          val reader = new Thread(observing)

          reader.start()
          ready.await()
          unsafely(file.claim[Ratel of Playbill](_.publish(recast.ratel)))
          published.countDown()
          reader.join()
          seen.get
        . check(_ == List(t"Feste", t"Hamlet"))

    suite(m"Changing an image in place (§10)"):
      import Ratel.Error.Reason
      val empty: Tel = t"tel 1.0\n".read[Tel]

      // The catalogue's schema, but for a catalogue which may have no entries, as one which
      // is begun empty has.
      val listSchema: Tels = schemaOf:
        Text("""|tel 1.0 specification.tel/tels:2.1.0
            |
            |name catalogue
            |
            |record Entry
            |  field name String key
            |  field info String optional
            |
            |document
            |  field entry Entry optional repeatable
            |""".stripMargin)

      // The names of the catalogue's entries, in the order the document has them.
      def names(holding: Holding): List[Text] =
        var found: List[Text] = Nil
        holding.open[Ratel]()((ratel.root / t"entry").each { row => found = row.text(t"name").or(t"") :: found })
        found.reverse

      test(m"a sealed image which is opened for writing is unsealed"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)
        val within = holding.open[Ratel](Read & Write)(ratel.state)
        (within, holding.u16(6L), holding.open[Ratel]()(ratel.state))
      . assert(_ == (Ratel.State.Unsealed, 0, Ratel.State.Unsealed))

      test(m"an image which was unsealed and not changed is sound"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)
        holding.open[Ratel](Read & Write)(())
        sound(holding)
      . assert(_ == ())

      test(m"an image is dirty for as long as it is open for writing"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)

        holding.open[Ratel](Read & Write):
          val copy = Ratel(holding.read(0L, holding.size.toInt))
          capture[Ratel.Error](copy.open[Ratel]()(ratel.state)).reason
      . assert(_ == Reason.Dirty)

      test(m"an image which cannot be changed is not opened for writing"):
        capture[Ratel.Error](catalogue.ratel(catalogueSchema).open[Ratel](Read & Write)(())).reason
      . assert(_ == Reason.Unwritable)

      test(m"a record is not put into an image which was opened for reading"):
        capture[Ratel.Error]:
          catalogue.ratel(catalogueSchema).open[Ratel]()((ratel.root / t"entry").insert(Entry(t"gamma")))
        . reason
      . assert(_ == Reason.Unwritable)

      // The history of §13: the worked example's document, reached by changes.
      val history: Holding = Holding(empty.ratel(listSchema).data)

      test(m"records are inserted, before and after others"):
        history.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          entries.insert(Entry(t"beta"))
          entries.insert(Prim, Entry(t"alpha"))
          entries.find(t"alpha").let(_.info = t"First letter")
          entries.insert(Entry(t"gamma"))

        names(history)
      . assert(_ == List(t"alpha", t"beta", t"gamma"))

      test(m"a record keeps its row when another is put before it"):
        history.open[Ratel]():
          val entries = ratel.root / t"entry"
          (entries.find(t"beta").let(_.index), entries.find(t"alpha").let(_.index))
      . assert(_ == (0L, 1L))

      test(m"a record is deleted, and its row left free"):
        history.open[Ratel](Read & Write)((ratel.root / t"entry").find(t"gamma").let(_.delete()))
        names(history)
      . assert(_ == List(t"alpha", t"beta"))

      test(m"the image which was changed is sound, with a free row and garbage in it"):
        sound(history)
        val image = history.read(0L, history.size.toInt)
        (image.u32(start(image, 3) + 32 + 20), image.u64(160) > 0L)
      . assert(_ == (2L, true))

      test(m"the image holds the document which the changes make"):
        history.open[Ratel]()(hex(ratel.materialise().bintel(listSchema, Tel.Codec.Bindings.all)))
      . assert: bytes =>
          val element = Tel.Type.assign(catalogue, listSchema)
          bytes == hex(element.bintel(listSchema, Tel.Codec.Bindings.all))

      test(m"sealing it gives the bytes which the document seals to, whatever its history"):
        history.open[Ratel]()(hex(ratel.seal().data))
      . assert(_ == canonical(catalogue, listSchema))

      test(m"a record with the key of another is refused"):
        history.open[Ratel](Read & Write):
          capture[Tel.Error]((ratel.root / t"entry").insert(Entry(t"alpha"))).reason
      . assert(_ == Tel.Error.Reason.DuplicateKeyValue)

      test(m"a change which is refused leaves every byte as it was"):
        val before = hex(history.read(0L, history.size.toInt))

        history.open[Ratel](Read & Write):
          safely((ratel.root / t"entry").insert(Entry(t"beta", t"Second letter")))
          safely((ratel.root / t"entry").find(t"beta").let(_.set(t"name", t"alpha")))
          safely((ratel.root / t"entry").find(t"beta").let(_.unset(t"name")))

        hex(history.read(0L, history.size.toInt)) == before
      . assert(_ == true)

      test(m"a record is not given the key of another"):
        history.open[Ratel](Read & Write):
          capture[Tel.Error]((ratel.root / t"entry").find(t"beta").let(_.set(t"name", t"alpha"))).reason
      . assert(_ == Tel.Error.Reason.DuplicateKeyValue)

      test(m"a member which must be present is not unset"):
        history.open[Ratel](Read & Write):
          capture[Tel.Error]((ratel.root / t"entry").find(t"beta").let(_.unset(t"name"))).reason
      . assert(_ == Tel.Error.Reason.RequiredMemberAbsent)

      test(m"a record which is given another key is found by it, and not by the old one"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)

        holding.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          entries.find(t"alpha").let(_.set(t"name", t"omega"))
          (entries.find(t"omega").let(_.text(t"info")), entries.find(t"alpha").absent, entries.sorted.size)
      . assert(_ == (t"First letter", true, 2))

      test(m"an optional member is unset, and set again"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)

        holding.open[Ratel](Read & Write):
          val alpha = (ratel.root / t"entry").find(t"alpha")
          alpha.let(_.unset(t"info"))
          val absent = alpha.let(_.text(t"info"))
          alpha.let(_.set(t"info", t"The first"))
          (absent, alpha.let(_.text(t"info")))
      . assert(_ == (Unset, t"The first"))

      test(m"a record is replaced where it lies in its collection"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)

        holding.open[Ratel](Read & Write):
          (ratel.root / t"entry").find(t"alpha").let(_.replace(Entry(t"aleph", t"Another first")))

        sound(holding)
        (names(holding), holding.open[Ratel]()((ratel.root / t"entry").find(t"aleph").let(_.text(t"info"))))
      . assert(_ == (List(t"aleph", t"beta"), t"Another first"))

      test(m"the last record of a member which must have one is not deleted"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)

        holding.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          entries.find(t"alpha").let(_.delete())
          (capture[Tel.Error](entries.find(t"beta").let(_.delete())).reason, entries.count)
      . assert(_ == (Tel.Error.Reason.RequiredMemberAbsent, 1L))

      test(m"a record is moved among its siblings, and found by its key as before"):
        val holding = Holding(listing(List(1, 2, 3, 4), 4).ratel(catalogueSchema).data)

        holding.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          entries.move(Prim, Ter)
          entries.move(Quat, Prim)

        sound(holding)
        (names(holding), holding.open[Ratel]()(hex(ratel.seal().data)))
      . assert(_ == (List(t"0004", t"0002", t"0003", t"0001"), canonical(listing(List(4, 2, 3, 1), 4), catalogueSchema)))

      // Growth past every capacity: the tables, the regions, the child list and the index.
      val numbers: List[Int] = List.range(0, 1500).map(_*7919%1500)
      val grown: Holding = Holding(empty.ratel(listSchema).data)

      test(m"many records are inserted into an image which began empty"):
        grown.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          numbers.each { number => entries.insert(Entry(key(number, 40))) }
          entries.count
      . assert(_ == 1500L)

      test(m"the image which grew is sound"):
        sound(grown)
      . assert(_ == ())

      test(m"its index is a tree of several levels, and orders the records by key"):
        val image = grown.read(0L, grown.size.toInt)
        val height = image.u8(start(image, 4) + 30)
        val sorted = grown.open[Ratel]()((ratel.root / t"entry").sorted.map(_.text(t"name").or(t"")))
        (height >= 2, sorted == List.range(0, 1500).map(key(_, 40)))
      . assert(_ == (true, true))

      test(m"sealing the image which grew gives the bytes its document seals to"):
        grown.open[Ratel]()(hex(ratel.seal().data))
      . assert(_ == canonical(listing(numbers, 40), listSchema))

      test(m"every other record is deleted, and the image is sound"):
        grown.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          List.range(0, 750).each { number => entries.find(key(2*number, 40)).let(_.delete()) }

        sound(grown)
        grown.open[Ratel]()((ratel.root / t"entry").count)
      . assert(_ == 750L)

      test(m"what is left seals to the bytes its document seals to"):
        grown.open[Ratel]()(hex(ratel.seal().data))
      . assert(_ == canonical(listing(numbers.filter(_%2 == 1), 40), listSchema))

      test(m"rows which were freed are taken again by records which are inserted"):
        val before = grown.read(0L, grown.size.toInt)
        val allocated = before.u32(start(before, 3) + 32 + 8)

        grown.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          List.range(0, 500).each { number => entries.insert(Entry(key(2*number, 40))) }

        sound(grown)
        val after = grown.read(0L, grown.size.toInt)
        after.u32(start(after, 3) + 32 + 8) == allocated
      . assert(_ == true)

      test(m"keys too long for a page are inserted and deleted through spilled entries"):
        val holding = Holding(empty.ratel(listSchema).data)

        holding.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          List.range(0, 60).each { number => entries.insert(Entry(key(number*37%60, 600))) }
          List.range(0, 20).each { number => entries.find(key(3*number, 600)).let(_.delete()) }

        sound(holding)
        holding.open[Ratel]()((ratel.root / t"entry").sorted.map(_.text(t"name").or(t"")))
      . assert(_ == List.range(0, 60).filter(_%3 != 0).map(key(_, 600)))

      test(m"a repacked image has room to grow, and holds the same document"):
        val repacked = grown.open[Ratel]()(ratel.repack())
        val holding = Holding(repacked.data)
        sound(holding)

        ( holding.open[Ratel]()(ratel.state),
          holding.u64(160L),
          holding.open[Ratel]()(hex(ratel.seal().data)) == grown.open[Ratel]()(hex(ratel.seal().data)) )
      . assert(_ == (Ratel.State.Unsealed, 0L, true))

      // The folio: secondary indexes, arrays which are indexed, flags and interned values.
      val shelf: Holding = Holding(folio.ratel(folioSchema).data)

      // The index is over the genre and then the acts, so the comedy of four acts comes first.
      test(m"a value on the path of a secondary index is changed, and the index with it"):
        shelf.open[Ratel](Read & Write):
          val plays = ratel.root / t"play"
          plays.find(t"Cardenio").let(_.genre = t"comedy")

          ( plays.where(t"/genre", t"comedy").map(_.text(t"title").or(t"")),
            plays.where(t"/genre", t"tragedy").map(_.text(t"title").or(t"")) )
      . assert(_ == (List(t"Cardenio", t"Twelfth Night"), List(t"Hamlet")))

      test(m"a value within a record's own record changes the index over its path"):
        shelf.open[Ratel](Read & Write):
          val plays = ratel.root / t"play"
          plays.find(t"Hamlet").let(_.record(t"author")).let(_.born = t"1579")
          plays.where(t"/author/born", t"1579").map(_.text(t"title").or(t""))
      . assert(_ == List(t"Hamlet", t"Cardenio"))

      test(m"the values of an indexed array are replaced, and found"):
        shelf.open[Ratel](Read & Write):
          val hamlet = (ratel.root / t"play").find(t"Hamlet")
          hamlet.let(_.role = List(t"Hamlet", t"Horatio", t"Yorick"))
          (hamlet.let(_.holds(t"role", t"Yorick")), hamlet.let(_.holds(t"role", t"Ophelia")))
      . assert(_ == (true, false))

      test(m"a flag is set and unset, and one which repeats is counted"):
        shelf.open[Ratel](Read & Write):
          val hamlet = (ratel.root / t"play").find(t"Hamlet")
          hamlet.let(_.set(t"lost"))
          hamlet.let(_.set(t"revised"))
          val during = (hamlet.let(_.flag(t"lost")), hamlet.let(_.count(t"revised")))
          hamlet.let(_.unset(t"lost"))
          (during, hamlet.let(_.flag(t"lost")))
      . assert(_ == ((true, 3L), false))

      test(m"a value which its scalar does not admit is refused"):
        shelf.open[Ratel](Read & Write):
          capture[Tel.Error]((ratel.root / t"play").find(t"Hamlet").let(_.acts = t"five")).reason
      . assert(_ == Tel.Error.Reason.EncodingRejected)

      test(m"a member is assigned by its name, whose keyword is in kebab case"):
        val sonnets = Sonnets(List(Sonnet(t"18", t"Shall I compare thee")))
        val quarto = Holding(sonnets.ratel.data)

        quarto.open[Ratel](Read & Write):
          val sonnet = (ratel.root / t"sonnet").find(t"18")
          sonnet.let(_.firstLine = t"Shall I compare thee to a summer's day?")
          sonnet.let(_.text(t"first-line"))
      . assert(_ == t"Shall I compare thee to a summer's day?")

      test(m"the folio which was changed is sound"):
        sound(shelf)
      . assert(_ == ())

      test(m"an image with interned values, arrays and selects is sealed from its rows"):
        val holding = Holding(folio.ratel(folioSchema).data)
        same(streamed(holding), modelled(holding))
      . assert(_ == true)

      test(m"an image which was changed is sealed from its rows as from its model"):
        same(streamed(shelf), modelled(shelf))
      . assert(_ == true)

      test(m"an image whose index is of several levels is sealed from its rows"):
        same(streamed(grown), modelled(grown))
      . assert(_ == true)

      test(m"an image with entries too long for a page is sealed from its rows"):
        val holding = Holding(entries(60, 600).ratel(catalogueSchema).data)
        same(streamed(holding), modelled(holding))
      . assert(_ == true)

      test(m"an index too large for the heap is sorted where it lies, to the same bytes"):
        val target = Holding()
        RatelTransfer(Ratel.open(grown), target, Holding(), Holding(), true, 1.0, 12, 0L)
        same(committed(target), modelled(grown))
      . assert(_ == true)

      test(m"an image is repacked from its rows as it is from its model"):
        val target = Holding()
        grown.open[Ratel]()(ratel.repack(target, 2.0))
        sound(target)

        ( same(committed(target), grown.open[Ratel]()(ratel.repack(2.0).data)),
          target.open[Ratel]()(ratel.state), target.open[Ratel]()(ratel.garbage) )
      . assert(_ == (true, Ratel.State.Unsealed, 0L))

      test(m"a row is found again in the image its own was repacked into"):
        val target = Holding()

        grown.open[Ratel]():
          val old = (ratel.root / t"entry").find(key(7, 40)).sure

          ratel.renumber(target, 1.5): renumbering =>
            target.open[Ratel]()(renumbering(old).let(_.text(t"name")))
      . assert(_ == key(7, 40))

      test(m"an owner reserves room, and counts what it has left as garbage"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)

        holding.open[Ratel](Read & Write):
          // An image which is unsealed has the room its digests took as its first garbage.
          val before = ratel.garbage
          ratel.reserve(1L << 20)
          (ratel.root / t"entry").insert(Entry(t"gamma"))
          (ratel.root / t"entry").find(t"gamma").let(_.delete())
          (before, ratel.garbage > before, holding.size >= ratel.committed + (1L << 20) - 4096L)
      . assert(_ == (64L, true, true))

      test(m"room is not reserved in an image which was not opened for writing"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)
        capture[Ratel.Error](holding.open[Ratel]()(ratel.reserve(64L))).reason
      . assert(_ == Reason.Unwritable)

      test(m"a leaf which is emptied is put on the list of free pages, and used again"):
        val holding = Holding(empty.ratel(listSchema).data)

        holding.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          List.range(0, 600).each { number => entries.insert(Entry(key(number, 40))) }
          List.range(0, 400).each { number => entries.find(key(number, 40)).let(_.delete()) }

        sound(holding)
        val image = holding.read(0L, holding.size.toInt)
        val freed = image.u32(start(image, 4) + 20) != 0xffffffffL
        val pages = image.u32(start(image, 4) + 8)

        holding.open[Ratel](Read & Write):
          val entries = ratel.root / t"entry"
          List.range(0, 400).each { number => entries.insert(Entry(key(number, 40))) }

        sound(holding)
        val after = holding.read(0L, holding.size.toInt)

        ( freed, after.u32(start(after, 4) + 8) <= pages + 1,
          holding.open[Ratel]()((ratel.root / t"entry").sorted.map(_.text(t"name").or(t""))) ==
            List.range(0, 600).map(key(_, 40)) )
      . assert(_ == (true, true, true))

      test(m"the pages of an index which grows begin at a multiple of their size"):
        val image = grown.read(0L, grown.size.toInt)
        image.u64(start(image, 4))%4096
      . assert(_ == 0L)

      test(m"a working image is written with room to grow"):
        val element = Tel.Type.assign(catalogue, catalogueSchema)
        val holding = Holding(Ratel.encode(element, catalogueSchema, slack = 2.0).data)
        sound(holding)
        (holding.open[Ratel]()(ratel.state), holding.u32(start(holding.read(0L, 200), 3) + 32 + 12))
      . assert(_ == (Ratel.State.Unsealed, 4L))

      test(m"an image which was left dirty is opened by an owner which asks to salvage it"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)
        holding.open[Ratel](Read & Write)(())
        holding.set16(6L, 8)
        val refused = capture[Ratel.Error](holding.open[Ratel](Read & Write)(())).reason

        holding.open[Ratel](Read & Write, Ratel.Flag.Salvage):
          (ratel.root / t"entry").insert(Entry(t"gamma"))

        (refused, names(holding), holding.u16(6L))
      . assert(_ == (Reason.Dirty, List(t"alpha", t"beta", t"gamma"), 0))

      test(m"an image which was left dirty and is not sound is not salvaged"):
        val holding = Holding(catalogue.ratel(catalogueSchema).data)
        holding.open[Ratel](Read & Write)(())
        val image = holding.read(0L, holding.size.toInt)
        holding.set16(6L, 8)
        holding.set32(rows(image, 1).toLong, 7L)
        capture[Ratel.Error](holding.open[Ratel](Read & Write, Ratel.Flag.Salvage)(())).reason
      . assert(_ == Reason.BadRowHeader)

      // A playbill whose every part must be billed: a validator of the struct says so.
      val billedSchema: Tels = schemaOf:
        Text("""|tel 1.0 specification.tel/tels:2.1.0
            |
            |name playbill
            |
            |record Part
            |  field name String key
            |  field play String
            |  field billed Flag optional
            |  validate billed
            |
            |document
            |  field part Part repeatable
            |""".stripMargin)

      // The validator `billed`: a part is valid if it has its flag, the third of its members.
      val billing: Tel.Validator.Registry = new Tel.Validator.Registry:
        def apply(request: Tel.Validator.Request): Tel.Validator.Response = request match
          case Tel.Validator.Request.Struct(t"billed", element) =>
            val billed = element.children.exists:
              case Tel.Element.Node(index, _, _) => index.or(0) == 2
              case _                             => false

            if billed then Tel.Validator.Response.Valid
            else Tel.Validator.Response.Invalid(Tel.Validator.Diagnostic.Struct(t"the part is not billed"))

          case other =>
            Tel.Validator.Response.Invalid(Tel.Validator.Diagnostic.Scalar(t"unknown validator"))

      val billed: Tel = t"tel 1.0\n\npart Hamlet\n  play Hamlet\n  billed\n".read[Tel]

      val bill: Holding =
        val registry = Tel.Validator.Registry.withFallback(billing)
        val element = Tel.Type.assign(billed, billedSchema, registry, Tel.Codec.Bindings.all)
        Holding(Ratel.encode(element, billedSchema).data)

      test(m"a change which a struct's validator refuses is refused, and nothing is written"):
        // The image is unsealed by being opened for writing, before it is compared.
        bill.open[Ratel](Read & Write)(())
        val before = hex(bill.read(0L, bill.size.toInt))

        val refused = bill.open[Ratel](Read & Write, Ratel.Flag.Validators(billing)):
          val hamlet = (ratel.root / t"part").find(t"Hamlet").sure
          capture[Tel.Error](hamlet.unset(t"billed")).reason

        val rejected = refused match
          case Tel.Error.Reason.ValidatorRejected(message) => true
          case _                                           => false

        (rejected, bill.open[Ratel]()(hex(bill.read(0L, bill.size.toInt)) == before))
      . assert(_ == (true, true))

      test(m"a change which a struct's validator accepts is made"):
        bill.open[Ratel](Read & Write, Ratel.Flag.Validators(billing)):
          val hamlet = (ratel.root / t"part").find(t"Hamlet").sure
          hamlet.play = t"The Mousetrap"
          hamlet.text(t"play")
      . assert(_ == t"The Mousetrap")

      test(m"a record which a struct's validator refuses is not inserted"):
        bill.open[Ratel](Read & Write, Ratel.Flag.Validators(billing)):
          val parts = ratel.root / t"part"

          capture[Tel.Error](parts.insert(Part(t"Viola", t"Twelfth Night"))).reason match
            case Tel.Error.Reason.ValidatorRejected(message) => parts.count
            case _                                           => -1L
      . assert(_ == 1L)

    suite(m"Changing records, choices and values where they lie (§10.3)"):
      val stock: Holding = Holding(folio.ratel(folioSchema).data)

      // The titles of the plays which are staged in London, by the index over that path.
      def london(holding: Holding): List[Text] =
        holding.open[Ratel]():
          (ratel.root / t"play").where(t".stage.city", t"London").map(_.text(t"title").or(t""))

      test(m"a record which may be absent is given, and the index through it finds it"):
        stock.open[Ratel](Read & Write):
          val twelfth = (ratel.root / t"play").find(t"Twelfth Night")
          twelfth.let(_.fill(t"stage", Stage(t"Middle Temple", t"London")))
          twelfth.let(_.record(t"stage")).let(_.text(t"theatre"))
      . assert(_ == t"Middle Temple")

      test(m"the plays staged in London now include it"):
        london(stock)
      . assert(_ == List(t"Hamlet", t"Twelfth Night"))

      test(m"a record which may be absent is taken away, and the index forgets it"):
        stock.open[Ratel](Read & Write):
          val hamlet = (ratel.root / t"play").find(t"Hamlet")
          hamlet.let(_.unset(t"stage"))
          (hamlet.let(_.has(t"stage")), hamlet.let(_.text(t"title")))
      . assert(_ == (false, t"Hamlet"))

      test(m"the plays staged in London no longer include it"):
        london(stock)
      . assert(_ == List(t"Twelfth Night"))

      test(m"a record gives way to another, and the index follows"):
        stock.open[Ratel](Read & Write):
          (ratel.root / t"play").find(t"Cardenio").let(_.fill(t"stage", Stage(t"Rose", t"London")))

        london(stock)
      . assert(_ == List(t"Twelfth Night", t"Cardenio"))

      test(m"a select is given another variant, which holds a value"):
        stock.open[Ratel](Read & Write):
          val hamlet = (ratel.root / t"play").find(t"Hamlet")
          hamlet.let(_.set(t"marriage", t"Gertrude"))
          (hamlet.let(_.has(t"death")), hamlet.let(_.text(t"marriage")))
      . assert(_ == (false, t"Gertrude"))

      test(m"a select is given a variant which holds a record"):
        stock.open[Ratel](Read & Write):
          val hamlet = (ratel.root / t"play").find(t"Hamlet")
          hamlet.let(_.fill(t"staged", Stage(t"Elsinore")))
          (hamlet.let(_.has(t"marriage")), hamlet.let(_.record(t"staged")).let(_.text(t"theatre")))
      . assert(_ == (false, t"Elsinore"))

      test(m"a select whose variant held a record is given one which is a flag"):
        stock.open[Ratel](Read & Write):
          val cardenio = (ratel.root / t"play").find(t"Cardenio")
          cardenio.let(_.set(t"death"))
          (cardenio.let(_.has(t"staged")), cardenio.let(_.flag(t"death")))
      . assert(_ == (false, true))

      test(m"a select which may be absent is left without a choice"):
        stock.open[Ratel](Read & Write):
          val twelfth = (ratel.root / t"play").find(t"Twelfth Night")
          twelfth.let(_.unset(t"death"))
          val still = twelfth.let(_.has(t"marriage"))
          twelfth.let(_.unset(t"marriage"))
          (still, twelfth.let(_.has(t"marriage")))
      . assert(_ == (true, false))

      test(m"the fillings of a repeatable select are read by their positions"):
        stock.open[Ratel]():
          val marks = (ratel.root / t"play").find(t"Hamlet").let(_.selections(t"Mark"))
          (marks.let(_.count), marks.let(_.keyword(Prim)), marks.let(_.keyword(Sec)), marks.let(_.text(Sec)))
      . assert(_ == (2L, t"starred", t"note", t"quarto"))

      test(m"fillings are put in, moved, replaced and taken out"):
        stock.open[Ratel](Read & Write):
          val marks = (ratel.root / t"play").find(t"Hamlet").let(_.selections(t"Mark")).sure
          marks.insert(t"note", t"folio")
          marks.insert(Prim, t"note", t"bad quarto")
          marks.move(Prim, Ter)
          marks.replace(Sec, t"starred")
          marks.delete(Prim)
          (marks.count, marks.keyword(Prim), marks.text(Sec), marks.text(Ter))
      . assert(_ == (3L, t"starred", t"bad quarto", t"folio"))

      test(m"a repeatable select which had no fillings is given one"):
        stock.open[Ratel](Read & Write):
          val marks = (ratel.root / t"play").find(t"Twelfth Night").let(_.selections(t"Mark")).sure
          marks.insert(t"starred")
          (marks.count, marks.keyword(Prim))
      . assert(_ == (1L, t"starred"))

      test(m"values are put into an indexed array, changed, taken out and moved"):
        stock.open[Ratel](Read & Write):
          val hamlet = (ratel.root / t"play").find(t"Hamlet").sure
          val roles = hamlet.values(t"role")
          roles.insert(t"Horatio")
          roles.insert(Prim, t"Ghost")
          roles(Sec) = t"Prince"
          roles.delete(Ter)
          roles.move(Ter, Prim)

          ( hamlet.texts(t"role"), roles.count, roles(Prim), hamlet.holds(t"role", t"Prince"),
            hamlet.holds(t"role", t"Ophelia"), hamlet.holds(t"role", t"Hamlet") )
      . assert(_ == (List(t"Horatio", t"Ghost", t"Prince"), 3L, t"Horatio", true, false, false))

      test(m"values of a fixed width are changed within their array"):
        stock.open[Ratel](Read & Write):
          val hamlet = (ratel.root / t"play").find(t"Hamlet").sure
          val years = hamlet.values(t"year")
          years.insert(Sec, t"1604")
          years.delete(Prim)
          years(Sec) = t"1632"

          ( hamlet.texts(t"year"), hamlet.holds(t"year", t"1632"), hamlet.holds(t"year", t"1623"),
            hamlet.holds(t"year", t"1604") )
      . assert(_ == (List(t"1604", t"1632"), true, false, true))

      test(m"an array which had no values is given one"):
        stock.open[Ratel](Read & Write):
          val cardenio = (ratel.root / t"play").find(t"Cardenio").sure
          cardenio.values(t"role").insert(t"Cardenio")
          (cardenio.texts(t"role"), cardenio.holds(t"role", t"Cardenio"))
      . assert(_ == (List(t"Cardenio"), true))

      test(m"a value which its scalar does not admit is refused, and nothing is written"):
        val before = hex(stock.read(0L, stock.size.toInt))

        val reason = stock.open[Ratel](Read & Write):
          val years = (ratel.root / t"play").find(t"Hamlet").sure.values(t"year")
          capture[Tel.Error](years.insert(t"never")).reason

        (reason, hex(stock.read(0L, stock.size.toInt)) == before)
      . assert(_ == (Tel.Error.Reason.EncodingRejected, true))

      test(m"the image which was changed is sound"):
        sound(stock)
      . assert(_ == ())

      test(m"it seals to the bytes which the document it now holds seals to"):
        stock.open[Ratel]()(hex(ratel.seal().data))
      . assert(_ == canonical(RatelFixture.changed, folioSchema))

      // A season of revels: members which repeat and of which there must be one at least, and
      // a repeatable select one of whose variants holds a record.
      val revelsSchema: Tels = schemaOf:
        Text("""|tel 1.0 specification.tel/tels:2.1.0
            |
            |name revels
            |
            |record Stage
            |  field theatre String
            |  field city String optional
            |
            |select Event
            |  variant feast Flag
            |  variant masque String
            |  variant play Stage
            |
            |record Season
            |  field year String key
            |  field alias String repeatable
            |  field held Flag repeatable
            |  select Event repeatable
            |
            |document
            |  field season Season optional repeatable
            |""".stripMargin)

      val revels: Tel =
        t"tel 1.0\n\nseason\n  year 1604\n  alias Jacobean\n  held\n  masque Blackness\n".read[Tel]

      val season: Holding = Holding(revels.ratel(revelsSchema).data)

      test(m"a filling which holds a record is put into a repeatable select, and replaced"):
        season.open[Ratel](Read & Write):
          val events = (ratel.root / t"season").find(t"1604").sure.selections(t"Event")
          events.fill(t"play", Stage(t"Whitehall", t"London"))
          events.fill(Prim, t"play", Stage(t"Globe"))
          events.refill(Prim, t"play", Stage(t"Blackfriars", t"London"))
          events.replace(Ter, t"feast")

          ( events.count, events.record(Prim).let(_.text(t"theatre")), events.keyword(Sec),
            events.keyword(Ter), events.record(Ter).absent )
      . assert(_ == (3L, t"Blackfriars", t"masque", t"feast", true))

      test(m"the last of the fillings a member must have is not taken out"):
        season.open[Ratel](Read & Write):
          val events = (ratel.root / t"season").find(t"1604").sure.selections(t"Event")
          events.delete(Prim)
          events.delete(Prim)
          (capture[Tel.Error](events.delete(Prim)).reason, events.count)
      . assert(_ == (Tel.Error.Reason.RequiredMemberAbsent, 1L))

      test(m"the last of the values a member must have is not taken out"):
        season.open[Ratel](Read & Write):
          val found = (ratel.root / t"season").find(t"1604").sure
          val aliases = found.values(t"alias")
          aliases.insert(t"Stuart")
          aliases.delete(Prim)

          ( capture[Tel.Error](aliases.delete(Prim)).reason,
            capture[Tel.Error](found.set(t"alias", List[Text]())).reason, found.texts(t"alias") )
      . assert(_ == (Tel.Error.Reason.RequiredMemberAbsent, Tel.Error.Reason.RequiredMemberAbsent, List(t"Stuart")))

      test(m"the last of the flags a member must have is not unset"):
        season.open[Ratel](Read & Write):
          val found = (ratel.root / t"season").find(t"1604").sure
          found.set(t"held")
          found.unset(t"held")
          (capture[Tel.Error](found.unset(t"held")).reason, found.count(t"held"))
      . assert(_ == (Tel.Error.Reason.RequiredMemberAbsent, 1L))

      test(m"the season which was changed is sound, and seals as its document does"):
        sound(season)
        season.open[Ratel]()(hex(ratel.seal().data))
      . assert(_ == canonical(t"tel 1.0\n\nseason\n  year 1604\n  alias Stuart\n  held\n  feast\n".read[Tel], revelsSchema))

    suite(m"Owning a file which is changed in place"):
      import systems.javaBaseSystem
      import temporaryDirectories.systemTemporaryDirectory

      // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
      // scratch directory, and `check` always runs inline, within it.
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
        val directory: Path on Local = handle.stem
        val work: Path on Local = directory / "playbill.work"
        val file: Path on Local = directory / "playbill.ratel"
        val playbill = Playbill(List(Part(t"Hamlet", t"Hamlet"), Part(t"Viola", t"Twelfth Night")))

        test(m"a working file is begun from an image, and changed where it lies"):
          unsafely:
            work.claim[Ratel of Playbill](_.publish(playbill.ratel))

            work.open[Ratel of Playbill](Read & Write):
              (ratel.root / t"part").insert(Part(t"Feste", t"Twelfth Night"))
              (ratel.root / t"part").find(t"Hamlet").let(_.delete())

            work.open[Ratel of Playbill](Ratel.Flag.Verify)(ratel.root.as[Playbill])
        . check(_ == Playbill(List(Part(t"Viola", t"Twelfth Night"), Part(t"Feste", t"Twelfth Night"))))

        test(m"what was changed is sealed, and published for observers of the name"):
          unsafely:
            work.open[Ratel of Playbill]()(file.claim[Ratel of Playbill](_.publish(ratel.sealAs[Playbill])))

            file.observe[Ratel of Playbill]: observer =>
              observer.open(Ratel.Flag.Verify):
                (ratel.state, (ratel.root / t"part").where(t"/play", t"Twelfth Night").size)
        . check(_ == (Ratel.State.Sealed, 2))

        test(m"a file which is open for writing is not opened for writing again"):
          unsafely:
            work.open[Ratel](Read & Write):
              capture[Io.Error](work.open[Ratel](Read & Write)(())).reason
        . check(_ == Io.Error.Reason.Busy)

        test(m"the working file is left clean when its scope ends"):
          unsafely(work.open[Ratel]()(ratel.state))
        . check(_ == Ratel.State.Unsealed)

        test(m"a file which is open for writing is not opened for reading"):
          unsafely:
            work.open[Ratel](Read & Write):
              capture[Io.Error](work.open[Ratel]()(())).reason
        . check(_ == Io.Error.Reason.Busy)

        test(m"a file which is open for reading is not opened for writing, but is for reading"):
          unsafely:
            work.open[Ratel]():
              ( capture[Io.Error](work.open[Ratel](Read & Write)(())).reason,
                work.open[Ratel]()(ratel.state) )
        . check(_ == (Io.Error.Reason.Busy, Ratel.State.Unsealed))

        test(m"a file which has been read is opened for writing once its readers have gone"):
          unsafely:
            work.open[Ratel]()(work.open[Ratel]()(()))
            work.open[Ratel](Read & Write)(ratel.state)
        . check(_ == Ratel.State.Unsealed)

        val ledger: Path on Local = directory / "catalogue.work"
        val listed: Tel = listing(List(0), 40)
        val numbers: List[Int] = List.range(1, 1500).map(_*7919%1500)

        test(m"a mapped file grows as records are put into it, and is sound"):
          unsafely:
            ledger.claim[Ratel](_.publish(listed.ratel(catalogueSchema)))

            ledger.open[Ratel](Read & Write):
              val entries = ratel.root / t"entry"
              numbers.each { number => entries.insert(Entry(key(number, 40))) }

            ledger.open[Ratel](Ratel.Flag.Verify)((ratel.root / t"entry").count)
        . check(_ == 1500L)

        val expected: Data =
          Ratel.encode(Tel.Type.assign(listing(0 :: numbers, 40), catalogueSchema), catalogueSchema).data

        test(m"a mapped file is sealed into another file, from row to row"):
          unsafely:
            val shut: Path on Local = directory / "catalogue.ratel"
            ledger.open[Ratel]()(ratel.seal(shut))
            shut.mapped { offheap => same(offheap.read(0L, offheap.size.toInt), expected) }
        . check(_ == true)

        test(m"the files which were spared for sealing it are gone"):
          unsafely(directory.children.to[List].map(_.name).filter(_.s.endsWith(".spare")))
        . check(_ == Nil)

        test(m"a mapped file is repacked into another, which is opened and changed"):
          unsafely:
            val repacked: Path on Local = directory / "catalogue.repacked"
            ledger.open[Ratel]()(ratel.repack(repacked, 2.0))

            repacked.open[Ratel](Read & Write):
              (ratel.root / t"entry").find(key(1, 40)).let(_.delete())

            repacked.open[Ratel](Ratel.Flag.Verify)((ratel.root / t"entry").count)
        . check(_ == 1499L)
