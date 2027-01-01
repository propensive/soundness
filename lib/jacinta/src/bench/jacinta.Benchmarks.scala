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

import scala.sys

import scala.quoted.*

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import denominative.*
import fulminate.*
import gossamer.*
import hellenism.*, classloaders.threadContextClassloader
import parasite.*, threads.virtualThreads, probates.cancelProbate
import prepositional.*
import probably.*
import probably.Baseline.Compare.Min
import proscenium.*
import quantitative.*
import quantitative.Byte
import sedentary.*
import spectacular.*
import superlunary.embeddings.automaticEmbedding
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import turbulence.*
import vacuous.*
import zephyrine.*

// Typed targets for the decode benchmarks (Example 4's shape). `BenchUsers`
// opts in to direct parsing, so `read[BenchUsers in Json]` never builds the
// AST that the `read[Json].as[BenchUsers]` arm materializes.
case class BenchUser(id: Int, username: Text, email: Text, active: Boolean, role: Text)

object BenchUser:
  given parsable: BenchUser is Json.Parsable = Json.Parsable.derived

case class BenchUsers(users: List[BenchUser])

object BenchUsers:
  given parsable: BenchUsers is Json.Parsable = Json.Parsable.derived

// A wide record, for the cost of finding which field a key names: twenty fields, all small
// integers, so that reading the values is cheap and the dispatch on each key is what is left.
case class BenchPlay
  ( acts:        Int,
    scenes:      Int,
    lines:       Int,
    speeches:    Int,
    characters:  Int,
    songs:       Int,
    deaths:      Int,
    duels:       Int,
    letters:     Int,
    ghosts:      Int,
    kings:       Int,
    queens:      Int,
    fools:       Int,
    storms:      Int,
    feasts:      Int,
    battles:     Int,
    weddings:    Int,
    disguises:   Int,
    soliloquies: Int,
    prologues:   Int )

case class BenchPlays(plays: List[BenchPlay])

// Jsoniter's view of the same records, with `String` fields and a stdlib
// `List` as a Jsoniter user would declare them (`Text` is an opaque zero-cost
// wrapper over `String`, so the two targets are materially identical, and
// `JsonCodecMaker` cannot see through the opaque `proscenium.List` to derive
// a codec for it).
case class JsoniterUser(id: Int, username: String, email: String, active: Boolean, role: String)
case class JsoniterUsers(users: scala.collection.immutable.List[JsoniterUser])

// Records whose weight is in one long string, for the documents which a vector scan can speed
// up: most of a speech's bytes are the content of `lines`.
case class BenchSpeech
  ( speaker: Text, play: Text, act: Int, scene: Int, aside: Boolean, lines: Text )

object BenchSpeech:
  given parsable: BenchSpeech is Json.Parsable = Json.Parsable.derived

case class BenchSpeeches(speeches: List[BenchSpeech])

object BenchSpeeches:
  given parsable: BenchSpeeches is Json.Parsable = Json.Parsable.derived

case class JsoniterSpeech
  ( speaker: String, play: String, act: Int, scene: Int, aside: Boolean, lines: String )

case class JsoniterSpeeches(speeches: scala.collection.immutable.List[JsoniterSpeech])

// simdjson-java's view of the same records, as its schema-based parser wants them: classes with
// one constructor, whose parameters are named by annotation since `scalac` does not record
// parameter names for reflection, and a `java.util.List` for the array.
final class SimdjsonSpeech
  ( @org.simdjson.annotations.JsonFieldName("speaker") val speaker: String,
    @org.simdjson.annotations.JsonFieldName("play")    val play:    String,
    @org.simdjson.annotations.JsonFieldName("act")     val act:     Int,
    @org.simdjson.annotations.JsonFieldName("scene")   val scene:   Int,
    @org.simdjson.annotations.JsonFieldName("aside")   val aside:   Boolean,
    @org.simdjson.annotations.JsonFieldName("lines")   val lines:   String )

final class SimdjsonSpeeches
  ( @org.simdjson.annotations.JsonFieldName("speeches")
    val speeches: java.util.List[SimdjsonSpeech] )

final class SimdjsonUser
  ( @org.simdjson.annotations.JsonFieldName("id")       val id:       Int,
    @org.simdjson.annotations.JsonFieldName("username") val username: String,
    @org.simdjson.annotations.JsonFieldName("email")    val email:    String,
    @org.simdjson.annotations.JsonFieldName("active")   val active:   Boolean,
    @org.simdjson.annotations.JsonFieldName("role")     val role:     String )

final class SimdjsonUsers
  ( @org.simdjson.annotations.JsonFieldName("users") val users: java.util.List[SimdjsonUser] )

enum JsonParser:
  case Merino, MerinoSimd, MerinoTracking, Jawn, Circe, Jsoniter, Jackson

enum Document:
  case Example1, Example2, Example3, Users, Logs, Integers, Decimals, Prose, Indented, Accented

// How a large document is read: by one parser from its bytes, as parts by two, four or eight
// tasks, by one parser from a stream of its bytes, which is how a document which is not all
// in memory is read, or by Jackson, whose time is what a machine's speed that day is measured
// by.
enum Reading:
  case Whole, Two, Four, Eight, Streamed, Jackson

// The lengths of the large documents.
enum Extent(val bytes: Int):
  case Kb64  extends Extent(64*1024)
  case Kb256 extends Extent(256*1024)
  case Mb1   extends Extent(1024*1024)
  case Mb4   extends Extent(4*1024*1024)
  case Mb16  extends Extent(16*1024*1024)

// The lengths about which reading in parts starts to pay.
enum Threshold(val bytes: Int):
  case Kb16  extends Threshold(16*1024)
  case Kb32  extends Threshold(32*1024)
  case Kb64  extends Threshold(64*1024)
  case Kb128 extends Threshold(128*1024)
  case Kb256 extends Threshold(256*1024)
  case Kb512 extends Threshold(512*1024)

object Benchmarks extends Suite("json-bench", m"Jacinta JSON parser benchmarks"):
  given decimalizer: Decimalizer     = Decimalizer(2)
  given device:      BenchmarkDevice = LocalhostDevice

  // Auto-scale byte sizes (B → kB → MB → GB → TB) and byte rates so the
  // table prints "1.3 GB·s¯¹" instead of "1.3×10⁹ B·s¯¹".
  given prefixes: Prefixes = Prefixes(List(Kilo, Mega, Giga, Tera))

  // Codec used by the Jsoniter benchmark to parse into a circe `Json` AST.
  val jsoniterCodec: com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec[io.circe.Json] =
    com.github.plokhotnyuk.jsoniter_scala.circe.JsoniterScalaCodec.jsonCodec()

  // Jackson tree-model parser (closest analog to the other parsers' AST
  // outputs). The `ObjectMapper` is shared across iterations because
  // construction is expensive and is intended to be amortised in production.
  val jacksonMapper: com.fasterxml.jackson.databind.ObjectMapper =
    new com.fasterxml.jackson.databind.ObjectMapper()

  // ── Streaming output ───────────────────────────────────────────────────
  //
  // Every arm writes the Logs document (500 entries, ~55 kB) to a discarding
  // `OutputStream`, as a server writing a response body would. Three arms
  // stream — Merino's `Json.emit` (chunks handed off from a fiber), Jackson's
  // generator (`ObjectMapper.writeValue` drives a `JsonGenerator` whose buffer
  // flushes to the stream as it fills) and Jsoniter's `writeToStream` — and two
  // render the whole document to a `String` first, the non-streaming baseline
  // each side pays today: Merino's `show` and circe's `noSpaces`. The Merino
  // streaming arm includes the cost of a `supervise` scope per operation,
  // which is what a caller without an ambient `Monitor` pays.
  lazy val logsJson: Json = Chain(jsonBytes5).read[Json]

  lazy val logsCirce: io.circe.Json =
    com.github.plokhotnyuk.jsoniter_scala.core.readFromString[io.circe.Json](jsonText5)
      ( using jsoniterCodec )

  lazy val logsJackson: com.fasterxml.jackson.databind.JsonNode =
    jacksonMapper.readTree(jsonText5).nn

  // The decode arms: materialize the AST and walk it with `Decodable`;
  // parse tokens straight into the records with `Parsable`; or use
  // Jsoniter's macro-generated direct codec (the state of the art for
  // direct-to-case-class parsing on the JVM).
  //
  // `decodeUsersDirectData` is also the production decoder the fused spike is checked against.
  def decodeUsersDirectData(): BenchUsers = jsonBytes4.read[BenchUsers in Json]

  // A hand-written parser over the public reader API: the "ceiling" for
  // monomorphic user code, isolating the derivation interpreter's overhead
  // from the tokenizer's.
  val handUsersParsable: BenchUsers is Json.Parsable =
    Json.Parsable(Morphology.Any): reader =>
      def user(): BenchUser =
        reader.openObject()
        var id = 0
        var username: Text = ""
        var email: Text = ""
        var active = false
        var role: Text = ""

        while
          reader.key().lay(false): key =>
            if key == "id" then id = reader.int()
            else if key == "username" then username = reader.string()
            else if key == "email" then email = reader.string()
            else if key == "active" then active = reader.boolean()
            else if key == "role" then role = reader.string()
            else reader.skipValue()
            true
        do ()

        BenchUser(id, username, email, active, role)

      reader.openObject()
      var users: List[BenchUser] = Nil

      while
        reader.key().lay(false): key =>
          if key == "users" then
            val builder = scala.collection.immutable.List.newBuilder[BenchUser]
            reader.openArray()
            while reader.element() do builder += user()
            users = builder.result().to(List)
          else reader.skipValue()
          true
      do ()

      BenchUsers(users)

  // Scans and validates every token of the document but materializes
  // nothing: the tokenizer's floor, separating scan cost from the cost of
  // building strings and records.
  val skimParsable: Unit is Json.Parsable =
    Json.Parsable(Morphology.Any)(_.skipValue())

  // The derived and staged instances, generated here rather than in a benchmark body, so that
  // each macro expands once, at its definition.
  val usersDecodable: BenchUsers is Json.Decodable = summon[BenchUsers is Json.Decodable]
  val playsDecodable: BenchPlays is Json.Decodable = summon[BenchPlays is Json.Decodable]
  val stagedUserParsable: BenchUser is Json.Parsable = Json.Parsable.staged
  val stagedUsersParsable: BenchUsers is Json.Parsable = Json.Parsable.staged
  val stagedPlayParsable: BenchPlay is Json.Parsable = Json.Parsable.staged
  val stagedPlaysParsable: BenchPlays is Json.Parsable = Json.Parsable.staged

  // As `stagedPlaysParsable`, but with the record's staged parser in scope when the list's is
  // generated, so the records are staged too; without it, they fall back to derivation.
  val stagedPlaysOfStagedPlays: BenchPlays is Json.Parsable =
    given BenchPlay is Json.Parsable = stagedPlayParsable
    Json.Parsable.staged

  // ── Fused-tokenizer spike ─────────────────────────────────────────────────
  // Hand-written approximation of what a builder-parameterized staged
  // tokenizer would GENERATE for `BenchUsers`: one function, parser state in
  // locals only, bytes read directly, keys compared as packed-Long literals,
  // scans inlined. Happy-path only (bails by exception on anything the
  // generator would route to a slow path); exists purely to measure the
  // ceiling of fully-fused generated code before building the generator.
  object FusedSpike:
    private val words: java.lang.invoke.VarHandle =
      java.lang.invoke.MethodHandles
        . byteArrayViewVarHandle(Class.forName("[J").nn, java.nio.ByteOrder.LITTLE_ENDIAN)
        . nn

    private inline val HighBits = 0x8080808080808080L
    private inline val EveryByte = 0x0101010101010101L

    private def pack(name: String): Long =
      var low = 0L
      var index = 0

      while index < Primitive.length(name) do
        low |= (Primitive.charAt(name, index).toLong & 0xFF) << (index*8)
        index += 1

      low

    private val UsersKey = pack("users")
    private val IdKey = pack("id")
    private val UsernameKey = pack("username")
    private val EmailKey = pack("email")
    private val ActiveKey = pack("active")
    private val RoleKey = pack("role")

    private def bail(): Nothing = sys.error("fused spike: unsupported input shape")

    def decode(buffer: scala.Array[Byte]): BenchUsers =
      val limit = buffer.length

      inline def ws(p0: Int): Int =
        var p = p0

        while
          p < limit && {
            val b = buffer(p)
            b == ' ' || b == '\t' || b == '\n' || b == '\r'
          }
        do p += 1

        p

      // At the first content byte; the index of the closing quote.
      inline def scanString(p0: Int): Int =
        var p = p0
        var stop = -1

        while stop < 0 && p <= limit - 8 do
          val word: Long = words.get(buffer, p)
          val x22 = word ^ (0x22L*EveryByte)
          val x5c = word ^ (0x5CL*EveryByte)

          val stops =
            ((x22 - EveryByte) & ~x22 & HighBits)
              | ((x5c - EveryByte) & ~x5c & HighBits)
              | ((word - (0x20L*EveryByte)) & ~word & HighBits)
              | (word & HighBits)

          if stops == 0L then p += 8
          else
            p += java.lang.Long.numberOfTrailingZeros(stops) >> 3
            stop = p

        if stop < 0 then
          while p < limit && buffer(p) >= ' ' && buffer(p) != '"' && buffer(p) != '\\' do p += 1
          stop = p

        if stop >= limit || buffer(stop) != '"' then bail()
        stop

      // Key step: whitespace, separator (unless first), quote, key content,
      // quote, colon. Result packs the new position (high 32) with the key's
      // packed word truncated to 32 bits... keys here are <= 8 bytes, so the
      // packed low word is matched in full via the `key` local instead.
      var keyWord = 0L

      inline def keyStep(p0: Int, first: Boolean): Int =
        var p = ws(p0)
        if p >= limit then bail()

        if buffer(p) == '}' then
          keyWord = -1L
          p + 1
        else
          if !first then
            if buffer(p) != ',' then bail()
            p = ws(p + 1)

          if p >= limit || buffer(p) != '"' then bail()
          p += 1
          val start = p
          val end = scanString(p)
          val length = end - start
          if length == 0 || length > 8 then bail()
          val word: Long = words.get(buffer, start)
          keyWord = if length == 8 then word else word & ((1L << (length*8)) - 1)
          p = ws(end + 1)
          if p >= limit || buffer(p) != ':' then bail()
          p + 1

      var intValue = 0

      inline def parseInt(p0: Int): Int =
        var p = ws(p0)
        var negative = false

        if p < limit && buffer(p) == '-' then
          negative = true
          p += 1

        val start = p
        var value = 0

        while p < limit && buffer(p) >= '0' && buffer(p) <= '9' do
          value = value*10 + (buffer(p) - '0')
          p += 1

        if p == start || p - start > 9 then bail()
        intValue = if negative then -value else value
        p

      var stringValue: String = ""

      inline def parseString(p0: Int): Int =
        var p = ws(p0)
        if p >= limit || buffer(p) != '"' then bail()
        p += 1
        val end = scanString(p)
        stringValue = new String(buffer, p, end - p, java.nio.charset.StandardCharsets.ISO_8859_1)
        end + 1

      var booleanValue = false

      inline def parseBoolean(p0: Int): Int =
        val p = ws(p0)

        if p + 4 <= limit && buffer(p) == 't' && buffer(p + 1) == 'r' && buffer(p + 2) == 'u'
            && buffer(p + 3) == 'e'
        then
          booleanValue = true
          p + 4
        else if p + 5 <= limit && buffer(p) == 'f' && buffer(p + 1) == 'a'
            && buffer(p + 2) == 'l' && buffer(p + 3) == 's' && buffer(p + 4) == 'e'
        then
          booleanValue = false
          p + 5
        else bail()

      // ── the generated shape for BenchUsers begins here ──
      var p = ws(0)
      if p >= limit || buffer(p) != '{' then bail()
      p += 1

      var users: List[BenchUser] = Nil
      var usersSeen = false
      var firstKey = true
      var scanning = true

      while scanning do
        p = keyStep(p, firstKey)
        firstKey = false

        if keyWord == -1L then scanning = false
        else if keyWord == UsersKey then
          usersSeen = true
          p = ws(p)
          if p >= limit || buffer(p) != '[' then bail()
          p += 1
          val builder = scala.collection.immutable.List.newBuilder[BenchUser]
          p = ws(p)

          if p < limit && buffer(p) == ']' then p += 1
          else
            var elements = true

            while elements do
              // ── inlined generated shape for BenchUser ──
              p = ws(p)
              if p >= limit || buffer(p) != '{' then bail()
              p += 1

              var id = 0
              var username = ""
              var email = ""
              var active = false
              var role = ""
              var seen = 0
              var userFirst = true
              var inUser = true

              while inUser do
                p = keyStep(p, userFirst)
                userFirst = false

                if keyWord == -1L then inUser = false
                else if keyWord == IdKey then { p = parseInt(p); id = intValue; seen |= 1 }
                else if keyWord == UsernameKey then
                  p = parseString(p)
                  username = stringValue
                  seen |= 2
                else if keyWord == EmailKey then
                  p = parseString(p)
                  email = stringValue
                  seen |= 4
                else if keyWord == ActiveKey then
                  p = parseBoolean(p)
                  active = booleanValue
                  seen |= 8
                else if keyWord == RoleKey then
                  p = parseString(p)
                  role = stringValue
                  seen |= 16
                else bail()

              if seen != 31 then bail()
              builder += BenchUser(id, username, email, active, role)
              p = ws(p)

              if p < limit && buffer(p) == ',' then p += 1
              else if p < limit && buffer(p) == ']' then
                p += 1
                elements = false
              else bail()

          users = builder.result().to(List)
        else bail()

      if !usersSeen then bail()
      BenchUsers(users)

  lazy val jsonArray4: scala.Array[Byte] = Primitive.getBytes(jsonText4, "UTF-8")

  // Also called by `run()`, to check the spike against the production decoder.
  def decodeUsersFused(): BenchUsers = FusedSpike.decode(jsonArray4)

  val jsoniterUsersCodec: com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec[JsoniterUsers] =
    com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker.make

  val jsoniterSpeechesCodec
  :   com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec[JsoniterSpeeches] =

    com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker.make

  // simdjson-java, the Vector API parser. One parser is kept, as its documentation advises: it
  // owns the buffers which every parse reuses. Its untyped result is a view of the tape it
  // has built and of one buffer of string bytes, not a tree of objects, so that arm does less
  // than the others' do: no `String` is made for any value until it is asked for.
  //
  // It needs vectors of 256 or 512 bits, and refuses to load where the widest are 128, as on
  // every Apple and most other ARM processors (and without the Vector API at all); its rows
  // are left out there, and `run` says so.
  lazy val simdjsonParser: org.simdjson.SimdJsonParser = new org.simdjson.SimdJsonParser()

  lazy val simdjsonAvailable: Boolean =
    try
      simdjsonParser
      true
    catch case _: LinkageError => false

  // The rivals read arrays of the JVM's own.
  lazy val proseArray: scala.Array[Byte] = Primitive.getBytes(proseText, "UTF-8")
  lazy val accentedArray: scala.Array[Byte] = Primitive.getBytes(accentedText, "UTF-8")

  private var tapeKey: String | Null = null
  private var tapeBytes: scala.Array[Byte] = new scala.Array[Byte](0)

  // The document's bytes are kept from one call to the next, as `utf8` keeps them.
  def simdjsonTape(text: String): org.simdjson.JsonValue =
    if !Universal.eq(tapeKey, text) then
      tapeKey = text
      tapeBytes = Primitive.getBytes(text, "UTF-8")

    simdjsonParser.parse(tapeBytes, tapeBytes.length).nn

  def simdjsonSpeeches(bytes: scala.Array[Byte]): SimdjsonSpeeches =
    simdjsonParser.parse(bytes, bytes.length, classOf[SimdjsonSpeeches]).nn

  def simdjsonUsers(): SimdjsonUsers =
    simdjsonParser.parse(jsonArray4, jsonArray4.length, classOf[SimdjsonUsers]).nn

  def decodeProseDirect(): BenchSpeeches = utf8(proseText).read[BenchSpeeches in Json]

  def decodeProseDirectSimd(): BenchSpeeches =
    import performanceTuning.simdJsonParsing
    utf8(proseText).read[BenchSpeeches in Json]
  def decodeAccentedDirect(): BenchSpeeches = utf8(accentedText).read[BenchSpeeches in Json]

  def decodeSpeechesJsoniter(bytes: scala.Array[Byte]): JsoniterSpeeches =
    com.github.plokhotnyuk.jsoniter_scala.core.readFromArray[JsoniterSpeeches](bytes)
      ( using jsoniterSpeechesCodec )

  def textFor(document: Document): String = document match
    case Document.Example1 => jsonText1
    case Document.Example2 => jsonText2
    case Document.Example3 => jsonText3
    case Document.Users    => jsonText4
    case Document.Logs     => jsonText5
    case Document.Integers => jsonText7
    case Document.Decimals => jsonText8
    case Document.Prose    => proseText
    case Document.Indented => indentedText
    case Document.Accented => accentedText

  // The document as bytes, where a body is measured: see `Portable`, which a body staged for
  // another platform calls directly, since this object could not be initialized there.
  def utf8(text: String): Data = Portable.utf8(text)

  // Where Merino's vectorized scanner can be chosen: wherever Phalanx has vectors, which is
  // the JVM alone today. A platform Phalanx comes to be built for, as Scala Native is to be,
  // is added here, and its cells appear.
  def vectorized(platform: Backend): Boolean = platform match
    case Backend.Jvm => true
    case _            => false

  def run(): Unit =
    // The spike must agree with the production decoder before being timed.
    assert(decodeUsersFused() == decodeUsersDirectData(), "fused spike disagrees")

    if !simdjsonAvailable then
      java.lang.System.out.nn.println:
        "simdjson-java needs vectors of 256 bits or more; its rows are left out."

    val bench = Bench()

    val size4 = jsonBytes4.length*Byte
    val size6 = jsonBytes6.length*Byte

    // One benchmark, two axes: six parsers against seven documents, anchored to Merino.
    // Each document rides `References` as a spliced value: ONE staged tree per parser,
    // with seven dispatches each carrying a different document, extracted once per run.
    // Each cell is sized by its document, so the rates are comparable across documents of
    // very different lengths, where the times are not.
    bench(m"Parse JSON documents")
      ( target = 1*Second, baseline = JsonParser.Merino, comparison = Baseline(compare = Min) )

    . sized: (_: JsonParser, document: Document) =>
        val size: OperationSize =
          Primitive.getBytes(jacinta.Benchmarks.textFor(document), "UTF-8").length*Byte

        size

    . over(Axis(JsonParser), Axis(Document)):
        case (parser, document) =>
          val text: String = jacinta.Benchmarks.textFor(document)

          parser match
            case JsonParser.Merino =>
              '{ jacinta.Benchmarks.utf8($text).read[Json.Ast] }

            case JsonParser.MerinoSimd =>
              '{
                  import performanceTuning.simdJsonParsing
                  jacinta.Benchmarks.utf8($text).read[Json.Ast]
              }

            case JsonParser.MerinoTracking =>
              '{ Json.Ast.parseTracked(jacinta.Benchmarks.utf8($text)) }

            case JsonParser.Jawn =>
              ' {
                  import org.typelevel.jawn.ast.JParser
                  JParser.parseFromString($text)
                }

            case JsonParser.Circe =>
              '{ io.circe.parser.parse($text) }

            case JsonParser.Jsoniter =>
              '{
                  com.github.plokhotnyuk.jsoniter_scala.core.readFromString[io.circe.Json]($text)
                    ( using jacinta.Benchmarks.jsoniterCodec )
              }

            case JsonParser.Jackson =>
              '{ jacinta.Benchmarks.jacksonMapper.readTree($text).nn }

    if simdjsonAvailable then
      bench(m"Parse JSON documents with simdjson-java")(target = 1*Second)

      . sized: (document: Document) =>
          val size: OperationSize =
            Primitive.getBytes(jacinta.Benchmarks.textFor(document), "UTF-8").length*Byte

          size

      . over(Axis(Document)): document =>
          val text: String = jacinta.Benchmarks.textFor(document)
          '{ jacinta.Benchmarks.simdjsonTape($text) }

    // The same parser reading the same documents on each platform Soundness is built for,
    // anchored to the JVM. A body here calls nothing of this object, which names the rivals
    // and so can be initialized on a JVM alone: what it shares with the suite is in `Portable`.
    bench(m"Parse JSON documents on each platform")
      ( target = 1*Second, baseline = Backend.Jvm, comparison = Baseline(compare = Min) )

    . sized: (_: Backend, document: Document) =>
        val size: OperationSize =
          Primitive.getBytes(jacinta.Benchmarks.textFor(document), "UTF-8").length*Byte

        size

    . over(Axis(Backend), Axis(Document)):
        case (platform, document) =>
          val text: String = jacinta.Benchmarks.textFor(document)
          '{ jacinta.Portable.utf8($text).read[Json.Ast] }

    // Every parser on every platform it can run on, reading one document. A rival is measured
    // where its library is built and this module's build has it, which for each of them is
    // the JVM; a cell which is not defined is left out of the table.
    bench(m"Parse the Users document by parser and platform")
      ( target        = 1*Second,
        operationSize = size4,
        baseline      = Backend.Jvm,
        comparison    = Baseline(compare = Min) )

    . over(Axis(Backend), Axis(JsonParser)):
        case (platform, JsonParser.Merino) =>
          val text: String = jacinta.Benchmarks.jsonText4
          '{ jacinta.Portable.utf8($text).read[Json.Ast] }

        case (platform, JsonParser.MerinoTracking) =>
          val text: String = jacinta.Benchmarks.jsonText4
          '{ jacinta.Portable.tracked($text) }

        case (platform, JsonParser.MerinoSimd) if jacinta.Benchmarks.vectorized(platform) =>
          val text: String = jacinta.Benchmarks.jsonText4

          ' {
              import performanceTuning.simdJsonParsing
              jacinta.Portable.utf8($text).read[Json.Ast]
            }

        case (Backend.Jvm, JsonParser.Jawn) =>
          val text: String = jacinta.Benchmarks.jsonText4

          ' {
              import org.typelevel.jawn.ast.JParser
              JParser.parseFromString($text)
            }

        case (Backend.Jvm, JsonParser.Circe) =>
          val text: String = jacinta.Benchmarks.jsonText4
          '{ io.circe.parser.parse($text) }

        case (Backend.Jvm, JsonParser.Jsoniter) =>
          val text: String = jacinta.Benchmarks.jsonText4

          ' {
              com.github.plokhotnyuk.jsoniter_scala.core.readFromString[io.circe.Json]($text)
                ( using jacinta.Benchmarks.jsoniterCodec )
            }

        case (Backend.Jvm, JsonParser.Jackson) =>
          val text: String = jacinta.Benchmarks.jsonText4
          '{ jacinta.Benchmarks.jacksonMapper.readTree($text).nn }

    // Sixteen keys of an object, evenly spread through it, each found by name: what
    // `json.name` or `json(name)` costs by the size of the object it is asked of.
    suite(m"Find keys in an object"):
      bench(m"Find sixteen keys in an object of 8")(target = 1*Second):
        '{ jacinta.Benchmarks.find(jacinta.Benchmarks.wide8, jacinta.Benchmarks.sought8) }

      bench(m"Find sixteen keys in an object of 32")(target = 1*Second):
        '{ jacinta.Benchmarks.find(jacinta.Benchmarks.wide32, jacinta.Benchmarks.sought32) }

      bench(m"Find sixteen keys in an object of 64")(target = 1*Second):
        '{ jacinta.Benchmarks.find(jacinta.Benchmarks.wide64, jacinta.Benchmarks.sought64) }

      bench(m"Find sixteen keys in an object of 128")(target = 1*Second):
        '{ jacinta.Benchmarks.find(jacinta.Benchmarks.wide128, jacinta.Benchmarks.sought128) }

      bench(m"Find sixteen keys in an object of 256")(target = 1*Second):
        '{ jacinta.Benchmarks.find(jacinta.Benchmarks.wide256, jacinta.Benchmarks.sought256) }

    // About two thousand keys in all, in objects of one size: what a table of an object's
    // keys costs to make as it is read.
    suite(m"Parse objects by their size"):
      bench(m"Parse objects of 40 keys")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.records40.length*Byte ):
        '{ jacinta.Benchmarks.records40.read[Json] }

      bench(m"Parse objects of 64 keys")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.records64.length*Byte ):
        '{ jacinta.Benchmarks.records64.read[Json] }

      bench(m"Parse objects of 100 keys")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.records100.length*Byte ):
        '{ jacinta.Benchmarks.records100.read[Json] }

    suite(m"Decode wide records (200 records of 20 fields)"):
      bench(m"Decode wide records with a staged Parsable")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.playsBytes.length*Byte ):
        '{
            given BenchPlay is Json.Parsable = jacinta.Benchmarks.stagedPlayParsable
            given BenchPlays is Json.Parsable = jacinta.Benchmarks.stagedPlaysParsable
            jacinta.Benchmarks.playsBytes.read[BenchPlays in Json]
        }

      bench(m"Decode wide records with staged Parsables throughout")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.playsBytes.length*Byte ):
        '{
            given BenchPlays is Json.Parsable = jacinta.Benchmarks.stagedPlaysOfStagedPlays
            jacinta.Benchmarks.playsBytes.read[BenchPlays in Json]
        }

      // The tree alone, the tree and its decoding, and the decoding alone: the second less the
      // first is what the derived `Decodable` costs, and the third measures it directly.
      bench(m"Parse wide records into the Json AST")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.playsBytes.length*Byte ):
        '{ jacinta.Benchmarks.playsBytes.read[Json] }

      bench(m"Decode wide records via the Json AST")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.playsBytes.length*Byte ):
        '{
            given BenchPlays is Json.Decodable = jacinta.Benchmarks.playsDecodable
            jacinta.Benchmarks.playsBytes.read[Json].as[BenchPlays]
        }

      bench(m"Decode wide records from a parsed Json AST")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.playsBytes.length*Byte ):
        '{
            given BenchPlays is Json.Decodable = jacinta.Benchmarks.playsDecodable
            jacinta.Benchmarks.playsJson.as[BenchPlays]
        }

    suite(m"Decode example 4 into records (100 user records)"):
      bench(m"Decode via the Json AST")(target = 1*Second, operationSize = size4):
        '{
            given BenchUsers is Json.Decodable = jacinta.Benchmarks.usersDecodable
            Chain(jacinta.Benchmarks.jsonBytes4).read[Json].as[BenchUsers]
        }

      bench(m"Decode directly with Parsable")(target = 1*Second, operationSize = size4):
        '{ Chain(jacinta.Benchmarks.jsonBytes4).read[BenchUsers in Json] }

      bench(m"Decode directly with Parsable (whole Data)")
        ( target = 1*Second, operationSize = size4 ):
        '{ jacinta.Benchmarks.decodeUsersDirectData() }

      bench(m"Scan all tokens, materialize nothing")(target = 1*Second, operationSize = size4):
        '{
            given Unit is Json.Parsable = jacinta.Benchmarks.skimParsable
            jacinta.Benchmarks.jsonBytes4.read[Unit in Json]
        }

      bench(m"Decode with a hand-written Parsable")(target = 1*Second, operationSize = size4):
        '{
            given BenchUsers is Json.Parsable = jacinta.Benchmarks.handUsersParsable
            jacinta.Benchmarks.jsonBytes4.read[BenchUsers in Json]
        }

      bench(m"Decode with a staged Parsable")(target = 1*Second, operationSize = size4):
        '{
            given BenchUser is Json.Parsable = jacinta.Benchmarks.stagedUserParsable
            given BenchUsers is Json.Parsable = jacinta.Benchmarks.stagedUsersParsable
            jacinta.Benchmarks.jsonBytes4.read[BenchUsers in Json]
        }

      bench(m"Decode with a hand-fused parser (spike)")
        ( target = 1*Second, operationSize = size4 ):
        '{ jacinta.Benchmarks.decodeUsersFused() }

      bench(m"Decode directly with Jsoniter")(target = 1*Second, operationSize = size4):
        '{
            com.github.plokhotnyuk.jsoniter_scala.core.readFromArray[JsoniterUsers]
              ( Array.unsafeJvm(jacinta.Benchmarks.jsonBytes4) )
              ( using jacinta.Benchmarks.jsoniterUsersCodec )
        }

      if simdjsonAvailable then
        bench(m"Decode directly with simdjson-java")(target = 1*Second, operationSize = size4):
          '{ jacinta.Benchmarks.simdjsonUsers() }

    // Long strings, with and without bytes beyond ASCII and escapes: the documents in which
    // finding the end of a string is most of the work.
    suite(m"Decode speeches into records (600 plain, 300 accented)"):
      bench(m"Decode plain speeches directly with Parsable")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.proseArray.length*Byte ):
        '{ jacinta.Benchmarks.decodeProseDirect() }

      bench(m"Decode plain speeches directly, tuned for vectors")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.proseArray.length*Byte ):
        '{ jacinta.Benchmarks.decodeProseDirectSimd() }

      bench(m"Decode plain speeches with Jsoniter")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.proseArray.length*Byte ):
        '{ jacinta.Benchmarks.decodeSpeechesJsoniter(jacinta.Benchmarks.proseArray) }

      if simdjsonAvailable then
        bench(m"Decode plain speeches with simdjson-java")
          ( target = 1*Second, operationSize = jacinta.Benchmarks.proseArray.length*Byte ):
          '{ jacinta.Benchmarks.simdjsonSpeeches(jacinta.Benchmarks.proseArray) }

      bench(m"Decode accented speeches directly with Parsable")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.accentedArray.length*Byte ):
        '{ jacinta.Benchmarks.decodeAccentedDirect() }

      bench(m"Decode accented speeches with Jsoniter")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.accentedArray.length*Byte ):
        '{ jacinta.Benchmarks.decodeSpeechesJsoniter(jacinta.Benchmarks.accentedArray) }

      if simdjsonAvailable then
        bench(m"Decode accented speeches with simdjson-java")
          ( target = 1*Second, operationSize = jacinta.Benchmarks.accentedArray.length*Byte ):
          '{ jacinta.Benchmarks.simdjsonSpeeches(jacinta.Benchmarks.accentedArray) }

      // Every value is skipped, so the long strings are scanned and never copied.
      bench(m"Skim plain speeches, materialize nothing")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.proseArray.length*Byte ):
        '{
            given Unit is Json.Parsable = jacinta.Benchmarks.skimParsable
            jacinta.Benchmarks.utf8(jacinta.Benchmarks.proseText).read[Unit in Json]
        }

      bench(m"Skim plain speeches, tuned for vectors")
        ( target = 1*Second, operationSize = jacinta.Benchmarks.proseArray.length*Byte ):
        '{
            import performanceTuning.simdJsonParsing
            given Unit is Json.Parsable = jacinta.Benchmarks.skimParsable
            jacinta.Benchmarks.utf8(jacinta.Benchmarks.proseText).read[Unit in Json]
        }

    suite(m"Parse example 6 (50 high-precision blockchain transactions)"):
      // Three Merino rows exercising each `Json.NumberMode` to visualise the
      // precision-vs-throughput trade-off on inputs that overflow the
      // in-Long fast path (every wei/gas value here is >15 nibbles).
      bench(m"Parse file with Merino (Full / Bcd scala.Array[Double])")
        (target = 1*Second, operationSize = size6):
        '{
            given jacinta.Json.NumberMode = jacinta.Json.NumberMode.Full
            jacinta.Benchmarks.jsonBytes6.read[Json.Ast]
        }

      bench(m"Parse file with Merino (Full, tracking)")
        (target = 1*Second, operationSize = size6):
        '{ Json.Ast.parseTracked(jacinta.Benchmarks.jsonBytes6)(using jacinta.Json.NumberMode.Full) }

      bench(m"Parse file with Merino (Bcd single Long)")
        (target = 1*Second, operationSize = size6):
        '{
            given jacinta.Json.NumberMode = jacinta.Json.NumberMode.Bcd
            jacinta.Benchmarks.jsonBytes6.read[Json.Ast]
        }

      bench(m"Parse file with Merino (Double)")
        (target = 1*Second, operationSize = size6):
        '{
            given jacinta.Json.NumberMode = jacinta.Json.NumberMode.Double
            jacinta.Benchmarks.jsonBytes6.read[Json.Ast]
        }

      bench(m"Parse file with Jawn")(target = 1*Second, operationSize = size6):
        ' {
            import org.typelevel.jawn.ast.JParser
            JParser.parseFromString(jacinta.Benchmarks.jsonText6)
          }

      bench(m"Parse file with Circe")(target = 1*Second, operationSize = size6):
        '{ io.circe.parser.parse(jacinta.Benchmarks.jsonText6) }

      bench(m"Parse file with Jsoniter")(target = 1*Second, operationSize = size6):
        '{
            com.github.plokhotnyuk.jsoniter_scala.core.readFromString[io.circe.Json]
              ( jacinta.Benchmarks.jsonText6 )
              ( using jacinta.Benchmarks.jsoniterCodec )
        }

      bench(m"Parse file with Jackson")(target = 1*Second, operationSize = size6):
        '{ jacinta.Benchmarks.jacksonMapper.readTree(jacinta.Benchmarks.jsonText6).nn }

    suite(m"Print high-precision-number AST"):
      bench(m"Print blockchain example (50 transactions)")(target = 1*Second):
        '{
            given Json.Formatting = Json.Formatting(Unset, false)
            jacinta.Benchmarks.blockchainAst.show
        }

    suite(m"Stream example 5 (500 log entries) to an output stream"):
      val size5 = jsonBytes5.length*Byte

      bench(m"Merino: emit, streamed chunk by chunk")(target = 1*Second, operationSize = size5):
        '{
            given Json.Formatting = Json.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn

            supervise:
              Json.emit(jacinta.Benchmarks.logsJson).each: chunk =>
                out.write(Primitive.getBytes(chunk, utf8))
        }

      bench(m"Merino: emit, pushed synchronously")(target = 1*Second, operationSize = size5):
        '{
            given Json.Formatting = Json.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val json = jacinta.Benchmarks.logsJson
            Json.emit[Text](json, chunk => out.write(Primitive.getBytes(chunk, utf8)))
        }

      bench(m"Merino: emit, pushed as UTF-8 bytes")(target = 1*Second, operationSize = size5):
        '{
            given Json.Formatting = Json.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn
            val json = jacinta.Benchmarks.logsJson
            Json.emit[Data](json, chunk => out.write(Universal.cast[scala.Array[Byte]](chunk)))
        }

      bench(m"Merino: lend, borrowed UTF-8 blocks")(target = 1*Second, operationSize = size5):
        '{
            given Json.Formatting = Json.Formatting(Unset, false)
            val out = java.io.OutputStream.nullOutputStream().nn

            Json.lend(jacinta.Benchmarks.logsJson): region =>
              interval =>
                val extent: Interval = interval
                val raw = unsafely(Universal.cast[scala.Array[Byte]](region.unsafeRaw))
                out.write(raw, extent.start.n0, extent.size)
        }

      bench(m"Merino: show, then write the whole text")(target = 1*Second, operationSize = size5):
        '{
            given Json.Formatting = Json.Formatting(Unset, false)
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = jacinta.Benchmarks.logsJson.show
            java.io.OutputStream.nullOutputStream().nn.write(Primitive.getBytes(text, utf8))
        }

      bench(m"Jackson: generator, streamed")(target = 1*Second, operationSize = size5):
        '{
            val out = java.io.OutputStream.nullOutputStream().nn
            jacinta.Benchmarks.jacksonMapper.writeValue(out, jacinta.Benchmarks.logsJackson)
        }

      bench(m"Jsoniter: writeToStream, streamed")(target = 1*Second, operationSize = size5):
        '{
            com.github.plokhotnyuk.jsoniter_scala.core.writeToStream
              ( jacinta.Benchmarks.logsCirce, java.io.OutputStream.nullOutputStream().nn )
              ( using jacinta.Benchmarks.jsoniterCodec )
        }

      bench(m"Circe: noSpaces, then write the whole text")(target = 1*Second, operationSize = size5):
        '{
            val utf8 = java.nio.charset.StandardCharsets.UTF_8.nn
            val text = jacinta.Benchmarks.logsCirce.noSpaces
            java.io.OutputStream.nullOutputStream().nn.write(Primitive.getBytes(text, utf8))
        }

    // Large documents, read whole and in parts (`Json.Parallelism`). Every cell has the same
    // heap and the same collector, one whose own work is done by several threads: under the
    // default, a single-threaded collector would be what the parts wait for. A cell which
    // reads in parts pays for its `supervise`, as a caller with no `Monitor` would, and has
    // a grain small enough that the number of parts is the number asked for.
    val large = Bench(heap = "2g", gc = "Parallel")

    // The parts must make the document the whole does, and each shape must be one which can
    // be divided, before either is timed.
    def divisible(shape: String): Unit =
      val document = jacinta.Benchmarks.large(shape, 262144)
      val whole = Json(document.read[Json.Ast])

      val parts: Any =
        supervise:
          Json.Parallelism(4, rudiments.Memory(1024L))
          . attempt(document, Json.NumberMode.Full, Json.Tuning.Scalar)

      assert(!parts.isInstanceOf[Json.Parallelism.Declination], shape+" was not divided")
      // Benchmarks have the equality of references, so the documents are compared by the
      // instance which says when two are the same.
      val same = summon[Json is Discernible]
      val joined = Json(parts)

      assert
        ( same.hash(joined) == same.hash(whole) && same.residual(joined, whole),
          shape+" differs when it is read in parts" )

    divisible("records")
    divisible("indented")
    divisible("coordinates")
    divisible("prose")
    divisible("nested")

    suite(m"Parse large documents in parts"):
      def measure(shape: Text): Unit =
        large(m"Parse $shape")
          ( target = 1*Second, baseline = Reading.Whole, comparison = Baseline(compare = Min) )

        . sized: (_: Reading, extent: Extent) =>
            val size: OperationSize = extent.bytes*Byte
            size

        . over(Axis(Reading), Axis(Extent)):
            case (reading, extent) =>
              val name: String = shape
              val bytes: Int = extent.bytes

              reading match
                case Reading.Whole =>
                  '{ jacinta.Benchmarks.large($name, $bytes).read[Json.Ast] }

                case Reading.Two =>
                  '{
                      supervise:
                        given Json.Parallelism = Json.Parallelism(2, rudiments.Memory(1024L))
                        jacinta.Benchmarks.large($name, $bytes).read[Json.Ast]
                  }

                case Reading.Four =>
                  '{
                      supervise:
                        given Json.Parallelism = Json.Parallelism(4, rudiments.Memory(1024L))
                        jacinta.Benchmarks.large($name, $bytes).read[Json.Ast]
                  }

                case Reading.Eight =>
                  '{
                      supervise:
                        given Json.Parallelism = Json.Parallelism(8, rudiments.Memory(1024L))
                        jacinta.Benchmarks.large($name, $bytes).read[Json.Ast]
                  }

                case Reading.Streamed =>
                  '{ Chain(jacinta.Benchmarks.large($name, $bytes)).read[Json.Ast] }

                case Reading.Jackson =>
                  '{
                      jacinta.Benchmarks.jacksonMapper.readTree
                        ( jacinta.Benchmarks.largeBytes($name, $bytes) )
                      . nn
                  }

      measure("records")
      measure("indented")
      measure("coordinates")
      measure("prose")
      measure("nested")

    // The same, about the length at which a second task first repays its start: records,
    // read each way.
    suite(m"Parse documents about the break-even length"):
      large(m"Parse records")
        ( target = 1*Second, baseline = Reading.Whole, comparison = Baseline(compare = Min) )

      . sized: (_: Reading, threshold: Threshold) =>
          val size: OperationSize = threshold.bytes*Byte
          size

      . over(Axis(Reading), Axis(Threshold)):
          case (reading, threshold) =>
            val bytes: Int = threshold.bytes

            reading match
              case Reading.Whole =>
                '{ jacinta.Benchmarks.large("records", $bytes).read[Json.Ast] }

              case Reading.Two =>
                '{
                    supervise:
                      given Json.Parallelism = Json.Parallelism(2, rudiments.Memory(1024L))
                      jacinta.Benchmarks.large("records", $bytes).read[Json.Ast]
                }

              case Reading.Four =>
                '{
                    supervise:
                      given Json.Parallelism = Json.Parallelism(4, rudiments.Memory(1024L))
                      jacinta.Benchmarks.large("records", $bytes).read[Json.Ast]
                }

              case Reading.Eight =>
                '{
                    supervise:
                      given Json.Parallelism = Json.Parallelism(8, rudiments.Memory(1024L))
                      jacinta.Benchmarks.large("records", $bytes).read[Json.Ast]
                }

              case Reading.Streamed =>
                '{ Chain(jacinta.Benchmarks.large("records", $bytes)).read[Json.Ast] }

              case Reading.Jackson =>
                '{
                    jacinta.Benchmarks.jacksonMapper.readTree
                      ( jacinta.Benchmarks.largeBytes("records", $bytes) )
                    . nn
                }

      // What a `supervise` with nothing in it costs: the least a cell which reads in parts
      // could take.
      large(m"An empty supervise")(target = 1*Second):
        '{ supervise(0) }

  // A large document of a shape, of the first length at or beyond `size` at which it can be
  // closed. The cells of a benchmark each have a JVM of their own, which reads one document
  // over and over, so the last one made is the only one kept.
  private var largeKey:  String             = ""
  private var largeRaw:  scala.Array[Byte]  = new scala.Array[Byte](0)
  private var largeData: Data               = Array[Byte]()

  private def enlarge(shape: String, size: Int): Unit =
    val key = shape+":"+size

    if key != largeKey then
      val text = shape match
        case "records"     => speeches(size, false)
        case "indented"    => speeches(size, true)
        case "coordinates" => coordinates(size)
        case "prose"       => prose(size)
        case _             => folios(size)

      largeRaw = Primitive.getBytes(text, "UTF-8")
      largeData = Array.unsafeFrozen(largeRaw)
      largeKey = key

  def large(shape: String, size: Int): Data =
    enlarge(shape, size)
    largeData

  def largeBytes(shape: String, size: Int): scala.Array[Byte] =
    enlarge(shape, size)
    largeRaw

  private val speakers: scala.Array[String] =
    scala.Array("Hamlet", "Ophelia", "Horatio", "Gertrude", "Claudius", "Laertes", "Polonius")

  private val plays: scala.Array[String] =
    scala.Array("Hamlet", "Macbeth", "Othello", "King Lear", "The Tempest")

  private val verses: scala.Array[String] =
    scala.Array
      ( "To be, or not to be, that is the question",
        "Whether 'tis nobler in the mind to suffer",
        "The slings and arrows of outrageous fortune",
        "Or to take arms against a sea of troubles",
        "And by opposing end them. To die, to sleep",
        "No more; and by a sleep to say we end" )

  // One short record for each line spoken: a few strings, a few small numbers, a flag and a
  // null, under the same seven keys. Indented, it has a line for each value.
  def speeches(size: Int, indented: Boolean): String =
    val sb = new _root_.java.lang.StringBuilder(size + 512)
    val open = if indented then "\n    {\n      " else "{"
    val next = if indented then ",\n      " else ","
    val close = if indented then "\n    }" else "}"
    val colon = if indented then ": " else ":"
    sb.append(if indented then "{\n  \"speeches\": [" else "{\"speeches\":[")
    var i = 0

    while sb.length < size do
      if i > 0 then sb.append(',')
      sb.append(open+"\"play\""+colon+"\""+plays(i%5)+"\""+next)
      sb.append("\"act\""+colon+(1 + i%5)+next+"\"scene\""+colon+(1 + i%7)+next)
      sb.append("\"line\""+colon+i+next+"\"speaker\""+colon+"\""+speakers(i%7)+"\""+next)
      sb.append("\"aside\""+colon+(if i%3 == 0 then "true" else "null")+next)
      sb.append("\"verse\""+colon+"\""+verses(i%6)+"\""+close)
      i += 1

    sb.append(if indented then "\n  ]\n}" else "]}")
    Universal.toString(sb).nn

  // Features of a map: a few strings and, for each, a line of some forty points, each a pair
  // of decimal numbers. Nearly all of it is digits.
  def coordinates(size: Int): String =
    val sb = new _root_.java.lang.StringBuilder(size + 2048)
    sb.append("{\"type\":\"FeatureCollection\",\"features\":[")
    var i = 0

    while sb.length < size do
      if i > 0 then sb.append(',')
      sb.append("{\"type\":\"Feature\",\"properties\":{\"name\":\""+plays(i%5)+"\",\"scene\":"+i)
      sb.append("},\"geometry\":{\"type\":\"LineString\",\"coordinates\":[")
      var point = 0

      while point < 40 do
        if point > 0 then sb.append(',')
        val east = (i*7919L + point*104729L)%3600000
        val north = (i*15485863L + point*32452843L)%1800000
        sb.append("["+east/10000+"."+(1000 + east%9000)+",")
        sb.append(""+(north/10000 - 90)+"."+(100000 + north%900000)+"]")
        point += 1

      sb.append("]}}")
      i += 1

    sb.append("]}")
    Universal.toString(sb).nn

  // Speeches of about three hundred bytes each: nearly all of it is the inside of strings.
  def prose(size: Int): String =
    val sb = new _root_.java.lang.StringBuilder(size + 1024)
    sb.append("{\"speeches\":[")
    var i = 0

    while sb.length < size do
      if i > 0 then sb.append(',')
      sb.append("{\"speaker\":\""+speakers(i%7)+"\",\"text\":\"")
      var verse = 0

      while verse < 6 do
        if verse > 0 then sb.append("; ")
        sb.append(verses((i + verse)%6))
        verse += 1

      sb.append("\"}")
      i += 1

    sb.append("]}")
    Universal.toString(sb).nn

  // Plays of acts of scenes of lines, each an object keyed by name or number: a document
  // which is deep everywhere, so that a cut leaves five or six containers open.
  def folios(size: Int): String =
    val sb = new _root_.java.lang.StringBuilder(size + 4096)
    sb.append("{\"folio\":{\"plays\":{")
    var play = 0

    while sb.length < size do
      if play > 0 then sb.append(',')
      sb.append("\"play"+play+"\":{\"title\":\""+plays(play%5)+"\",\"acts\":{")
      var act = 1

      while act <= 5 do
        if act > 1 then sb.append(',')
        sb.append("\""+act+"\":{\"scenes\":{")
        var scene = 1

        while scene <= 4 do
          if scene > 1 then sb.append(',')
          sb.append("\""+scene+"\":{\"lines\":[")
          var line = 0

          while line < 8 do
            if line > 0 then sb.append(',')
            sb.append("{\"speaker\":\""+speakers((play + line)%7)+"\",\"words\":[")
            sb.append(""+line+","+line*scene+","+play+"]}")
            line += 1

          sb.append("]}")
          scene += 1

        sb.append("}}")
        act += 1

      sb.append("}}")
      play += 1

    sb.append("}}}")
    Universal.toString(sb).nn

  lazy val jsonText1: String = jsonExample1
  lazy val jsonText2: String = jsonExample2
  lazy val jsonText3: String = jsonExample3
  lazy val jsonBytes1: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText1, "UTF-8"))
  lazy val jsonBytes2: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText2, "UTF-8"))
  lazy val jsonBytes3: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText3, "UTF-8"))

  // Example 4: array of 100 user records — the typical "JSON array of records"
  // pattern with a small fixed key set repeated across all elements.
  lazy val jsonText4: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("{\"users\":[")
    var i = 0
    while i < 100 do
      if i > 0 then sb.append(',')
      val active = if (i & 1) == 0 then "true" else "false"
      val role = if i % 10 == 0 then "admin" else "user"
      sb.append(s"""{"id":$i,"username":"user$i","email":"user$i@example.com",""")
      sb.append(s"""\"active":$active,"role":"$role"}""")
      i += 1
    sb.append("]}")
    Universal.toString(sb).nn

  lazy val jsonBytes4: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText4, "UTF-8"))

  // One object of `count` keys, and sixteen of its keys as strings of their own, as the names
  // in a program are.
  def wide(count: Int): Json =
    val members = (0 until count).map { index => "\"part"+index+"\": "+index }.mkString(", ")
    Array.unsafeFrozen(Primitive.getBytes("{"+members+"}", "UTF-8")).read[Json]

  def sought(count: Int): scala.Array[String] =
    scala.Array.tabulate(16)(index => new String("part"+(index*count/16 + count/32)))

  lazy val wide8: Json = wide(8)
  lazy val wide32: Json = wide(32)
  lazy val wide64: Json = wide(64)
  lazy val wide128: Json = wide(128)
  lazy val wide256: Json = wide(256)
  lazy val sought8: scala.Array[String] = sought(8)
  lazy val sought32: scala.Array[String] = sought(32)
  lazy val sought64: scala.Array[String] = sought(64)
  lazy val sought128: scala.Array[String] = sought(128)
  lazy val sought256: scala.Array[String] = sought(256)

  // As many objects of `count` keys as have two thousand keys between them, in an array.
  def records(count: Int): Data =
    val members = (0 until count).map { index => "\"part"+index+"\": "+index }.mkString(", ")
    val objects = (0 until 2000/count).map { index => "{"+members+"}" }.mkString(",")
    Array.unsafeFrozen(Primitive.getBytes("["+objects+"]", "UTF-8"))

  lazy val records40: Data = records(40)
  lazy val records64: Data = records(64)
  lazy val records100: Data = records(100)

  def find(json: Json, keys: scala.Array[String]): Int =
    var total = 0
    var index = 0

    while index < keys.length do
      total += json.root.objectIndexOf(keys(index))
      index += 1

    total

  // Two hundred wide records, every field present, in the order the fields are declared.
  lazy val playsText: String =
    val names = scala.Array
                 ( "acts", "scenes", "lines", "speeches", "characters", "songs", "deaths",
                   "duels", "letters", "ghosts", "kings", "queens", "fools", "storms", "feasts",
                   "battles", "weddings", "disguises", "soliloquies", "prologues" )

    val text = new _root_.java.lang.StringBuilder
    text.append("{\"plays\":[")
    var play = 0

    while play < 200 do
      if play > 0 then text.append(',')
      text.append('{')
      var field = 0

      while field < names.length do
        if field > 0 then text.append(',')
        text.append('"')
        text.append(names(field))
        text.append("\":")
        text.append((play*31 + field*7)%1000)
        field += 1

      text.append('}')
      play += 1

    text.append("]}")
    Universal.toString(text).nn

  lazy val playsBytes: Data = Array.unsafeFrozen(Primitive.getBytes(playsText, "UTF-8"))
  lazy val playsJson: Json = playsBytes.read[Json]

  // Example 5: a longer NDJSON-style log array with 500 entries; 6 keys per
  // entry, all repeating across entries. Larger than Example 4 and stresses
  // the per-key path more heavily.
  lazy val jsonText5: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("{\"logs\":[")
    val levels = scala.Array("info", "debug", "warn", "error")
    val services = scala.Array("auth", "api", "db", "cache", "worker")
    var i = 0
    while i < 500 do
      if i > 0 then sb.append(',')
      val ts = 1700000000L + i
      val level = levels(i & 3)
      val service = services(i % 5)
      val userId = 1000 + (i % 50)
      sb.append(s"""{"timestamp":$ts,"level":"$level","service":"$service",""")
      sb.append(s"""\"requestId":"req-$i","userId":$userId,"message":"event $i processed"}""")
      i += 1
    sb.append("]}")
    Universal.toString(sb).nn

  lazy val jsonBytes5: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText5, "UTF-8"))

  // The same 500 entries as a pretty-printer would write them: a line for each value, two more
  // spaces of indentation at each level, and a space after each colon, so that about a third
  // of the document is whitespace.
  lazy val indentedText: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("{\n  \"logs\": [")
    val levels = scala.Array("info", "debug", "warn", "error")
    val services = scala.Array("auth", "api", "db", "cache", "worker")
    var i = 0
    while i < 500 do
      if i > 0 then sb.append(',')
      val ts = 1700000000L + i
      val level = levels(i & 3)
      val service = services(i % 5)
      val userId = 1000 + (i % 50)
      sb.append("\n    {")
      sb.append(s"\n      \"timestamp\": $ts,")
      sb.append(s"\n      \"level\": \"$level\",")
      sb.append(s"\n      \"service\": \"$service\",")
      sb.append(s"\n      \"requestId\": \"req-$i\",")
      sb.append(s"\n      \"userId\": $userId,")
      sb.append(s"\n      \"message\": \"event $i processed\"")
      sb.append("\n    }")
      i += 1
    sb.append("\n  ]\n}\n")
    Universal.toString(sb).nn

  // Six speeches, each a single line of printable ASCII with no quote or backslash in it.
  val speeches: scala.Array[(String, String, Int, Int, String)] = scala.Array
    ( ( "Hamlet", "Hamlet", 3, 1,
        "To be, or not to be, that is the question: Whether 'tis nobler in the mind to suffer "+
        "The slings and arrows of outrageous fortune, Or to take arms against a sea of troubles "+
        "And by opposing end them. To die, to sleep; No more; and by a sleep to say we end The "+
        "heart-ache and the thousand natural shocks That flesh is heir to: 'tis a consummation "+
        "Devoutly to be wish'd. To die, to sleep; To sleep, perchance to dream: ay, there's the "+
        "rub; For in that sleep of death what dreams may come, When we have shuffled off this "+
        "mortal coil, Must give us pause." ),
      ( "Macbeth", "Macbeth", 5, 5,
        "To-morrow, and to-morrow, and to-morrow, Creeps in this petty pace from day to day, To "+
        "the last syllable of recorded time; And all our yesterdays have lighted fools The way "+
        "to dusty death. Out, out, brief candle! Life's but a walking shadow, a poor player, "+
        "That struts and frets his hour upon the stage, And then is heard no more. It is a tale "+
        "Told by an idiot, full of sound and fury, Signifying nothing." ),
      ( "Portia", "The Merchant of Venice", 4, 1,
        "The quality of mercy is not strain'd, It droppeth as the gentle rain from heaven Upon "+
        "the place beneath: it is twice blest; It blesseth him that gives and him that takes: "+
        "'Tis mightiest in the mightiest: it becomes The throned monarch better than his crown." ),
      ( "Jaques", "As You Like It", 2, 7,
        "All the world's a stage, And all the men and women merely players: They have their "+
        "exits and their entrances; And one man in his time plays many parts, His acts being "+
        "seven ages." ),
      ( "Prospero", "The Tempest", 4, 1,
        "Our revels now are ended. These our actors, As I foretold you, were all spirits and "+
        "Are melted into air, into thin air: And, like the baseless fabric of this vision, The "+
        "cloud-capp'd towers, the gorgeous palaces, The solemn temples, the great globe itself, "+
        "Yea, all which it inherit, shall dissolve And, like this insubstantial pageant faded, "+
        "Leave not a rack behind. We are such stuff As dreams are made on, and our little life "+
        "Is rounded with a sleep." ),
      ( "King Henry", "Henry V", 3, 1,
        "Once more unto the breach, dear friends, once more; Or close the wall up with our "+
        "English dead. In peace there's nothing so becomes a man As modest stillness and "+
        "humility: But when the blast of war blows in our ears, Then imitate the action of the "+
        "tiger; Stiffen the sinews, summon up the blood, Disguise fair nature with hard-favour'd "+
        "rage." ) )

  // `count` speeches in turn, every third of them run on into the next so that the lengths
  // vary; `rewrite` is applied to each string value before it is written.
  def speechesText(count: Int)(rewrite: String => String): String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("{\"speeches\":[")
    var i = 0
    while i < count do
      if i > 0 then sb.append(',')
      val (speaker, play, act, scene, words) = speeches(i%speeches.length)
      val lines = if i%3 == 2 then words+" "+speeches((i + 1)%speeches.length)(4) else words
      val aside = if i%7 == 0 then "true" else "false"
      sb.append(s"""{"speaker":"${rewrite(speaker)}","play":"${rewrite(play)}","act":$act,""")
      sb.append(s"""\"scene":$scene,"aside":$aside,"lines":"${rewrite(lines)}"}""")
      i += 1
    sb.append("]}")
    Universal.toString(sb).nn

  // 600 speeches of plain ASCII: about 300 kB, nearly all of it inside long strings.
  lazy val proseText: String = speechesText(600)(identity)

  // 300 speeches as a careful typesetter would have them: a curled apostrophe (three bytes of
  // UTF-8) for each straight one, the Folio's ligature (two bytes) in a name, an escaped line
  // break after each colon and semicolon, and a clef (four bytes) to end each speech.
  lazy val accentedText: String = speechesText(300): text =>
    Primitive.replace(Primitive.replace(Primitive.replace(Primitive.replace(text, "'", "\u2019"), "Hamlet", "Hamlet, Prince of D\u00e6nmark"), ": ", ":\\n"), "; ", ";\\n")
    + (if Primitive.length(text) > 100 then " \ud834\udd1e" else "")


  // Example 6: 50 blockchain-style transaction records exercising high-
  // precision numbers — wei values are 25-digit integers (overflowing
  // `Long`), gas prices are ~22-digit decimals, both well beyond the
  // 15-nibble fast path of `parseNumber`. Today these silently round to
  // `Double`; the future Array[Long] BCD work would preserve precision.
  lazy val jsonText6: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append("{\"transactions\":[")
    var i = 0
    while i < 50 do
      if i > 0 then sb.append(',')
      val nonce = i
      val blockNumber = 18500000 + i
      val gasUsed = 21000 + i*100
      // 25-digit integer (overflows Long ~19 digits)
      val valueWei = s"12345678901234567890${1000 + i}"
      // 22-digit decimal (overflows Double precision ~15-17 digits)
      val valueEth = s"1234567890.12345678901${i % 10}"
      // 22-digit decimal
      val gasPriceWei = s"30000000000.0123456789${i % 10}"
      // Scientific notation, ~20 sig figs
      val temperature = s"2.7345678901234567890${i % 10}e-3"
      sb.append(s"""{"from":"0xabcdef${i}","to":"0x123456${i}","value":$valueWei,""")
      sb.append(s"""\"valueEth":$valueEth,"gasPriceWei":$gasPriceWei,"gasUsed":$gasUsed,""")
      sb.append(s"""\"blockNumber":$blockNumber,"nonce":$nonce,"temperatureDelta":$temperature}""")
      i += 1
    sb.append("]}")
    Universal.toString(sb).nn

  lazy val jsonBytes6: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText6, "UTF-8"))

  // Pre-parsed AST of the blockchain corpus. Many of its number literals
  // overflow the parser's 14-nibble compact-BCD path and materialise as
  // `JsonBcd` values, so this exercises the printer's high-precision
  // number path on a realistic input rather than a microcase.
  lazy val blockchainAst: Json.Ast = unsafely(jsonBytes6.read[Json.Ast])

  // Example 7: a 1000-element array of small integers — the workload the
  // unboxed `Array[Long]` AST node was designed to accelerate (no per-
  // element boxing, no parity-padding sentinel).
  lazy val jsonText7: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append('[')
    var i = 0
    while i < 1000 do
      if i > 0 then sb.append(',')
      sb.append((i*37 + 1).tt)
      i += 1
    sb.append(']')
    Universal.toString(sb).nn

  lazy val jsonBytes7: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText7, "UTF-8"))

  // Example 8: 1000 small decimals — fractional values still fit the
  // compact-BCD payload, so the array stays in the unboxed form.
  lazy val jsonText8: String =
    val sb = new _root_.java.lang.StringBuilder
    sb.append('[')
    var i = 0
    while i < 1000 do
      if i > 0 then sb.append(',')
      sb.append(s"${i*7 + 1}.${(i*13 + 1) % 1000}")
      i += 1
    sb.append(']')
    Universal.toString(sb).nn

  lazy val jsonBytes8: Data = Array.unsafeFrozen(Primitive.getBytes(jsonText8, "UTF-8"))

  val jsonExample1: Text = """

{"web-app": {
  "servlet": [
    {
      "servlet-name": "cofaxCDS",
      "servlet-class": "org.cofax.cds.CDSServlet",
      "init-param": {
        "configGlossary:installationAt": "Philadelphia, PA",
        "configGlossary:adminEmail": "ksm@pobox.com",
        "configGlossary:poweredBy": "Cofax",
        "configGlossary:poweredByIcon": "/images/cofax.gif",
        "configGlossary:staticPath": "/content/static",
        "templateProcessorClass": "org.cofax.WysiwygTemplate",
        "templateLoaderClass": "org.cofax.FilesTemplateLoader",
        "templatePath": "templates",
        "templateOverridePath": "",
        "defaultListTemplate": "listTemplate.htm",
        "defaultFileTemplate": "articleTemplate.htm",
        "useJSP": false,
        "jspListTemplate": "listTemplate.jsp",
        "jspFileTemplate": "articleTemplate.jsp",
        "cachePackageTagsTrack": 200,
        "cachePackageTagsStore": 200,
        "cachePackageTagsRefresh": 60,
        "cacheTemplatesTrack": 100,
        "cacheTemplatesStore": 50,
        "cacheTemplatesRefresh": 15,
        "cachePagesTrack": 200,
        "cachePagesStore": 100,
        "cachePagesRefresh": 10,
        "cachePagesDirtyRead": 10,
        "searchEngineListTemplate": "forSearchEnginesList.htm",
        "searchEngineFileTemplate": "forSearchEngines.htm",
        "searchEngineRobotsDb": "WEB-INF/robots.db",
        "useDataStore": true,
        "dataStoreClass": "org.cofax.SqlDataStore",
        "redirectionClass": "org.cofax.SqlRedirection",
        "dataStoreName": "cofax",
        "dataStoreDriver": "com.microsoft.jdbc.sqlserver.SQLServerDriver",
        "dataStoreUrl": "jdbc:microsoft:sqlserver://LOCALHOST:1433;DatabaseName=goon",
        "dataStoreUser": "sa",
        "dataStorePassword": "dataStoreTestQuery",
        "dataStoreTestQuery": "SET NOCOUNT ON;select test='test';",
        "dataStoreLogFile": "/usr/local/tomcat/logs/datastore.log",
        "dataStoreInitConns": 10,
        "dataStoreMaxConns": 100,
        "dataStoreConnUsageLimit": 100,
        "dataStoreLogLevel": "debug",
        "maxUrlLength": 500}},
    {
      "servlet-name": "cofaxEmail",
      "servlet-class": "org.cofax.cds.EmailServlet",
      "init-param": {
      "mailHost": "mail1",
      "mailHostOverride": "mail2"}},
    {
      "servlet-name": "cofaxAdmin",
      "servlet-class": "org.cofax.cds.AdminServlet"},

    {
      "servlet-name": "fileServlet",
      "servlet-class": "org.cofax.cds.FileServlet"},
    {
      "servlet-name": "cofaxTools",
      "servlet-class": "org.cofax.cms.CofaxToolsServlet",
      "init-param": {
        "templatePath": "toolstemplates/",
        "log": 1,
        "logLocation": "/usr/local/tomcat/logs/CofaxTools.log",
        "logMaxSize": "",
        "dataLog": 1,
        "dataLogLocation": "/usr/local/tomcat/logs/dataLog.log",
        "dataLogMaxSize": "",
        "removePageCache": "/content/admin/remove?cache=pages&id=",
        "removeTemplateCache": "/content/admin/remove?cache=templates&id=",
        "fileTransferFolder": "/usr/local/tomcat/webapps/content/fileTransferFolder",
        "lookInContext": 1,
        "adminGroupID": 4,
        "betaServer": true}}],
  "servlet-mapping": {
    "cofaxCDS": "/",
    "cofaxEmail": "/cofaxutil/aemail/*",
    "cofaxAdmin": "/admin/*",
    "fileServlet": "/static/*",
    "cofaxTools": "/tools/*"},

  "taglib": {
    "taglib-uri": "cofax.tld",
    "taglib-location": "/WEB-INF/tlds/cofax.tld"}}}
"""

  val jsonExample2: Text = """
{"menu":{"id":"file","value":"File","popup":{"menuitem":[{"value":"New","onclick":"CreateNewDoc()"},
{"value":"Open","onclick":"OpenDoc()"},{"value":"Close","onclick":"CloseDoc()"}]}}}
"""

  val jsonExample3: Text = """
{"menu": {
  "header": "SVG Viewer",
    "items": [
        {"id": "Open"},
        {"id": "OpenNew", "label": "Open New"},
        null,
        {"id": "ZoomIn", "label": "Zoom In"},
        {"id": "ZoomOut", "label": "Zoom Out"},
        {"id": "OriginalView", "label": "Original View"},
        null,
        {"id": "Quality"},
        {"id": "Pause"},
        {"id": "Mute"},
        null,
        {"id": "Find", "label": "Find..."},
        {"id": "FindAgain", "label": "Find Again"},
        {"id": "Copy"},
        {"id": "CopyAgain", "label": "Copy Again"},
        {"id": "CopySVG", "label": "Copy SVG"},
        {"id": "ViewSVG", "label": "View SVG"},
        {"id": "ViewSource", "label": "View Source"},
        {"id": "SaveAs", "label": "Save As"},
        null,
        {"id": "Help"},
        {"id": "About", "label": "About Adobe CVG Viewer..."}
    ]
}}
"""
