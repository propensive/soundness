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
package breviloquence

import scala.math

import soundness.*

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import proscenium.dysasymptotics.linearSize
import proscenium.dysasymptotics.linearEdit // single edits are what these suites build their fixtures with
import supervisors.globalSupervisor
import threads.virtualThreads
import probates.panicProbate

case class BadPerson(name: Int, age: Text) derives Discernible

object BProbe:
  // [test-harness] test construction-counter object var
  @scala.caps.unsafe.untrackedCaptures
  var constructions: Int = 0

// The body statement observes construction: decoding must never construct from garbage
// fallback values, so a decode with any failed field must leave the counter untouched.
case class BChecked(name: Text, age: Int) derives Discernible:
  BProbe.constructions += 1

case class Point(x: Int, y: Int) derives Discernible
case class Person(name: Text, age: Int) derives Discernible
case class Wrapper(values: List[Int], label: Text) derives Discernible

// Recursion through a collection (#1429) and a generic product used over a recursive type.
case class Tree(value: Text, children: List[Tree]) derives Discernible
case class Boxed[value](value: value) derives Discernible
case class Play(hero: Person, year: Int) derives Discernible
case class OptPerson(name: Text, age: Optional[Int]) derives Discernible
case class OptionPerson(name: Text, age: Option[Int]) derives Discernible
case class Renamed
   (@name[Cbor](t"data_files")  dataFiles:  List[Long],
    @name[Cbor](t"index_files") indexFiles: List[Long])
derives Discernible

enum Shape derives Discernible:
  case Circle(radius: Double)
  case Square(side: Double)

// Model types for the direct-parsing (`Inlinable`) suite. Same-run types
// stay on the structural ladder: the staging summon refuses them, which is
// exactly the degradation the suite exercises.
case class Defaulted(x: Int, y: Int = 7) derives Discernible
case class Wide(seventeenCharacter: Int, y: Int) derives Discernible

// Wide enough that a generated parser finds its fields by a perfect hash of their names rather
// than by comparing with each in turn.
case class Census
  ( acts: Int, scenes: Int, lines: Int, songs: Int, deaths: Int, duels: Int, ghosts: Int, fools: Int )
derives Discernible
case class Blob(data: Data)
case class Nums(values: List[Int]) derives Discernible
case class Mixed(a: Double, b: Boolean, c: Text) derives Discernible

// For the codec modes: a record that generates its codec once with `derives`, and a pair of
// mutually recursive records.
case class CDeclared(id: Int, name: Text) derives Cbor.Direct, Discernible
case class CPing(n: Int, pongs: List[CPong]) derives Discernible
case class CPong(n: Int, pings: List[CPing]) derives Discernible

enum CStatus derives Discernible:
  @name[Cbor](t"ok") case Active(since: Int)
  @name(t"gone")     case Removed(at: Int)
                     case Pending(at: Int)

given (CStatus is Discriminable in Cbor) = Cbor.discriminatedUnion(t"kind")

private def hex(s: String): Data =
  val clean = s.filter(c => !c.isWhitespace)
  val out = new scala.Array[Byte](clean.length/2)
  var index = 0
  while index < out.length do
    out(index) = Integer.parseInt(clean.substring(index*2, index*2 + 2), 16).toByte
    index += 1
  Universal.cast[Data](out)

private def hexOf(bytes: Data): String =
  val sb = new StringBuilder
  var index = 0
  while index < bytes.length do
    sb.append(f"${bytes.readUnchecked(index) & 0xFF}%02x") // index ranges over bytes
    index += 1
  Universal.toString(sb)

// The bytes as a chain of `size`-byte chunks, so every multi-byte item whose
// length is not a multiple of `size` straddles a chunk boundary somewhere.
private def chunked(bytes: Data, size: Int): Chain[Data] =
  if bytes.length == 0 then Chain() else
    val split = size.min(bytes.length)
    Chain.cons
     ( bytes.segment((0).z till split.z),
       chunked(bytes.segment(split.z till bytes.length.z), size) )

object Tests extends Suite("cbor", m"Breviloquence Tests"):
  def run(): Unit =
    suite(m"Parsing primitives"):
      test(m"Equal values which hold byte strings have the same hash"):
        val first = Cbor.ast(Cbor.Ast.parse(hex("82430102036161")))
        val second = Cbor.ast(Cbor.Ast.parse(hex("82430102036161")))
        val third = Cbor.ast(Cbor.Ast.parse(hex("82430102046161")))

        val discernible = summon[Cbor is Discernible]

        (first == second, discernible.hash(first) == discernible.hash(second), first == third)
      . assert(_ == (true, true, false))

      test(m"A value which holds a number which is not a number is itself"):
        val first = Cbor.ast(Cbor.Ast.parse(hex("81f97e00")))
        val second = Cbor.ast(Cbor.Ast.parse(hex("81f97e00")))

        val discernible = summon[Cbor is Discernible]

        (first == second, discernible.hash(first) == discernible.hash(second))
      . assert(_ == (true, true))

      test(m"A tagged byte string is compared by its bytes"):
        val first = Cbor.ast(Cbor.Ast.parse(hex("c243010203")))
        val second = Cbor.ast(Cbor.Ast.parse(hex("c243010203")))

        val discernible = summon[Cbor is Discernible]

        ( first == second, discernible.hash(first) == discernible.hash(second),
          first == Cbor.ast(Cbor.Ast.parse(hex("c243010204"))) )
      . assert(_ == (true, true, false))

      test(m"Parse 0"):
        Cbor.ast(Cbor.Ast.parse(hex("00"))).as[Int]
      . assert(_ == 0)

      test(m"Parse 1"):
        Cbor.ast(Cbor.Ast.parse(hex("01"))).as[Int]
      . assert(_ == 1)

      test(m"Parse 23 (single-byte head)"):
        Cbor.ast(Cbor.Ast.parse(hex("17"))).as[Int]
      . assert(_ == 23)

      test(m"Parse 24 (1-byte payload)"):
        Cbor.ast(Cbor.Ast.parse(hex("1818"))).as[Int]
      . assert(_ == 24)

      test(m"Parse 1000 (2-byte payload)"):
        Cbor.ast(Cbor.Ast.parse(hex("1903e8"))).as[Int]
      . assert(_ == 1000)

      test(m"Parse 1000000 (4-byte payload)"):
        Cbor.ast(Cbor.Ast.parse(hex("1a000f4240"))).as[Long]
      . assert(_ == 1000000L)

      test(m"Parse 1000000000000 (8-byte payload)"):
        Cbor.ast(Cbor.Ast.parse(hex("1b000000e8d4a51000"))).as[Long]
      . assert(_ == 1000000000000L)

      test(m"Parse -1"):
        Cbor.ast(Cbor.Ast.parse(hex("20"))).as[Int]
      . assert(_ == -1)

      test(m"Parse -100"):
        Cbor.ast(Cbor.Ast.parse(hex("3863"))).as[Int]
      . assert(_ == -100)

      test(m"Parse false"):
        Cbor.ast(Cbor.Ast.parse(hex("f4"))).as[Boolean]
      . assert(!_)

      test(m"Parse true"):
        Cbor.ast(Cbor.Ast.parse(hex("f5"))).as[Boolean]
      . assert(identity)

      test(m"Parse null as Unit"):
        Cbor.ast(Cbor.Ast.parse(hex("f6"))).as[Unit]
      . assert(_ == ())

      test(m"Parse double-precision float"):
        Cbor.ast(Cbor.Ast.parse(hex("fb3ff199999999999a"))).as[Double]
      . assert(_.coincides(1.1))

      test(m"Parse single-precision float (3.4028235e38)"):
        // 0xfa 7f7fffff = max positive float
        val v = Cbor.ast(Cbor.Ast.parse(hex("fa7f7fffff"))).as[Double]
        math.abs(v - 3.4028234663852886e38) < 1e30
      . assert(identity)

      test(m"Parse half-precision float 1.0"):
        Cbor.ast(Cbor.Ast.parse(hex("f93c00"))).as[Double]
      . assert(_.coincides(1.0))

    suite(m"Parsing strings"):
      test(m"Parse empty text string"):
        Cbor.ast(Cbor.Ast.parse(hex("60"))).as[Text]
      . assert(_ == t"")

      test(m"Parse text 'a'"):
        Cbor.ast(Cbor.Ast.parse(hex("6161"))).as[Text]
      . assert(_ == t"a")

      test(m"Parse text 'IETF'"):
        Cbor.ast(Cbor.Ast.parse(hex("6449455446"))).as[Text]
      . assert(_ == t"IETF")

      test(m"Parse byte string [01 02 03 04]"):
        val bytes = Cbor.ast(Cbor.Ast.parse(hex("4401020304"))).as[Data]
        bytes.to[List]
      . assert(_ == List(1.toByte, 2.toByte, 3.toByte, 4.toByte))

    suite(m"Parsing arrays"):
      test(m"Parse empty array"):
        Cbor.ast(Cbor.Ast.parse(hex("80"))).as[List[Int]]
      . assert(_ == Nil)

      test(m"Parse [1, 2, 3]"):
        Cbor.ast(Cbor.Ast.parse(hex("83010203"))).as[List[Int]]
      . assert(_ == List(1, 2, 3))

      test(m"Parse indefinite-length array [1, 2, 3]"):
        Cbor.ast(Cbor.Ast.parse(hex("9f010203ff"))).as[List[Int]]
      . assert(_ == List(1, 2, 3))

    suite(m"Parsing maps"):
      test(m"Parse empty map"):
        Cbor.ast(Cbor.Ast.parse(hex("a0"))).as[Map[Text, Int]]
      . assert(_.nil)

      test(m"Parse {a: 1}"):
        Cbor.ast(Cbor.Ast.parse(hex("a1616101"))).as[Map[Text, Int]]
      . assert(_ == Map(t"a" -> 1))

      test(m"Parse {a: 1, b: 2}"):
        Cbor.ast(Cbor.Ast.parse(hex("a26161016162 02"))).as[Map[Text, Int]]
      . assert(_ == Map(t"a" -> 1, t"b" -> 2))

    suite(m"Tags"):
      test(m"Tag 1 (epoch time) preserves tag and inner value"):
        val cbor = Cbor.ast(Cbor.Ast.parse(hex("c11a514b67b0")))
        val ast = Cbor.unseal(cbor)
        ast.isTag && ast.tag.tag == 1L
      . assert(identity)

      test(m"The AST accessors are reached through the umbrella import alone"):
        breviloquenceConsumer.UmbrellaAccess.tagged(hex("c11a514b67b0"))
      . assert(identity)

    suite(m"Encoder"):
      test(m"Round-trip integer 42"):
        val original = hex("182a")
        val ast = Cbor.Ast.parse(original)
        hexOf(Cbor.Ast.encodable.encoded(ast))
      . assert(_ == "182a")

      test(m"Round-trip [1, 2, 3]"):
        val original = hex("83010203")
        val ast = Cbor.Ast.parse(original)
        hexOf(Cbor.Ast.encodable.encoded(ast))
      . assert(_ == "83010203")

      test(m"Round-trip {a: 1, b: 2}"):
        val original = hex("a26161016162 02")
        val ast = Cbor.Ast.parse(original)
        hexOf(Cbor.Ast.encodable.encoded(ast))
      . assert(_ == "a2616101616202")

    suite(m"Diagnostic notation"):
      test(m"Render 42 as '42'"):
        Cbor.Ast.parse(hex("182a")).show
      . assert(_ == t"42")

      test(m"Render [1, 2, 3]"):
        Cbor.Ast.parse(hex("83010203")).show
      . assert(_ == t"[1, 2, 3]")

      test(m"Render a text string, escaping its quotes"):
        Cbor.Ast.parse(hex("6548616c2221")).show
      . assert(_ == t"\"Hal\\\"!\"")

      test(m"Render byte string as hex"):
        Cbor.Ast.parse(hex("4401020304")).show
      . assert(_ == t"h'01020304'")

    suite(m"Generic derivation"):
      test(m"Encode Point(1, 2)"):
        val cbor = Point(1, 2).in[Cbor]
        val ast = Cbor.unseal(cbor)
        ast.isMap && ast.entries == 2
      . assert(identity)

      test(m"Round-trip Point(3, 4)"):
        val cbor = Point(3, 4).in[Cbor]
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(cbor))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[Point]
      . assert(_ == Point(3, 4))

      test(m"Round-trip Person(\"Hal\", 16)"):
        val cbor = Person(t"Hal", 16).in[Cbor]
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(cbor))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[Person]
      . assert(_ == Person(t"Hal", 16))

      test(m"Round-trip Wrapper with list"):
        val original = Wrapper(List(1, 2, 3), t"hello")
        val cbor = original.in[Cbor]
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(cbor))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[Wrapper] == original
      . assert(identity)

      val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))

      test(m"Round-trip a type recursive through a List"):
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(tree.in[Cbor]))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[Tree] == tree
      . assert(identity)

      test(m"A generic product over a recursive type stays structurally derived"):
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(Boxed(tree).in[Cbor]))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[Boxed[Tree]] == Boxed(tree)
      . assert(identity)

    suite(m"Aggregable"):
      test(m"Aggregate single-chunk Chain[Data] to Cbor"):
        val original = Point(3, 4)
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(original.in[Cbor]))
        proscenium.Chain(bytes).read[Cbor].as[Point]
      . assert(_ == Point(3, 4))

      test(m"Aggregate split-chunk Chain[Data] to Cbor"):
        val original = Person(t"Hal", 16)
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(original.in[Cbor]))
        val half = bytes.length/2
        proscenium.Chain(bytes.segment((0).z till (half).z), bytes.segment((half).z till (bytes.length).z)).read[Cbor].as[Person]
      . assert(_ == Person(t"Hal", 16))

      test(m"Aggregate single-chunk Chain[Data] to Cbor.Ast"):
        val original = Wrapper(List(1, 2, 3), t"hi")
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(original.in[Cbor]))
        Cbor.ast(proscenium.Chain(bytes).read[Cbor.Ast]).as[Wrapper]
      . assert(_ == Wrapper(List(1, 2, 3), t"hi"))

    // The parser reads chunks as they arrive, so an item split anywhere must
    // read as one that arrived whole, and every error offset is absolute.
    suite(m"Chunked input"):
      def encoded[value: Encodable in Cbor](value: value): Data =
        Cbor.Ast.encodable.encoded(Cbor.unseal(value.in[Cbor]))

      test(m"a record split one byte per chunk reads as the AST path"):
        chunked(encoded(Play(Person(t"Lear", 80), 1606)), 1).read[Cbor].as[Play]
      . assert(_ == Play(Person(t"Lear", 80), 1606))

      test(m"a 64-bit integer split mid-value reads whole"):
        chunked(hex("1b 00 00 00 01 00 00 00 00"), 3).read[Cbor].as[Long]
      . assert(_ == 4294967296L)

      test(m"a double split mid-value reads whole"):
        chunked(hex("fb 3ff8000000000000"), 4).read[Cbor].as[Double]
      . assert(_.coincides(1.5))

      test(m"a long text string split across chunks reads whole"):
        chunked(hex("79 012c " + "78".repeat(300).nn), 7).read[Cbor].as[Text]
      . assert(_ == "x".repeat(300).nn.tt)

      test(m"an indefinite-length text string with a chunk head on a boundary reads whole"):
        chunked(hex("7f 63 616263 62 6465 ff"), 2).read[Cbor].as[Text]
      . assert(_ == t"abcde")

      test(m"a byte string split across chunks reads whole"):
        chunked(hex("54 000102030405060708090a0b0c0d0e0f10111213"), 5).read[Cbor].as[Data].to[List]
      . assert(_ == List.tabulate(20)(_.toByte))

      test(m"a nested array split across chunks reads whole"):
        chunked(hex("a1 66 76616c756573 83 01 02 03"), 2).read[Cbor].as[Nums]
      . assert(_ == Nums(List(1, 2, 3)))

      test(m"truncation inside a later chunk reports the absolute offset"):
        capture[Cbor.Error](chunked(hex("1b 00 00 00"), 2).read[Cbor]).reason match
          case Cbor.Error.Reason.Truncated(offset) => offset
          case _                                   => -1L
      . assert(_ == 1L)

      test(m"trailing bytes in a later chunk report their absolute offset"):
        capture[Cbor.Error](chunked(hex("00 00"), 1).read[Cbor]).reason match
          case Cbor.Error.Reason.Trailing(offset) => offset
          case _                                 => -1L
      . assert(_ == 1L)

      test(m"a reserved head byte in a later chunk reports its absolute offset"):
        capture[Cbor.Error](chunked(hex("82 00 1c"), 1).read[Cbor]).reason match
          case Cbor.Error.Reason.Reserved(offset, byte) => (offset, byte)
          case _                                        => (-1L, -1)
      . assert(_ == (2L, 28))

      test(m"a complete item on a live stream reads without waiting for more"):
        // The item is published as soon as it is parsed, and the producer only finishes
        // the stream after it has been seen: the parse must complete without the parser
        // asking the source for a byte it has not yet sent.
        val slot = new java.util.concurrent.atomic.AtomicReference[Point | Null](null)

        supervise:
          Conduit[Data]() match
           case (intake, stream) =>
            val task = stream.transfer: (stream, _, _) ?=>
              val parser = CborParser(stream())
              slot.set(Cbor.ast(parser.value()).as[Point])

            intake.put(encoded(Point(3, 4)))
            intake.flush()
            val deadline = java.lang.System.nanoTime + 2000000000L
            while slot.get == null && java.lang.System.nanoTime < deadline do Thread.sleep(10)
            val result = slot.get
            intake.finish()
            unsafely(task.await())
            result
      . assert(_ == Point(3, 4))

    suite(m"Emitting a tree a block at a time"):
      // Eight-byte blocks, so every container in the value is split across several.
      given Buffering:
        def capacity(substrate: Substrate): Int = 8
        def depth: Int = 2

      val value = Wrapper(List(1, 2, 300, 70000), t"hello, world")
      val cbor = value.in[Cbor]
      val whole = Cbor.Ast.encodable.encoded(Cbor.unseal(cbor)).to[List]

      test(m"the pulled blocks are the tree's bytes"):
        Cbor.emit(cbor).flatMap(_.to[List]).to[List]
      . assert(_ == whole)

      test(m"a tree is emitted in several blocks"):
        Cbor.emit(cbor).size
      . assert(_ > 1)

      test(m"the pushed blocks are the tree's bytes"):
        val blocks = scala.collection.mutable.ListBuffer[Data]()
        Cbor.emit(cbor, blocks += _)
        blocks.toList.flatMap(_.to[List].stdlib)
      . assert(_ == whole.stdlib)

      test(m"a streamed tree reads back as the value"):
        val stream = summon[Cbor is Streamable by Data over Credit].stream(cbor)
        summon[Data is Aggregable by Data].accept(stream).read[Wrapper in Cbor]
      . assert(_ == value)

    suite(m"`in Cbor` decoder shorthand"):
      test(m"`read[T in Cbor]` resolves a value directly from bytes"):
        val original = Point(3, 4)
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(original.in[Cbor]))
        proscenium.Chain(bytes).read[Point in Cbor]
      . assert(_ == Point(3, 4))

      test(m"`in[Data over Cbor]` writes what `read[T in Cbor]` reads"):
        Point(3, 4).in[Data over Cbor].read[Point in Cbor]
      . assert(_ == Point(3, 4))

      test(m"`in[Data over Cbor]` writes the tree's bytes"):
        (Point(3, 4).in[Data over Cbor]: Data).to[List]
      . assert(_ == Cbor.Ast.encodable.encoded(Cbor.unseal(Point(3, 4).in[Cbor])).to[List])

      test(m"`read[T in Cbor]` works for nested case classes"):
        val original = Wrapper(List(1, 2, 3), t"hi")
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(original.in[Cbor]))
        proscenium.Chain(bytes).read[Wrapper in Cbor]
      . assert(_ == Wrapper(List(1, 2, 3), t"hi"))

    suite(m"@name field renaming"):
      test(m"Encode renames fields to wire keys"):
        val cbor = Renamed(List(1L, 2L), List(3L)).in[Cbor]
        val ast = Cbor.unseal(cbor)
        val keys = (0 until ast.entries).map(ast.key(_).string).toSet
        Set.from(keys) == Set("data_files", "index_files")
      . assert(identity)

      test(m"Decode reads wire keys back into Scala fields"):
        val original = Renamed(List(10L, 20L, 30L), List(99L))
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(original.in[Cbor]))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[Renamed]
      . assert(_ == Renamed(List(10L, 20L, 30L), List(99L)))

      test(m"No relabelling uses original field names"):
        val original = Wrapper(List(1, 2, 3), t"x")
        val cbor = original.in[Cbor]
        val ast = Cbor.unseal(cbor)
        val keys = (0 until ast.entries).map(ast.key(_).string).toSet
        Set.from(keys) == Set("values", "label")
      . assert(identity)

      test(m"@name renames a variant's discriminator"):
        val ast = Cbor.unseal((CStatus.Active(5): CStatus).in[Cbor])
        (0 until ast.entries).collectFirst:
          case i if ast.key(i).string == "kind" => ast.value(i).string
        . getOrElse("none")
      . assert(_ == "ok")

      test(m"@name variants round-trip"):
        List(CStatus.Active(5), CStatus.Removed(9), CStatus.Pending(1)).map: status =>
          val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal((status: CStatus).in[Cbor]))
          Cbor.ast(Cbor.Ast.parse(bytes)).as[CStatus]
      . assert(_ == List(CStatus.Active(5), CStatus.Removed(9), CStatus.Pending(1)))

    suite(m"HTTP content-type integration"):
      test(m"serialises with the application/cbor media type"):
        Person(t"Percy", 30).in[Cbor].generic(0)
      . assert(_ == t"application/cbor")

      test(m"request/response body round-trips"):
        val body = Person(t"Percy", 30).in[Cbor]
        body.generic(1).read[Person in Cbor]
      . assert(_ == Person(t"Percy", 30))

    suite(m"Optics"):
      import dynamicAccess.dynamicCbor, conversions.encodableToCbor

      val play = Play(Person(t"Lear", 80), 1606).in[Cbor]
      val list = Wrapper(List(1, 2, 3), t"hi").in[Cbor]

      test(m"lens reads a field by name"):
        summon["year" is Lens from Cbor onto Cbor](play).as[Int]
      . assert(_ == 1606)

      test(m"lens sets a top-level field"):
        play.lens(_.year = 1608.in[Cbor]).as[Play]
      . assert(_ == Play(Person(t"Lear", 80), 1608))

      test(m"lens sets a nested field"):
        play.lens(_.hero.name = t"Kent").as[Play]
      . assert(_ == Play(Person(t"Kent", 80), 1606))

      test(m"lens.modify transforms a field through a function"):
        val lens = summon["year" is Lens from Cbor onto Cbor]
        lens.modify(play)(cbor => (cbor.as[Int] + 1).in[Cbor]).as[Play]
      . assert(_ == Play(Person(t"Lear", 80), 1607))

      test(m"ordinal optic updates an array element"):
        list.lens(_.values(Sec) = 9).as[Wrapper]
      . assert(_ == Wrapper(List(1, 9, 3), t"hi"))

      test(m"each optic updates every array element"):
        list.lens(_.values(Each) = 0).as[Wrapper]
      . assert(_ == Wrapper(List(0, 0, 0), t"hi"))

      test(m"filter optic updates only matching elements"):
        list.lens(_.values(Filter[Cbor](_.as[Int] > 1)) = 0).as[Wrapper]
      . assert(_ == Wrapper(List(1, 0, 0), t"hi"))

      test(m"setting an absent field inserts it"):
        list.lens(_.extra = 7).selectDynamic("extra").as[Int]
      . assert(_ == 7)

    suite(m"Error byte-offsets"):
      test(m"truncated input reports the offset of the missing byte"):
        capture[Cbor.Error](Cbor.Ast.parse(hex("18"))).reason match
          case Cbor.Error.Reason.Truncated(offset) => offset
          case _                                   => -1L
      . assert(_ == 1L)

      test(m"trailing bytes report the offset where they begin"):
        capture[Cbor.Error](Cbor.Ast.parse(hex("0000"))).reason match
          case Cbor.Error.Reason.Trailing(offset) => offset
          case _                                 => -1L
      . assert(_ == 1L)

      test(m"a reserved head byte reports its offset and byte value"):
        capture[Cbor.Error](Cbor.Ast.parse(hex("1c"))).reason match
          case Cbor.Error.Reason.Reserved(offset, byte) => (offset, byte)
          case _                                        => (-1L, -1)
      . assert(_ == (0L, 28))

      test(m"a text string of malformed UTF-8 reports its offset"):
        capture[Cbor.Error](Cbor.Ast.parse(hex("62 ff fe"))).reason match
          case Cbor.Error.Reason.InvalidUtf8(offset) => offset
          case _                                     => -1L
      . assert(_ == 0L)

      test(m"a text string holding a genuine U+FFFD is accepted"):
        safely(Cbor.Ast.parse(hex("63 ef bf bd"))).present
      . assert(identity)

    suite(m"Dynamic access"):
      import dynamicAccess.dynamicCbor

      test(m"selectDynamic reads a map field by name"):
        Person(t"Hal", 16).in[Cbor].selectDynamic("name").as[Text]
      . assert(_ == t"Hal")

      test(m"applyDynamic indexes into an array-valued field"):
        Wrapper(List(10, 20, 30), t"hi").in[Cbor].applyDynamic("values")(1).as[Int]
      . assert(_ == 20)

      test(m"updateDynamic replaces a field's value"):
        Person(t"Hal", 16).in[Cbor].updateDynamic("age")(17).as[Person]
      . assert(_ == Person(t"Hal", 17))

      test(m"updateDynamic with Unset deletes a field"):
        Person(t"Hal", 16).in[Cbor].updateDynamic("age")(Unset).as[OptPerson]
      . assert(_ == OptPerson(t"Hal", Unset))

    suite(m"Optional fields"):
      test(m"an Optional field round-trips when present"):
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(OptPerson(t"Hal", 16).in[Cbor]))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[OptPerson]
      . assert(_ == OptPerson(t"Hal", 16))

      test(m"an Optional field round-trips when unset"):
        val bytes = Cbor.Ast.encodable.encoded(Cbor.unseal(OptPerson(t"Nym", Unset).in[Cbor]))
        Cbor.ast(Cbor.Ast.parse(bytes)).as[OptPerson]
      . assert(_ == OptPerson(t"Nym", Unset))

    suite(m"Optionality policies"):
      // {"name": "Nym", "age": null}
      val nullAge = hex("a2 646e616d65 634e796d 63616765 f6")
      // {"name": "Nym", "age": "x"}
      val textAge = hex("a2 646e616d65 634e796d 63616765 6178")
      // {"name": "Nym"}
      val noAge = hex("a1 646e616d65 634e796d")

      test(m"a null Optional field reads as Unset by default"):
        Cbor.ast(Cbor.Ast.parse(nullAge)).as[OptPerson]
      . assert(_ == OptPerson(t"Nym", Unset))

      test(m"a null Option field reads as None by default"):
        Cbor.ast(Cbor.Ast.parse(nullAge)).as[OptionPerson]
      . assert(_ == OptionPerson(t"Nym", None))

      test(m"a wrong-typed Optional field raises NotType by default"):
        capture[Cbor.Error](Cbor.ast(Cbor.Ast.parse(textAge)).as[OptPerson]).reason
      . assert(_ == Cbor.Error.Reason.NotType(Cbor.Error.Primitive.TextString, Cbor.Error.Primitive.Integer))

      test(m"strict nulls hand a null Optional field to the inner decoder"):
        import optionalityOptions.strictCborNulls
        capture[Cbor.Error](Cbor.ast(Cbor.Ast.parse(nullAge)).as[OptPerson]).reason
      . assert(_ == Cbor.Error.Reason.NotType(Cbor.Error.Primitive.Null, Cbor.Error.Primitive.Integer))

      test(m"strict absence raises Absent for an absent Optional field"):
        import optionalityOptions.strictCborAbsence
        capture[Cbor.Error](Cbor.ast(Cbor.Ast.parse(noAge)).as[OptPerson]).reason
      . assert(_ == Cbor.Error.Reason.Absent)

      test(m"lenient faults read a wrong-typed Optional field as Unset"):
        import optionalityOptions.lenientCborFaults
        Cbor.ast(Cbor.Ast.parse(textAge)).as[OptPerson]
      . assert(_ == OptPerson(t"Nym", Unset))

      test(m"lenient faults read a wrong-typed Option field as None"):
        import optionalityOptions.lenientCborFaults
        Cbor.ast(Cbor.Ast.parse(textAge)).as[OptionPerson]
      . assert(_ == OptionPerson(t"Nym", None))

    suite(m"Direct parsing (Inlinable)"):
      given (Point is Cbor.Parsable) = Inlinable.parsable[Point]
      given (Person is Cbor.Parsable) = Inlinable.parsable[Person]
      given (Wrapper is Cbor.Parsable) = Inlinable.parsable[Wrapper]
      given (Play is Cbor.Parsable) = Inlinable.parsable[Play]
      given (OptPerson is Cbor.Parsable) = Inlinable.parsable[OptPerson]
      given (Defaulted is Cbor.Parsable) = Inlinable.parsable[Defaulted]
      given (Wide is Cbor.Parsable) = Inlinable.parsable[Wide]
      given (Blob is Cbor.Parsable) = Inlinable.parsable[Blob]
      given (Nums is Cbor.Parsable) = Inlinable.parsable[Nums]
      given (Mixed is Cbor.Parsable) = Inlinable.parsable[Mixed]

      def encoded[value: Encodable in Cbor](value: value): Data =
        Cbor.Ast.encodable.encoded(Cbor.unseal(value.in[Cbor]))

      test(m"a flat product reads directly from bytes"):
        encoded(Point(3, 4)).read[Point in Cbor]
      . assert(_ == Point(3, 4))

      test(m"a wide product finds each of its fields"):
        given (Census is Cbor.Parsable) = Inlinable.parsable[Census]
        encoded(Census(1, 2, 3, 4, 5, 6, 7, 8)).read[Census in Cbor]
      . assert(_ == Census(1, 2, 3, 4, 5, 6, 7, 8))

      test(m"text and numeric scalars agree with the AST path"):
        encoded(Mixed(2.5, true, t"hello")).read[Mixed in Cbor]
      . assert(_ == Mixed(2.5, true, t"hello"))

      test(m"a nested product inlines through its own generated parser"):
        encoded(Play(Person(t"Lear", 80), 1606)).read[Play in Cbor]
      . assert(_ == Play(Person(t"Lear", 80), 1606))

      test(m"a collection field loops over a definite-length array"):
        encoded(Wrapper(List(1, 2, 3), t"hi")).read[Wrapper in Cbor]
      . assert(_ == Wrapper(List(1, 2, 3), t"hi"))

      test(m"a byte-string field reads in place"):
        encoded(Blob(hex("01020304"))).read[Blob in Cbor].data.to[List]
      . assert(_ == List(1.toByte, 2.toByte, 3.toByte, 4.toByte))

      test(m"an indefinite-length map parses to the same record"):
        hex("bf 6178 03 6179 04 ff").read[Point in Cbor]
      . assert(_ == Point(3, 4))

      test(m"an indefinite-length array parses to the same collection"):
        hex("a1 6676616c756573 9f 010203 ff").read[Nums in Cbor]
      . assert(_ == Nums(List(1, 2, 3)))

      test(m"an unknown key is skipped whole"):
        hex("a3 617a 05 6178 03 6179 04").read[Point in Cbor]
      . assert(_ == Point(3, 4))

      test(m"the first occurrence of a repeated key wins"):
        hex("a3 6178 03 6178 09 6179 04").read[Point in Cbor]
      . assert(_ == Point(3, 4))

      test(m"a non-text-keyed entry is ignored"):
        hex("a3 05 05 6178 03 6179 04").read[Point in Cbor]
      . assert(_ == Point(3, 4))

      test(m"a float coerces into an integer field as the AST accessor"):
        hex("a2 6178 fb3ff8000000000000 6179 02").read[Point in Cbor]
      . assert(_ == Point(1, 2))

      test(m"a key too long to pack resolves through the general step"):
        encoded(Wide(9, 2)).read[Wide in Cbor]
      . assert(_ == Wide(9, 2))

      test(m"a missing required field aborts with Absent"):
        capture[Cbor.Error](hex("a1 6178 03").read[Point in Cbor]).reason
      . assert(_ == Cbor.Error.Reason.Absent)

      test(m"a missing field with a declared default takes it"):
        hex("a1 6178 03").read[Defaulted in Cbor]
      . assert(_ == Defaulted(3, 7))

      test(m"an Optional field bridges to Unset when absent"):
        hex("a1 646e616d65 634e796d").read[OptPerson in Cbor]
      . assert(_ == OptPerson(t"Nym", Unset))

      test(m"an Optional field bridges to Unset from a wire undefined"):
        hex("a2 646e616d65 634e796d 63616765 f7").read[OptPerson in Cbor]
      . assert(_ == OptPerson(t"Nym", Unset))

      test(m"an Optional field reads its value when present"):
        encoded(OptPerson(t"Hal", 16)).read[OptPerson in Cbor]
      . assert(_ == OptPerson(t"Hal", 16))

      test(m"a non-map item reads as an empty record"):
        capture[Cbor.Error](hex("07").read[Point in Cbor]).reason
      . assert(_ == Cbor.Error.Reason.Absent)

      test(m"trailing bytes are rejected as on the AST path"):
        val bytes = encoded(Point(3, 4))
        val padded = Array.concat(bytes, Data(0.toByte))
        capture[Cbor.Error](padded.read[Point in Cbor]).reason match
          case Cbor.Error.Reason.Trailing(offset) => offset
          case _                                 => -1L
      . assert(_ == 7L)

      test(m"a record split one byte per chunk reads directly"):
        chunked(encoded(Play(Person(t"Lear", 80), 1606)), 1).read[Play in Cbor]
      . assert(_ == Play(Person(t"Lear", 80), 1606))

      test(m"a packed key split across chunks reads directly"):
        chunked(encoded(Person(t"Hal", 16)), 2).read[Person in Cbor]
      . assert(_ == Person(t"Hal", 16))

      test(m"a key too long to pack split across chunks reads directly"):
        chunked(encoded(Wide(1, 2)), 3).read[Wide in Cbor]
      . assert(_ == Wide(1, 2))

      test(m"a collection field split across chunks reads directly"):
        chunked(encoded(Nums(List(1, 2, 3, 400, 500))), 2).read[Nums in Cbor]
      . assert(_ == Nums(List(1, 2, 3, 400, 500)))

      test(m"a byte-string field split across chunks reads directly"):
        chunked(encoded(Blob(hex("0102030405060708"))), 3).read[Blob in Cbor].data.to[List]
      . assert(_ == List.tabulate(8)(index => (index + 1).toByte))

      test(m"truncation inside a later chunk reports the absolute offset directly"):
        capture[Cbor.Error](chunked(hex("a2 6178 03 6179"), 2).read[Point in Cbor]).reason match
          case Cbor.Error.Reason.Truncated(offset) => offset
          case _                                   => -1L
      . assert(_ == 6L)

      test(m"the aggregable trigger routes a stream through the direct parser"):
        val bytes = encoded(Person(t"Hal", 16))
        proscenium.Chain(bytes).read[Person in Cbor]
      . assert(_ == Person(t"Hal", 16))

      test(m"a recursive type degrades its recursive field to the seam"):
        given (Tree is Cbor.Parsable) = Inlinable.parsable[Tree]
        val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))
        encoded(tree).read[Tree in Cbor]
      . assert(_ == Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil))))))

    suite(m"Validation accrual"):
      case class CIssues(items: List[(Text, Cbor.Error)] = Nil)(using Diagnostics)
      extends Error(m"${items.size} CBOR issues"):
        def +(focus: Text, error: Cbor.Error): CIssues = CIssues(items :+ (focus, error))

      // Inline, with a directly-constructed `Validate`; see rep/DECISIONS.md.
      inline def collectCbor[result](cbor: Cbor)
        (inline decode: Cbor => result raises Cbor.Error tracks Pointer)
      :   CIssues =
        Validate[CIssues, [r] =>> r raises Cbor.Error, Pointer]
          (CIssues(), { case error: Cbor.Error => accrual + (prior.let(_.text).or(t"?"), error) })
        . protect(decode(cbor))

      test(m"Two mistyped fields both accrue, with their pointers"):
        collectCbor(BadPerson(1, t"x").in[Cbor])(_.as[Person]).items.map(_(0).s).to[Set]
      . assert(_ == Set("name", "age"))

      test(m"Two missing fields both accrue"):
        collectCbor(Point(1, 2).in[Cbor])(_.as[Person]).items.map(_(0).s).to[Set]
      . assert(_ == Set("name", "age"))

      test(m"A fully-valid record accrues nothing"):
        collectCbor(Person(t"Hal", 16).in[Cbor])(_.as[Person]).items.size
      . assert(_ == 0)

      test(m"Constructor does not run when any field failed"):
        val cbor = Point(1, 2).in[Cbor]
        BProbe.constructions = 0
        val issues = collectCbor(cbor)(_.as[BChecked])
        (issues.items.size, BProbe.constructions)
      . assert(_ == (2, 0))

      test(m"Constructor runs exactly once when all fields are clean"):
        val cbor = BChecked(t"Hal", 16).in[Cbor]
        BProbe.constructions = 0
        collectCbor(cbor)(_.as[BChecked])
        BProbe.constructions
      . assert(_ == 1)

    suite(m"Codec modes"):
      def bytes(data: Data): List[Int] =
        data.to[List].map(_ & 0xff)

      def derivedBytes[value: Encodable in Cbor](value: value): List[Int] =
        bytes(Cbor.Ast.encodable.encoded(Cbor.unseal(value.in[Cbor])))

      val play = Play(Person(t"Lear", 80), 1606)
      val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))
      val ping = CPing(1, List(CPong(2, List(CPing(3, Nil))), CPong(4, Nil)))
      val present = OptPerson(t"Hal", 16)
      val absent = OptPerson(t"Nym", Unset)
      val option = OptionPerson(t"Cy", None)
      val mixed = Mixed(2.5, true, t"héllo 😀")
      val wrapper = Wrapper(List(1, -1, 300, 70000), t"w")

      test(m"`codecs.direct` writes each record as the derivation does"):
        import codecs.direct

        ( bytes(play.in[Data over Cbor]), bytes(tree.in[Data over Cbor]),
          bytes(ping.in[Data over Cbor]), bytes(present.in[Data over Cbor]),
          bytes(absent.in[Data over Cbor]), bytes(option.in[Data over Cbor]),
          bytes(mixed.in[Data over Cbor]), bytes(wrapper.in[Data over Cbor]) )
      . assert(_ == (derivedBytes(play), derivedBytes(tree), derivedBytes(ping),
          derivedBytes(present), derivedBytes(absent), derivedBytes(option), derivedBytes(mixed),
          derivedBytes(wrapper)))

      test(m"`codecs.direct` reads each record back"):
        import codecs.direct

        ( play.in[Data over Cbor].read[Play in Cbor],
          tree.in[Data over Cbor].read[Tree in Cbor],
          ping.in[Data over Cbor].read[CPing in Cbor] )
      . assert(_ == (play, tree, ping))

      test(m"`codecs.direct` writes a record with no instance of its own directly"):
        import codecs.direct

        given personSeam: (Person is Encodable in Cbor) =
          _ => panic(m"a generated printer encoded a nested record through its Encodable")

        bytes(play.in[Data over Cbor])
      . assert(_ == derivedBytes(Play(Person(t"Lear", 80), 1606)))

      test(m"`codecs.direct` reads a record with no instance of its own directly"):
        import codecs.direct

        given personSeam: (Person is Decodable in Cbor) =
          _ => panic(m"a generated parser decoded a nested record through its Decodable")

        given playSeam: (Play is Decodable in Cbor) =
          _ => panic(m"the read decoded the record through its Decodable")

        Cbor.Ast.encodable.encoded(Cbor.unseal(play.in[Cbor])).read[Play in Cbor]
      . assert(_ == play)

      test(m"`codecs.direct` leaves a generic record on the derived path"):
        import codecs.direct
        Boxed(7).in[Data over Cbor].read[Boxed[Int] in Cbor]
      . assert(_ == Boxed(7))

      test(m"`codecs.derived` encodes even where a direct printer is in scope"):
        import codecs.derived

        given (Play is Cbor.Printable) =
          Cbor.Printable.fromEncodable[Play](_ => panic(m"printed directly"))

        bytes(play.in[Data over Cbor])
      . assert(_ == derivedBytes(play))

      test(m"`codecs.derived` decodes even where a direct parser is in scope"):
        import codecs.derived
        given (Play is Cbor.Parsable) = Inlinable.parsable[Play]
        given (Play is Decodable in Cbor) = _ => Play(Person(t"derived", 0), 0)
        Cbor.Ast.encodable.encoded(Cbor.unseal(play.in[Cbor])).read[Play in Cbor]
      . assert(_ == Play(Person(t"derived", 0), 0))

      test(m"`codecs.strict` writes and reads a record directly"):
        import codecs.strict

        given personSeam: (Person is Encodable in Cbor) =
          _ => panic(m"a generated printer encoded a nested record through its Encodable")

        play.in[Data over Cbor].read[Play in Cbor]
      . assert(_ == play)

      test(m"`derives Cbor.Direct` writes and reads without an import"):
        CDeclared(5, t"five").in[Data over Cbor].read[CDeclared in Cbor]
      . assert(_ == CDeclared(5, t"five"))

      test(m"a printed record is written in blocks as it is printed"):
        given Buffering:
          def capacity(substrate: Substrate): Int = 8
          def depth: Int = 2

        given (Tree is Cbor.Printable) = Inlinable.printable[Tree]
        val blocks = scala.collection.mutable.ListBuffer[Data]()
        Cbor.Printable.emit(tree, blocks += _)
        (blocks.length > 1, List.from(blocks).flatMap(bytes))
      . assert(_ == (true, derivedBytes(tree)))

