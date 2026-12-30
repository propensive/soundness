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
package locomotion

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics
import threads.virtualThreads
import probates.panicProbate

case class Sample(@field(1) value: Int) derives Discernible
case class Point(@field(1) x: Int, @field(2) y: Int) derives Discernible
case class Person(@field(1) name: Text, @field(2) age: Int) derives Discernible
case class Wrapper(@field(1) point: Point, @field(2) label: Text) derives Discernible
case class Tags(@field(1) tags: List[Text]) derives Discernible
case class Numbers(@field(1) values: List[Int]) derives Discernible
case class MaybeName(@field(1) name: Optional[Text]) derives Discernible
case class Unnumbered(first: Int, second: Int) derives Discernible
case class Sparse(@field(3) a: Int, @field(7) b: Text) derives Discernible

enum Shape derives Discernible:
  case Circle(radius: Int)
  case Rectangle(width: Int, height: Int)

case class Typed
   ( @field(1) unsigned:  U32,
     @field(2) unsigned64: U64,
     @field(3) signed:    S32,
     @field(4) signed64:  S64,
     @field(5) fixed:     B32,
     @field(6) fixed64:   B64 )
derives Discernible

case class Signed(@field(3) value: S32) derives Discernible
case class Fixed(@field(5) value: B32) derives Discernible

case class Labels(@field(1) entries: Map[Text, Text]) derives Discernible
case class Counts(@field(1) counts: Map[Text, Int]) derives Discernible

// Recursion through a collection (#1429) and a generic product used over a recursive type.
case class Tree(@field(1) value: Text, @field(2) children: List[Tree]) derives Discernible

// The other prelude collections a repeated field may gather into, and a repeated nested
// message for the no-materialization probe.
case class Names(@field(1) names: Set[Text]) derives Discernible
case class Longs(@field(1) values: Sequence[Long]) derives Discernible
case class Item(@field(1) id: Int, @field(2) name: Text) derives Discernible
case class Batch(@field(1) items: List[Item]) derives Discernible

// Encodings at the printer's size boundaries: a two-byte tag, and nested payloads.
case class HighField(@field(16) value: Int) derives Discernible
case class Envelope(@field(1) person: Person) derives Discernible
case class TagsEnvelope(@field(1) tags: Tags) derives Discernible

// Shapes the direct printer must write byte for byte as the derivation does: every scalar kind
// in one message, text beyond ASCII, a oneof in a field position, and an optional message.
case class Scalars
   ( @field(1) int:     Int,
     @field(2) long:    Long,
     @field(3) boolean: Boolean,
     @field(4) double:  Double,
     @field(5) float:   Float,
     @field(6) text:    Text,
     @field(7) data:    Data )
derives Discernible

case class Doubles(@field(1) values: List[Double]) derives Discernible

// The unboxed repeated representation: a frozen array of packable scalars, read and written
// both through the derived codecs and through generated parsers and printers.
case class LongArray(@field(1) values: Array[Long]^{}) derives Discernible
case class DoubleArray(@field(1) values: Array[Double]^{}) derives Discernible
case class ItemArray(@field(1) items: Array[Item]^{}) derives Discernible
case class Inventory(@field(1) items: Map[Text, Item]) derives Discernible
case class NameArray(@field(1) names: Array[Text]^{}) derives Discernible
case class Shaped(@field(1) name: Text, @field(2) shape: Shape) derives Discernible
case class MaybePoint(@field(1) point: Optional[Point]) derives Discernible

case class Defaulted(@field(1) a: Int, @field(2) b: Int = 7) derives Discernible

// For the codec modes: a message that generates its codec once with `derives`, and a pair of
// mutually recursive messages.
case class Declared(@field(1) id: Int, @field(2) name: Text) derives Protobuf.Direct, Discernible
case class Ping(@field(1) n: Int, @field(2) pongs: List[Pong]) derives Discernible
case class Pong(@field(1) n: Int, @field(2) pings: List[Ping]) derives Discernible
case class Boxed[value](@field(1) value: value) derives Discernible

// A singular nested field whose type parses through the runtime seam (`Tree` has a
// `Parsable` but no `Inlinable`), for the absent-nested-value window.
case class Holder(@field(1) label: Text, @field(2) inner: Tree) derives Discernible

// The bytes as a chain of `size`-byte chunks, so every multi-byte value whose
// length is not a multiple of `size` straddles a chunk boundary somewhere.
private def chunked(bytes: Data, size: Int): Chain[Data] =
  if bytes.length == 0 then Chain() else
    val split = size.min(bytes.length)
    Chain.cons
     ( bytes.segment((0).z till split.z),
       chunked(bytes.segment(split.z till bytes.length.z), size) )

object Tests extends Suite("protobuf", m"Locomotion Protobuf Tests") uses soundness.threads:
  def run(): Unit =
    def wire[value: Encodable in Protobuf](value: value): List[Int] =
      value.in[Protobuf].encode.to[List].map(_.toInt & 0xff)

    suite(m"Wire-format golden vectors"):
      test(m"a single varint field encodes to the canonical bytes"):
        wire(Sample(150))
      . assert(_ == List(0x08, 0x96, 0x01))

      test(m"a string field is length-delimited"):
        wire(Person(t"AB", 0))
      . assert(_ == List(0x0a, 0x02, 0x41, 0x42, 0x10, 0x00))

      test(m"sparse field numbers produce the right tags"):
        wire(Sparse(1, t"")).keep(2)
      . assert(_ == List(0x18, 0x01))

      test(m"a negative int encodes as a ten-byte varint"):
        wire(Sample(-1))
      . assert(_ == List(0x08, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x01))

      test(m"field number 16 takes a two-byte tag"):
        wire(HighField(1))
      . assert(_ == List(0x80, 0x01, 0x01))

      test(m"a nested payload over 127 bytes takes a two-byte length"):
        // Person: tag, 2-byte length, 200 bytes of name, then age = 1: 205 bytes.
        val bytes = wire(Envelope(Person("x".repeat(200).nn.tt, 1)))
        (bytes.keep(3), bytes.size, bytes.keep(2, Bidi.Rtl))
      . assert:
          _ == (List(0x0a, 0xcd, 0x01), 208, List(0x10, 0x01))

      test(m"a repeated field inside a nested message is sized whole"):
        wire(TagsEnvelope(Tags(List(t"a", t"b"))))
      . assert(_ == List(0x0a, 0x06, 0x0a, 0x01, 0x61, 0x0a, 0x01, 0x62))

    suite(m"Round-trips"):
      test(m"single int field"):
        proscenium.Chain(Sample(150).in[Protobuf].encode).read[Sample in Protobuf]
      . assert(_ == Sample(150))

      test(m"two int fields, one at its default"):
        proscenium.Chain(Point(0, 5).in[Protobuf].encode).read[Point in Protobuf]
      . assert(_ == Point(0, 5))

      test(m"string and int fields"):
        proscenium.Chain(Person(t"Percy", 30).in[Protobuf].encode).read[Person in Protobuf]
      . assert(_ == Person(t"Percy", 30))

      test(m"read[Protobuf] then as[T] (two-step)"):
        proscenium.Chain(Person(t"Percy", 30).in[Protobuf].encode).read[Protobuf].as[Person]
      . assert(_ == Person(t"Percy", 30))

      test(m"nested message"):
        proscenium.Chain(Wrapper(Point(3, 4), t"origin").in[Protobuf].encode).read[Wrapper in Protobuf]
      . assert(_ == Wrapper(Point(3, 4), t"origin"))

      test(m"sparse field numbers"):
        proscenium.Chain(Sparse(9, t"x").in[Protobuf].encode).read[Sparse in Protobuf]
      . assert(_ == Sparse(9, t"x"))

    suite(m"Repeated fields"):
      test(m"repeated strings round-trip in order"):
        proscenium.Chain(Tags(List(t"a", t"b", t"c")).in[Protobuf].encode).read[Tags in Protobuf]
      . assert(_ == Tags(List(t"a", t"b", t"c")))

      test(m"repeated ints round-trip, keeping default elements"):
        proscenium.Chain(Numbers(List(0, 1, 2)).in[Protobuf].encode).read[Numbers in Protobuf]
      . assert(_ == Numbers(List(0, 1, 2)))

      test(m"repeated ints are packed into one length-delimited field"):
        wire(Numbers(List(3, 270, 86942))).keep(2)
      . assert(_ == List(0x0a, 0x06))

      test(m"a packed field produced elsewhere decodes back to a List"):
        // The canonical packed encoding of [3, 270, 86942] (matches `protoc`).
        val packed = Array[Byte](0x0a, 0x06, 0x03, 0x8e.toByte, 0x02, 0x9e.toByte, 0xa7.toByte, 0x05)
        proscenium.Chain(packed).read[Numbers in Protobuf]
      . assert(_ == Numbers(List(3, 270, 86942)))

      test(m"empty repeated field writes nothing"):
        wire(Tags(Nil))
      . assert(_ == Nil)

      val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))

      test(m"a type recursive through a List round-trips"):
        proscenium.Chain(tree.in[Protobuf].encode).read[Protobuf].as[Tree]
      . assert(_ == tree)

      test(m"a generic product over a recursive type stays structurally derived"):
        proscenium.Chain(Boxed(tree).in[Protobuf].encode).read[Protobuf].as[Boxed[Tree]]
      . assert(_ == Boxed(tree))

      test(m"a derived codec over a frozen array encodes the packed form"):
        LongArray(Array[Long](1L, 300L, -1L)).in[Protobuf].encode.to[List]
      . assert(_ == Longs(Sequence(1L, 300L, -1L)).in[Protobuf].encode.to[List])

      test(m"a derived codec over a frozen array of longs round-trips"):
        LongArray(Array[Long](1L, 300L, -1L)).in[Protobuf].encode.read[LongArray in Protobuf]
        . values.to[List]
      . assert(_ == List(1L, 300L, -1L))

      test(m"a derived codec over a frozen array of doubles round-trips"):
        DoubleArray(Array[Double](0.5, -2.0)).in[Protobuf].encode.read[DoubleArray in Protobuf]
        . values.to[List]
      . assert(_ == List(0.5, -2.0))

    suite(m"Optional presence"):
      test(m"a set optional round-trips"):
        proscenium.Chain(MaybeName(t"set").in[Protobuf].encode).read[MaybeName in Protobuf]
      . assert(_ == MaybeName(t"set"))

      test(m"an unset optional writes nothing and round-trips to Unset"):
        proscenium.Chain(MaybeName(Unset).in[Protobuf].encode).read[MaybeName in Protobuf]
      . assert(_ == MaybeName(Unset))

    suite(m"Sum types (oneof)"):
      test(m"the Circle variant round-trips"):
        val shape: Shape = Shape.Circle(5)
        proscenium.Chain(shape.in[Protobuf].encode).read[Shape in Protobuf]
      . assert(_ == Shape.Circle(5))

      test(m"the Rectangle variant round-trips"):
        val shape: Shape = Shape.Rectangle(3, 4)
        proscenium.Chain(shape.in[Protobuf].encode).read[Shape in Protobuf]
      . assert(_ == Shape.Rectangle(3, 4))

    suite(m"Field-number fallback"):
      test(m"unannotated fields use 1-based declaration order"):
        wire(Unnumbered(150, 0)).keep(2)
      . assert(_ == List(0x08, 0x96))

      test(m"unannotated message round-trips"):
        proscenium.Chain(Unnumbered(7, 9).in[Protobuf].encode).read[Unnumbered in Protobuf]
      . assert(_ == Unnumbered(7, 9))

    suite(m"Typed integer encodings"):
      val typed = Typed(7.bits.u32, 8L.bits.u64, (-3).bits.s32, (-4L).bits.s64, 5.bits, 6L.bits)

      test(m"all typed integers round-trip"):
        proscenium.Chain(typed.in[Protobuf].encode).read[Typed in Protobuf]
      . assert(_ == typed)

      test(m"sint32 uses zig-zag (field 3, -1 ⇒ tag 0x18, 0x01)"):
        wire(Signed((-1).bits.s32))
      . assert(_ == List(0x18, 0x01))

      test(m"fixed32 is little-endian 4 bytes (field 5, value 5)"):
        wire(Fixed(5.bits))
      . assert(_ == List(0x2d, 0x05, 0x00, 0x00, 0x00))

    suite(m"Maps"):
      test(m"a string→string map round-trips"):
        val labels = Labels(Map(t"a" -> t"1", t"b" -> t"2"))
        proscenium.Chain(labels.in[Protobuf].encode).read[Labels in Protobuf]
      . assert(_ == Labels(Map(t"a" -> t"1", t"b" -> t"2")))

      test(m"a string→int map round-trips"):
        val counts = Counts(Map(t"x" -> 10, t"y" -> 20))
        proscenium.Chain(counts.in[Protobuf].encode).read[Counts in Protobuf]
      . assert(_ == Counts(Map(t"x" -> 10, t"y" -> 20)))

      test(m"an empty map writes nothing"):
        wire(Labels(Map()))
      . assert(_ == Nil)

      test(m"a single entry encodes as a length-delimited message"):
        wire(Labels(Map(t"a" -> t"b")))
      . assert(_ == List(0x0a, 0x06, 0x0a, 0x01, 0x61, 0x12, 0x01, 0x62))

    suite(m"Parse errors carry a byte offset"):
      def decode(bytes: Byte*): Sample raises Protobuf.Error =
        proscenium.Chain(bytes.to[Array]).read[Sample in Protobuf]

      test(m"a truncated length-delimited payload reports the offset where data ran out"):
        // field 1, wire type Len, length 5, but only one payload byte present.
        capture[Protobuf.Error](decode(0x0a, 0x05, 0x41))
      . assert(_ == Protobuf.Error(Protobuf.Error.Reason.Truncated(2)))

      test(m"an unexpected wire type reports the offset of the tag"):
        // field 1, wire type 3 (group-start) is not a valid proto3 wire type.
        capture[Protobuf.Error](decode(0x0b))
      . assert(_ == Protobuf.Error(Protobuf.Error.Reason.UnexpectedWireType(3, 0)))

      test(m"a varint longer than ten bytes is malformed"):
        capture[Protobuf.Error]:
          proscenium.Chain[Data](Array.fill(11)(0x80.toByte)).read[Sample in Protobuf]
      . assert(_ == Protobuf.Error(Protobuf.Error.Reason.MalformedVarint(0)))

      test(m"a varint whose value overflows 64 bits is rejected"):
        // nine continuation bytes then a tenth byte contributing more than bit 63.
        capture[Protobuf.Error]:
          decode(0x80.toByte, 0x80.toByte, 0x80.toByte, 0x80.toByte, 0x80.toByte, 0x80.toByte,
              0x80.toByte, 0x80.toByte, 0x80.toByte, 0x02)
      . assert(_ == Protobuf.Error(Protobuf.Error.Reason.Overflow(0)))

    // The direct parser reads chunks as they arrive, so a value split anywhere must read
    // as one that arrived whole, and every error offset is absolute. (The `Protobuf` ADT
    // path reads a whole message, so it is exercised on chunked input only as a control.)
    suite(m"Chunked input"):
      def encoded[value: Encodable in Protobuf](value: value): Data = value.in[Protobuf].encode

      given (Person is Protobuf.Parsable) = Inlinable.parsable[Person]
      given (Point is Protobuf.Parsable) = Inlinable.parsable[Point]
      given (Wrapper is Protobuf.Parsable) = Inlinable.parsable[Wrapper]
      given (Tags is Protobuf.Parsable) = Inlinable.parsable[Tags]
      given (Numbers is Protobuf.Parsable) = Inlinable.parsable[Numbers]
      given (Typed is Protobuf.Parsable) = Inlinable.parsable[Typed]
      given (Counts is Protobuf.Parsable) = Inlinable.parsable[Counts]
      given (Shape is Protobuf.Parsable) = Inlinable.parsable[Shape]
      given (Tree is Protobuf.Parsable) = Inlinable.parsable[Tree]
      given (Holder is Protobuf.Parsable) = Inlinable.parsable[Holder]

      test(m"a message split one byte per chunk reads through the ADT path"):
        chunked(encoded(Wrapper(Point(3, 4), t"origin")), 1).read[Protobuf].as[Wrapper]
      . assert(_ == Wrapper(Point(3, 4), t"origin"))

      test(m"a message split one byte per chunk reads directly"):
        chunked(encoded(Person(t"Hal", 16)), 1).read[Person in Protobuf]
      . assert(_ == Person(t"Hal", 16))

      test(m"a multi-byte varint split mid-value reads whole"):
        chunked(encoded(Point(Int.MaxValue, 300)), 2).read[Point in Protobuf]
      . assert(_ == Point(Int.MaxValue, 300))

      test(m"fixed-width values split mid-value read whole"):
        val typed = Typed(7.bits.u32, 8L.bits.u64, (-3).bits.s32, (-4L).bits.s64, 5.bits, 6L.bits)
        chunked(encoded(typed), 3).read[Typed in Protobuf]
      . assert(_ == Typed(7.bits.u32, 8L.bits.u64, (-3).bits.s32, (-4L).bits.s64, 5.bits, 6L.bits))

      test(m"a long string split across chunks reads whole"):
        val name = "x".repeat(300).nn.tt
        chunked(encoded(Person(name, 1)), 7).read[Person in Protobuf]
      . assert(_ == Person("x".repeat(300).nn.tt, 1))

      test(m"a nested message whose length prefix straddles a boundary reads whole"):
        // Field 1 (Len, length 4: Point(3, 4)) then field 2 "origin": the 2-byte chunking
        // puts the length byte at the end of the first chunk.
        chunked(encoded(Wrapper(Point(3, 4), t"origin")), 2).read[Wrapper in Protobuf]
      . assert(_ == Wrapper(Point(3, 4), t"origin"))

      test(m"repeated strings split across chunks gather in order"):
        chunked(encoded(Tags(List(t"alpha", t"beta", t"gamma"))), 4).read[Tags in Protobuf]
      . assert(_ == Tags(List(t"alpha", t"beta", t"gamma")))

      test(m"a packed repeated field split across chunks reads its run"):
        chunked(encoded(Numbers(List(3, 270, 86942, 1))), 2).read[Numbers in Protobuf]
      . assert(_ == Numbers(List(3, 270, 86942, 1)))

      test(m"a map field split across chunks bridges through the seam"):
        chunked(encoded(Counts(Map(t"a" -> 1, t"bb" -> 2))), 3).read[Counts in Protobuf]
      . assert(_ == Counts(Map(t"a" -> 1, t"bb" -> 2)))

      test(m"a oneof whose variant is not the first field dispatches, split across chunks"):
        // An unknown field 9 (varint 1), then Rectangle (field 2) width=3 height=4, then a
        // later occurrence of field 2 that wins (width=5 height=6).
        val bytes =
          Array[Byte](0x48, 0x01, 0x12, 0x04, 0x08, 0x03, 0x10, 0x04, 0x12, 0x04, 0x08, 0x05,
              0x10, 0x06)
        (bytes.read[Shape in Protobuf], chunked(bytes, 3).read[Shape in Protobuf])
      . assert(_ == (Shape.Rectangle(5, 6), Shape.Rectangle(5, 6)))

      test(m"the lowest-numbered oneof variant wins over a later higher one, split"):
        // Rectangle (field 2) first, then Circle (field 1): Circle wins.
        val bytes = Array[Byte](0x12, 0x04, 0x08, 0x03, 0x10, 0x04, 0x0a, 0x02, 0x08, 0x07)
        chunked(bytes, 2).read[Shape in Protobuf]
      . assert(_ == Shape.Circle(7))

      test(m"an absent nested runtime-seam field parses from an empty window"):
        Array[Byte](0x0a, 0x01, 0x78).read[Holder in Protobuf]
      . assert(_ == Holder(t"x", Tree(t"", Nil)))

      test(m"truncation inside a later chunk reports the absolute offset directly"):
        capture[Protobuf.Error]:
          chunked(Array[Byte](0x0a, 0x05, 0x41), 2).read[Person in Protobuf]
      . assert(_ == Protobuf.Error(Protobuf.Error.Reason.Truncated(2)))

      test(m"a truncated varint in a later chunk reports its absolute offset directly"):
        capture[Protobuf.Error]:
          chunked(Array[Byte](0x10, 0x80.toByte), 1).read[Point in Protobuf]
      . assert(_ == Protobuf.Error(Protobuf.Error.Reason.Truncated(2)))

      test(m"a complete field on a live stream reads without waiting for more"):
        // The field is published as soon as it is parsed, and the producer only finishes
        // the stream after it has been seen: the read must complete without the parser
        // asking the source for a byte it has not yet sent.
        val slot = new java.util.concurrent.atomic.AtomicReference[String | Null](null)

        supervise:
          Conduit[Data]() match
           case (intake, stream) =>
            val task = stream.transfer: (stream, _, _) ?=>
              val parser = ProtobufParser(stream.unsafeRelease()(using Unsafe))
              val tactic = summon[Tactic[Protobuf.Error]]
              val tag = parser.directTag()(using tactic)
              val saved = parser.directEnterField(tag & 7)(using tactic)
              val text = parser.directStringWindow()(using tactic)
              parser.directLeaveField(saved)(using tactic)
              slot.set(s"${tag >>> 3}:$text")

            intake.put(Array[Byte](0x0a, 0x03, 0x41, 0x42, 0x43))
            intake.flush()
            val deadline = java.lang.System.nanoTime + 2000000000L
            while slot.get == null && java.lang.System.nanoTime < deadline do Thread.sleep(10)
            val result = slot.get
            intake.finish()
            unsafely(task.await())
            result
      . check(_ == "1:ABC")

    suite(m"HTTP content-type integration"):
      test(m"serialises with the application/protobuf media type"):
        Person(t"Percy", 30).in[Protobuf].generic(0)
      . assert(_ == t"application/protobuf")

      test(m"request/response body round-trips"):
        val message = Person(t"Percy", 30).in[Protobuf]
        message.generic(1).read[Person in Protobuf]
      . assert(_ == Person(t"Percy", 30))

    suite(m"Optics"):
      import conversions.encodableToProtobuf
      // Protobuf is number-keyed: the `Ordinal` selects a field by number (Prim =
      // field 1). Wrapper encodes `point` at field 1 and `label` at field 2.
      def wrapper: Protobuf = Wrapper(Point(3, 4), t"origin").in[Protobuf]

      test(m"field optic replaces a sub-message field by number"):
        wrapper.lens(_(Prim) = Point(7, 8).in[Protobuf]).as[Wrapper]
      . assert(_ == Wrapper(Point(7, 8), t"origin"))

      test(m"field optic leaves other fields unchanged"):
        wrapper.lens(_(Prim) = Point(7, 8)).as[Wrapper].label
      . assert(_ == t"origin")

      test(m"an absent field number is a no-op"):
        wrapper.lens(_(Sen) = Point(7, 8)).as[Wrapper]
      . assert(_ == Wrapper(Point(3, 4), t"origin"))

    suite(m"Direct parsing (Inlinable)"):
      given (Point is Protobuf.Parsable) = Inlinable.parsable[Point]
      given (Person is Protobuf.Parsable) = Inlinable.parsable[Person]
      given (Wrapper is Protobuf.Parsable) = Inlinable.parsable[Wrapper]
      given (Sparse is Protobuf.Parsable) = Inlinable.parsable[Sparse]
      given (Tags is Protobuf.Parsable) = Inlinable.parsable[Tags]
      given (Numbers is Protobuf.Parsable) = Inlinable.parsable[Numbers]
      given (MaybeName is Protobuf.Parsable) = Inlinable.parsable[MaybeName]
      given (Shape is Protobuf.Parsable) = Inlinable.parsable[Shape]
      given (Typed is Protobuf.Parsable) = Inlinable.parsable[Typed]
      given (Counts is Protobuf.Parsable) = Inlinable.parsable[Counts]
      given (Tree is Protobuf.Parsable) = Inlinable.parsable[Tree]
      given (Defaulted is Protobuf.Parsable) = Inlinable.parsable[Defaulted]
      given (Names is Protobuf.Parsable) = Inlinable.parsable[Names]
      given (Longs is Protobuf.Parsable) = Inlinable.parsable[Longs]

      def encoded[value: Encodable in Protobuf](value: value): Data = value.in[Protobuf].encode

      test(m"a flat message reads directly from bytes"):
        encoded(Person(t"Percy", 30)).read[Person in Protobuf]
      . assert(_ == Person(t"Percy", 30))

      test(m"a nested message inlines through its own generated parser"):
        encoded(Wrapper(Point(3, 4), t"origin")).read[Wrapper in Protobuf]
      . assert(_ == Wrapper(Point(3, 4), t"origin"))

      test(m"sparse @field numbers dispatch correctly"):
        encoded(Sparse(9, t"x")).read[Sparse in Protobuf]
      . assert(_ == Sparse(9, t"x"))

      test(m"repeated strings gather in stream order"):
        encoded(Tags(List(t"a", t"b", t"c"))).read[Tags in Protobuf]
      . assert(_ == Tags(List(t"a", t"b", t"c")))

      test(m"a packed repeated field reads its run in place"):
        val packed = Array[Byte](0x0a, 0x06, 0x03, 0x8e.toByte, 0x02, 0x9e.toByte, 0xa7.toByte, 0x05)
        packed.read[Numbers in Protobuf]
      . assert(_ == Numbers(List(3, 270, 86942)))

      test(m"unpacked occurrences of a packable element still gather"):
        // Two unpacked varint occurrences of field 1: 3 and 270.
        val unpacked = Array[Byte](0x08, 0x03, 0x08, 0x8e.toByte, 0x02)
        unpacked.read[Numbers in Protobuf]
      . assert(_ == Numbers(List(3, 270)))

      test(m"the last occurrence of a scalar field wins"):
        // x=1, x=9, y=2.
        val bytes = Array[Byte](0x08, 0x01, 0x08, 0x09, 0x10, 0x02)
        bytes.read[Point in Protobuf]
      . assert(_ == Point(9, 2))

      test(m"an unknown field number is skipped whole"):
        // Field 5 (varint 1), then x=3, y=4.
        val bytes = Array[Byte](0x28, 0x01, 0x08, 0x03, 0x10, 0x04)
        bytes.read[Point in Protobuf]
      . assert(_ == Point(3, 4))

      test(m"a missing scalar field takes its proto3 zero"):
        // Only x=3.
        Array[Byte](0x08, 0x03).read[Point in Protobuf]
      . assert(_ == Point(3, 0))

      test(m"a missing field with a declared default takes it"):
        Array[Byte](0x08, 0x03).read[Defaulted in Protobuf]
      . assert(_ == Defaulted(3, 7))

      test(m"an empty message reads as all-absent"):
        Array[Byte]().read[Point in Protobuf]
      . assert(_ == Point(0, 0))

      test(m"a set optional bridges through its Decodable"):
        encoded(MaybeName(t"set")).read[MaybeName in Protobuf]
      . assert(_ == MaybeName(t"set"))

      test(m"an unset optional reads back to Unset"):
        encoded(MaybeName(Unset)).read[MaybeName in Protobuf]
      . assert(_ == MaybeName(Unset))

      test(m"the Circle variant of a oneof round-trips"):
        encoded(Shape.Circle(5): Shape).read[Shape in Protobuf]
      . assert(_ == Shape.Circle(5))

      test(m"the Rectangle variant of a oneof round-trips"):
        encoded(Shape.Rectangle(3, 4): Shape).read[Shape in Protobuf]
      . assert(_ == Shape.Rectangle(3, 4))

      test(m"typed integers bridge through their Decodables"):
        val typed = Typed(7.bits.u32, 8L.bits.u64, (-3).bits.s32, (-4L).bits.s64, 5.bits, 6L.bits)
        encoded(typed).read[Typed in Protobuf]
      . assert(_ == Typed(7.bits.u32, 8L.bits.u64, (-3).bits.s32, (-4L).bits.s64, 5.bits, 6L.bits))

      test(m"a map field bridges through the entry-message Decodable"):
        encoded(Counts(Map(t"a" -> 1, t"b" -> 2))).read[Counts in Protobuf]
      . assert(_ == Counts(Map(t"a" -> 1, t"b" -> 2)))

      test(m"a recursive type degrades its recursive field to the seam"):
        val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))
        encoded(tree).read[Tree in Protobuf]
      . assert(_ == Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil))))))

      test(m"a repeated nested message gathers directly, never through a Decodable"):
        // Either seam — the element's or the whole field's `Decodable` — would materialize
        // a `Protobuf`; a lexically-scoped given beats the derived ones, so invoking it is
        // the failure.
        given itemSeam: (Item is Decodable in Protobuf) =
          _ => panic(m"the generated parser decoded a repeated element through its Decodable")

        given itemsSeam: (List[Item] is Decodable in Protobuf) =
          _ => panic(m"the generated parser decoded a repeated field through its Decodable")

        given (Batch is Protobuf.Parsable) = Inlinable.parsable[Batch]
        encoded(Batch(List(Item(1, t"a"), Item(2, t"b")))).read[Batch in Protobuf]
      . assert(_ == Batch(List(Item(1, t"a"), Item(2, t"b"))))

      test(m"a prelude Set of strings gathers element by element"):
        encoded(Names(Set(t"x", t"y", t"z"))).read[Names in Protobuf]
      . assert(_ == Names(Set(t"x", t"y", t"z")))

      test(m"a packed Sequence of longs reads its run in place"):
        // Field 1, Len 4: varints 1, 300, 3.
        Array[Byte](0x0a, 0x04, 0x01, 0xac.toByte, 0x02, 0x03).read[Longs in Protobuf]
      . assert(_ == Longs(Sequence(1L, 300L, 3L)))

      // One value per encoded width, one to ten bytes, packed and round-tripped.
      val widths = List(1L, 1L << 7, 1L << 14, 1L << 21, 1L << 28, 1L << 35, 1L << 42,
        1L << 49, 1L << 56, -1L)

      given (LongArray is Protobuf.Parsable) = Inlinable.parsable[LongArray]
      given (LongArray is Protobuf.Printable) = Inlinable.printable[LongArray]
      given (DoubleArray is Protobuf.Parsable) = Inlinable.parsable[DoubleArray]
      given (DoubleArray is Protobuf.Printable) = Inlinable.printable[DoubleArray]

      test(m"a frozen array of longs prints as the packed List form"):
        Protobuf.Printable.print(LongArray(Array[Long](1L, 300L, -1L))).to[List]
      . assert(_ == Longs(Sequence(1L, 300L, -1L)).in[Protobuf].encode.to[List])

      test(m"a frozen array of longs parses from the packed form"):
        Longs(Sequence(1L, 300L, 3L)).in[Protobuf].encode.read[LongArray in Protobuf].values.to[List]
      . assert(_ == List(1L, 300L, 3L))

      test(m"a frozen array of longs parses from the unpacked form"):
        Array[Byte](0x08, 0x01, 0x08, 0xac.toByte, 0x02).read[LongArray in Protobuf].values.to[List]
      . assert(_ == List(1L, 300L))

      test(m"a frozen array of doubles round-trips directly"):
        Protobuf.Printable.print(DoubleArray(Array[Double](0.5, -2.0)))
        . read[DoubleArray in Protobuf].values.to[List]
      . assert(_ == List(0.5, -2.0))

      test(m"an empty frozen array prints nothing and parses back empty"):
        val bytes = Protobuf.Printable.print(LongArray(Array[Long]()))
        (bytes.length, bytes.read[LongArray in Protobuf].values.length)
      . assert(_ == (0, 0))

      given (ItemArray is Protobuf.Parsable) = Inlinable.parsable[ItemArray]
      given (ItemArray is Protobuf.Printable) = Inlinable.printable[ItemArray]
      given (NameArray is Protobuf.Parsable) = Inlinable.parsable[NameArray]
      given (NameArray is Protobuf.Printable) = Inlinable.printable[NameArray]

      test(m"a frozen array of messages prints as the List form"):
        Protobuf.Printable.print(ItemArray(Array[Item](Item(1, t"a"), Item(2, t"b")))).to[List]
      . assert(_ == Batch(List(Item(1, t"a"), Item(2, t"b"))).in[Protobuf].encode.to[List])

      test(m"a frozen array of messages parses from the List form"):
        Batch(List(Item(1, t"a"), Item(2, t"b"))).in[Protobuf].encode
        . read[ItemArray in Protobuf].items.to[List]
      . assert(_ == List(Item(1, t"a"), Item(2, t"b")))

      test(m"a frozen array of strings round-trips directly"):
        Protobuf.Printable.print(NameArray(Array[Text](t"x", t"yy")))
        . read[NameArray in Protobuf].names.to[List]
      . assert(_ == List(t"x", t"yy"))

      test(m"a frozen array of messages gathers and prints without a seam"):
        given itemSeam: (Item is Decodable in Protobuf) =
          _ => panic(m"the generated parser decoded an array element through its Decodable")

        given itemEncodeSeam: (Item is Encodable in Protobuf) =
          _ => panic(m"the generated printer encoded an array element through its Encodable")

        val bytes = Protobuf.Printable.print(ItemArray(Array[Item](Item(1, t"a"))))
        (bytes.to[List].map(_ & 0xff), bytes.read[ItemArray in Protobuf].items.to[List])
      . assert(_ == (List(0x0a, 0x05, 0x08, 0x01, 0x12, 0x01, 0x61), List(Item(1, t"a"))))

      test(m"a map of scalars gathers and prints directly, never through a seam"):
        given mapSeam: (Map[Text, Int] is Decodable in Protobuf) =
          _ => panic(m"the generated parser decoded a map through its Decodable")

        given mapEncodeSeam: (Map[Text, Int] is Encodable in Protobuf) =
          _ => panic(m"the generated printer encoded a map through its Encodable")

        given (Counts is Protobuf.Parsable) = Inlinable.parsable[Counts]
        given (Counts is Protobuf.Printable) = Inlinable.printable[Counts]
        val bytes = Protobuf.Printable.print(Counts(Map(t"a" -> 1, t"bb" -> 300)))
        (bytes.to[List].map(_ & 0xff), bytes.read[Counts in Protobuf])
      . assert(_ == (List(0x0a, 0x05, 0x0a, 0x01, 0x61, 0x10, 0x01, 0x0a, 0x07, 0x0a, 0x02, 0x62,
          0x62, 0x10, 0xac, 0x02), Counts(Map(t"a" -> 1, t"bb" -> 300))))

      val inventory = Inventory(Map(t"x" -> Item(1, t"one"), t"y" -> Item(2, t"two")))

      test(m"a map of messages prints as the derivation and parses back directly"):
        given (Inventory is Protobuf.Parsable) = Inlinable.parsable[Inventory]
        given (Inventory is Protobuf.Printable) = Inlinable.printable[Inventory]
        val bytes = Protobuf.Printable.print(inventory)
        (bytes.to[List], bytes.read[Inventory in Protobuf])
      . assert(_ == (inventory.in[Protobuf].encode.to[List], inventory))

      test(m"a map entry missing its value decodes as the value's zero directly"):
        given (Counts is Protobuf.Parsable) = Inlinable.parsable[Counts]
        // Field 1, Len 3: an entry with only key "a".
        Array[Byte](0x0a, 0x03, 0x0a, 0x01, 0x61).read[Counts in Protobuf]
      . assert(_ == Counts(Map(t"a" -> 0)))

      test(m"a frozen array gathers and prints directly, never through a seam"):
        given arraySeam: ((Array[Long]^{}) is Decodable in Protobuf) =
          _ => panic(m"the generated parser decoded an array field through its Decodable")

        given arrayEncodeSeam: ((Array[Long]^{}) is Encodable in Protobuf) =
          _ => panic(m"the generated printer encoded an array field through its Encodable")

        val bytes = Protobuf.Printable.print(LongArray(Array[Long](1L, 300L, -1L)))
        (bytes.to[List], bytes.read[LongArray in Protobuf].values.to[List])
      . assert(_ == (List[Byte](0x0a, 13, 1, 0xac.toByte, 2, 0xff.toByte, 0xff.toByte, 0xff.toByte,
          0xff.toByte, 0xff.toByte, 0xff.toByte, 0xff.toByte, 0xff.toByte, 0xff.toByte, 1), List(1L, 300L, -1L)))

      test(m"varints of every width read directly"):
        given (Longs is Protobuf.Printable) = Inlinable.printable[Longs]
        Protobuf.Printable.print(Longs(widths.to[Sequence])).read[Longs in Protobuf]
      . assert(_ == Longs(widths.to[Sequence]))

      test(m"unpacked occurrences gather into a Sequence"):
        Array[Byte](0x08, 0x01, 0x08, 0xac.toByte, 0x02).read[Longs in Protobuf]
      . assert(_ == Longs(Sequence(1L, 300L)))

    suite(m"Direct printing (Inlinable)"):
      given (Sample is Protobuf.Printable) = Inlinable.printable[Sample]
      given (Point is Protobuf.Printable) = Inlinable.printable[Point]
      given (Person is Protobuf.Printable) = Inlinable.printable[Person]
      given (Wrapper is Protobuf.Printable) = Inlinable.printable[Wrapper]
      given (Tags is Protobuf.Printable) = Inlinable.printable[Tags]
      given (Numbers is Protobuf.Printable) = Inlinable.printable[Numbers]
      given (MaybeName is Protobuf.Printable) = Inlinable.printable[MaybeName]
      given (Sparse is Protobuf.Printable) = Inlinable.printable[Sparse]
      given (Typed is Protobuf.Printable) = Inlinable.printable[Typed]
      given (Labels is Protobuf.Printable) = Inlinable.printable[Labels]
      given (Counts is Protobuf.Printable) = Inlinable.printable[Counts]
      given (Tree is Protobuf.Printable) = Inlinable.printable[Tree]
      given (Defaulted is Protobuf.Printable) = Inlinable.printable[Defaulted]
      given (Names is Protobuf.Printable) = Inlinable.printable[Names]
      given (Longs is Protobuf.Printable) = Inlinable.printable[Longs]
      given (Batch is Protobuf.Printable) = Inlinable.printable[Batch]
      given (HighField is Protobuf.Printable) = Inlinable.printable[HighField]
      given (Envelope is Protobuf.Printable) = Inlinable.printable[Envelope]
      given (TagsEnvelope is Protobuf.Printable) = Inlinable.printable[TagsEnvelope]
      given (Scalars is Protobuf.Printable) = Inlinable.printable[Scalars]
      given (Doubles is Protobuf.Printable) = Inlinable.printable[Doubles]
      given (Shaped is Protobuf.Printable) = Inlinable.printable[Shaped]
      given (MaybePoint is Protobuf.Printable) = Inlinable.printable[MaybePoint]

      // The derivation's bytes, which the printer must reproduce exactly. The evidence is
      // resolved under `codecs.derived` wherever this is used, so that a `Printable` in scope
      // cannot stand in for the derivation it is checked against.
      def reference[value: Encodable in Protobuf](value: value): List[Int] =
        value.in[Protobuf].encode.to[List].map(_ & 0xff)

      def printed[value: Protobuf.Printable](value: value): List[Int] =
        Protobuf.Printable.print(value).to[List].map(_ & 0xff)

      inline def same[value: {Encodable in Protobuf, Protobuf.Printable}](name: Message, value: value)
      :   Unit =

        test(name)(printed(value)).assert(_ == reference(value))

      test(m"`in[Protobuf]` is direct when a Printable is in scope"):
        // A derived `Encodable` on the way would be the resolved one here; a Printable in
        // scope makes `encodablePrinted` win, and its message is the printed array itself.
        val expected =
          import codecs.derived
          reference(Wrapper(Point(5, 6), t"w"))

        (Wrapper(Point(5, 6), t"w").in[Protobuf].encode.to[List].map(_ & 0xff), expected)
      . assert((direct, expected) => direct == expected)

      test(m"a repeated nested message is written directly, never through an Encodable"):
        given itemSeam: (Item is Encodable in Protobuf) =
          _ => panic(m"the generated printer encoded a repeated element through its Encodable")

        given itemsSeam: (List[Item] is Encodable in Protobuf) =
          _ => panic(m"the generated printer encoded a repeated field through its Encodable")

        printed(Batch(List(Item(1, t"a"), Item(2, t"b"))))
      . assert(_ == List(0x0a, 0x05, 0x08, 0x01, 0x12, 0x01, 0x61, 0x0a, 0x05, 0x08, 0x02, 0x12, 0x01, 0x62))

      test(m"text beyond ASCII parses back directly"):
        given (Person is Protobuf.Parsable) = Inlinable.parsable[Person]
        Protobuf.Printable.print(Person(t"héllo 😀 — ✓", 1)).read[Person in Protobuf]
      . assert(_ == Person(t"héllo 😀 — ✓", 1))

      test(m"a high byte at the end of otherwise ASCII text parses back directly"):
        given (Person is Protobuf.Parsable) = Inlinable.parsable[Person]
        Protobuf.Printable.print(Person(t"plain ascii then é", 1)).read[Person in Protobuf]
      . assert(_ == Person(t"plain ascii then é", 1))

      test(m"empty and one-byte text parse back directly"):
        given (Wrapper is Protobuf.Parsable) = Inlinable.parsable[Wrapper]
        val bytes = Protobuf.Printable.print(Wrapper(Point(0, 0), t""))
        (bytes.read[Wrapper in Protobuf].label, Protobuf.Printable.print(Wrapper(Point(0, 0), t"x")).read[Wrapper in Protobuf].label)
      . assert(_ == (t"", t"x"))

      test(m"text beyond ASCII decodes through the derived path"):
        Person(t"héllo 😀", 1).in[Protobuf].encode.read[Person in Protobuf]
      . assert(_ == Person(t"héllo 😀", 1))

      test(m"printed bytes parse back directly"):
        given (Wrapper is Protobuf.Parsable) = Inlinable.parsable[Wrapper]
        Protobuf.Printable.print(Wrapper(Point(5, 6), t"w")).read[Wrapper in Protobuf]
      . assert(_ == Wrapper(Point(5, 6), t"w"))

      // Spelled out, not taken from the derivation: the derived codecs over a `Data` field do
      // not yet capture-check (#2249).
      test(m"every scalar kind"):
        printed(Scalars(-7, 1L << 40, true, 2.5, -1.5f, t"text", Array[Byte](1, 2, 3)))
      . assert(_ == List(0x08, 0xf9, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x01, 0x10,
          0x80, 0x80, 0x80, 0x80, 0x80, 0x20, 0x18, 0x01, 0x21, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
          0x04, 0x40, 0x2d, 0x00, 0x00, 0xc0, 0xbf, 0x32, 0x04, 0x74, 0x65, 0x78, 0x74, 0x3a, 0x03,
          0x01, 0x02, 0x03))

      // Every `same` below takes its reference bytes from the derivation.
      import codecs.derived

      same(m"a single int field", Sample(7))
      same(m"a negative int takes ten bytes", Sample(-1))
      same(m"a message of two ints", Point(3, 4))
      same(m"a string and an int", Person(t"Nym", 42))
      same(m"a nested message then a string", Wrapper(Point(1, 2), t"origin"))
      same(m"repeated strings, one field each", Tags(List(t"a", t"bb", t"ccc")))
      same(m"an empty repeated field writes nothing", Tags(Nil))
      same(m"repeated ints pack into one field", Numbers(List(1, 300, -1)))
      same(m"an empty packed field writes nothing", Numbers(Nil))
      same(m"a present optional string", MaybeName(t"x"))
      same(m"an absent optional string writes nothing", MaybeName(Unset))
      same(m"sparse field numbers", Sparse(9, t"x"))
      same(m"empty text is still written", Sparse(1, t""))
      same(m"typed integers go through the seam", Typed(1.bits.u32, 2L.bits.u64, (-3).bits.s32, (-4L).bits.s64, 5.bits, 6L.bits))
      same(m"a string map goes through the seam", Labels(Map(t"a" -> t"1", t"b" -> t"2")))
      same(m"an int map goes through the seam", Counts(Map(t"a" -> 1)))
      same(m"a recursive message", Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil))))))
      same(m"a field with a declared default is still written", Defaulted(1))
      same(m"a prelude Set of strings", Names(Set(t"x", t"y")))
      same(m"a packed Sequence of longs", Longs(Sequence(1L, 300L, 3L)))
      same(m"repeated nested messages", Batch(List(Item(1, t"a"), Item(2, t"b"))))
      same(m"field number 16 takes a two-byte tag", HighField(1))
      same(m"a nested payload over 127 bytes", Envelope(Person("x".repeat(200).nn.tt, 1)))
      same(m"a repeated field inside a nested message", TagsEnvelope(Tags(List(t"a", t"b"))))


      same(m"text beyond ASCII is UTF-8", Person(t"héllo 😀 — ✓", 1))
      same(m"a lone surrogate encodes as the JDK substitutes", Person(("a\ud83dz").tt, 1))
      same(m"packed doubles", Doubles(List(0.0, 1.5, -2.25)))
      same(m"a oneof in a field position: first variant", Shaped(t"c", Shape.Circle(3)))
      same(m"a oneof in a field position: last variant", Shaped(t"r", Shape.Rectangle(2, 3)))
      same(m"a present optional message", MaybePoint(Point(1, 2)))
      same(m"an absent optional message writes nothing", MaybePoint(Unset))

    suite(m"Codec modes"):
      def bytes[value: Encodable in Protobuf](value: value): List[Int] =
        value.in[Protobuf].encode.to[List].map(_ & 0xff)

      val wrapper = Wrapper(Point(1, 2), t"origin")
      val tree = Tree(t"root", List(Tree(t"a", Nil), Tree(t"b", List(Tree(t"c", Nil)))))
      val ping = Ping(1, List(Pong(2, List(Ping(3, Nil))), Pong(4, Nil)))
      val shaped = Shaped(t"r", Shape.Rectangle(2, 3))
      val batch = Batch(List(Item(1, t"a"), Item(2, t"b")))

      // The derivation's encodings, each the reference for the generated printer's.
      val (wrapperData, treeData, pingData, shapedData, batchData) =

        ( wrapper.in[Protobuf].encode,
          tree.in[Protobuf].encode,
          ping.in[Protobuf].encode,
          shaped.in[Protobuf].encode,
          batch.in[Protobuf].encode )

      def list(data: Data): List[Int] = data.to[List].map(_ & 0xff)

      val reference =
        (list(wrapperData), list(treeData), list(pingData), list(shapedData), list(batchData))

      test(m"`codecs.direct` prints each message as the derivation does"):
        import codecs.direct
        (bytes(wrapper), bytes(tree), bytes(ping), bytes(shaped), bytes(batch))
      . assert(_ == reference)

      test(m"`codecs.direct` reads each message back"):
        import codecs.direct

        ( wrapperData.read[Wrapper in Protobuf],
          treeData.read[Tree in Protobuf],
          pingData.read[Ping in Protobuf],
          shapedData.read[Shaped in Protobuf],
          batchData.read[Batch in Protobuf] )
      . assert(_ == (wrapper, tree, ping, shaped, batch))

      test(m"`codecs.direct` reads a message with no instance of its own directly"):
        import codecs.direct

        given itemSeam: (Item is Decodable in Protobuf) =
          _ => panic(m"a generated parser decoded a repeated element through its Decodable")

        given batchSeam: (Batch is Decodable in Protobuf) =
          _ => panic(m"the read decoded the message through its Decodable")

        batchData.read[Batch in Protobuf]
      . assert(_ == batch)

      test(m"`codecs.direct` prints a message with no instance of its own directly"):
        import codecs.direct

        given itemSeam: (Item is Encodable in Protobuf) =
          _ => panic(m"a generated printer encoded a repeated element through its Encodable")

        bytes(batch)
      . assert(_ == List(0x0a, 0x05, 0x08, 0x01, 0x12, 0x01, 0x61, 0x0a, 0x05, 0x08, 0x02, 0x12, 0x01, 0x62))

      test(m"`codecs.direct` leaves a generic message on the derived path"):
        Boxed(7).in[Protobuf].encode.read[Boxed[Int] in Protobuf]
      . assert(_ == Boxed(7))

      test(m"`codecs.derived` decodes even where a direct parser is in scope"):
        import codecs.derived
        given (Wrapper is Protobuf.Parsable) = Inlinable.parsable[Wrapper]

        // A sentinel decoder: only the derived path can return it.
        given (Wrapper is Decodable in Protobuf) = _ => Wrapper(Point(0, 0), t"derived")

        wrapperData.read[Wrapper in Protobuf]
      . assert(_ == Wrapper(Point(0, 0), t"derived"))

      test(m"`codecs.derived` encodes even where a direct printer is in scope"):
        import codecs.derived

        given (Batch is Protobuf.Printable) =
          Protobuf.Printable
            ( (_, _) => panic(m"the write measured through the Printable"),
              (_, _, _) => panic(m"the write printed through the Printable") )

        bytes(batch)
      . assert(_ == reference(4))

      test(m"`codecs.strict` prints and reads a message directly"):
        import codecs.strict

        given itemSeam: (Item is Decodable in Protobuf) =
          _ => panic(m"a generated parser decoded a repeated element through its Decodable")

        batch.in[Data over Protobuf].read[Batch in Protobuf]
      . assert(_ == batch)

      test(m"`codecs.strict` rejects a message with no direct codec"):
        val errors = demilitarize:
          import codecs.strict
          Boxed(7).in[Data over Protobuf]

        errors.map(_.message.contains("has no direct codec"))
      . assert(_ == List(true))

      // A printer's bytes may be its own buffer, returned as frozen, so asking for them gives
      // the printer up (#2903).
      test(m"A printer cannot be written to once its data has been taken"):
        demilitarize:
          val printer = ProtobufPrinter.blocks(16, block => ())
          val data: Data = printer.data()
          printer.byte(2)
        . map(_.message)
      . assert(!_.nil)

      test(m"A printer's data is taken once it has been written"):
        demilitarize:
          val printer = ProtobufPrinter.exact(1)
          printer.byte(2)
          val data: Data = printer.data()
        . map(_.message)
      . assert(_ == Nil)

      test(m"`derives Protobuf.Direct` reads directly without an import"):
        given (Declared is Decodable in Protobuf) =
          _ => panic(m"the read decoded the message through its Decodable")

        Protobuf.Printable.print(Declared(5, t"five")).read[Declared in Protobuf]
      . assert(_ == Declared(5, t"five"))

      test(m"`derives Protobuf.Direct` takes precedence over `codecs.direct`"):
        Universal.eq(summon[Declared is Protobuf.Parsable], summon[Protobuf.Direct[Declared]].parsable)
      . assert(_ == true)

      test(m"`codecs.derived` decodes a type that derives `Protobuf.Direct`"):
        import codecs.derived
        given (Declared is Decodable in Protobuf) = _ => Declared(0, t"derived")
        Protobuf.Printable.print(Declared(5, t"five")).read[Declared in Protobuf]
      . assert(_ == Declared(0, t"derived"))

      test(m"`in[Data over Protobuf]` writes what `read[T in Protobuf]` reads"):
        wrapper.in[Data over Protobuf].read[Wrapper in Protobuf]
      . assert(_ == wrapper)

      test(m"`in[Data over Protobuf]` is direct under `codecs.direct`"):
        import codecs.direct

        given itemSeam: (Item is Encodable in Protobuf) =
          _ => panic(m"a generated printer encoded a repeated element through its Encodable")

        list(batch.in[Data over Protobuf])
      . assert(_ == reference(4))

    suite(m"Printing in blocks"):
      // Sixteen-byte blocks (the smallest a printer takes), so the message spans several, and its
      // long string overruns a whole block.
      given Buffering:
        def capacity(substrate: Substrate): Int = 16
        def depth: Int = 2

      given (Batch is Protobuf.Printable) = Inlinable.printable[Batch]
      given (Person is Protobuf.Printable) = Inlinable.printable[Person]

      val batch = Batch(List(Item(1, t"a"), Item(2, t"b"), Item(300, t"cee"), Item(4, t"dddd")))
      val person = Person("x".repeat(40).nn.tt, 1)

      def pushed[value: Protobuf.Printable](value: value)
      :   (Int, List[Int]) =

        val blocks = scala.collection.mutable.ListBuffer[Data]()
        Protobuf.Printable.emit(value, blocks += _)
        (blocks.length, List.from(blocks).flatMap(_.to[List].map(_ & 0xff)))

      test(m"pushed blocks are the printed bytes"):
        pushed(batch)(1)
      . assert(_ == Protobuf.Printable.print(batch).to[List].map(_ & 0xff))

      test(m"a message spans several blocks"):
        pushed(batch)(0)
      . assert(_ > 1)

      test(m"a string longer than a block is delivered whole"):
        pushed(person)(1)
      . assert(_ == Protobuf.Printable.print(person).to[List].map(_ & 0xff))

      test(m"pulled blocks are the printed bytes"):
        supervise(Protobuf.Printable.emit(batch).to[List]).flatMap(_.to[List].map(_ & 0xff))
      . check(_ == Protobuf.Printable.print(batch).to[List].map(_ & 0xff))
