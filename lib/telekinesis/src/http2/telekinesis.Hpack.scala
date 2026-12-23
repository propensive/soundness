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
package telekinesis

import java.nio.charset.StandardCharsets

import anticipation.*
import contingency.*
import distillate.*
import gossamer.*
import rudiments.*
import urticose.*
import vacuous.*

import Http2.Error.Reason

// HPACK header-block compression and decompression (RFC 7541). A `Hpack` instance owns the
// dynamic table of one connection's inbound header blocks. Encoding keeps no table: every field
// is written from the static table or as a literal which is not indexed, so a block depends on
// nothing before it, and one connection's blocks may be encoded on any thread, in any order.
object Hpack:
  // The canonical HPACK Huffman code (RFC 7541, Appendix B): for each of the 256
  // byte values plus the EOS symbol (index 256), the right-aligned code and its bit
  // length. Codes are most-significant-bit first.
  object Huffman:
    private val codes: Array[Int]^{} = Array[Int](
      0x1ff8, 0x7fffd8, 0xfffffe2, 0xfffffe3, 0xfffffe4, 0xfffffe5, 0xfffffe6, 0xfffffe7,
      0xfffffe8, 0xffffea, 0x3ffffffc, 0xfffffe9, 0xfffffea, 0x3ffffffd, 0xfffffeb, 0xfffffec,
      0xfffffed, 0xfffffee, 0xfffffef, 0xffffff0, 0xffffff1, 0xffffff2, 0x3ffffffe, 0xffffff3,
      0xffffff4, 0xffffff5, 0xffffff6, 0xffffff7, 0xffffff8, 0xffffff9, 0xffffffa, 0xffffffb,
      0x14, 0x3f8, 0x3f9, 0xffa, 0x1ff9, 0x15, 0xf8, 0x7fa,
      0x3fa, 0x3fb, 0xf9, 0x7fb, 0xfa, 0x16, 0x17, 0x18,
      0x0, 0x1, 0x2, 0x19, 0x1a, 0x1b, 0x1c, 0x1d,
      0x1e, 0x1f, 0x5c, 0xfb, 0x7ffc, 0x20, 0xffb, 0x3fc,
      0x1ffa, 0x21, 0x5d, 0x5e, 0x5f, 0x60, 0x61, 0x62,
      0x63, 0x64, 0x65, 0x66, 0x67, 0x68, 0x69, 0x6a,
      0x6b, 0x6c, 0x6d, 0x6e, 0x6f, 0x70, 0x71, 0x72,
      0xfc, 0x73, 0xfd, 0x1ffb, 0x7fff0, 0x1ffc, 0x3ffc, 0x22,
      0x7ffd, 0x3, 0x23, 0x4, 0x24, 0x5, 0x25, 0x26,
      0x27, 0x6, 0x74, 0x75, 0x28, 0x29, 0x2a, 0x7,
      0x2b, 0x76, 0x2c, 0x8, 0x9, 0x2d, 0x77, 0x78,
      0x79, 0x7a, 0x7b, 0x7ffe, 0x7fc, 0x3ffd, 0x1ffd, 0xffffffc,
      0xfffe6, 0x3fffd2, 0xfffe7, 0xfffe8, 0x3fffd3, 0x3fffd4, 0x3fffd5, 0x7fffd9,
      0x3fffd6, 0x7fffda, 0x7fffdb, 0x7fffdc, 0x7fffdd, 0x7fffde, 0xffffeb, 0x7fffdf,
      0xffffec, 0xffffed, 0x3fffd7, 0x7fffe0, 0xffffee, 0x7fffe1, 0x7fffe2, 0x7fffe3,
      0x7fffe4, 0x1fffdc, 0x3fffd8, 0x7fffe5, 0x3fffd9, 0x7fffe6, 0x7fffe7, 0xffffef,
      0x3fffda, 0x1fffdd, 0xfffe9, 0x3fffdb, 0x3fffdc, 0x7fffe8, 0x7fffe9, 0x1fffde,
      0x7fffea, 0x3fffdd, 0x3fffde, 0xfffff0, 0x1fffdf, 0x3fffdf, 0x7fffeb, 0x7fffec,
      0x1fffe0, 0x1fffe1, 0x3fffe0, 0x1fffe2, 0x7fffed, 0x3fffe1, 0x7fffee, 0x7fffef,
      0xfffea, 0x3fffe2, 0x3fffe3, 0x3fffe4, 0x7ffff0, 0x3fffe5, 0x3fffe6, 0x7ffff1,
      0x3ffffe0, 0x3ffffe1, 0xfffeb, 0x7fff1, 0x3fffe7, 0x7ffff2, 0x3fffe8, 0x1ffffec,
      0x3ffffe2, 0x3ffffe3, 0x3ffffe4, 0x7ffffde, 0x7ffffdf, 0x3ffffe5, 0xfffff1, 0x1ffffed,
      0x7fff2, 0x1fffe3, 0x3ffffe6, 0x7ffffe0, 0x7ffffe1, 0x3ffffe7, 0x7ffffe2, 0xfffff2,
      0x1fffe4, 0x1fffe5, 0x3ffffe8, 0x3ffffe9, 0xffffffd, 0x7ffffe3, 0x7ffffe4, 0x7ffffe5,
      0xfffec, 0xfffff3, 0xfffed, 0x1fffe6, 0x3fffe9, 0x1fffe7, 0x1fffe8, 0x7ffff3,
      0x3fffea, 0x3fffeb, 0x1ffffee, 0x1ffffef, 0xfffff4, 0xfffff5, 0x3ffffea, 0x7ffff4,
      0x3ffffeb, 0x7ffffe6, 0x3ffffec, 0x3ffffed, 0x7ffffe7, 0x7ffffe8, 0x7ffffe9, 0x7ffffea,
      0x7ffffeb, 0xffffffe, 0x7ffffec, 0x7ffffed, 0x7ffffee, 0x7ffffef, 0x7fffff0, 0x3ffffee,
      0x3fffffff )

    private val lengths: Array[Int]^{} = Array[Int](
      13, 23, 28, 28, 28, 28, 28, 28,
      28, 24, 30, 28, 28, 30, 28, 28,
      28, 28, 28, 28, 28, 28, 30, 28,
      28, 28, 28, 28, 28, 28, 28, 28,
      6, 10, 10, 12, 13, 6, 8, 11,
      10, 10, 8, 11, 8, 6, 6, 6,
      5, 5, 5, 6, 6, 6, 6, 6,
      6, 6, 7, 8, 15, 6, 12, 10,
      13, 6, 7, 7, 7, 7, 7, 7,
      7, 7, 7, 7, 7, 7, 7, 7,
      7, 7, 7, 7, 7, 7, 7, 7,
      8, 7, 8, 13, 19, 13, 14, 6,
      15, 5, 6, 5, 6, 5, 6, 6,
      6, 5, 7, 7, 6, 6, 6, 5,
      6, 7, 6, 5, 5, 6, 7, 7,
      7, 7, 7, 15, 11, 14, 13, 28,
      20, 22, 20, 20, 22, 22, 22, 23,
      22, 23, 23, 23, 23, 23, 24, 23,
      24, 24, 22, 23, 24, 23, 23, 23,
      23, 21, 22, 23, 22, 23, 23, 24,
      22, 21, 20, 22, 22, 23, 23, 21,
      23, 22, 22, 24, 21, 22, 23, 23,
      21, 21, 22, 21, 23, 22, 23, 23,
      20, 22, 22, 22, 23, 22, 22, 23,
      26, 26, 20, 19, 22, 23, 22, 25,
      26, 26, 26, 27, 27, 26, 24, 25,
      19, 21, 26, 27, 27, 26, 27, 24,
      21, 21, 26, 26, 28, 27, 27, 27,
      20, 24, 20, 21, 22, 21, 21, 23,
      22, 22, 25, 25, 24, 24, 26, 23,
      26, 27, 26, 26, 27, 27, 27, 27,
      27, 28, 27, 27, 27, 27, 27, 26,
      30 )

    // Encodes bytes with the HPACK Huffman code, padding the final byte with 1-bits
    // (the most-significant bits of the EOS symbol), per RFC 7541 §5.2.
    def encode(data: Data): Data =
      val buf: ByteBuf^ = ByteBuf()
      var bitBuffer = 0L
      var bitCount = 0
      var i = 0

      while i < data.length do
        val symbol = data.readUnchecked(i) & 0xff
        val code = codes.readUnchecked(symbol)
        val length = lengths.readUnchecked(symbol)
        bitBuffer = (bitBuffer << length) | (code.toLong & ((1L << length) - 1))
        bitCount += length

        while bitCount >= 8 do
          bitCount -= 8
          buf.add(((bitBuffer >>> bitCount) & 0xff).toByte)

        i += 1

      if bitCount > 0 then
        val pad = 8 - bitCount
        buf.add((((bitBuffer << pad) | ((1L << pad) - 1)) & 0xff).toByte)

      buf.data

    // The decoder is a state machine over half-bytes. A state is an internal node of the code
    // tree, the root being state 0; `transitions` holds, for each state and each of the sixteen
    // values of a half-byte, the state it leads to (the low nine bits), and above them `Emits`
    // with the symbol decoded on the way (no code is shorter than five bits, so a half-byte
    // completes one symbol at most), `Fails` if the half-byte runs into the end-of-string
    // symbol, and `Accepts` if the string may end in that state: at the root, or fewer than
    // eight one-bits past it, which is the padding RFC 7541 §5.2 allows.
    private inline val Emits = 0x200
    private inline val Fails = 0x400
    private inline val Accepts = 0x800

    private val transitions: Array[Int]^{} =
      // Children of each internal node: an internal node's index, or `-1 - symbol` for a leaf.
      val zero = new scala.Array[Int](257)
      val one = new scala.Array[Int](257)
      val padding = new scala.Array[Boolean](257)
      var nodes = 1
      var symbol = 0

      while symbol <= 256 do
        val code = codes.readUnchecked(symbol)
        val length = lengths.readUnchecked(symbol)
        var node = 0
        var bit = length - 1

        while bit >= 0 do
          val branch = if ((code >>> bit) & 1) == 0 then zero else one

          if bit == 0 then branch(node) = -1 - symbol else
            if branch(node) == 0 then
              branch(node) = nodes
              nodes += 1

            node = branch(node)

          bit -= 1

        symbol += 1

      // The states a string may end in: the root, and the seven below it along the one-bits.
      var node = 0
      var depth = 0

      while depth < 8 do
        padding(node) = true
        node = one(node)
        depth += 1

      val table: Array[Int]^ = Array.allocate[Int](nodes*16)
      var state = 0

      while state < nodes do
        var half = 0

        while half < 16 do
          var node = state
          var entry = 0
          var bit = 3

          while bit >= 0 do
            val next = if ((half >>> bit) & 1) == 0 then zero(node) else one(node)

            if next < 0 then
              if next == -257 then entry |= Fails else entry |= Emits | ((-1 - next) << 12)
              node = 0
            else
              node = next

            bit -= 1

          table(state*16 + half) = entry | node | (if padding(node) then Accepts else 0)
          half += 1

        state += 1

      Array.freeze(table)

    // Decodes the `length` bytes of `source` from `offset` into `target`, which must have room
    // for `length*8/5 + 1` bytes: the shortest code is five bits. The result is the count of
    // bytes decoded, or -1 if the input is not a valid Huffman string.
    private[telekinesis] def decode
      ( source: scala.Array[Byte], offset: Int, length: Int, target: scala.Array[Byte]^ )
    :   Int =

      var state = 0
      var accepts = true
      var failed = false
      var count = 0
      var index = offset
      val end = offset + length

      while index < end do
        val byte = source(index) & 0xff
        var entry = transitions.readUnchecked(state*16 + (byte >>> 4))

        if (entry & Emits) != 0 then
          target(count) = (entry >>> 12).toByte
          count += 1

        failed |= (entry & Fails) != 0
        entry = transitions.readUnchecked((entry & 0x1ff)*16 + (byte & 0xf))

        if (entry & Emits) != 0 then
          target(count) = (entry >>> 12).toByte
          count += 1

        failed |= (entry & Fails) != 0
        accepts = (entry & Accepts) != 0
        state = entry & 0x1ff
        index += 1

      if failed || !accepts then -1 else count

    // Decodes an HPACK Huffman string; the trailing padding (all one-bits, fewer than eight) is
    // accepted and discarded. The tactic is a plain using-parameter, de-sugared from `raises`.
    def decode(data: Data)(using Tactic[Http2.Error]): Data =
      val target = new scala.Array[Byte](data.length*8/5 + 1)
      val count = decode(Array.unsafeJvm(data), 0, data.length, target)
      if count < 0 then abort(Http2.Error(Reason.BadHuffman))
      Array.unsafeFrozen(java.util.Arrays.copyOf(target, count).nn)

  // Minted fresh: the constructor proxy's result would be read-only.
  def apply(maxTableSize: Int = 4096): Hpack^ = new Hpack(maxTableSize)

  // The most bytes that `encode` writes for one field.
  def bound(name: Text, value: Text): Int = name.s.length + value.s.length + 12

  // Writes `value` into the low `prefix` bits of `first` (its high bits preserved), with
  // continuation bytes as needed; the result is the position after it.
  private def integer
    ( target: scala.Array[Byte]^, position: Int, first: Int, prefix: Int, value: Int )
  :   Int =

    val mask = (1 << prefix) - 1

    if value < mask then
      target(position) = (first | value).toByte
      position + 1
    else
      target(position) = (first | mask).toByte
      var rest = value - mask
      var index = position + 1

      while rest >= 0x80 do
        target(index) = ((rest & 0x7f) | 0x80).toByte
        rest >>>= 7
        index += 1

      target(index) = rest.toByte
      index + 1

  // The static table's names, without repeats, as their (one-based) indices in order of the
  // names' lengths, and where each length's run of them starts: a field's name is looked up
  // among the handful of its own length, compared without regard to case.
  private val candidates: Array[Int]^{} =
    val indices = new scala.Array[Int](Table.static.length)
    var count = 0
    var length = 0

    while length < 32 do
      var index = 0

      while index < Table.static.length do
        val name = Table.static.readUnchecked(index).name

        if name.s.length == length &&
          (index == 0 || Table.static.readUnchecked(index - 1).name != name)
        then
          indices(count) = index + 1
          count += 1

        index += 1

      length += 1

    Array.unsafeFrozen(java.util.Arrays.copyOf(indices, count).nn)

  private val runs: Array[Int]^{} =
    val starts: Array[Int]^ = Array.allocate[Int](32)
    var index = candidates.length - 1

    java.util.Arrays.fill(starts.raw, -1)

    while index >= 0 do
      starts(Table.static.readUnchecked(candidates.readUnchecked(index) - 1).name.s.length) = index
      index -= 1

    Array.freeze(starts)

  private def lower(char: Char): Int = if char >= 'A' && char <= 'Z' then char + 32 else char

  private def named(index: Int, name: String): Boolean =
    val static = Table.static.readUnchecked(index - 1).name.s
    var position = 0
    var same = true

    while same && position < name.length do
      same = static.charAt(position) == lower(name.charAt(position))
      position += 1

    same

  // The index of the first static entry called `name`, in any case, or zero.
  private def index(name: String): Int =
    val length = name.length
    var position = if length < 32 then runs.readUnchecked(length) else -1
    var found = 0

    if position >= 0 then
      while found == 0 && position < candidates.length do
        val candidate = candidates.readUnchecked(position)

        if Table.static.readUnchecked(candidate - 1).name.s.length != length
        then position = candidates.length
        else if named(candidate, name) then found = candidate
        else position += 1

    found

  // Whether a header belongs to an HTTP/1.1 connection rather than to the message on it, and
  // so must not be sent on HTTP/2 (RFC 9113 §8.2.2).
  def hopByHop(name: Text): Boolean = name.s.length match
    case 7  => name.s.equalsIgnoreCase("upgrade")
    case 10 => name.s.equalsIgnoreCase("connection") || name.s.equalsIgnoreCase("keep-alive")
    case 16 => name.s.equalsIgnoreCase("proxy-connection")
    case 17 => name.s.equalsIgnoreCase("transfer-encoding")
    case _  => false

  // Write one field at `position` in `target`, which must have `bound(name, value)` bytes of
  // room, and return the position after it. The field is one byte if the static table has it
  // whole; otherwise a literal which the peer is not to index, its name from the static table
  // if it is there, and in lower case (RFC 9113 §8.2.1) if not. Strings are not Huffman-coded:
  // that would save a few bytes of each response at the cost of a pass over every one.
  @scala.annotation.nowarn("cat=deprecation")
  def encode(target: scala.Array[Byte]^, position: Int, name: Text, value: Text): Int =
    val first = index(name.s)
    var whole = 0
    var next = position

    if first > 0 then
      var candidate = first
      val static = Table.static.readUnchecked(first - 1).name

      while whole == 0 && candidate <= Table.static.length &&
        Table.static.readUnchecked(candidate - 1).name == static
      do
        if Table.static.readUnchecked(candidate - 1).value.s == value.s then whole = candidate
        candidate += 1

    if whole > 0 then integer(target, position, 0x80, 7, whole) else
      if first > 0 then next = integer(target, next, 0, 4, first) else
        target(next) = 0
        next = integer(target, next + 1, 0, 7, name.s.length)
        var offset = 0

        while offset < name.s.length do
          target(next + offset) = lower(name.s.charAt(offset)).toByte
          offset += 1

        next += offset

      next = integer(target, next, 0, 7, value.s.length)
      // Header values are ASCII by the protocol, for which the low-byte copy is exact.
      value.s.getBytes(0, value.s.length, target, next)
      next + value.s.length

  // Encode a whole header block. Pseudo-headers must already be ordered ahead of regular
  // headers by the caller (RFC 9113 §8.3).
  def encode(headers: List[Entry]): Data =
    var size = 0
    var rest: List[Entry] = headers
    var continue: Boolean = true

    // A while-loop rather than `each`: the cons extractor walks the list in O(1) per step.
    while continue do rest.absolve match
      case Nil            => continue = false
      case header :: tail => size += bound(header.name, header.value); rest = tail

    val target = new scala.Array[Byte](size)
    var position = 0
    rest = headers
    continue = true

    while continue do rest.absolve match
      case Nil =>
        continue = false

      case header :: tail =>
        position = encode(target, position, header.name, header.value)
        rest = tail

    Array.unsafeFrozen(java.util.Arrays.copyOf(target, position).nn)

  // An HPACK header field: a name and value. The encoded byte size used for dynamic
  // table accounting is `name + value + 32` (RFC 7541 §4.1). A field which a peer has indexed
  // is decoded once and then met again in every block which refers to it, so what a request
  // is built from — the header, and the host and method that its value may name — is made
  // once here, when first asked for.
  case class Entry(name: Text, value: Text):
    def size: Int = name.s.length + value.s.length + 32

    lazy val header: Http.Header = Http.Header(name, value)

    // The value as an `:authority`: a host, with any port dropped.
    lazy val host: Optional[Host] =
      safely(value.as[Host]).or(safely(value.cut(t":").head.as[Host]))

    lazy val method: Optional[Http.Method] = safely(value.as[Http.Method])

    // What part the field plays in a request's header block: one of `Hpack.Field`'s values.
    lazy val kind: Int = Field.of(name.s, value.s)

  // The parts a field may play in a request (RFC 9113 §8.2, §8.3): a pseudo-header, one of the
  // two regular headers which the request itself is read from, any other regular header, or
  // `Malformed` — a name which is empty or not in lower case, a pseudo-header which a request
  // may not have, or a header which belongs to an HTTP/1.1 connection.
  object Field:
    inline val Regular = 0
    inline val Method = 1
    inline val Path = 2
    inline val Authority = 3
    inline val Scheme = 4
    inline val Malformed = 5
    inline val ContentLength = 6
    inline val HostHeader = 7

    def of(name: String, value: String): Int =
      if name.isEmpty then Malformed else if name.charAt(0) == ':' then name match
        case ":method"    => Method
        case ":path"      => if value.isEmpty then Malformed else Path
        case ":authority" => Authority
        case ":scheme"    => Scheme
        case _            => Malformed
      else
        var index = 0
        var lower = true

        while lower && index < name.length do
          val char = name.charAt(index)
          lower = char < 'A' || char > 'Z'
          index += 1

        if !lower || hopByHop(name.tt) then Malformed else name match
          case "te"             => if value == "trailers" then Regular else Malformed
          case "content-length" => ContentLength
          case "host"           => HostHeader
          case _                => Regular

  object Table:
    // The 61-entry static table (RFC 7541, Appendix A). Index 1 is element 0 here.
    val static: Array[Entry]^{} = Array[Entry](
      Entry(t":authority", t""),
      Entry(t":method", t"GET"),
      Entry(t":method", t"POST"),
      Entry(t":path", t"/"),
      Entry(t":path", t"/index.html"),
      Entry(t":scheme", t"http"),
      Entry(t":scheme", t"https"),
      Entry(t":status", t"200"),
      Entry(t":status", t"204"),
      Entry(t":status", t"206"),
      Entry(t":status", t"304"),
      Entry(t":status", t"400"),
      Entry(t":status", t"404"),
      Entry(t":status", t"500"),
      Entry(t"accept-charset", t""),
      Entry(t"accept-encoding", t"gzip, deflate"),
      Entry(t"accept-language", t""),
      Entry(t"accept-ranges", t""),
      Entry(t"accept", t""),
      Entry(t"access-control-allow-origin", t""),
      Entry(t"age", t""),
      Entry(t"allow", t""),
      Entry(t"authorization", t""),
      Entry(t"cache-control", t""),
      Entry(t"content-disposition", t""),
      Entry(t"content-encoding", t""),
      Entry(t"content-language", t""),
      Entry(t"content-length", t""),
      Entry(t"content-location", t""),
      Entry(t"content-range", t""),
      Entry(t"content-type", t""),
      Entry(t"cookie", t""),
      Entry(t"date", t""),
      Entry(t"etag", t""),
      Entry(t"expect", t""),
      Entry(t"expires", t""),
      Entry(t"from", t""),
      Entry(t"host", t""),
      Entry(t"if-match", t""),
      Entry(t"if-modified-since", t""),
      Entry(t"if-none-match", t""),
      Entry(t"if-range", t""),
      Entry(t"if-unmodified-since", t""),
      Entry(t"last-modified", t""),
      Entry(t"link", t""),
      Entry(t"location", t""),
      Entry(t"max-forwards", t""),
      Entry(t"proxy-authenticate", t""),
      Entry(t"proxy-authorization", t""),
      Entry(t"range", t""),
      Entry(t"referer", t""),
      Entry(t"refresh", t""),
      Entry(t"retry-after", t""),
      Entry(t"server", t""),
      Entry(t"set-cookie", t""),
      Entry(t"strict-transport-security", t""),
      Entry(t"transfer-encoding", t""),
      Entry(t"user-agent", t""),
      Entry(t"vary", t""),
      Entry(t"via", t""),
      Entry(t"www-authenticate", t"") )

  // The HPACK dynamic table: a FIFO of recently-seen header fields, bounded by a
  // byte-size limit, with oldest-first eviction. Combined with the static table it
  // forms the HPACK address space: index 1..61 is static; 62.. is the dynamic table,
  // most-recently-inserted first (RFC 7541 §2.3.3). The fields are held in a ring, whose
  // length is a power of two: `head` is where the next is put, and the `count` before it are
  // live. The table is confined to its owning `Hpack` codec, which is itself confined to one
  // connection's reader.
  class Table(initialMaxSize: Int = 4096)
  extends scala.caps.ExclusiveCapability, scala.caps.Stateful:
    private var entries: scala.Array[Entry | Null]^ = new scala.Array[Entry | Null](32)
    private var head: Int = 0
    private var count: Int = 0
    private var maxSize: Int = initialMaxSize
    private var currentSize: Int = 0

    def size: Int = currentSize
    def capacity: Int = maxSize

    // Resize (HPACK dynamic-table-size-update); evicts to fit the new bound.
    update def resize(newMax: Int): Unit =
      maxSize = newMax
      evict()

    private update def evict(): Unit =
      while currentSize > maxSize && count > 0 do
        val oldest = (head - count) & (entries.length - 1)
        currentSize -= entries(oldest).nn.size
        entries(oldest) = null
        count -= 1

    private update def grow(): Unit =
      val grown = new scala.Array[Entry | Null](entries.length*2)
      var index = 0

      while index < count do
        grown(index) = entries((head - count + index) & (entries.length - 1))
        index += 1

      head = count
      entries = grown

    // Insert at the front (most recent). An entry larger than the whole table
    // clears it and is itself not stored (RFC 7541 §4.4).
    update def add(entry: Entry): Unit =
      if count == entries.length then grow()
      entries(head) = entry
      head = (head + 1) & (entries.length - 1)
      count += 1
      currentSize += entry.size
      evict()

    // Resolve an HPACK index (1-based) to its entry: static for 1..61, then dynamic.
    def lookup(index: Int): Optional[Entry] =
      if index >= 1 && index <= Table.static.length then Table.static.readUnchecked(index - 1)
      else
        val dynamicIndex = index - Table.static.length - 1

        if dynamicIndex >= 0 && dynamicIndex < count
        then entries((head - 1 - dynamicIndex) & (entries.length - 1)).nn
        else Unset

// A stateful capability: its dynamic table changes with every block it decodes, so a codec is
// owned by one reader. A block is decoded where it lies, in the array it was read into; what
// goes wrong is recorded in `failure` rather than raised, so that the decoder can be driven
// from an event loop which has no tactic to raise it to.
class Hpack(maxTableSize: Int = 4096) extends scala.caps.ExclusiveCapability, scala.caps.Stateful:
  private val table: Hpack.Table^ = new Hpack.Table(maxTableSize)

  // Where a Huffman-coded string is decoded to, before it becomes a `Text`.
  private var scratch: scala.Array[Byte]^ = new scala.Array[Byte](256)

  // The position in the block being decoded, and why decoding it stopped, if it did.
  private var cursor: Int = 0
  private var fault: Optional[Reason] = Unset

  def failure: Reason = fault.or(Reason.Truncated)

  // An integer (RFC 7541 §5.1) uses the low `prefix` bits of the byte at the cursor; if those
  // are all 1 it continues in subsequent 7-bit groups (low 7 bits, high bit = continuation).
  private update def integer(source: scala.Array[Byte], end: Int, prefix: Int): Int =
    val mask = (1 << prefix) - 1
    val first = source(cursor) & mask
    cursor += 1

    if first < mask then first else
      var result = mask
      var shift = 0
      var continue = true

      while continue do
        if cursor >= end then
          fault = Reason.Truncated
          continue = false
        else
          val byte = source(cursor) & 0xff
          result += (byte & 0x7f) << shift
          shift += 7
          cursor += 1
          continue = (byte & 0x80) != 0

          if shift > 28 && continue then
            fault = Reason.BadInteger
            continue = false

      result

  private update def reserve(size: Int): Unit =
    if scratch.length < size then scratch = new scala.Array[Byte](size.max(scratch.length*2))

  // A string literal (RFC 7541 §5.2) is a length-prefixed octet sequence; the prefix's high
  // bit flags Huffman coding.
  private update def string(source: scala.Array[Byte], end: Int): Text =
    if cursor >= end then
      fault = Reason.Truncated
      t""
    else
      val huffman = (source(cursor) & 0x80) != 0
      val length = integer(source, end, 7)

      if fault.present then t"" else if length < 0 || cursor + length > end then
        fault = Reason.Truncated
        t""
      else
        val start = cursor
        cursor += length

        if !huffman then String(source, start, length, StandardCharsets.UTF_8).tt else
          reserve(length*8/5 + 1)
          val count = Hpack.Huffman.decode(source, start, length, scratch)

          if count < 0 then
            fault = Reason.BadHuffman
            t""
          else
            String(scratch, 0, count, StandardCharsets.UTF_8).tt

  // A literal field: its name from the table, unless `index` is zero and the name follows.
  private update def literal(source: scala.Array[Byte], end: Int, index: Int): Hpack.Entry =
    val name: Text =
      if index == 0 then string(source, end) else table.lookup(index).let(_.name).or:
        fault = Reason.BadIndex(index)
        t""

    Hpack.Entry(name, if fault.present then t"" else string(source, end))

  // Decode the complete header block in the `length` bytes of `source` from `offset`. The
  // result is `Unset` if the block is malformed, and `failure` then says how.
  update def decode(source: scala.Array[Byte], offset: Int, length: Int)
  :   Optional[List[Hpack.Entry]] =

    val builder = scala.collection.immutable.List.newBuilder[Hpack.Entry]
    val end = offset + length
    cursor = offset
    fault = Unset

    while cursor < end && fault.absent do
      val byte = source(cursor) & 0xff

      if (byte & 0x80) != 0 then
        // Indexed header field (§6.1): whole field from the table.
        val index = integer(source, end, 7)

        if fault.absent then table.lookup(index).let(builder += _).or:
          fault = Reason.BadIndex(index)

      else if (byte & 0x40) != 0 then
        // Literal with incremental indexing (§6.2.1): adds to the dynamic table.
        val entry = literal(source, end, integer(source, end, 6))

        if fault.absent then
          table.add(entry)
          builder += entry

      else if (byte & 0x20) != 0 then
        // Dynamic table size update (§6.3).
        val size = integer(source, end, 5)
        if fault.absent then table.resize(size)
      else
        // Literal without indexing (§6.2.2) or never-indexed (§6.2.3): 4-bit prefix,
        // not added to the table either way.
        val entry = literal(source, end, integer(source, end, 4))
        if fault.absent then builder += entry

    if fault.present then Unset else builder.result().to(List)

  // The tactic is a parameter rather than `raises`: on a stateful class a context-function
  // result would capture `this`, which an update method may not let escape.
  update def decode(data: Data)(using Tactic[Http2.Error]): List[Hpack.Entry] =
    decode(Array.unsafeJvm(data), 0, data.length).or(abort(Http2.Error(failure)))

  def encode(headers: List[Hpack.Entry]): Data = Hpack.encode(headers)
