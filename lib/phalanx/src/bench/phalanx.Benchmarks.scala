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
package phalanx

import ambience.*, environments.javaBaseEnvironment, systems.javaBaseSystem
import anticipation.*
import contingency.*, strategies.throwUnsafely
import denominative.*
import fulminate.*
import hellenism.*, classloaders.threadContextClassloader
import hypotenuse.*
import prepositional.*
import probably.*
import probably.Baseline.Compare.Min
import proscenium.*
import quantitative.*
import sedentary.*
import simdBackends.adaptiveSimd
import symbolism.*
import temporaryDirectories.systemTemporaryDirectory
import vacuous.*
import zephyrine.{Cursor, Offheap, Region, Words}

// Whether a loop over lanes is worth having. Each row runs one loop over the same 64 KiB of
// text three ways: as a Phalanx loop; as the plain loop over elements which anyone would write,
// and which the JIT compiler vectorizes by itself where it can; and, for the searches, as the
// eight-bytes-at-a-time loop over `zephyrine.Words` which the parsers use today.
//
// The Phalanx rows run their vector kernels only in a JVM started with
// `--add-modules jdk.incubator.vector`, which `etc/ci/fume-run.sh` asks for; with
// `SOUNDNESS_SEQUENTIAL_SIMD` set it does not, and they measure the sequential kernels. `run`
// says which.
enum Loop:
  case Phalanx, Plain, Swar, Seek

object Benchmarks extends Suite("simd-bench", m"Phalanx benchmarks"):
  given device: BenchmarkDevice = LocalhostDevice

  val size: Int = 65536

  // Printable ASCII with a newline every 61 bytes, and nothing which a JSON string scan would
  // stop at before the last few bytes.
  val text: Data = Array.tabulate(size): index =>
    if index == size - 3 then '"'.toByte
    else if index%61 == 60 then '\n'.toByte
    else ('a' + index%26).toByte

  // The same text, with one byte changed near the end.
  val other: Data = Array.tabulate(size): index =>
    if index == size - 5 then '?'.toByte
    else if index == size - 3 then '"'.toByte
    else if index%61 == 60 then '\n'.toByte
    else ('a' + index%26).toByte

  def newlinesPhalanx(): Int = text.simd(byte => (byte == '\n').count)

  def newlinesPlain(): Int =
    var total = 0
    var index = 0

    while index < size do
      if text(index) == '\n' then total += 1
      index += 1

    total

  // The stop set of a JSON string: a quote, a backslash or a control character.
  def stopPhalanx(): Int =
    text.simd(byte => (byte == '"' || byte == '\\' || byte < ' ' && byte != '\n').first)
    . lay(-1)(_.n0)

  def stopPlain(): Int =
    var found = -1
    var index = 0

    while found < 0 && index < size do
      val byte = text(index)
      if byte == '"' || byte == '\\' || byte < ' ' && byte != '\n' then found = index
      index += 1

    found

  // The words are read from the text's own array, which a region lends for the scan.
  def stopSwar(): Int =
    Region.spanning[Byte, Int](text): region =>
      range =>
        region.borrow(range): (raw, start, length) =>
          val quote = Words.replicate('"')
          val slash = Words.replicate('\\')
          val space = Words.replicate(' ')
          val newline = Words.replicate('\n')
          var found = -1
          var index = start

          while found < 0 && index + 8 <= start + length do
            val word = Words.load(raw, index)

            val stops =
              Words.matches(word, quote) | Words.matches(word, slash) |
                (Words.below(word, space) & ~Words.matches(word, newline))

            if stops != 0L then found = index + Words.first(stops) else index += 8

          while found < 0 && index < start + length do
            val byte = raw(index)
            if byte == '"' || byte == '\\' || byte < ' ' && byte != '\n' then found = index
            index += 1

          found

  def differencePhalanx(): Int =
    text.simd(left => other.simd(right => (left != right).first)).lay(-1)(_.n0)

  def differencePlain(): Int =
    var found = -1
    var index = 0

    while found < 0 && index < size do
      if text(index) != other(index) then found = index
      index += 1

    found

  def extremesPhalanx(): Int =
    val (least, greatest) = text.simd(byte => (byte.minimum, byte.maximum))
    least.lay(0)(_.toInt)*256 + greatest.lay(0)(_.toInt)

  def extremesPlain(): Int =
    var least: Int = 127
    var greatest: Int = -128
    var index = 0

    while index < size do
      val byte: Int = text(index)
      if byte < least then least = byte
      if byte > greatest then greatest = byte
      index += 1

    least*256 + greatest

  // An element-wise transformation into a new array: the shape the JIT compiler vectorizes
  // best by itself.
  def upperPhalanx(): Int =
    val upper: Data = text.simd(byte => (byte & 0x5f).sweep)
    upper.length

  def upperPlain(): Int =
    val upper: Data = Data.build(size): array =>
      var index = 0

      while index < size do
        array(index) = (text(index) & 0x5f).toByte
        index += 1

    upper.length

  // The lines of the text, as a parser finds them: a search for each newline from a cursor,
  // which is then moved past it. `seek` is the cursor's own search, an element at a time.
  def linesPhalanx(): Int =
    val cursor = Cursor(text)
    var count = 0

    while cursor.simd(byte => (byte == '\n').first).present do
      cursor.advance()
      count += 1

    count

  def linesSeek(): Int =
    val cursor = Cursor(text)
    val newline = Universal.cast[cursor.addressable.Operand]('\n'.toByte)
    var count = 0

    while cursor.seek(newline) do
      cursor.advance()
      count += 1

    count

  // Lanes of other types: a dot product of doubles, whose additions the JIT compiler may not
  // reorder and so does not vectorize, and a count of ints under a condition.
  val weights: Array[Double]^{} = Array.tabulate(8192)(index => (index%13)*0.25)
  val samples: Array[Double]^{} = Array.tabulate(8192)(index => (index%7)*2.0)
  val readings: Array[Int]^{} = Array.tabulate(16384)(index => (index*7919)%1000)

  def dotPhalanx(): Double =
    import simdPermits.permitReassociation
    weights.simd(x => samples.simd(y => (x*y).total))

  def dotPlain(): Double =
    var total = 0.0
    var index = 0

    while index < 8192 do
      total += weights(index)*samples(index)
      index += 1

    total

  def abovePhalanx(): Int = readings.simd(x => (x > 900).count)

  def abovePlain(): Int =
    var total = 0
    var index = 0

    while index < 16384 do
      if readings(index) > 900 then total += 1
      index += 1

    total

  // Filtered lanes: the text without its newlines, and the sum of the readings above a bound.
  def keptPhalanx(): Int = text.simd(byte => byte.filter(byte != '\n').sweep).length

  def keptPlain(): Int =
    var kept = 0

    val all: Data = Data.build(size): array =>
      var index = 0

      while index < size do
        val byte = text(index)

        if byte != '\n' then
          array(kept) = byte
          kept += 1

        index += 1

    kept + all.length - size

  // The position of every newline, which is the index of its lines that a parser makes of a
  // text. The plain loop counts them and then writes them, as the Phalanx loop does.
  def placesPhalanx(): Int = text.simd(byte => (byte == '\n').positions).length

  def placesPlain(): Int =
    var count = 0
    var index = 0

    while index < size do
      if text(index) == '\n' then count += 1
      index += 1

    val places = new scala.Array[Int](count)
    var next = 0
    index = 0

    while index < size do
      if text(index) == '\n' then
        places(next) = index
        next += 1

      index += 1

    places.length

  // What a parser does with each line of a buffer it has been lent: from where it stands,
  // find the next line feed or carriage return. `Swar` is the loop which the TEL parser has
  // for this, of eight bytes at a time. The Phalanx loop is over the window from the
  // parser's position to the end of the buffer, which is made again for each line, so this
  // row measures what a short search costs to begin, sixty-one bytes at a time.
  def endsSwar(): Int =
    Region.spanning[Byte, Int](text): region =>
      range =>
        region.borrow(range): (raw, start, length) =>
          val feed = Words.replicate('\n')
          val carriage = Words.replicate('\r')
          val end = start + length
          var position = start
          var lines = 0

          while position < end do
            var scanning = true

            while scanning && position + 8 <= end do
              val word = Words.load(raw, position)
              val found = Words.matches(word, feed) | Words.matches(word, carriage)

              if found != 0L then
                position += Words.first(found)
                scanning = false
              else position += 8

            if scanning then
              while position < end && raw(position) != '\n' && raw(position) != '\r' do
                position += 1

            if position < end then
              lines += 1
              position += 1

          lines

  def endsPhalanx(): Int =
    Region.spanning[Byte, Int](text): region =>
      range =>
        region.borrow(range): (raw, start, length) =>
          val end = start + length
          var position = start
          var lines = 0

          while position < end do
            val found: Optional[Ordinal] =
              Region.over[Data, Optional[Ordinal]](raw, position, end): window =>
                extent => window.simd(extent)(byte => (byte == '\n' || byte == '\r').first)

            position = found.lay(end)(position + _.n0)

            if position < end then
              lines += 1
              position += 1

          lines

  // Width change: the bytes of the text, totaled as ints, so that the total does not wrap;
  // and widened into an array of ints.
  def sumPhalanx(): Int = text.simd(byte => byte.int.total)

  def sumPlain(): Int =
    var total = 0
    var index = 0

    while index < size do
      total += text(index)
      index += 1

    total

  def widePhalanx(): Int =
    val wide: Array[Int]^{} = text.simd(byte => (byte.int*3).sweep)
    wide.length

  def widePlain(): Int =
    val wide = new scala.Array[Int](size)
    var index = 0

    while index < size do
      wide(index) = text(index)*3
      index += 1

    wide.length

  // A stencil: the difference of each byte from the one before it, as a delta filter makes.
  def deltaPhalanx(): Int =
    val deltas: Data = text.simd(byte => (byte - byte.earlier(1)).sweep)
    deltas.length

  def deltaPlain(): Int =
    val deltas: Data = Data.build(size): array =>
      array(0) = text(0)
      var index = 1

      while index < size do
        array(index) = (text(index) - text(index - 1)).toByte
        index += 1

    deltas.length

  // The readings above the middle of their range, which is half of them, in no order the
  // processor could learn: the sweep whose plain loop cannot guess whether it keeps the next.
  def medianPhalanx(): Int = readings.simd(x => x.filter(x >= 500).sweep).length

  def medianPlain(): Int =
    val array: Array[Int]^ = Array.allocate[Int](readings.length)
    var kept = 0
    var index = 0

    while index < readings.length do
      val reading = readings(index)

      if reading >= 500 then
        array(kept) = reading
        kept += 1

      index += 1

    kept + array.length - readings.length

  def highPhalanx(): Int = readings.simd(x => x.filter(x > 900).total)

  def highPlain(): Int =
    var total = 0
    var index = 0

    while index < 16384 do
      if readings(index) > 900 then total += readings(index)
      index += 1

    total

  // A lookup: the hexadecimal digit of the low four bits of each byte.
  val digits: Data = Array.tabulate(16)(index => Primitive.charAt("0123456789abcdef", index).toByte)

  def digitsPhalanx(): Int =
    val low: Data = text.simd(byte => byte.lookup(digits).sweep)
    low.length

  def digitsPlain(): Int =
    val low: Data = Data.build(size): array =>
      var index = 0

      while index < size do
        array(index) = digits(text(index) & 15)
        index += 1

    low.length

  // A bitmap: one bit for each byte of the text, set where it is a newline.
  def bitmapPhalanx(): Int =
    val bits: Array[B64]^{} = text.simd(byte => (byte == '\n').bitmap)
    bits.length

  def bitmapPlain(): Int =
    val bits = new scala.Array[Long](size/64)
    var index = 0

    while index < size do
      if text(index) == '\n' then bits(index >> 6) |= 1L << (index & 63)
      index += 1

    bits.length

  // Carried state: the running total of the readings.
  def runningPhalanx(): Int =
    val totals: Array[Int]^{} = readings.simd(_.totals.sweep)
    totals.length

  def runningPlain(): Int =
    val totals = new scala.Array[Int](16384)
    var total = 0
    var index = 0

    while index < 16384 do
      total += readings(index)
      totals(index) = total
      index += 1

    totals.length

  // A conditional store: the case of every letter of a copy is changed, and the newlines are
  // left. Both loops make the copy.
  def togglePhalanx(): Int =
    val scratch: Array[Byte]^ = Array.thaw(text)
    scratch.simd(byte => if byte >= 'A' then byte() = byte ^ 0x20)
    scratch.length

  def togglePlain(): Int =
    val scratch: Array[Byte]^ = Array.thaw(text)
    var index = 0

    while index < size do
      val byte = scratch(index)
      if byte >= 'A' then scratch(index) = (byte ^ 0x20).toByte
      index += 1

    scratch.length

  // A change in the number of elements: the text as hexadecimal digits, two for each byte,
  // and those digits as the bytes they stand for.
  val encoded: Data = Array.tabulate(2*size): index =>
    val byte: Int = text(index/2) & 0xff
    Primitive.charAt("0123456789abcdef", if index%2 == 0 then byte >>> 4 else byte & 15).toByte

  def decodePhalanx(): Int =
    val bytes: Data = encoded.simd: digit =>
      val high = digit.every(2)
      val low = digit.every(2, 1)
      ((((high & 15) + (high >>> 6)*9) << 4) | ((low & 15) + (low >>> 6)*9)).sweep

    bytes.length

  def decodePlain(): Int =
    val bytes: Data = Data.build(size): array =>
      var index = 0

      while index < size do
        val high: Int = encoded(2*index)
        val low: Int = encoded(2*index + 1)
        array(index) = ((((high & 15) + (high >>> 6)*9) << 4) | ((low & 15) + (low >>> 6)*9)).toByte
        index += 1

    bytes.length

  def encodePhalanx(): Int =
    val written: Array[Byte]^ = Array.allocate[Byte](2*size)

    text.simd: byte =>
      written.simd: digit =>
        digit.every(2)() = (byte >>> 4).lookup(digits)
        digit.every(2, 1)() = byte.lookup(digits)

    written.length

  def encodePlain(): Int =
    val written: Data = Data.build(2*size): array =>
      var index = 0

      while index < size do
        val byte: Int = text(index) & 0xff
        array(2*index) = digits(byte >>> 4)
        array(2*index + 1) = digits(byte & 15)
        index += 1

    written.length

  // Rotation: a step of a hash, each int rotated and mixed with itself, then totalled.
  val words: Array[Int]^{} = Array.tabulate(16384)(index => index*0x9e3779b9)

  def rotatePhalanx(): Int = words.simd(x => (x.rotateRight(7) ^ x.rotateRight(12) ^ x).total)

  def rotatePlain(): Int =
    var total = 0
    var index = 0

    while index < 16384 do
      val word = words(index)
      total += Integer.rotateRight(word, 7) ^ Integer.rotateRight(word, 12) ^ word
      index += 1

    total

  // Extremes lane by lane: each reading clamped between two bounds, then totalled.
  def clampPhalanx(): Int = readings.simd(x => x.max(100).min(900).total)

  def clampPlain(): Int =
    var total = 0
    var index = 0

    while index < 16384 do
      total += Math.min(Math.max(readings(index), 100), 900)
      index += 1

    total

  // A bitwise reduction: the exclusive or of every byte of the text.
  def parityPhalanx(): Byte = text.simd(_.exclusion)

  def parityPlain(): Byte =
    var bits = 0
    var index = 0

    while index < size do
      bits ^= text(index)
      index += 1

    bits.toByte

  // A table of sixty-four: each three bytes of the text as four Base64 digits.
  val alphabet: Data =
    Array.tabulate(64): index =>
      if index < 26 then ('A' + index).toByte
      else if index < 52 then ('a' + index - 26).toByte
      else if index < 62 then ('0' + index - 52).toByte
      else if index == 62 then '+'.toByte
      else '/'.toByte

  val groups: Int = size/3

  def base64Phalanx(): Int =
    val written: Array[Byte]^ = Array.allocate[Byte](4*groups)

    text.simd: byte =>
      written.simd: digit =>
        val first = byte.every(3)
        val second = byte.every(3, 1)
        val third = byte.every(3, 2)
        digit.every(4)() = (first >>> 2).lookup(alphabet, 6)
        digit.every(4, 1)() = ((first << 4) | (second >>> 4)).lookup(alphabet, 6)
        digit.every(4, 2)() = ((second << 2) | (third >>> 6)).lookup(alphabet, 6)
        digit.every(4, 3)() = third.lookup(alphabet, 6)

    Array.freeze(written).simd(_.int.total)

  def base64Plain(): Int =
    val written: Data = Data.build(4*groups): array =>
      var index = 0

      while index < groups do
        val bits =
          ((text(3*index) & 0xff) << 16) | ((text(3*index + 1) & 0xff) << 8) |
            (text(3*index + 2) & 0xff)

        array(4*index) = alphabet(bits >>> 18)
        array(4*index + 1) = alphabet((bits >>> 12) & 63)
        array(4*index + 2) = alphabet((bits >>> 6) & 63)
        array(4*index + 3) = alphabet(bits & 63)
        index += 1

    written.simd(_.int.total)

  // Reinterpretation: the text as the ints which its bytes are, four at a time, the most
  // significant byte first, as a binary format would hold them.
  def wordsPhalanx(): Int = text.simd(_.bigEndian[Int].total)

  def wordsPlain(): Int =
    var total = 0
    var index = 0

    while index < size do
      total +=
        (text(index) << 24) | ((text(index + 1) & 0xff) << 16) | ((text(index + 2) & 0xff) << 8) |
          (text(index + 3) & 0xff)

      index += 4

    total

  // Bytes which are not on the heap: the same text, in a segment of memory of its own, read
  // through an `Offheap` which gives that memory.
  val segment: java.lang.foreign.MemorySegment =
    val segment = java.lang.foreign.Arena.global().nn.allocate(size.toLong).nn
    val byte = java.lang.foreign.ValueLayout.JAVA_BYTE.nn
    var index = 0

    while index < size do
      segment.set(byte, index.toLong, text(index))
      index += 1

    segment

  val remote: Offheap = new Offheap:
    private val byte = java.lang.foreign.ValueLayout.JAVA_BYTE.nn
    def size: Long = segment.byteSize()

    override def memory: Optional[zephyrine.Segment] = segment

    def u8(offset: Long): Int = segment.get(byte, offset) & 0xff
    def u16(offset: Long): Int = u8(offset) | (u8(offset + 1) << 8)
    def i32(offset: Long): Int = u16(offset) | (u16(offset + 2) << 16)
    def u32(offset: Long): Long = i32(offset) & 0xffffffffL
    def u64(offset: Long): Long = u32(offset) | (u32(offset + 4) << 32)
    def slice(offset: Long, length: Long): Offheap = this
    def read(offset: Long, length: Int): Data = Array.tabulate(length)(index => u8(offset + index).toByte)
    def same(offset: Long, data: Data): Boolean = false
    def compare(offset: Long, length: Long, data: Data): Int = 0

  def remotePhalanx(): Int = remote.simd(byte => (byte == '\n').count)

  def remotePlain(): Int =
    val byte = java.lang.foreign.ValueLayout.JAVA_BYTE.nn
    var total = 0
    var index = 0

    while index < size do
      if segment.get(byte, index.toLong) == '\n' then total += 1
      index += 1

    total

  def run(): Unit =
    java.lang.System.out.nn.println:
      if Engine.vectorized then "Phalanx: the vector kernels are being measured."
      else "Phalanx: no Vector API was found; the sequential kernels are being measured."

    assert(newlinesPhalanx() == newlinesPlain(), "the counts of newlines differ")
    assert(stopPhalanx() == stopPlain(), "the Phalanx search differs from the plain one")
    assert(stopSwar() == stopPlain(), "the SWAR search differs from the plain one")
    assert(differencePhalanx() == differencePlain(), "the first differences differ")
    assert(extremesPhalanx() == extremesPlain(), "the extremes differ")
    assert(linesPhalanx() == linesSeek(), "the counts of lines differ")
    assert(endsPhalanx() == endsSwar(), "the counts of line ends differ")
    assert(sumPhalanx() == sumPlain(), "the totals of the bytes differ")
    assert(linesPhalanx() == newlinesPlain(), "the lines are not the newlines")
    assert(dotPhalanx() == dotPlain(), "the dot products differ")
    assert(abovePhalanx() == abovePlain(), "the counts of readings differ")
    assert(keptPhalanx() == keptPlain(), "the lengths of the text without newlines differ")
    assert(highPhalanx() == highPlain(), "the sums of the high readings differ")
    assert(medianPhalanx() == medianPlain(), "the counts of the upper readings differ")
    assert(wordsPhalanx() == wordsPlain(), "the totals of the big-endian ints differ")
    assert(remotePhalanx() == newlinesPlain(), "the counts of newlines off the heap differ")
    assert(decodePhalanx() == decodePlain(), "the lengths of the decoded bytes differ")
    assert(rotatePhalanx() == rotatePlain(), "the totals of the rotated ints differ")
    assert(clampPhalanx() == clampPlain(), "the totals of the clamped readings differ")
    assert(parityPhalanx() == parityPlain(), "the exclusive ors of the text differ")
    assert(base64Phalanx() == base64Plain(), "the Base64 digits differ")

    val bench = Bench()

    bench(m"Count the newlines in 64 KiB of text")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.newlinesPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.newlinesPlain() }

    bench(m"Find the end of a 64 KiB JSON string")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.stopPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.stopPlain() }
        case Loop.Swar    => '{ phalanx.Benchmarks.stopSwar() }

    bench(m"Find where two 64 KiB texts first differ")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.differencePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.differencePlain() }

    bench(m"Find the least and greatest bytes of 64 KiB")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.extremesPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.extremesPlain() }

    bench(m"Make an upper-case copy of 64 KiB of text")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.upperPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.upperPlain() }

    bench(m"Find every line of 64 KiB of text through a cursor")
      ( target = 1*Second,
        baseline = Loop.Seek,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.linesPhalanx() }
        case Loop.Seek    => '{ phalanx.Benchmarks.linesSeek() }

    bench(m"The dot product of two arrays of 8192 doubles")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.dotPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.dotPlain() }

    bench(m"Count the ints above a bound among 16384")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.abovePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.abovePlain() }

    bench(m"Sweep 64 KiB of text without its newlines")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.keptPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.keptPlain() }

    bench(m"Sweep the upper half of 16,384 readings")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.medianPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.medianPlain() }

    bench(m"Find the position of every newline in 64 KiB of text")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.placesPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.placesPlain() }

    bench(m"Find the end of every line of 64 KiB from a lent buffer")
      ( target = 1*Second,
        baseline = Loop.Swar,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.endsPhalanx() }
        case Loop.Swar    => '{ phalanx.Benchmarks.endsSwar() }

    bench(m"Total the bytes of 64 KiB of text as ints")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.sumPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.sumPlain() }

    bench(m"Widen 64 KiB of bytes into ints, each tripled")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.widePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.widePlain() }

    bench(m"Take the difference of each byte of 64 KiB from the one before")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.deltaPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.deltaPlain() }

    bench(m"Sum the ints above a bound among 16384")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.highPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.highPlain() }

    bench(m"Look up the low four bits of each byte of 64 KiB")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.digitsPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.digitsPlain() }

    bench(m"Map the newlines of 64 KiB of text to a bitmap")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.bitmapPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.bitmapPlain() }

    bench(m"Keep the running total of 16384 ints")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.runningPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.runningPlain() }

    bench(m"Change the case of every letter of 64 KiB of text in place")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.togglePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.togglePlain() }

    bench(m"Decode 128 KiB of hexadecimal digits")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.decodePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.decodePlain() }

    bench(m"Encode 64 KiB of text as hexadecimal digits")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.encodePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.encodePlain() }

    bench(m"Total the big-endian ints which 64 KiB of bytes hold")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.wordsPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.wordsPlain() }

    bench(m"Count the newlines in 64 KiB of text which is not on the heap")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.remotePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.remotePlain() }

    bench(m"Rotate and mix 16384 ints, as a step of a hash does")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.rotatePhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.rotatePlain() }

    bench(m"Clamp 16384 ints between two bounds")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.clampPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.clampPlain() }

    bench(m"Take the exclusive or of every byte of 64 KiB")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.parityPhalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.parityPlain() }

    bench(m"Encode 64 KiB of text as Base64 digits")
      ( target = 1*Second,
        baseline = Loop.Plain,
        comparison = Baseline(compare = Min) )

    . over(Loop):
        case Loop.Phalanx => '{ phalanx.Benchmarks.base64Phalanx() }
        case Loop.Plain   => '{ phalanx.Benchmarks.base64Plain() }
