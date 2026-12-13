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
package gastronomy

import java.nio.charset.StandardCharsets

import scala.reflect.Selectable.reflectiveSelectable
import scala.{caps, math}

import anticipation.*
import corpuscular.*
import denominative.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*

object Blake3:
  private final val OutLen   = 32
  private final val KeyLen   = 32
  private final val BlockLen = 64
  private final val ChunkLen = 1024

  private final val ChunkStart        = 1
  private final val ChunkEnd          = 2
  private final val ParentFlag        = 4
  private final val RootFlag          = 8
  private final val KeyedHashFlag     = 16
  private final val DeriveKeyContext  = 32
  private final val DeriveKeyMaterial = 64

  // With `Tuning.Simd`, the whole chunks of a long input are compressed together, one to each
  // lane, `Batch` at most at a time, and only when there are at least `Together`: below that,
  // filling the lanes costs more than compressing one chunk after another.
  private final val Together = 16
  private final val Batch    = 64

  // Whether a long input's chunks are compressed one after another, with `Scalar`, or many at
  // once in vectors, with `Simd`, which `performanceTuning.simdBlake3Hashing` selects. The hash
  // is the same either way. `Scalar` is the default.
  object Tuning:
    given default: Tuning = Scalar

  enum Tuning derives CanEqual, Discernible:
    case Scalar, Simd

  private final val Iv: Array[Int]^{} =
    Universal.cast[Array[Int]^{}]:
      scala.Array      ( 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
          0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19 )

  private final val MsgPermutation: Array[Int]^{} =
    Universal.cast[Array[Int]^{}](scala.Array(2, 6, 3, 10, 7, 0, 4, 13, 1, 11, 12, 5, 9, 14, 15, 8))

  // The message schedule, flattened: entry 16r + i is the permutation applied r times to i, so
  // each round reads its words straight from the block through its row, and the block is never
  // permuted or copied. Frozen, like `Iv` and `MsgPermutation`, so the object stays pure.
  private final val Schedule: Array[Int]^{} =
    @tailrec
    def permuted(times: Int, index: Int): Int =
      if times == 0 then index else permuted(times - 1, MsgPermutation.readUnchecked(index))

    Universal.cast[Array[Int]^{}]
      ( scala.Array.tabulate(112) { entry => permuted(entry/16, entry%16) } )

  // The schedule as the JVM array, read natively in `round`; `Array.unsafeJvm` asserts only that
  // the rounds do not write to it. A `def`, as `ivWords` is, since a JVM-array field would make
  // the object impure.
  private def schedule: scala.Array[Int] = Array.unsafeJvm(Schedule)

  // Reads `chainingValue` and `blockWords`, and never writes them. The state is sixteen local
  // variables rather than an array, so the seven rounds run in registers: each round is the
  // four column mixes and then the four diagonal ones, with the message words in the order
  // `Schedule` gives for the round.
  private def compress
    ( chainingValue: scala.Array[Int],
      blockWords:    scala.Array[Int],
      counter:       Long,
      blockLen:      Int,
      flags:         Int )
  :   scala.Array[Int]^ =

    val m = blockWords
    val s = schedule
    var s0 = chainingValue(0)
    var s1 = chainingValue(1)
    var s2 = chainingValue(2)
    var s3 = chainingValue(3)
    var s4 = chainingValue(4)
    var s5 = chainingValue(5)
    var s6 = chainingValue(6)
    var s7 = chainingValue(7)
    var s8 = Iv.readUnchecked(0)
    var s9 = Iv.readUnchecked(1)
    var s10 = Iv.readUnchecked(2)
    var s11 = Iv.readUnchecked(3)
    var s12 = counter.toInt
    var s13 = (counter >>> 32).toInt
    var s14 = blockLen
    var s15 = flags
    var row = 0

    while row < 7 do
      val o = 16*row

        s0 = s0 + s4 + m(s(o))
        s12 = Integer.rotateRight(s12 ^ s0, 16)
        s8 = s8 + s12
        s4 = Integer.rotateRight(s4 ^ s8, 12)
        s0 = s0 + s4 + m(s(o + 1))
        s12 = Integer.rotateRight(s12 ^ s0, 8)
        s8 = s8 + s12
        s4 = Integer.rotateRight(s4 ^ s8, 7)
        s1 = s1 + s5 + m(s(o + 2))
        s13 = Integer.rotateRight(s13 ^ s1, 16)
        s9 = s9 + s13
        s5 = Integer.rotateRight(s5 ^ s9, 12)
        s1 = s1 + s5 + m(s(o + 3))
        s13 = Integer.rotateRight(s13 ^ s1, 8)
        s9 = s9 + s13
        s5 = Integer.rotateRight(s5 ^ s9, 7)
        s2 = s2 + s6 + m(s(o + 4))
        s14 = Integer.rotateRight(s14 ^ s2, 16)
        s10 = s10 + s14
        s6 = Integer.rotateRight(s6 ^ s10, 12)
        s2 = s2 + s6 + m(s(o + 5))
        s14 = Integer.rotateRight(s14 ^ s2, 8)
        s10 = s10 + s14
        s6 = Integer.rotateRight(s6 ^ s10, 7)
        s3 = s3 + s7 + m(s(o + 6))
        s15 = Integer.rotateRight(s15 ^ s3, 16)
        s11 = s11 + s15
        s7 = Integer.rotateRight(s7 ^ s11, 12)
        s3 = s3 + s7 + m(s(o + 7))
        s15 = Integer.rotateRight(s15 ^ s3, 8)
        s11 = s11 + s15
        s7 = Integer.rotateRight(s7 ^ s11, 7)

        s0 = s0 + s5 + m(s(o + 8))
        s15 = Integer.rotateRight(s15 ^ s0, 16)
        s10 = s10 + s15
        s5 = Integer.rotateRight(s5 ^ s10, 12)
        s0 = s0 + s5 + m(s(o + 9))
        s15 = Integer.rotateRight(s15 ^ s0, 8)
        s10 = s10 + s15
        s5 = Integer.rotateRight(s5 ^ s10, 7)
        s1 = s1 + s6 + m(s(o + 10))
        s12 = Integer.rotateRight(s12 ^ s1, 16)
        s11 = s11 + s12
        s6 = Integer.rotateRight(s6 ^ s11, 12)
        s1 = s1 + s6 + m(s(o + 11))
        s12 = Integer.rotateRight(s12 ^ s1, 8)
        s11 = s11 + s12
        s6 = Integer.rotateRight(s6 ^ s11, 7)
        s2 = s2 + s7 + m(s(o + 12))
        s13 = Integer.rotateRight(s13 ^ s2, 16)
        s8 = s8 + s13
        s7 = Integer.rotateRight(s7 ^ s8, 12)
        s2 = s2 + s7 + m(s(o + 13))
        s13 = Integer.rotateRight(s13 ^ s2, 8)
        s8 = s8 + s13
        s7 = Integer.rotateRight(s7 ^ s8, 7)
        s3 = s3 + s4 + m(s(o + 14))
        s14 = Integer.rotateRight(s14 ^ s3, 16)
        s9 = s9 + s14
        s4 = Integer.rotateRight(s4 ^ s9, 12)
        s3 = s3 + s4 + m(s(o + 15))
        s14 = Integer.rotateRight(s14 ^ s3, 8)
        s9 = s9 + s14
        s4 = Integer.rotateRight(s4 ^ s9, 7)

      row += 1

    val state: scala.Array[Int]^ = new scala.Array[Int](16)
    state(0) = s0 ^ s8
    state(1) = s1 ^ s9
    state(2) = s2 ^ s10
    state(3) = s3 ^ s11
    state(4) = s4 ^ s12
    state(5) = s5 ^ s13
    state(6) = s6 ^ s14
    state(7) = s7 ^ s15
    state(8) = s8 ^ chainingValue(0)
    state(9) = s9 ^ chainingValue(1)
    state(10) = s10 ^ chainingValue(2)
    state(11) = s11 ^ chainingValue(3)
    state(12) = s12 ^ chainingValue(4)
    state(13) = s13 ^ chainingValue(5)
    state(14) = s14 ^ chainingValue(6)
    state(15) = s15 ^ chainingValue(7)
    state

  private def wordsFromBytes(bytes: scala.Array[Byte], offset: Int, words: scala.Array[Int]^)
  :   Unit =

    var i = 0

    while i < words.length do
      val o = offset + 4*i

      words(i) =
        (bytes(o)     & 0xff) |
          ((bytes(o + 1) & 0xff) <<  8) |
          ((bytes(o + 2) & 0xff) << 16) |
          ((bytes(o + 3) & 0xff) << 24)

      i += 1

  // Pure: both word arrays are frozen, so an output is a value, shared freely between the
  // hasher's stack and the parent nodes built from it.
  private final class Output
    ( val inputChainingValue: Array[Int]^{},
      val blockWords:         Array[Int]^{},
      val counter:            Long,
      val blockLen:           Int,
      val flags:              Int )
  extends caps.Pure:

    // `compress` only reads its words, so the frozen arrays may cross as JVM arrays.
    private def compressed(counter: Long, flags: Int): scala.Array[Int]^ =
      compress
        ( Array.unsafeJvm(inputChainingValue), Array.unsafeJvm(blockWords), counter, blockLen,
          flags )

    def chainingValue(): Array[Int]^{} =
      val out = compressed(counter, flags)
      val cv = Array.allocate[Int](8)
      System.arraycopy(out, 0, cv.raw, 0, 8)
      Array.freeze(cv)

    // Interior scratch, as the block buffers are: the generic `Array.allocate`/`update` would
    // allocate reflectively and box every byte, which costs more than the hash itself.
    def rootOutputBytes(outLen: Int): Array[Byte]^{} =
      val result = Array.allocate[Byte](outLen)
      var blockCounter = 0L
      var pos = 0

      while pos < outLen do
        val words = compressed(blockCounter, flags | RootFlag)

        val take = math.min(2*OutLen, outLen - pos)
        var i = 0

        while i < take do
          result(pos + i) = (words(i/4) >>> (8*(i%4))).toByte
          i += 1

        pos += take
        blockCounter += 1

      // Fresh and never escaping before this point, so no writer can alias it.
      Array.freeze(result)

  private def parentOutput
    ( leftCv: Array[Int]^{}, rightCv: Array[Int]^{}, keyWords: Array[Int]^{}, flags: Int )
  :   Output =

    val blockWords = Array.allocate[Int](16)
    blockWords.place(leftCv, 0, 0, 8)
    blockWords.place(rightCv, 0, 8, 8)
    Output(keyWords, Array.freeze(blockWords), 0L, BlockLen, ParentFlag | flags)

  private def parentCv
    ( leftCv: Array[Int]^{}, rightCv: Array[Int]^{}, keyWords: Array[Int]^{}, flags: Int )
  :   Array[Int]^{} =

    parentOutput(leftCv, rightCv, keyWords, flags).chainingValue()

  private final class ChunkState
    ( keyWordsInit: Array[Int]^{}, var chunkCounter: Long, val flags: Int )
  extends caps.Mutable:
    // Cloning only reads the frozen key words.
    private var chainingValue: scala.Array[Int]^ = Array.unsafeJvm(keyWordsInit).clone()
    private var block:         scala.Array[Byte]^ = new scala.Array[Byte](BlockLen)

    var blockLen:         Int = 0
    var blocksCompressed: Int = 0

    def len: Int = BlockLen*blocksCompressed + blockLen

    private def startFlag: Int = if blocksCompressed == 0 then ChunkStart else 0

    update def update(input: Array[Byte]^{caps.any.rd}, start: Int, end: Int): Unit =
      // The window is copied out of, never into, so one named JVM view covers the whole call.
      val source = Array.unsafeJvm(input)
      var pos = start

      while pos < end do
        if blockLen == BlockLen then
          // Allocated only when a block actually compresses: a short input never does.
          val blockWords = new scala.Array[Int](16)
          wordsFromBytes(block, 0, blockWords)

          val out =
            compress(chainingValue, blockWords, chunkCounter, BlockLen, flags | startFlag)

          System.arraycopy(out, 0, chainingValue, 0, 8)
          blocksCompressed += 1
          java.util.Arrays.fill(block, 0.toByte)
          blockLen = 0

        val want = BlockLen - blockLen
        val take = math.min(want, end - pos)
        System.arraycopy(source, pos, block, blockLen, take)
        blockLen += take
        pos += take

    def output(): Output =
      val blockWords = Array.allocate[Int](16)
      wordsFromBytes(block, 0, blockWords.raw)

      val cv = Array.allocate[Int](8)
      System.arraycopy(chainingValue, 0, cv.raw, 0, 8)

      Output
        ( Array.freeze(cv),
          Array.freeze(blockWords),
          chunkCounter,
          blockLen,
          flags | startFlag | ChunkEnd )

  // The key words are frozen, so the hasher, its chunks and its outputs share them uncopied.
  private final class Hasher(keyWords: Array[Int]^{}, val flags: Int, lanes: Boolean)
  extends caps.Mutable:
    private var chunkState: ChunkState^ = ChunkState(keyWords, 0L, flags)
    // The stack of chaining values, one per level of the tree, so at most 54 deep; grown on
    // demand, since an input of one chunk — a key, a path, a short message — never pushes.
    private var cvStack: scala.Array[Array[Int]^{}]^ = new scala.Array[Array[Int]^{}](0)
    private var cvStackLen: Int = 0

    private update def pushStack(cv: Array[Int]^{}): Unit =
      if cvStackLen == cvStack.length then
        val bigger = new scala.Array[Array[Int]^{}]((cvStack.length*2).max(8).min(54))
        System.arraycopy(cvStack, 0, bigger, 0, cvStackLen)
        cvStack = bigger

      cvStack(cvStackLen) = cv
      cvStackLen += 1

    private update def popStack(): Array[Int]^{} =
      cvStackLen -= 1
      cvStack(cvStackLen)

    private update def addChunkCv(initialCv: Array[Int]^{}, initialTotal: Long): Unit =
      var cv = initialCv
      var totalChunks = initialTotal

      while (totalChunks & 1L) == 0L do
        cv = parentCv(popStack(), cv, keyWords, flags)
        totalChunks >>= 1

      pushStack(cv)

    update def update(data: Array[Byte]^{}): Unit = update(data, 0, data.length)

    // How many whole chunks of `remaining` bytes to compress together: those before the last
    // byte, which may end the root chunk, `Batch` at most, and none unless there are `Together`;
    // and never so many that the low word of a chunk's counter would carry into the high one.
    private def together(remaining: Int): Int =
      val whole = ((remaining - 1)/ChunkLen).min(Batch)
      val room = 0x100000000L - (chunkState.chunkCounter & 0xffffffffL)
      val count = room.min(whole.toLong).toInt
      if lanes && chunkState.len == 0 && count >= Together then count else 0

    update def update(input: Array[Byte]^{caps.any.rd}, start: Int, end: Int): Unit =
      var pos = start

      while pos < end do
        if chunkState.len == ChunkLen then
          val chunkCv = chunkState.output().chainingValue()
          val totalChunks = chunkState.chunkCounter + 1L
          addChunkCv(chunkCv, totalChunks)
          chunkState = ChunkState(keyWords, totalChunks, flags)

        val whole = together(end - pos)

        if whole > 0 then
          val counter = chunkState.chunkCounter

          val (cv0, cv1, cv2, cv3, cv4, cv5, cv6, cv7) =
            Blake3Lanes.chunks(input, pos, whole, keyWords, counter, flags)

          // Each chunk's chaining value joins the tree in order, as if compressed alone.
          cv0.iterate: chunk =>
            val chunkCv = Array.scribe[Int](8): scribe =>
              _ =>
                scribe.append(cv0.at(chunk))
                scribe.append(cv1.at(chunk).or(0))
                scribe.append(cv2.at(chunk).or(0))
                scribe.append(cv3.at(chunk).or(0))
                scribe.append(cv4.at(chunk).or(0))
                scribe.append(cv5.at(chunk).or(0))
                scribe.append(cv6.at(chunk).or(0))
                scribe.append(cv7.at(chunk).or(0))

            addChunkCv(chunkCv, counter + chunk.n0 + 1L)

          chunkState = ChunkState(keyWords, counter + whole, flags)
          pos += whole*ChunkLen
        else
          val want = ChunkLen - chunkState.len
          val take = math.min(want, end - pos)
          chunkState.update(input, pos, pos + take)
          pos += take

    update def complete(outLen: Int): Array[Byte]^{} =
      var current = chunkState.output()
      var i = cvStackLen

      while i > 0 do
        i -= 1
        current = parentOutput(cvStack(i), current.chainingValue(), keyWords, flags)

      current.rootOutputBytes(outLen)

  // BLAKE3 has one implementation, Soundness's own, so `Tuning.Simd` names it directly: the
  // provider must still offer BLAKE3, but its digestion is the one compressing in vectors.
  given hash: (hashing: Hashing { def blake3: Hashing.Function }, tuning: Tuning)
  =>  Hash in Blake3 =

    if tuning == Tuning.Simd then Hash(t"BLAKE3", t"HMAC-BLAKE3", lanes)
    else Hash(t"BLAKE3", t"HMAC-BLAKE3", hashing.blake3)

  private val lanes: Hashing.Function = new Hashing.Function:
    def digestion(): Digestion^ = Blake3.digestion()(using Tuning.Simd)

  // The pure-Scala BLAKE3 `Digestion`, used by the Soundness hashing provider.
  def digestion()(using tuning: Tuning): Digestion^ = new Digestion:
    private var hasher: Hasher^ = Hasher(Iv, 0, tuning == Tuning.Simd)
    update def append(bytes: Data): Unit = hasher.update(bytes)

    override update def append(array: Array[Byte]^{caps.any.rd}, start: Int, count: Int): Unit =
      hasher.update(array, start, start + count)

    update def digest(): Data = hasher.complete(OutLen)

  def hashOf(input: Array[Byte]^{}, length: Int = OutLen)(using tuning: Tuning)
  :   Array[Byte]^{} =

    val hasher: Hasher^ = Hasher(Iv, 0, tuning == Tuning.Simd)
    hasher.update(input)
    hasher.complete(length)

  def keyedHash(key: Array[Byte]^{}, input: Array[Byte]^{}, length: Int = OutLen)
    ( using tuning: Tuning )
  :   Array[Byte]^{} =

    if key.length != KeyLen then panic(m"BLAKE3 key must be $KeyLen bytes (got ${key.length})")

    val keyWords = Array.allocate[Int](8)
    // `wordsFromBytes` only reads its bytes.
    wordsFromBytes(Array.unsafeJvm(key), 0, keyWords.raw)

    val hasher: Hasher^ = Hasher(Array.freeze(keyWords), KeyedHashFlag, tuning == Tuning.Simd)
    hasher.update(input)
    hasher.complete(length)

  def deriveKey(context: Text, material: Array[Byte]^{}, length: Int = OutLen)
    ( using tuning: Tuning )
  :   Array[Byte]^{} =

    val ctxBytes = Array.unsafeFrozen(context.s.getBytes(StandardCharsets.UTF_8).nn)
    val ctxHasher: Hasher^ = Hasher(Iv, DeriveKeyContext, false)
    ctxHasher.update(ctxBytes)

    val ctxKey = ctxHasher.complete(KeyLen)
    val ctxKeyWords = Array.allocate[Int](8)
    wordsFromBytes(Array.unsafeJvm(ctxKey), 0, ctxKeyWords.raw)

    val matHasher: Hasher^ =
      Hasher(Array.freeze(ctxKeyWords), DeriveKeyMaterial, tuning == Tuning.Simd)

    matHasher.update(material)
    matHasher.complete(length)

sealed trait Blake3 extends Algorithm:
  type Bits = 256
