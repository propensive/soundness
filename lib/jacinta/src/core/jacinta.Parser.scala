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

import scala.compiletime.*
import scala.language.dynamics
import scala.language.experimental.pureFunctions
import scala.language.experimental.separationChecking
import scala.{caps, math}

import anticipation.*
import contingency.*
import denominative.*
import distillate.*
import hypotenuse.Bcd
import phalanx.*, simdBackends.adaptiveSimd
import prepositional.*
import proscenium.*
import rudiments.*
import vacuous.*
import zephyrine.*

private[jacinta] object Parser:
  // The number-array AST nodes are frozen arrays (frozen at their single build sites): the
  // arrays are filled once during the parse and never mutated after, and typing them
  // immutable keeps `Raw` free of stateful members under separation checking.
  private[jacinta] type Raw =
    ( Long | Int | Double | Bcd | String | Array[Any] |
      Array[Long] | Array[Int] |
      Boolean | Json.JsonNull.type | Unset )^{}

  private inline val NumZero       = 0
  private inline val NumInt        = 1
  private inline val NumAfterDot   = 2
  private inline val NumFrac       = 3
  private inline val NumAfterE     = 4
  private inline val NumAfterESign = 5
  private inline val NumExp        = 6

  // `parseArray` number-container modes (see comment on `parseArray`).
  private[jacinta] inline val ModeUndecided = 0
  private[jacinta] inline val ModeBoxed     = 1
  private[jacinta] inline val ModeBcdLong   = 2
  private[jacinta] inline val ModeBcdInt    = 3

  // ASCII bytes of the JSON keyword literals, packed little-endian: byte at
  // offset i goes into bits (i*8)..(i*8+7). Four-byte literals (`true`,
  // `null`) fit an `Int`; `false` spans 5 bytes and uses a `Long` whose
  // top 24 bits are unused (the parser reads exactly 5 bytes, so those
  // bits aren't loaded). Allows the keyword check to collapse from a
  // four-or-five-step `expect` chain into a single integer compare.
  //
  //   't' 'r' 'u' 'e'  → 0x65_75_72_74  (read LSB-first)
  //   'n' 'u' 'l' 'l'  → 0x6C_6C_75_6E
  //   'f' 'a' 'l' 's' 'e' (low 40 bits) → 0x0000_0065_736C_6166
  private inline val TrueWord  = 0x6575_7274
  private inline val NullWord  = 0x6C6C_756E
  private inline val FalseWord = 0x0000_0065_736C_6166L

  // The SWAR scans read eight bytes at a time through `zephyrine.Words` (its `load` is the
  // platform's word read: a byte-array view `VarHandle` on the JVM, shift-and-or on the
  // crosses) and classify the lanes with its masks.

  // How much of a string is scanned a word at a time before the rest is given to a loop over
  // lanes, and the least which that loop is given.
  private inline val VectorAfter   = 64
  private inline val VectorAtLeast = 32

  // What `plainNumber` returns for a number it leaves to the state machine: no packing has a
  // count of 0x7F nibbles.
  private inline val NotPlain = -1L

  // Eight spaces, as a word.
  private inline val IndentWord = 0x2020202020202020L

  // A string scan's stop bytes — quote, backslash, control, non-ASCII — in
  // one mask; zero means all eight bytes are plain string content.
  private inline def stringStops(word: Long): Long =
    Words.matches(word, Words.replicate('"')) | Words.matches(word, Words.replicate('\\')) |
      Words.below(word, Words.replicate(0x20)) | Words.nonAscii(word)

  // The same without the bytes beyond ASCII: `below` never flags a lane whose high bit is set,
  // and the lowest flagged lane stays exact, since only a flagged lane can borrow.
  private inline def contentStops(word: Long): Long =
    Words.matches(word, Words.replicate('"')) | Words.matches(word, Words.replicate('\\')) |
      Words.below(word, Words.replicate(0x20))

  // Immutable (frozen) so class methods can index it without a global-mutable uses clause.
  private val TenPow: Array[Double]^{} =
    Array.tabulate(23): i =>
      var p = 1.0
      var n = i
      while n > 0 do { p *= 10.0; n -= 1 }
      p

  // Byte-class table for `parseString`'s fast-scan loop. Entry `i` is
  // 1 when byte `i` keeps the scan going (printable ASCII other than
  // `"` and `\`), 0 when it ends it (`"`, `\`, any control byte, or
  // any byte ≥ 128 — UTF-8 continuation or lead). Single load + compare
  // per byte beats the three-compare chain
  // `b >= 32 && b != Quote && b != Backslash`. The 128–255 range stops
  // for the same reason the original signed-Byte `b >= 32` test did:
  // those bytes appear as negative when read as signed and need the
  // multi-byte UTF-8 decoder in `tail`, not the fast slice path.
  // Immutable (frozen) so class methods can index it without a global-mutable uses clause.
  private val StringScanContinue: Array[Byte]^{} =
    val arr = Array.allocate[Byte](256)
    var i = 0

    while i < 256 do
      arr(i) =
        if i >= 32 && i < 128 && i != 0x22 && i != 0x5C then 1.toByte else 0.toByte

      i += 1

    Array.freeze(arr)

  // One parser for each thread, lent to one parse at a time: a parse which begins while
  // another is in progress on the same thread (a `Json.Parsable` which itself reads JSON; an
  // input whose production does) is lent a parser of its own, and not the one in use.
  private[jacinta] object pool extends Reserve[Parser^{}]:
    protected def make(): Parser^ = new Parser

    // A parser holds its cursor for one parse: it is given back holding none.
    override protected def settle(parser: Parser^): Unit = parser.relinquish()

  def parse(source: Data, mode: Json.NumberMode, tuning: Json.Tuning): Raw raises Parse.Error =
    pool.lend: parser =>
      parser.tracking = false
      parser.resetData(source)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.parse()

  def parse(source: Data, holes: Boolean, mode: Json.NumberMode, tuning: Json.Tuning)
  :   Raw raises Parse.Error =

    pool.lend: parser =>
      parser.tracking = false
      parser.resetData(source)
      parser.holes = holes
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.parse()

  def parse(consume input: Iterator[Data]^, mode: Json.NumberMode, tuning: Json.Tuning)
    ( using Tactic[Parse.Error] )
  :   Raw =

    val parser = pool.take()

    try
      parser.tracking = false
      parser.resetIterator(input)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.parse()
    finally
      pool.give(parser)

  def parse
    ( consume input: Iterator[Data]^, holes: Boolean, mode: Json.NumberMode, tuning: Json.Tuning )
    ( using Tactic[Parse.Error] )
  :   Raw =

    val parser = pool.take()

    try
      parser.tracking = false
      parser.resetIterator(input)
      parser.holes = holes
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.parse()
    finally
      pool.give(parser)

  def parseTracked(source: Data, mode: Json.NumberMode, tuning: Json.Tuning)
  :   (Json.Ast, Json.PositionIndex) raises Parse.Error =

    pool.lend: parser =>
      parser.tracking = true
      parser.resetData(source)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      val raw = parser.parse()
      (Universal.cast[Json.Ast](raw), Json.PositionIndex(parser.rootIndex.nn))

  def parseTracked(consume input: Iterator[Data]^, mode: Json.NumberMode, tuning: Json.Tuning)
  ( using Tactic[Parse.Error] )
  :   (Json.Ast, Json.PositionIndex) =

    val parser = pool.take()

    try
      parser.tracking = true
      parser.resetIterator(input)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      val raw = parser.parse()
      (Universal.cast[Json.Ast](raw), Json.PositionIndex(parser.rootIndex.nn))
    finally
      pool.give(parser)

  def parse(consume input: (Stream[Data] over Credit)^, mode: Json.NumberMode, tuning: Json.Tuning)
    ( using Tactic[Parse.Error] )
  :   Raw =

    val parser = pool.take()

    try
      parser.tracking = false
      parser.resetStream(input)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      parser.parse()
    finally
      pool.give(parser)

  def parseTracked
    ( consume input: (Stream[Data] over Credit)^, mode: Json.NumberMode, tuning: Json.Tuning )
    ( using Tactic[Parse.Error] )
  :   (Json.Ast, Json.PositionIndex) =

    val parser = pool.take()

    try
      parser.tracking = true
      parser.resetStream(input)
      parser.holes = false
      parser.numberMode = mode
      parser.simd = tuning == Json.Tuning.Simd
      val raw = parser.parse()
      (Universal.cast[Json.Ast](raw), Json.PositionIndex(parser.rootIndex.nn))
    finally
      pool.give(parser)

  // The part of `source` between two of its cuts, the `index`th of one more part than there
  // are cuts, read by the parser of the thread which asks; `Fragment.Failed` if it is not
  // what a part of a JSON document may be.
  private[jacinta] def part
    ( source: Data, cuts: Scroll[Int], index: Int, mode: Json.NumberMode, tuning: Json.Tuning )
  :   Fragment =

    val start = if index == 0 then 0 else cuts(index - 1)
    val limit = if index == cuts.length then source.length else cuts(index)

    val fragment: Optional[Fragment] =
      safely:
        pool.lend: parser =>
          parser.tracking = false
          parser.resetData(source)
          parser.holes = false
          parser.numberMode = mode
          parser.simd = tuning == Json.Tuning.Simd
          parser.parseFragment(start, limit, index == 0)

    fragment.or(Fragment.Failed)

  // The parts joined, if they fit together.
  private[jacinta] def whole(parts: Scroll[Fragment]): Optional[Fragment.Whole] =
    safely:
      pool.lend(parser => new Fragment.Whole(parser.join(parts)))

  // The document read as the parts its cuts make of it, one after another, and joined: what
  // `Json.Parallelism` does with a thread for each part. `Unset` if any part or the join
  // fails, which the document's being invalid is one cause of.
  private[jacinta] def parseParts
    ( source: Data, cuts: Scroll[Int], mode: Json.NumberMode, tuning: Json.Tuning )
  :   Optional[Fragment.Whole] =

    val parts: Scroll[Fragment] = Scroll(cuts.length + 1)
    var failed = false

    (0.z thru cuts.length.z).each: index =>
      if !failed then
        val fragment = part(source, cuts, index.n0, mode, tuning)
        if fragment.valley.kind == Fragment.Broken then failed = true else parts.append(fragment)

    if failed then Unset else whole(parts)

// The parser is a stateful capability: one exclusive owner per instance (guaranteed by
// the per-thread pool), with every state-mutating method classified `update`. This unit
// is separation-checked; consumers (capture-checked only) interact through the exclusive
// reference the pool hands out.
// Public as a type — generated parsers hold a `Parser` in a local and read
// through its direct rim — but acquiring the instance behind a live read is
// sealed inside `Json.Reader.rawParser`, which only jacinta's own generated
// splices can reach; the pool and every reset entry point remain private.
final class Parser
extends caps.ExclusiveCapability, caps.Stateful, Cursor.Snapshot[Data, Byte]:
  import scala.annotation.switch
  import Json.Ast.AsciiByte.*
  import Json.Ast.{Issue, Position}

  import Parser.*

  protected[jacinta] var holes: Boolean = false

  // When true, the cursor is built with a line-feed-tracking `Lineation` so
  // `cursor.line` / `cursor.column` reflect real source coordinates, and the
  // parser emits a parallel `PositionIndex`.
  protected[jacinta] var tracking: Boolean = false

  // Storage shape `parseNumber` uses for each parsed JSON number. See
  // `Json.NumberMode` for semantics. Reset before each `parse()` call.
  protected[jacinta] var numberMode: Json.NumberMode = Json.NumberMode.Full

  // Whether a string which runs on beyond `VectorAfter` bytes is handed to a vector search:
  // `Json.Tuning.Simd`. Set before each parse.
  protected[jacinta] var simd: Boolean = false

  protected var arraySize:           Int = 16
  // Exclusive scratch arrays: element reads/writes go through DIRECT field paths only
  // (`chars(i) = x`) — binding one into a local would hide the parser for the rest of
  // the scope (see `reconcileLineation`).
  protected var chars:               scala.Array[Char]^ = new scala.Array(arraySize)
  protected var stringCursor:        Int = 0
  // The bytes of a string with escapes, as UTF-8 with each escape resolved (`richString`).
  private var scratch:               scala.Array[Byte]^ = new scala.Array(256)
  private var scratchCursor:         Int = 0
  // Whether the number which `plainNumber` last read had a point.
  private var plainPoint:            Boolean = false
  protected var arrayBufferId:       Int = -1
  protected val arrayBuffers:        Scroll[Scroll[Any]]       = Scroll()
  protected var bcdLongBufferId:     Int = -1
  protected val bcdLongBuffers:      Scroll[Scroll[Long]] = Scroll()
  protected var bcdIntBufferId:      Int = -1
  protected val bcdIntBuffers:       Scroll[Scroll[Int]] = Scroll()
  protected var indexBufferId:       Int = -1
  protected val indexBuffers:        Scroll[Scroll[Int]] = Scroll()

  // Finalised root-level position index produced by the previous `parse()`
  // call when `tracking` was on. Reset to `null` at the start of every parse.
  protected[jacinta] var rootIndex: Array[Int]^{} | Null = null

  // Small open-addressed cache of recently-seen object keys. Index is
  // `hash & (KeyCacheSize - 1)`; on a hash collision the existing entry is
  // overwritten. Persisted across parses (per-thread, since the parser
  // pool is `ThreadLocal`) so repeating JSON shapes hit the cache from
  // the first key onward. Only consulted on the fast ASCII path with no
  // escapes — escaped keys still go through `parseString`'s slow tail.
  // Small open-addressed object-key cache. Keys of up to 16 ASCII bytes are
  // packed losslessly into a pair of Longs (low = bytes 0–7, high = bytes
  // 8–15, both LSB-first, with trailing positions zero) — and since JSON
  // object keys can't contain `\0` (the parser fast-path rejects bytes
  // < 32), every distinct ASCII key produces a distinct (low, high) pair.
  // Lookup is then a pair of Long equality checks — *no* byte-by-byte
  // comparison, and *no* hash-collision false positives. Keys longer than
  // 16 cells (rare for typical record-shape JSON) bypass the cache and
  // allocate normally.
  private inline val KeyCacheSize = 256
  private inline val KeyCacheMaxBytes = 16
  private val keyCache:    scala.Array[String | Null]^ = new scala.Array(KeyCacheSize)
  private val keyCacheLow:  scala.Array[Long]^        = new scala.Array(KeyCacheSize)
  private val keyCacheHigh: scala.Array[Long]^       = new scala.Array(KeyCacheSize)

  update def resetData(input: Data): Unit =
    if tracking then
      import zephyrine.lineation.linefeedByte
      adopt(Cursor[Data](input))
    else
      import Lineation.untrackedData
      adopt(Cursor[Data](input))

    syncFrom()
    stringCursor = 0
    arrayBufferId = -1
    bcdLongBufferId = -1
    bcdIntBufferId = -1
    indexBufferId = -1
    rootIndex = null

  update def resetIterator(consume input: Iterator[Data]^): Unit =
    if tracking then
      import zephyrine.lineation.linefeedByte
      adopt(Cursor(input))
    else
      import Lineation.untrackedData
      adopt(Cursor(input))

    syncFrom()
    stringCursor = 0
    arrayBufferId = -1
    bcdLongBufferId = -1
    bcdIntBufferId = -1
    indexBufferId = -1
    rootIndex = null

  update def resetStream(consume input: (Stream[Data] over Credit)^): Unit =
    if tracking then
      import zephyrine.lineation.linefeedByte
      adopt(Cursor(input))
    else
      import Lineation.untrackedData
      adopt(Cursor(input))

    syncFrom()
    stringCursor = 0
    arrayBufferId = -1
    bcdLongBufferId = -1
    bcdIntBufferId = -1
    indexBufferId = -1
    rootIndex = null

  // ──────────────────────────────────────────────────────────────────────────
  // Substrate.

  // Block-scoped cursor reads: each is a plain (non-inline) method so callers get no
  // synthesized receiver binder, and the binding inside hides the parser only for the
  // remainder of the helper body — i.e. nothing (see `reconcileLineation`).
  private update def cursorLine: Int =
    val current = cursor
    current.line.n1

  private update def cursorColumn: Int =
    val current = cursor
    current.column.n1

  private update def cursorPosition: Long =
    val current = cursor
    current.position.n0.toLong

  // A tracked parse catches the cursor's lineation up before each refill, while the
  // consumed bytes can still be walked (`Cursor.Snapshot`).
  protected update def reconcile(): Unit = if tracking then reconcileLineation()
  protected update def resynced(): Unit = ()

  protected update def errorAt(issue: Issue, start: Optional[Cursor.Mark] = Unset)
    ( using Tactic[Parse.Error] )
  :   Nothing =

    syncTo()
    val end = cursorPosition.toInt
    val offset: Optional[Int] = start.let(_.absolute.toInt)
    val length: Optional[Int] = start.let: mark => end - mark.absolute.toInt
    abort(Parse.Error(Json.Ast, Position(0, end, offset = offset, length = length), issue))

  // A `Region` is just a `Cursor.Mark` (an absolute `Long` position). With
  // the single-buffer model there's no need to remember the starting block
  // for boundary detection.
  type Region = Cursor.Mark

  // A mark is branded with the hold which made it (`Cursor.Mark in held.type`), and is read
  // only where that hold is in scope; `errorAt` takes any mark, since it reads only its
  // position.
  protected update def begin()(using held: Cursor.Held): Cursor.Mark in held.type =
    syncTo()
    val current = cursor
    current.mark(using held)

  protected update def slice(using held: Cursor.Held)(start: Cursor.Mark in held.type): String =
    syncTo()
    val current = cursor
    val end = current.mark(using held)

    current.slice(start, end): (storage, off, len) =>
      val arr = Universal.cast[scala.Array[Byte]](storage)
      new String(arr, off, len, java.nio.charset.StandardCharsets.ISO_8859_1)

  protected update def appendRegionToBuffer(using held: Cursor.Held)
    ( start: Cursor.Mark in held.type )
  :   Unit =

    syncTo()

    // Two phases: measure the region first (cursor work, block-scoped), then grow the
    // string buffer (parser work), then copy through pre-read locals — the slice lambda
    // itself may not touch parser state (see `reconcileLineation`).
    val end =
      locally:
        val current = cursor
        current.mark(using held)

    val len = (end.absolute - start.absolute).toInt

    if len > 0 then
      val copied =
        locally:
          val current = cursor

          current.slice(start, end): (storage, off, len2) =>
            val arr = Universal.cast[scala.Array[Byte]](storage)
            val tmp = new scala.Array[Char](len2)
            var i = 0

            while i < len2 do
              tmp(i) = (arr(off + i) & 0xFF).toChar
              i += 1

            tmp

      ensureStringSpace(len)
      System.arraycopy(copied, 0, chars, stringCursor, len)
      stringCursor += len

  // BOM probing runs once per parse, and almost no JSON inputs actually
  // start with one. The fast path peeks the first byte directly from the
  // parser-local snapshot — if it isn't `0xEF` (the BOM lead byte), no
  // valid BOM is possible and we return immediately, skipping the
  // `cursor.hold` token allocation, the mark/cue, and the
  // `syncTo`/`syncFrom` round-trip. The slow path retains full BOM
  // semantics (including rolling back if only the first byte matches).
  protected update def bom(): Unit =
    if !more || peek != (-17).toByte then return

    // Block-scoped like `reconcileLineation`, with parser state read before the cursor
    // binding and one binding used throughout (each cursor access through `this` would
    // re-hide the parser from the next statement). The first line is `syncTo()` inlined
    // against the binding.
    locally:
      val parserPos = pos
      val current = cursor
      current.unsafeAdvanceBy(parserPos - current.unsafePos(using Unsafe))(using Unsafe)

      current.hold:
        val mk = current.mark

        // The cursor is over bytes, so each operand is a byte.
        def holds(byte: Int): Boolean =
          current.more && Universal.cast[Byte](current.unsafeDatum(using Unsafe)) == byte.toByte

        val bom = holds(-17) && { current.next(); holds(-69) } && { current.next(); holds(-65) }

        if bom then current.next() else current.cue(mk)

    syncFrom()

  // The action names `this` in its capture set (the documented escape hatch for
  // capture-polymorphic arguments), and receives the hold token contextually — the
  // parser no longer round-trips it through a field, which cursor-scope hiding forbids.
  protected update def holding[result](action: Cursor.Held ?->{caps.any, this} result): result =
    syncTo()
    // The action captures the parser, whose cursor is the held receiver — legitimate
    // single-threaded reentrancy (parser methods inside a hold use the cursor through
    // the parser), which the hidden-set check cannot see. Sealed before the cursor
    // binding hides the parser: the audited rim.
    val act: Cursor.Held -> result =
      // [by-name-receiver] hold action captures parser owning the held cursor
      caps.unsafe.unsafeAssumePure: (held: Cursor.Held) => action(using held)

    val current = cursor
    current.hold(act(summon[Cursor.Held]))

  // ──────────────────────────────────────────────────────────────────────────
  // String buffer plumbing (unchanged).

  protected update def resetString(): Unit = stringCursor = 0

  protected update def ensureStringSpace(n: Int): Unit =
    while stringCursor + n > arraySize do arraySize *= 2

    if chars.length < arraySize then
      val newArr = new scala.Array[Char](arraySize)
      System.arraycopy(chars, 0, newArr, 0, stringCursor)
      chars = newArr

  protected update def appendChar(char: Char): Unit =
    if stringCursor == arraySize then
      arraySize *= 2
      val newArray = new scala.Array[Char](arraySize)
      System.arraycopy(chars, 0, newArray, 0, stringCursor)
      chars = newArray

    chars(stringCursor) = char
    stringCursor += 1

  protected update def getString(): String = String(chars, 0, stringCursor)

  protected update def getArrayBuffer(): Scroll[Any] =
    arrayBufferId += 1

    if arrayBuffers.length <= arrayBufferId then
      val newBuffer = Scroll[Any]()
      arrayBuffers.append(value = newBuffer)
      newBuffer
    else
      val buffer = arrayBuffers(arrayBufferId)
      buffer.clear()
      buffer

  protected inline update def relinquishArrayBuffer(): Unit = arrayBufferId -= 1

  protected update def getBcdLongBuffer(): Scroll[Long] =
    bcdLongBufferId += 1

    if bcdLongBuffers.length <= bcdLongBufferId then
      val newBuffer = Scroll[Long]()
      bcdLongBuffers.append(value = newBuffer)
      newBuffer
    else
      val buffer = bcdLongBuffers(bcdLongBufferId)
      buffer.clear()
      buffer

  protected inline update def relinquishBcdLongBuffer(): Unit = bcdLongBufferId -= 1

  // Decode a single-Long BCD value to its scalar `JsonNumber` form for storage
  // in a boxed (`Array[Any]^{}`) array: a `Long` if it is an exact integer that
  // fits, else a `Double`. A boxed array must never hold a raw packed BCD-Long —
  // its bits are `sign | count | nibbles`, not the numeric value, so
  // `Json.Ast.double`/`long` (which treat a bare `Long` node as numeric) would
  // misread it (see #1576).
  protected def decodeBcdLongToScalar(value: Long): Any =
    val text = Bcd.bcdLongText(value)

    Numerals.long(text.tt)(java.lang.Double.parseDouble(text))

  protected update def getBcdIntBuffer(): Scroll[Int] =
    bcdIntBufferId += 1

    if bcdIntBuffers.length <= bcdIntBufferId then
      val newBuffer = Scroll[Int]()
      bcdIntBuffers.append(value = newBuffer)
      newBuffer
    else
      val buffer = bcdIntBuffers(bcdIntBufferId)
      buffer.clear()
      buffer

  protected inline update def relinquishBcdIntBuffer(): Unit = bcdIntBufferId -= 1

  protected update def getIndexBuffer(): Scroll[Int] =
    indexBufferId += 1

    if indexBuffers.length <= indexBufferId then
      val newBuffer = Scroll[Int]()
      indexBuffers.append(value = newBuffer)
      newBuffer
    else
      val buffer = indexBuffers(indexBufferId)
      buffer.clear()
      buffer

  protected inline update def relinquishIndexBuffer(): Unit = indexBufferId -= 1

  // Assemble a composite (array or object) descriptor in `indexOut`. `scratch`
  // holds the concatenated entry descriptors back-to-back (an entry is a
  // child for arrays, or `[keyLine, keyColumn, keyLength, value descriptor]`
  // for objects). `ends(i)` is the position in `scratch` immediately after
  // the i-th entry, so the i-th entry's size is `ends(i) - ends(i-1)`.
  protected update def emitCompositeDescriptor
    ( indexOut:    Scroll[Int],
      scratch:     Scroll[Int],
      ends:        Scroll[Int],
      startLine:   Int,
      startColumn: Int,
      startMark:   Long )
  :   Unit =

    syncTo()
    val n = ends.length
    val sourceLength = (cursorPosition - startMark).toInt
    val sizeSlot = indexOut.length

    indexOut.append(0)
    indexOut.append(startLine)
    indexOut.append(startColumn)
    indexOut.append(sourceLength)
    indexOut.append(n)

    val headerSize = 5 + n
    var i = 0

    while i < n do
      val childStart = if i == 0 then 0 else ends(i - 1)
      indexOut.append(headerSize + childStart)
      i += 1

    indexOut.append(scratch)
    indexOut(sizeSlot) = indexOut.length - sizeSlot

  // ──────────────────────────────────────────────────────────────────────────
  // Parser body (unchanged from the previous abstract base).

  protected inline update def must()(using Tactic[Parse.Error]): Byte =
    if more then peek else errorAt(Issue.PrematureEnd)

  protected inline update def next()(using Tactic[Parse.Error]): Byte =
    advance()
    if more then peek else errorAt(Issue.PrematureEnd)

  // The rest of a long plain string, as a loop over lanes, whose signed `byte < ' '` is true
  // of the bytes from 0x80 as well as of the control characters. It is a method of its own,
  // and not part of `scanEnd`, because a loop's type is only known once its lambda has been
  // read, which is not until an `inline` method that holds it has been inlined.
  private def longStringEnd(start: Int, limit: Int): Int =
    val found: Optional[Ordinal] =
      Region.over[Data, Optional[Ordinal]]
        ( Universal.cast[scala.Array[Byte]](cells), start, limit ): window =>
        extent => window.simd(extent): byte => (byte == '"' || byte == '\\' || byte < ' ').first

    found.lay(limit)(start + _.n0)

  // Where a string's content stops in `cells[start, limit)`, or `limit` if it does not. With
  // `ascii`, it is the plain content: the stop is the first quote, backslash, control or
  // non-ASCII byte. Without, bytes beyond ASCII are content too. The first `VectorAfter` bytes
  // are scanned a word at a time, which is quickest for the short strings that most are; a
  // string which runs on beyond them is handed to a loop over lanes.
  private inline def scanEnd(start: Int, limit: Int, inline ascii: Boolean): Int =
    var i = start
    var scanning = true
    val near = math.min(limit, start + VectorAfter)

    while scanning && i <= near - 8 do
      val word: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), i)
      val stops = if ascii then stringStops(word) else contentStops(word)

      if stops == 0L then i += 8
      else
        i += java.lang.Long.numberOfTrailingZeros(stops) >> 3
        scanning = false

    if scanning then
      if simd && limit - i >= VectorAtLeast then
        i = if ascii then longStringEnd(i, limit) else longContentEnd(i, limit)
      else
        while scanning && i <= limit - 8 do
          val word: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), i)
          val stops = if ascii then stringStops(word) else contentStops(word)

          if stops == 0L then i += 8
          else
            i += java.lang.Long.numberOfTrailingZeros(stops) >> 3
            scanning = false

        // `i` stays within `[start, limit)`, which is within the window.
        if scanning then
          while i < limit && {
            if ascii then StringScanContinue.readUnchecked(cells(i) & 0xFF) != 0
            else
              val byte = cells(i)
              byte != Quote && byte != Backslash && (byte < 0 || byte >= Space)
          }
          do i += 1

    i

  private inline def stringEnd(start: Int, limit: Int): Int = scanEnd(start, limit, true)
  private def contentEnd(start: Int, limit: Int): Int = scanEnd(start, limit, false)

  // The rest of a long string whose bytes beyond ASCII are content: `byte >= 0` keeps them
  // out of the signed `byte < ' '`.
  private def longContentEnd(start: Int, limit: Int): Int =
    val found: Optional[Ordinal] =
      Region.over[Data, Optional[Ordinal]]
        ( Universal.cast[scala.Array[Byte]](cells), start, limit ): window =>
        extent =>
          window.simd(extent): byte =>
            (byte == '"' || byte == '\\' || byte >= 0 && byte < ' ').first

    found.lay(limit)(start + _.n0)

  private inline def hexDigit(byte: Byte): Int =
    if byte >= Num0 && byte <= Num9 then byte - Num0
    else if byte >= LowerA && byte <= LowerF then byte - LowerA + 10
    else if byte >= UpperA && byte <= UpperF then byte - UpperA + 10
    else -1

  // Copies `cells[from, to)` onto the end of the scratch bytes.
  private update def appendBytes(from: Int, to: Int): Unit =
    val length = to - from

    if length > 0 then
      ensureScratchSpace(length)
      System.arraycopy(cells, from, scratch, scratchCursor, length)
      scratchCursor += length

  private update def appendByte(byte: Int): Unit =
    ensureScratchSpace(1)
    scratch(scratchCursor) = byte.toByte
    scratchCursor += 1

  private update def ensureScratchSpace(count: Int): Unit =
    if scratchCursor + count > scratch.length then
      var size = scratch.length*2
      while scratchCursor + count > size do size *= 2
      val larger = new scala.Array[Byte](size)
      System.arraycopy(scratch, 0, larger, 0, scratchCursor)
      scratch = larger

  // A string which is not plain ASCII, but which closes inside the window: `stop` is where
  // `stringEnd` stopped, at a byte beyond ASCII or a backslash. A string with no escape is
  // decoded straight from the window. Otherwise the runs between its escapes are found a vector
  // at a time and copied as they are, each escape is written as the UTF-8 of what it stands
  // for, and the whole is decoded once; the JDK's decoder does that, vectorized, and writes
  // U+FFFD for bytes which are not UTF-8. It leaves `pos` after the closing quote, or, for
  // anything it will not decide (the window's end, a control character, an escape which is
  // not well formed or is half of a surrogate pair), leaves `pos` alone and returns `null`,
  // and the general path, which reads across windows and reports errors, begins again.
  private update def richString(start: Int, stop: Int, limit: Int): String | Null =
    var i = contentEnd(stop, limit)

    if i < limit && cells(i) == Quote then
      pos = i + 1
      new String(cells, start, i - start, java.nio.charset.StandardCharsets.UTF_8)
    else
      scratchCursor = 0
      var from = start
      var state = 0 // 0 while reading, 1 once closed, 2 to give up

      while state == 0 do
        if i >= limit then state = 2
        else
          appendBytes(from, i)
          val byte = cells(i)

          if byte == Quote then state = 1
          else if byte != Backslash || i + 1 >= limit then state = 2
          else
            val escape = cells(i + 1)

            if escape == LowerU then
              if i + 6 > limit then state = 2
              else
                val point =
                  hexDigit(cells(i + 2)) << 12 | hexDigit(cells(i + 3)) << 8 |
                    hexDigit(cells(i + 4)) << 4 | hexDigit(cells(i + 5))

                if point < 0 || point >= 0xD800 && point < 0xE000 then state = 2
                else
                  if point < 0x80 then appendByte(point)
                  else if point < 0x800 then
                    appendByte(0xC0 | point >> 6)
                    appendByte(0x80 | point & 0x3F)
                  else
                    appendByte(0xE0 | point >> 12)
                    appendByte(0x80 | point >> 6 & 0x3F)
                    appendByte(0x80 | point & 0x3F)

                  i += 6
            else
              val char: Int = (escape: @switch) match
                case Quote     => '"'
                case Slash     => '/'
                case Backslash => '\\'
                case LowerB    => '\b'
                case LowerF    => '\f'
                case LowerN    => '\n'
                case LowerR    => '\r'
                case LowerT    => '\t'
                case _         => -1

              if char < 0 then state = 2
              else
                appendByte(char)
                i += 2

            if state == 0 then
              from = i
              i = contentEnd(i, limit)

      if state == 1 then
        pos = i + 1
        new String(scratch, 0, scratchCursor, java.nio.charset.StandardCharsets.UTF_8)
      else
        null

  private update def skip(): Unit =
    while
      more && {
        val ch = peek
        // One comparison for the common non-whitespace byte; the full test
        // only for bytes at or below the space character.
        ch <= Space && (ch == Space || ch == Tab || ch == Newline || ch == Return)
      }
    do
      // A line break is most often followed by indentation: the spaces among the next eight
      // bytes are passed over as one word. The word differs from eight spaces first in its
      // first byte which is not a space, and not at all (64 trailing zeros) if all are.
      if peek == Newline && pos + 9 <= bufEnd then
        val word: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), pos + 1)
        pos += 1 + (java.lang.Long.numberOfTrailingZeros(word ^ IndentWord) >> 3)
      else
        advance()

  private update def fromHex(ch: Byte)(using Tactic[Parse.Error]): Int =
    if ch <= Num9 && ch >= Num0 then ch - Num0
    else if ch <= UpperF && ch >= UpperA then ch - UpperA + 10
    else if ch <= LowerF && ch >= LowerA then ch - LowerA + 10
    else errorAt(Issue.ExpectedHexDigit(ch.toChar))

  private update def parseUnicode()(using Tactic[Parse.Error]): Char =
    var acc = fromHex(next()) << 12
    acc |= fromHex(next()) << 8
    acc |= fromHex(next()) << 4
    acc |= fromHex(next())
    acc.toChar

  private update def parseString()(using Tactic[Parse.Error]): String =
    // Buffer-local fast path, as `directString`: a plain-ASCII string that
    // closes inside the current window is materialized straight from the
    // local snapshot — no marks, no hold, no cursor sync — scanning eight
    // bytes per step. Falls back (without moving) for escapes, control or
    // non-ASCII cells, and the window's end.
    val start = pos
    val limit = bufEnd
    val i = stringEnd(start, limit)

    if i < limit && cells(i) == Quote then
      val out = new String(cells, start, i - start, java.nio.charset.StandardCharsets.ISO_8859_1)
      pos = i + 1
      out
    else
      val rich = if i < limit then richString(start, i, limit) else null
      if rich != null then rich else parseStringGeneral()

  private update def parseStringGeneral()(using Tactic[Parse.Error]): String = holding:
    val region = begin()

    // Fast scan for plain printable ASCII that needs no escape handling.
    // The 256-entry `StringScanContinue` table collapses the three
    // comparisons (`>= 32`, `!= "`, `!= \`) into a single load + compare.
    while more && StringScanContinue.readUnchecked(peek & 0xFF) != 0 do advance()

    // Span from the string token's opening quote (one byte before the
    // content region) — see `tail`.
    if !more
    then errorAt(Issue.PrematureEnd, Cursor.Mark.unsafeAt(region.absolute - 1)(using Unsafe))

    if peek == Quote then slice(region).also(advance()) else tail(region)

  // Like `parseString`, but routes the no-escape result through `keyCache`.
  // The key's bytes are packed losslessly into a `(packedLow, packedHigh)`
  // Long pair *after* the scan, inside the `cursor.slice` callback where
  // the byte array is directly addressable — this keeps the per-byte
  // inner loop identical to `parseString` (no hash/packing overhead per
  // byte) and confines the cache work to a single per-key step.
  //
  // Every distinct ≤16-byte ASCII key produces a distinct (low, high)
  // pair (JSON keys can't contain `\0`, so trailing-zero padding can't
  // alias another key), so the lookup needs only two Long equality
  // checks — no byte-by-byte comparison and no hash-collision false
  // positives. Keys longer than 16 bytes bypass the cache.
  private update def parseObjectKey()(using Tactic[Parse.Error]): String =
    // Buffer-local fast path, as `directKeyName`: scan to the closing quote
    // within the current window and probe the intern cache straight from
    // the local snapshot; the general path (marks + slice) handles escapes
    // and window-crossing keys. The cache arrays are indexed through direct
    // field paths only — binding one to a local would hide the parser (see
    // `reconcileLineation`).
    val start = pos
    val limit = bufEnd
    val i = stringEnd(start, limit)

    if i < limit && cells(i) == Quote then
      val length = i - start

      if length <= KeyCacheMaxBytes && length > 0 then
        val packedLow = packBytes(cells, start, math.min(length, 8))
        val packedHigh = if length > 8 then packBytes(cells, start + 8, length - 8) else 0L

        val index = ((packedLow.toInt ^ (packedLow >>> 32).toInt) ^
          (packedHigh.toInt ^ (packedHigh >>> 32).toInt)) & (KeyCacheSize - 1)

        val cached = keyCache(index)
        pos = i + 1

        if cached != null && keyCacheLow(index) == packedLow && keyCacheHigh(index) == packedHigh
        then cached
        else
          val fresh =
            new String(cells, start, length, java.nio.charset.StandardCharsets.ISO_8859_1)

          keyCache(index) = fresh
          keyCacheLow(index) = packedLow
          keyCacheHigh(index) = packedHigh
          fresh
      else
        val out = new String(cells, start, length, java.nio.charset.StandardCharsets.ISO_8859_1)
        pos = i + 1
        out
    else
      parseObjectKeyGeneral()

  private update def parseObjectKeyGeneral()(using Tactic[Parse.Error]): String = holding:
    val region = begin()

    while more && StringScanContinue.readUnchecked(peek & 0xFF) != 0 do advance()

    // Span from the string token's opening quote (one byte before the
    // content region) — see `tail`.
    if !more
    then errorAt(Issue.PrematureEnd, Cursor.Mark.unsafeAt(region.absolute - 1)(using Unsafe))

    if peek != Quote then tail(region)
    else
      // Parser state used inside the cursor block is read into locals first; the
      // cursor is bound once and hides the parser for the rest of the block (see
      // `reconcileLineation`). The `val` array fields alias the same storage, so the
      // key-cache writes inside the slice lambda land in the parser's caches.
      val parserPos = pos
      val kc        = keyCache
      val kcLow     = keyCacheLow
      val kcHigh    = keyCacheHigh

      val out =
        locally:
          val current = cursor
          current.unsafeAdvanceBy(parserPos - current.unsafePos(using Unsafe))(using Unsafe)
          val end = current.mark

          current.slice(region, end): (storage, off, len) =>
            val arr = Universal.cast[scala.Array[Byte]](storage)

            if len > KeyCacheMaxBytes then
              new String(arr, off, len, java.nio.charset.StandardCharsets.ISO_8859_1)
            else
              val packedLow  = packBytes(arr, off, math.min(len, 8))
              val packedHigh = if len > 8 then packBytes(arr, off + 8, len - 8) else 0L

              val idx        = ((packedLow.toInt ^ (packedLow >>> 32).toInt) ^
                (packedHigh.toInt ^ (packedHigh >>> 32).toInt)) & (KeyCacheSize - 1)

              val cached     = kc(idx)

              if cached != null && kcLow(idx) == packedLow && kcHigh(idx) == packedHigh
              then cached
              else
                val fresh = new String(arr, off, len, java.nio.charset.StandardCharsets.ISO_8859_1)
                kc(idx)     = fresh
                kcLow(idx)  = packedLow
                kcHigh(idx) = packedHigh
                fresh

      advance()
      out

  // Pack up to 8 bytes from `arr[off..off+n)` into a Long, LSB-first
  // (byte at offset `i` goes to bit position `i*8`). Bytes beyond `n` are
  // zero — combined with the fact that JSON keys can't contain `\0`,
  // this means two distinct byte sequences of length ≤ 8 always pack to
  // distinct Longs.
  private inline update def packBytes(arr: scala.Array[Byte], off: Int, n: Int): Long =
    var out: Long = 0L
    var i = 0

    while i < n do
      out = out | ((arr(off + i) & 0xFFL) << (i << 3))
      i += 1

    out

  private update def tail(using tactic: Tactic[Parse.Error], held: Cursor.Held)
    ( start: Cursor.Mark in held.type )
  :   String =

    resetString()
    appendRegionToBuffer(start)

    // `start` marks the string *content* (it doubles as the slice region), but
    // error spans must cover the whole string token from its opening quote —
    // one byte earlier. A synthesized mark is safe here: `errorAt` only reads
    // its absolute position.
    val token: Cursor.Mark = Cursor.Mark.unsafeAt(start.absolute - 1)(using Unsafe)
    var continue = true

    while continue do
      if !more then errorAt(Issue.PrematureEnd, token)
      val ch = peek

      ch match
        case Quote =>
          continue = false

        case Tab | Newline | Return =>
          errorAt(Issue.InvalidWhitespace, token)

        case Backslash =>
          advance()
          if !more then errorAt(Issue.PrematureEnd, token)

          (peek: @switch) match
            case Quote     => appendChar('"')
            case Slash     => appendChar('/')
            case Backslash => appendChar('\\')
            case LowerB    => appendChar('\b')
            case LowerF    => appendChar('\f')
            case LowerN    => appendChar('\n')
            case LowerR    => appendChar('\r')
            case LowerT    => appendChar('\t')
            case LowerU    => appendChar(parseUnicode())
            case bad       => errorAt(Issue.IncorrectEscape(bad.toChar), token)

        case _ =>
          if ch == 0 && holes then appendChar('\u0000')
          else ((ch >> 5): @switch) match
            case 0                 => errorAt(Issue.NotEscaped(ch.toChar), token)
            case 1 | 2 | 3 | 4 | 5 => appendChar(ch.toChar)

            case _ =>
              if (ch & 0xE0) == 0xC0 then
                var char: Int = (ch & 0x1F) << 6
                char |= next() & 0x3F
                appendChar(char.toChar)
              else if (ch & 0xF0) == 0xE0 then
                var char: Int = (ch & 0x0F) << 12
                char |= (next() & 0x3F) << 6
                char |= next() & 0x3F
                appendChar(char.toChar)
              else if (ch & 0xF8) == 0xF0 then
                var char: Int = (ch & 0x07) << 18
                char |= (next() & 0x3F) << 12
                char |= (next() & 0x3F) << 6
                char |= next() & 0x3F
                // Beyond the basic plane: a `Char` holds 16 bits, so the code point is
                // written as its surrogate pair.
                val supplementary = char - 0x10000
                appendChar((0xD800 + (supplementary >> 10)).toChar)
                appendChar((0xDC00 + (supplementary & 0x3FF)).toChar)

      if continue then advance()

    advance()
    getString()

  protected inline update def expect(byte: Byte, issue: Issue)(using Tactic[Parse.Error]): Unit =
    if next() != byte then errorAt(issue)

  private update def parseFalse()(using Tactic[Parse.Error]): false =
    // Fast path: 5 bytes available in the local buffer. Pack them into a
    // Long and compare against `FalseWord` in one step. Falls back to the
    // byte-by-byte `expect` chain only at a buffer boundary.
    if pos + 5 <= bufEnd then
      val word: Long =
        (cells(pos)     & 0xFFL) |
          ((cells(pos + 1) & 0xFFL) <<  8) |
          ((cells(pos + 2) & 0xFFL) << 16) |
          ((cells(pos + 3) & 0xFFL) << 24) |
          ((cells(pos + 4) & 0xFFL) << 32)

      if word != FalseWord then errorAt(Issue.ExpectedFalse)
      pos += 5
      false
    else
      expect(LowerA, Issue.ExpectedFalse)
      expect(LowerL, Issue.ExpectedFalse)
      expect(LowerS, Issue.ExpectedFalse)
      expect(LowerE, Issue.ExpectedFalse)
      advance()
      false

  private update def parseTrue()(using Tactic[Parse.Error]): true =
    if pos + 4 <= bufEnd then
      val word: Int =
        (cells(pos)     & 0xFF) |
          ((cells(pos + 1) & 0xFF) <<  8) |
          ((cells(pos + 2) & 0xFF) << 16) |
          ((cells(pos + 3) & 0xFF) << 24)

      if word != TrueWord then errorAt(Issue.ExpectedTrue)
      pos += 4
      true
    else
      expect(LowerR, Issue.ExpectedTrue)
      expect(LowerU, Issue.ExpectedTrue)
      expect(LowerE, Issue.ExpectedTrue)
      advance()
      true

  private update def parseNull()(using Tactic[Parse.Error]): Json.JsonNull.type =
    if pos + 4 <= bufEnd then
      val word: Int =
        (cells(pos)     & 0xFF) |
          ((cells(pos + 1) & 0xFF) <<  8) |
          ((cells(pos + 2) & 0xFF) << 16) |
          ((cells(pos + 3) & 0xFF) << 24)

      if word != NullWord then errorAt(Issue.ExpectedNull)
      pos += 4
      Json.JsonNull
    else
      expect(LowerU, Issue.ExpectedNull)
      expect(LowerL, Issue.ExpectedNull)
      expect(LowerL, Issue.ExpectedNull)
      advance()
      Json.JsonNull

  // A number of the common shape, read straight from the window with nothing but locals:
  // digits, then perhaps a point and more digits, of no more than fourteen nibbles in all,
  // ended inside the window by a byte which could not continue a number. `first` is its first
  // digit, which `pos` is just beyond. It is returned as the unsigned single-`Long` BCD
  // packing, with `pos` after it and `plainPoint` saying whether it had a point. Anything else
  // (an exponent, a fifteenth nibble, a digit after a leading zero, a point with no digit
  // after it, the window's end) is `NotPlain`, and `pos` is not moved: the state machine in
  // `parseNumber`, which reads across windows and reports the errors, takes it from there.
  private update def plainNumber(first: Int): Long =
    val limit = bufEnd
    var i = pos
    var packed: Long = first.toLong
    var count: Int = 1
    var point: Boolean = false
    var plain: Boolean = true

    // `i` stays within `[pos, limit)`, which is within the window.
    if first != 0 then
      while i < limit && count < 14 && { val digit = cells(i) - Num0; digit >= 0 && digit <= 9 }
      do
        packed = (packed << 4) | (cells(i) & 0xF).toLong
        count += 1
        i += 1

    if i < limit && cells(i) == Period && count < 14 then
      // "0.5" keeps no nibble for its zero, as in `parseNumber`.
      if first == 0 then count = 0
      packed = (packed << 4) | 0xAL
      count += 1
      i += 1
      point = true
      val fraction = i

      while i < limit && count < 14 && { val digit = cells(i) - Num0; digit >= 0 && digit <= 9 }
      do
        packed = (packed << 4) | (cells(i) & 0xF).toLong
        count += 1
        i += 1

      if i == fraction then plain = false

    if i >= limit then plain = false
    else
      val after = cells(i)

      if after == LowerE || after == UpperE || after == Period || after >= Num0 && after <= Num9
      then plain = false

    if plain then
      pos = i
      plainPoint = point
      Bcd.packBcdLong(packed, count, false)
    else
      NotPlain

  private update def parseNumber(first: Int, negative: Boolean, bcdOnly: Boolean = false)
    ( using Tactic[Parse.Error] )
  :   Double | Long | Bcd =

    var content: Long = first.toLong
    var nibbles: Int = 1
    var bcdValid: Boolean = true
    var floating: Boolean = false
    var continue: Boolean = true
    var state: Int = if first == 0 then NumZero else NumInt
    // Null-free: `| Null` would erase the Unscoped classifier of the union's capture.
    // `bcdValid` guards every use, matching the parser's cursor-field idiom.
    var bcdBuilder: Bcd.Builder^ = Universal.cast[Bcd.Builder^](null)

    // When the in-Long fast path overflows (the 16th nibble is about to be
    // appended), behavior depends on `numberMode`:
    //   - Full   : seed a `Bcd.Builder` with the existing 15 nibbles plus the
    //              overflowing one and continue accumulation there. Preserves
    //              full precision; one heap allocation per overflowing number.
    //   - Bcd    : drop the overflowing nibble and continue scanning the
    //              number's remaining digits without recording them. The
    //              accumulator stays the truncated first 15 nibbles. No
    //              heap allocation.
    //   - Double : same drop-on-overflow behavior as `Bcd`; the construction
    //              site then derives a `Double` from the truncated nibbles.
    inline def fallback(extraNibble: Int): Unit =
      if bcdOnly || numberMode == Json.NumberMode.Full then
        val b = new Bcd.Builder
        b.seedFromLong(content, nibbles)
        b.add(extraNibble)
        bcdBuilder = b
        bcdValid = false

    inline def appendNibble(n: Int): Unit =
      if bcdValid then
        if nibbles >= 15 then fallback(n)
        else
          content = (content << 4) | n.toLong
          nibbles += 1
      else
        bcdBuilder.add(n)

    inline def rewriteEAsNeg(): Unit =
      if bcdValid then content = (content & ~0xFL) | 0xCL else bcdBuilder.overwriteLast(0xC)

    val quick = plainNumber(first)

    if quick != NotPlain then
      content = quick & 0x00FF_FFFF_FFFF_FFFFL
      nibbles = Bcd.bcdLongNibbleCount(quick)
      floating = plainPoint
      state = if floating then NumFrac else NumInt
      continue = false

    while continue && more do
      val ch = peek

      (state: @switch) match
        case NumZero =>
          ch match
            case Period =>
              // Drop the leading "0" — it's redundant for "0.xxx" and the
              // BCD printer reinserts it on emit. Saves one nibble per such
              // input, which can shift a value from `Array[Long]` to the
              // tighter `Array[Int]` shape when it lands right at the
              // 7-nibble boundary.
              nibbles = 0
              appendNibble(0xA); floating = true; state = NumAfterDot; advance()

            case UpperE | LowerE =>
              appendNibble(0xB); floating = true; state = NumAfterE; advance()

            case _ =>
              continue = false

        case NumInt =>
          ch match
            case Num0 | Num1 | Num2 | Num3 | Num4 | Num5 | Num6 | Num7 | Num8 | Num9 =>
              appendNibble(ch & 0xF); advance()

            case Period =>
              appendNibble(0xA); floating = true; state = NumAfterDot; advance()

            case UpperE | LowerE =>
              appendNibble(0xB); floating = true; state = NumAfterE; advance()

            case _ =>
              continue = false

        case NumAfterDot =>
          ch match
            case Num0 | Num1 | Num2 | Num3 | Num4 | Num5 | Num6 | Num7 | Num8 | Num9 =>
              appendNibble(ch & 0xF); state = NumFrac; advance()

            case _ =>
              errorAt(Issue.ExpectedDigit(ch.toChar))

        case NumFrac =>
          ch match
            case Num0 | Num1 | Num2 | Num3 | Num4 | Num5 | Num6 | Num7 | Num8 | Num9 =>
              appendNibble(ch & 0xF); advance()

            case UpperE | LowerE =>
              appendNibble(0xB); state = NumAfterE; advance()

            case _ =>
              continue = false

        case NumAfterE =>
          ch match
            case Plus =>
              advance(); state = NumAfterESign

            case Minus =>
              rewriteEAsNeg(); advance(); state = NumAfterESign

            case Num0 | Num1 | Num2 | Num3 | Num4 | Num5 | Num6 | Num7 | Num8 | Num9 =>
              appendNibble(ch & 0xF); state = NumExp; advance()

            case _ =>
              errorAt(Issue.ExpectedDigit(ch.toChar))

        case NumAfterESign =>
          ch match
            case Num0 | Num1 | Num2 | Num3 | Num4 | Num5 | Num6 | Num7 | Num8 | Num9 =>
              appendNibble(ch & 0xF); state = NumExp; advance()

            case _ =>
              errorAt(Issue.ExpectedDigit(ch.toChar))

        case NumExp =>
          ch match
            case Num0 | Num1 | Num2 | Num3 | Num4 | Num5 | Num6 | Num7 | Num8 | Num9 =>
              appendNibble(ch & 0xF); advance()

            case _ =>
              continue = false

        case _ => ()

    (state: @switch) match
      case NumAfterDot | NumAfterE | NumAfterESign =>
        errorAt(Issue.PrematureEnd)

      case _ => ()

    if bcdOnly then
      // Array-element fast path: skip the decode loop and the `Double`
      // materialisation. Return a single-Long BCD value if it fits the
      // 14-nibble cap, allocate a 2-word `Bcd` directly for the 15-nibble
      // boundary case, and use the Builder only when the in-Long path
      // already overflowed.
      if bcdValid then
        if nibbles <= Bcd.MaxBcdLongNibbles then
          Bcd.packBcdLong(content, nibbles, negative)
        else
          // frozen: built fresh, immutable after return
          Universal.cast[Bcd](Bcd.fromContent15(content, negative))
      else
        // frozen: Bcd is opaque over a post-finish-immutable array
        Universal.cast[Bcd](bcdBuilder.finish(negative))
    else if bcdValid then
      if numberMode == Json.NumberMode.Bcd then
        // BCD mode: skip the decode loop and hand back the raw in-Long BCD
        // accumulator. Sign and numeric value aren't recoverable from this
        // Long — consumers under this mode treat it as opaque.
        content: Long
      else
        var mantissa: Long = 0L
        var decimalDigits: Int = 0
        var explicitExp: Int = 0
        var expSign: Int = 1
        var inFraction: Boolean = false
        var inExponent: Boolean = false

        var i = nibbles - 1

        while i >= 0 do
          val n = ((content >>> (i * 4)) & 0xFL).toInt

          if n <= 9 then
            if inExponent then explicitExp = explicitExp*10 + n
            else
              mantissa = mantissa*10 + n
              if inFraction then decimalDigits += 1
          else if n == 0xA then
            inFraction = true
          else if n == 0xB then
            inExponent = true
          else if n == 0xC then
            inExponent = true
            expSign = -1

          i -= 1

        if !floating then
          val signed: Long = if negative then -mantissa else mantissa
          if numberMode == Json.NumberMode.Double then signed.toDouble else signed
        else
          val totalExp = expSign * explicitExp - decimalDigits

          val mag =
            if mantissa == 0L then 0.0
            else if mantissa < (1L << 53) && totalExp >= 0 && totalExp <= 22 then
              mantissa.toDouble * TenPow.readUnchecked(totalExp)
            else if mantissa < (1L << 53) && totalExp < 0 && totalExp >= -22 then
              mantissa.toDouble / TenPow.readUnchecked(-totalExp)
            else
              // Beyond Clinger's exact range the digits and the exponent are read as a decimal.
              // A `BigDecimal` scaled by the exponent has the same nearest `Double`, but one
              // mention of it links `java.math` into a Scala.js program (#2815).
              val digits = String.valueOf(mantissa).nn
              java.lang.Double.parseDouble(digits+"E"+String.valueOf(totalExp).nn)

          if negative then -mag else mag
    else
      // High-precision path: hand back the `Bcd` directly. Reached only in
      // `Json.NumberMode.Full`; `Bcd` and `Double` modes leave `bcdValid` true
      // and truncate on overflow rather than allocating a `Bcd.Builder`.
      // frozen: Bcd is opaque over a post-finish-immutable array
      Universal.cast[Bcd](bcdBuilder.finish(negative))

  // `bcdOnly` propagates through the `Minus` recursion so that `-3.14`
  // parsed from an array context still short-circuits the Double path.
  // The flag has no effect on non-number values, so we don't need to
  // propagate it to `parseObject` / `parseArray` / `parseString`.
  private update def parseValue(minus: Boolean = false, bcdOnly: Boolean = false)
    ( using Tactic[Parse.Error] )
  :   Raw =

    if !more then errorAt(Issue.PrematureEnd)
    val ch = peek

    if (ch & 0xF8) == Num0 || (ch & 0xFE) == 0x38 then
      advance()
      parseNumber(ch & 0x0F, minus, bcdOnly)
    else if minus then
      errorAt(Issue.ExpectedDigit(ch.toChar))
    else if holes && ch == 0 then
      advance()
      Unset
    else
      (ch: @switch) match
        case Quote       => advance() yet parseString()
        case Minus       => advance() yet parseValue(true, bcdOnly)
        case OpenBracket => advance() yet parseArray()
        case LowerF      => parseFalse()
        case LowerN      => parseNull()
        case LowerT      => parseTrue()
        case OpenBrace   => advance() yet parseObject()
        case other       => errorAt(Issue.ExpectedSomeValue(other.toChar))

  // Tracked-mode `parseValue`. Captures source position before dispatch,
  // delegates composite cases to the `*Tracked` variants (so they emit
  // their own descriptors into `indexOut`), and writes a 4-int primitive
  // descriptor afterwards for everything else. The `Minus` recursion
  // routes to the untracked variant since the outer call already owns
  // the descriptor for the full `-N` span.
  private update def parseValueTracked
    ( indexOut: Scroll[Int],
      minus:    Boolean = false,
      bcdOnly:  Boolean = false )
    ( using Tactic[Parse.Error] )
  :   Raw =

    if !more then errorAt(Issue.PrematureEnd)

    locally:
      syncTo()

    reconcileLineation()

    // Each read is block-scoped: binding the cursor hides the parser for the rest of
    // the enclosing scope (see `reconcileLineation`).
    val startLine =
      locally:
        val current = cursor
        current.line.n1

    val startColumn =
      locally:
        val current = cursor
        current.column.n1

    val startMark =
      locally:
        val current = cursor
        current.position.n0.toLong

    val ch = peek

    val result: Raw =
      if (ch & 0xF8) == Num0 || (ch & 0xFE) == 0x38 then
        advance()
        parseNumber(ch & 0x0F, minus, bcdOnly)
      else if minus then
        errorAt(Issue.ExpectedDigit(ch.toChar))
      else if holes && ch == 0 then
        advance()
        Unset
      else
        (ch: @switch) match
          case Quote       => advance() yet parseString()
          case Minus       => advance() yet parseValue(true, bcdOnly)

          case OpenBracket =>
            advance()
            parseArrayTracked(indexOut, startLine, startColumn, startMark)

          case LowerF      => parseFalse()
          case LowerN      => parseNull()
          case LowerT      => parseTrue()

          case OpenBrace =>
            advance()
            parseObjectTracked(indexOut, startLine, startColumn, startMark)

          case other       => errorAt(Issue.ExpectedSomeValue(other.toChar))

    if ch != OpenBracket && ch != OpenBrace then
      syncTo()
      val length = (cursorPosition - startMark).toInt
      indexOut.append(4)
      indexOut.append(startLine)
      indexOut.append(startColumn)
      indexOut.append(length)

    result

  private update def parseArray()(using Tactic[Parse.Error]): Raw =
    // The array starts in "undecided" mode. Each element is parsed with
    // `bcdOnly = true`, so a number comes back as either a single-Long
    // BCD packing (count + sign + nibbles encoded in the Long itself) or
    // a heap-allocated `Bcd` if it overflows the 14-nibble cap. The mode
    // is decided from the first element and tightens / widens as we go:
    //
    //   `Array[Int]`  if every element fits 7 nibbles  (4 bytes / element)
    //   `Array[Long]` if every element fits 14 nibbles (8 bytes / element)
    //   `Array[Any]^{}` otherwise                        (boxed)
    //
    // Subsequent elements either fit the current container (cheap append)
    // or trigger a one-step migration to the next-wider form, with the
    // existing elements re-packed in place. We never widen past the
    // boxed form; once boxed we stay boxed.
    var mode: Int = ModeUndecided
    var intItems:  Scroll[Int]  | Null = null
    var longItems: Scroll[Long] | Null = null
    var anyItems:  Scroll[Any]  | Null = null
    var first    = true
    var continue = true

    inline def migrateIntToLong(): Unit =
      val src = intItems.nn
      val dst = getBcdLongBuffer()
      val n = src.length
      var i = 0

      while i < n do
        dst.append(Bcd.repackBcdIntAsLong(src(i)))
        i += 1

      relinquishBcdIntBuffer()
      intItems = null
      longItems = dst
      mode = ModeBcdLong

    inline def migrateIntToBoxed(): Unit =
      val src = intItems.nn
      val dst = getArrayBuffer()
      val n = src.length
      var i = 0

      // Each Int *is* a small-BCD `JsonNumber` variant — append directly.
      while i < n do
        dst.append(src(i))
        i += 1

      relinquishBcdIntBuffer()
      intItems = null
      anyItems = dst
      mode = ModeBoxed

    inline def migrateLongToBoxed(): Unit =
      val src = longItems.nn
      val dst = getArrayBuffer()
      val n = src.length
      var i = 0

      // Decode each BCD-Long to its scalar JsonNumber form (see #1576).
      while i < n do
        dst.append(decodeBcdLongToScalar(src(i)))
        i += 1

      relinquishBcdLongBuffer()
      longItems = null
      anyItems = dst
      mode = ModeBoxed

    inline def appendBcd(bcdLong: Long): Unit =
      val nibbles = ((bcdLong >>> 56) & 0x7FL).toInt

      if first then
        first = false

        if nibbles <= Bcd.MaxBcdIntNibbles then
          mode = ModeBcdInt
          val buf = getBcdIntBuffer()
          intItems = buf
          buf.append(Bcd.packBcdIntFromLong(bcdLong))
        else
          mode = ModeBcdLong
          val buf = getBcdLongBuffer()
          longItems = buf
          buf.append(bcdLong)
      else
        (mode: @switch) match
          case ModeBcdInt =>
            if nibbles <= Bcd.MaxBcdIntNibbles then
              intItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
            else
              migrateIntToLong()
              longItems.nn.append(bcdLong)

          case ModeBcdLong =>
            longItems.nn.append(bcdLong)

          case _ =>
            // Boxed mode — surface the value as a JsonNumber. For ≤7
            // nibbles the small-BCD `Int` is a self-describing
            // `JsonNumber` (accessors decode it via `bcdIntToDouble`);
            // a larger BCD-Long must be decoded to a scalar, never
            // stored raw (see #1576).
            if nibbles <= Bcd.MaxBcdIntNibbles then
              anyItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
            else
              anyItems.nn.append(decodeBcdLongToScalar(bcdLong))

    while continue do
      skip()

      must() match
        case CloseBracket =>
          if !first then errorAt(Issue.ExpectedSomeValue(']'))
          continue = false

        case start =>
          // A plain number, the usual element of an array of numbers, is read without the
          // dispatch of `parseValue` and without a box for its `Long`.
          var quick: Long = NotPlain
          val digit = start - Num0

          if digit >= 0 && digit <= 9 then
            pos += 1
            quick = plainNumber(digit)
            if quick == NotPlain then pos -= 1
          else if start == Minus && pos + 1 < bufEnd then
            val second = cells(pos + 1) - Num0

            if second >= 0 && second <= 9 then
              pos += 2
              quick = plainNumber(second)
              if quick == NotPlain then pos -= 2 else quick |= 0x8000_0000_0000_0000L

          val value: Raw = if quick != NotPlain then Unset else parseValue(bcdOnly = true)
          skip()

          val terminator: Byte = must()

          terminator match
            case Comma | CloseBracket => ()
            case char                 => errorAt(Issue.ExpectedSomeValue(char.toChar))

          // Classify the parsed value:
          //   bcdLong:    a Long return — parseNumber's bcdOnly fast path
          //               packed sign+count+nibbles into a single Long.
          //   nonNumber:  anything else (Bcd, String, Boolean, Null,
          //               Array[Any]^{}, etc.) — goes to boxed mode.
          if quick != NotPlain then appendBcd(quick) else value match
            case bcdLong: Long => appendBcd(bcdLong)

            case _ =>
              if first then
                first = false
                mode = ModeBoxed
                val buf = getArrayBuffer()
                anyItems = buf
                buf.append(value)
              else
                (mode: @switch) match
                  case ModeBcdInt =>
                    migrateIntToBoxed()
                    anyItems.nn.append(value)

                  case ModeBcdLong =>
                    migrateLongToBoxed()
                    anyItems.nn.append(value)

                  case _ =>
                    anyItems.nn.append(value)

          if terminator == CloseBracket then continue = false

      advance()

    if first then
      // Empty array — no buffer was ever allocated. The empty case has
      // even (zero) length so the sentinel pad is required to keep arrays
      // distinguishable from objects.
      val out = new scala.Array[Any](1)
      out(0) = Json.Ast.arrayPad
      Universal.cast[Array[Any]^{}](out)
    else
      (mode: @switch) match
        case ModeBcdInt =>
          val src = intItems.nn
          val out = src.freeze
          relinquishBcdIntBuffer()
          out

        case ModeBcdLong =>
          val src = longItems.nn
          val out = src.freeze
          relinquishBcdLongBuffer()
          out

        case _ =>
          // Mixed/boxed array — stored as `Array[Any]^{}` and parity-padded
          // when the element count is even, so arrays always have odd
          // length and can be distinguished from objects (always even).
          val src = anyItems.nn
          val n = src.length

          val out =
            if (n & 1) == 1 then
              val arr = new scala.Array[Any](n)
              src.copy(arr, 0)
              arr
            else
              val arr = new scala.Array[Any](n + 1)
              src.copy(arr, 0)
              arr(n) = Json.Ast.arrayPad
              arr

          relinquishArrayBuffer()
          Universal.cast[Array[Any]^{}](out)

  // Tracked-mode `parseArray`. Mirrors `parseArray` exactly but uses
  // `parseValueTracked` for children and emits a composite descriptor
  // into `indexOut` at close.
  private update def parseArrayTracked
    ( indexOut:    Scroll[Int],
      startLine:   Int,
      startColumn: Int,
      startMark:   Long )
    ( using Tactic[Parse.Error] )
  :   Raw =

    var mode: Int = ModeUndecided
    var intItems:  Scroll[Int]  | Null = null
    var longItems: Scroll[Long] | Null = null
    var anyItems:  Scroll[Any]  | Null = null
    var first    = true
    var continue = true

    val indexScratch = getIndexBuffer()
    val indexEnds    = getIndexBuffer()

    inline def migrateIntToLong(): Unit =
      val src = intItems.nn
      val dst = getBcdLongBuffer()
      val n = src.length
      var i = 0

      while i < n do
        dst.append(Bcd.repackBcdIntAsLong(src(i)))
        i += 1

      relinquishBcdIntBuffer()
      intItems = null
      longItems = dst
      mode = ModeBcdLong

    inline def migrateIntToBoxed(): Unit =
      val src = intItems.nn
      val dst = getArrayBuffer()
      val n = src.length
      var i = 0

      while i < n do
        dst.append(src(i))
        i += 1

      relinquishBcdIntBuffer()
      intItems = null
      anyItems = dst
      mode = ModeBoxed

    inline def migrateLongToBoxed(): Unit =
      val src = longItems.nn
      val dst = getArrayBuffer()
      val n = src.length
      var i = 0

      while i < n do
        val v = src(i)
        val text = Bcd.bcdLongText(v)

        val ast: Any = Numerals.long(text.tt)(java.lang.Double.parseDouble(text))

        dst.append(ast)
        i += 1

      relinquishBcdLongBuffer()
      longItems = null
      anyItems = dst
      mode = ModeBoxed

    while continue do
      skip()

      must() match
        case CloseBracket =>
          if !first then errorAt(Issue.ExpectedSomeValue(']'))
          continue = false

        case _ =>
          val value = parseValueTracked(indexScratch, bcdOnly = true)
          indexEnds.append(indexScratch.length)
          skip()

          val terminator: Byte = must()

          terminator match
            case Comma | CloseBracket => ()
            case char                 => errorAt(Issue.ExpectedSomeValue(char.toChar))

          value match
            case bcdLong: Long =>
              val nibbles = ((bcdLong >>> 56) & 0x7FL).toInt

              if first then
                first = false

                if nibbles <= Bcd.MaxBcdIntNibbles then
                  mode = ModeBcdInt
                  val buf = getBcdIntBuffer()
                  intItems = buf
                  buf.append(Bcd.packBcdIntFromLong(bcdLong))
                else
                  mode = ModeBcdLong
                  val buf = getBcdLongBuffer()
                  longItems = buf
                  buf.append(bcdLong)
              else
                (mode: @switch) match
                  case ModeBcdInt =>
                    if nibbles <= Bcd.MaxBcdIntNibbles then
                      intItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
                    else
                      migrateIntToLong()
                      longItems.nn.append(bcdLong)

                  case ModeBcdLong =>
                    longItems.nn.append(bcdLong)

                  case _ =>
                    if nibbles <= Bcd.MaxBcdIntNibbles then
                      anyItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
                    else
                      anyItems.nn.append(decodeBcdLongToScalar(bcdLong))

            case _ =>
              if first then
                first = false
                mode = ModeBoxed
                val buf = getArrayBuffer()
                anyItems = buf
                buf.append(value)
              else
                (mode: @switch) match
                  case ModeBcdInt =>
                    migrateIntToBoxed()
                    anyItems.nn.append(value)

                  case ModeBcdLong =>
                    migrateLongToBoxed()
                    anyItems.nn.append(value)

                  case _ =>
                    anyItems.nn.append(value)

          if terminator == CloseBracket then continue = false

      advance()

    val astValue: Raw =
      if first then
        val out = new scala.Array[Any](1)
        out(0) = Json.Ast.arrayPad
        Universal.cast[Array[Any]^{}](out)
      else
        (mode: @switch) match
          case ModeBcdInt =>
            val src = intItems.nn
            val out = src.freeze
            relinquishBcdIntBuffer()
            out

          case ModeBcdLong =>
            val src = longItems.nn
            val out = src.freeze
            relinquishBcdLongBuffer()
            out

          case _ =>
            val src = anyItems.nn
            val n = src.length

            val out =
              if (n & 1) == 1 then
                val arr = new scala.Array[Any](n)
                src.copy(arr, 0)
                arr
              else
                val arr = new scala.Array[Any](n + 1)
                src.copy(arr, 0)
                arr(n) = Json.Ast.arrayPad
                arr

            relinquishArrayBuffer()
            Universal.cast[Array[Any]^{}](out)

    emitCompositeDescriptor
      ( indexOut, indexScratch, indexEnds, startLine, startColumn, startMark )

    relinquishIndexBuffer()
    relinquishIndexBuffer()

    astValue

  // The node of an object of more than `Json.Ast.KeysLinear` keys: its pairs, and after them
  // a table of its keys, through which one is found without the others being read
  // (`Json.Ast.objectIndexOf`). The table is open-addressed, a power of two of slots and at
  // most three quarters full, and a slot holds one more than a key's position among the
  // pairs: in a byte while the positions fit one, as an unsigned number, and in an `Int`
  // beyond. A key takes the first free slot from the one its hash names, so of two keys the
  // same, the earlier is the one a search comes to first. A slot probed is masked to the
  // table's length.
  private def keyed(items: Scroll[Any]): scala.Array[Any] =
    val length = items.length
    val count = length >> 1
    val out = new scala.Array[Any](length + 2)
    items.copy(out, 0)
    val twice = java.lang.Integer.highestOneBit(count)*2
    val capacity = if 4*count > 3*twice then 2*twice else twice
    val shift = 32 - java.lang.Integer.numberOfTrailingZeros(capacity)
    var position = 0

    if count < 256 then
      val table = new scala.Array[Byte](capacity)

      while position < count do
        val digest = Discernible.string.digest(Universal.cast[String](out(2*position))).toInt
        var slot = (digest*Json.Ast.KeyScramble) >>> shift
        while table(slot) != 0 do slot = (slot + 1) & (capacity - 1)
        position += 1
        table(slot) = position.toByte

      out(length) = table
    else
      val table = new scala.Array[Int](capacity)

      while position < count do
        val digest = Discernible.string.digest(Universal.cast[String](out(2*position))).toInt
        var slot = (digest*Json.Ast.KeyScramble) >>> shift
        while table(slot) != 0 do slot = (slot + 1) & (capacity - 1)
        position += 1
        table(slot) = position

      out(length) = table

    out(length + 1) = Unset
    out

  // Parse an object directly into the flat alternating-key/value layout. The
  // buffer always grows in pairs, so its length stays even, which is the
  // object/array parity invariant.
  private update def parseObject()(using Tactic[Parse.Error]): Array[Any]^{} =
    val items: Scroll[Any] = getArrayBuffer()
    var continue = true

    while continue do
      skip()

      must() match
        case Quote =>
          advance()
          val string = parseObjectKey()
          skip()

          must() match
            case Colon =>
              advance()
              skip()
              val value = parseValue()
              skip()

              must() match
                case Comma =>
                  advance()
                  items.append(string)
                  items.append(value)
                  skip()

                case CloseBrace =>
                  advance()
                  items.append(string)
                  items.append(value)
                  continue = false

                case ch  => errorAt(Issue.UnexpectedChar(ch.toChar))

            case ch => errorAt(Issue.ExpectedColon(ch.toChar))

        case 0 if holes =>
          advance()
          skip()

          must() match
            case Colon =>
              advance()
              skip()
              val value = parseValue()
              skip()

              must() match
                case Comma =>
                  advance()
                  items.append("\u0000")
                  items.append(value)
                  skip()

                case CloseBrace =>
                  advance()
                  items.append("\u0000")
                  items.append(value)
                  continue = false

                case ch => errorAt(Issue.UnexpectedChar(ch.toChar))

            case Comma =>
              advance()
              items.append("\u0000")
              items.append(Unset)
              skip()

            case CloseBrace =>
              advance()
              items.append("\u0000")
              items.append(Unset)
              continue = false

            case ch => errorAt(Issue.UnexpectedChar(ch.toChar))

        case CloseBrace =>
          if !items.isEmpty then errorAt(Issue.ExpectedSomeValue('}'))
          advance()
          continue = false

        case ch =>
          errorAt(Issue.ExpectedString(ch.toChar))

    val out =
      if items.length > 2*Json.Ast.KeysLinear && !holes then keyed(items) else
        val pairs = new scala.Array[Any](items.length)
        items.copy(pairs, 0)
        pairs

    relinquishArrayBuffer()
    Universal.cast[Array[Any]^{}](out)

  // Tracked-mode `parseObject`. Mirrors `parseObject` exactly but captures
  // key positions, runs values through `parseValueTracked`, and emits a
  // composite descriptor into `indexOut` at close.
  private update def parseObjectTracked
    ( indexOut:    Scroll[Int],
      startLine:   Int,
      startColumn: Int,
      startMark:   Long )
    ( using Tactic[Parse.Error] )
  :   Array[Any]^{} =

    val items: Scroll[Any] = getArrayBuffer()
    var continue = true

    val indexScratch = getIndexBuffer()
    val indexEnds    = getIndexBuffer()

    var keyLine:   Int  = 0
    var keyColumn: Int  = 0
    var keyMark:   Long = 0L

    while continue do
      skip()
      syncTo()
      reconcileLineation()
      keyLine   = cursorLine
      keyColumn = cursorColumn
      keyMark   = cursorPosition

      must() match
        case Quote =>
          advance()
          val string = parseObjectKey()
          syncTo()
          val keyLength = (cursorPosition - keyMark).toInt
          skip()

          must() match
            case Colon =>
              advance()
              skip()
              indexScratch.append(keyLine)
              indexScratch.append(keyColumn)
              indexScratch.append(keyLength)
              val value = parseValueTracked(indexScratch)
              indexEnds.append(indexScratch.length)
              skip()

              must() match
                case Comma =>
                  advance()
                  items.append(string)
                  items.append(value)
                  skip()

                case CloseBrace =>
                  advance()
                  items.append(string)
                  items.append(value)
                  continue = false

                case ch  => errorAt(Issue.UnexpectedChar(ch.toChar))

            case ch => errorAt(Issue.ExpectedColon(ch.toChar))

        case 0 if holes =>
          advance()
          val keyLength = 1
          skip()

          must() match
            case Colon =>
              advance()
              skip()
              indexScratch.append(keyLine)
              indexScratch.append(keyColumn)
              indexScratch.append(keyLength)
              val value = parseValueTracked(indexScratch)
              indexEnds.append(indexScratch.length)
              skip()

              must() match
                case Comma =>
                  advance()
                  items.append("\u0000")
                  items.append(value)
                  skip()

                case CloseBrace =>
                  advance()
                  items.append("\u0000")
                  items.append(value)
                  continue = false

                case ch => errorAt(Issue.UnexpectedChar(ch.toChar))

            case Comma =>
              syncTo()
              reconcileLineation()
              val unsetLine   = cursorLine
              val unsetColumn = cursorColumn
              indexScratch.append(keyLine)
              indexScratch.append(keyColumn)
              indexScratch.append(keyLength)
              indexScratch.append(4)
              indexScratch.append(unsetLine)
              indexScratch.append(unsetColumn)
              indexScratch.append(0)
              indexEnds.append(indexScratch.length)
              advance()
              items.append("\u0000")
              items.append(Unset)
              skip()

            case CloseBrace =>
              syncTo()
              reconcileLineation()
              val unsetLine   = cursorLine
              val unsetColumn = cursorColumn
              indexScratch.append(keyLine)
              indexScratch.append(keyColumn)
              indexScratch.append(keyLength)
              indexScratch.append(4)
              indexScratch.append(unsetLine)
              indexScratch.append(unsetColumn)
              indexScratch.append(0)
              indexEnds.append(indexScratch.length)
              advance()
              items.append("\u0000")
              items.append(Unset)
              continue = false

            case ch => errorAt(Issue.UnexpectedChar(ch.toChar))

        case CloseBrace =>
          if !items.isEmpty then errorAt(Issue.ExpectedSomeValue('}'))
          advance()
          continue = false

        case ch =>
          errorAt(Issue.ExpectedString(ch.toChar))

    val out =
      if items.length > 2*Json.Ast.KeysLinear && !holes then keyed(items) else
        val pairs = new scala.Array[Any](items.length)
        items.copy(pairs, 0)
        pairs

    relinquishArrayBuffer()

    emitCompositeDescriptor
      ( indexOut, indexScratch, indexEnds, startLine, startColumn, startMark )

    relinquishIndexBuffer()
    relinquishIndexBuffer()

    Universal.cast[Array[Any]^{}](out)

  update def parse()(using Tactic[Parse.Error]): Raw =
    bom()
    skip()
    if !more then abort(Parse.Error(Json.Ast, Position(0, 0), Issue.EmptyInput))

    val result =
      if tracking then
        val rootBuf = getIndexBuffer()
        val r = parseValueTracked(rootBuf)
        // Array.from's result carries a spurious fresh via the mutable source's reach;
        // the copy is immutable — freeze-assert.
        rootIndex = rootBuf.freeze
        relinquishIndexBuffer()
        r
      else
        parseValue()

    while more do
      peek match
        case Tab | Return | Newline | Space => advance()
        case char                           => errorAt(Issue.SpuriousContent(char.toChar))

    result

  // ──────────────────────────────────────────────────────────────────────────
  // Direct-parsing rim (used by `Json.Reader`). The token-level operations
  // behind `Json.Parsable` instances: each consumes exactly one token (or one
  // structural step) from the input, without building AST nodes for the values
  // the caller reads directly. Container stepping (`directKey`,
  // `directElement`) tracks a first-entry bit per nesting level so separator
  // commas are enforced exactly as strictly as the AST parser's loops, and
  // each error mirrors the `Issue` the corresponding AST loop would raise.

  // Bit `level & 63` of `directMask(level >> 6)` is set once the container
  // open at that nesting level has consumed its first entry (so a separator
  // comma is required before the next). Exclusive scratch: reached only
  // through this (exclusive) parser.
  private var directDepth: Int = 0
  private var directMask0: Long = 0L
  private var directMask: scala.Array[Long]^ = new scala.Array[Long](1)

  // Depths zero to sixty-three — all realistic JSON — keep their seen-bits
  // in a single `Long` field, so the per-key `directSeen` test is two
  // register operations; the array carries deeper nesting only.
  private update def directPush(): Unit =
    val level = directDepth

    if level < 64 then directMask0 &= ~(1L << level)
    else
      val word = (level - 64) >> 6

      if directMask.length <= word then
        val grown = new scala.Array[Long](directMask.length*2)
        System.arraycopy(directMask, 0, grown, 0, directMask.length)
        directMask = grown

      directMask(word) &= ~(1L << ((level - 64) & 63))

    directDepth = level + 1

  private update def directSeen(): Boolean =
    val level = directDepth - 1

    if level < 64 then (directMask0 & (1L << level)) != 0
    else (directMask((level - 64) >> 6) & (1L << ((level - 64) & 63))) != 0

  private update def directMark(): Unit =
    val level = directDepth - 1

    if level < 64 then directMask0 |= 1L << level
    else directMask((level - 64) >> 6) |= 1L << ((level - 64) & 63)

  private update def directPop(): Unit = directDepth -= 1

  private[jacinta] update def directBegin()(using Tactic[Parse.Error]): Unit =
    directDepth = 0
    bom()
    skip()
    if !more then abort(Parse.Error(Json.Ast, Position(0, 0), Issue.EmptyInput))

  // Trailing-content check, identical to the tail of `parse()`.
  private[jacinta] update def directEnd()(using Tactic[Parse.Error]): Unit =
    while more do
      peek match
        case Tab | Return | Newline | Space => advance()
        case char                           => errorAt(Issue.SpuriousContent(char.toChar))

  private[jacinta] update def directValue()(using Tactic[Parse.Error]): Raw =
    skip()
    parseValue()

  // Structure-aware skip of one whole value: a validated scan that enforces
  // the same grammar (and raises the same `Issue`s) as `parseValue`'s loops,
  // but builds nothing — no AST nodes, no scratch buffers, no key strings.
  update def directSkipValue()(using Tactic[Parse.Error]): Unit =
    skip()
    skipValue1()

  // Positioned at the first byte of a value (no leading whitespace).
  private update def skipValue1()(using Tactic[Parse.Error]): Unit =
    val ch = must()

    if (ch & 0xF8) == Num0 || (ch & 0xFE) == 0x38 then
      advance()
      parseNumber(ch & 0x0F, false)
      ()
    else
      (ch: @switch) match
        case Quote       => advance() yet skipString()
        case OpenBracket => advance() yet skipArrayBody()
        case LowerF      => parseFalse() yet ()
        case LowerN      => parseNull() yet ()
        case LowerT      => parseTrue() yet ()
        case OpenBrace   => advance() yet skipObjectBody()

        case Minus =>
          advance()
          val digit = must()

          if (digit & 0xF8) == Num0 || (digit & 0xFE) == 0x38 then
            advance()
            parseNumber(digit & 0x0F, true)
            ()
          else
            errorAt(Issue.ExpectedDigit(digit.toChar))

        case other => errorAt(Issue.ExpectedSomeValue(other.toChar))

  // Mirrors `parseObject`'s loop structure and issues, without materializing
  // keys or values.
  private update def skipObjectBody()(using Tactic[Parse.Error]): Unit =
    var continue = true
    var first = true

    while continue do
      skip()

      must() match
        case Quote =>
          advance()
          skipString()
          skip()

          must() match
            case Colon =>
              advance()
              skip()
              skipValue1()
              skip()

              must() match
                case Comma      => advance()
                case CloseBrace => advance() yet { continue = false }
                case ch         => errorAt(Issue.UnexpectedChar(ch.toChar))

            case ch => errorAt(Issue.ExpectedColon(ch.toChar))

        case CloseBrace =>
          if !first then errorAt(Issue.ExpectedSomeValue('}'))
          advance()
          continue = false

        case ch => errorAt(Issue.ExpectedString(ch.toChar))

      first = false

  // Mirrors `parseArray`'s loop structure and issues.
  private update def skipArrayBody()(using Tactic[Parse.Error]): Unit =
    var continue = true
    var first = true

    while continue do
      skip()

      must() match
        case CloseBracket =>
          if !first then errorAt(Issue.ExpectedSomeValue(']'))
          advance()
          continue = false

        case _ =>
          skipValue1()
          skip()

          must() match
            case Comma        => advance()
            case CloseBracket => advance() yet { continue = false }
            case ch           => errorAt(Issue.ExpectedSomeValue(ch.toChar))

      first = false

  // Skips a string, validating escapes, hex digits and character legality
  // exactly as `tail` does, without accumulating characters. Positioned
  // after the opening quote; consumes the closing quote.
  private update def skipString()(using Tactic[Parse.Error]): Unit =
    var continue = true

    while continue do
      // SWAR within the window, then the general per-byte loop across
      // refills.
      pos = stringEnd(pos, bufEnd)
      if pos < bufEnd && cells(pos) < 0 then pos = contentEnd(pos, bufEnd)
      while more && StringScanContinue.readUnchecked(peek & 0xFF) != 0 do advance()
      if !more then errorAt(Issue.PrematureEnd)
      val ch = peek

      ch match
        case Quote =>
          advance()
          continue = false

        case Tab | Newline | Return =>
          errorAt(Issue.InvalidWhitespace)

        case Backslash =>
          advance()
          if !more then errorAt(Issue.PrematureEnd)

          (peek: @switch) match
            case Quote | Slash | Backslash | LowerB | LowerF | LowerN | LowerR | LowerT =>
              advance()

            case LowerU =>
              parseUnicode()
              advance()

            case bad => errorAt(Issue.IncorrectEscape(bad.toChar))

        case _ =>
          if ch == 0 && holes then advance()
          else ((ch >> 5): @switch) match
            case 0                 => errorAt(Issue.NotEscaped(ch.toChar))
            case 1 | 2 | 3 | 4 | 5 => advance()

            case _ =>
              if (ch & 0xE0) == 0xC0 then { next(); advance() }
              else if (ch & 0xF0) == 0xE0 then { next(); next(); advance() }
              else if (ch & 0xF8) == 0xF0 then { next(); next(); next(); advance() }
              else advance()

  update def directString()(using Tactic[Parse.Error]): String =
    skip()

    if must() == Quote then
      advance()
      // Buffer-local fast path: a plain-ASCII string that closes inside the
      // current window is materialized straight from the local snapshot —
      // no marks, no hold, no cursor sync — scanning eight bytes per step.
      // Falls back (without moving) for escapes, control or non-ASCII
      // cells, and the window's end.
      val start = pos
      val limit = bufEnd
      val i = stringEnd(start, limit)

      if i < limit && cells(i) == Quote then
        val out = new String(cells, start, i - start, java.nio.charset.StandardCharsets.ISO_8859_1)
        pos = i + 1
        out
      else
        val rich = if i < limit then richString(start, i, limit) else null
        if rich != null then rich else parseStringGeneral()
    else
      errorAt(Issue.ExpectedString(peek.toChar))

  update def directBoolean()(using Tactic[Parse.Error]): Boolean =
    skip()

    must() match
      case LowerT => parseTrue()
      case LowerF => parseFalse()
      case ch     => errorAt(Issue.ExpectedBoolean(ch.toChar))

  private[jacinta] update def directNull()(using Tactic[Parse.Error]): Unit =
    skip()
    if must() == LowerN then { parseNull(); () } else errorAt(Issue.ExpectedNull)

  // Non-consuming: is the next value a `null`? False at end of input (the
  // subsequent read reports the missing value with its own expectation).
  private[jacinta] update def directIsNull(): Boolean =
    skip()
    more && peek == LowerN

  // The kind of the next value, from its first byte, without consuming it.
  private[jacinta] update def directPrimitive(): Optional[Json.Primitive] =
    skip()

    if !more then Unset
    else if peek == Quote then Json.Primitive.String
    else if peek == OpenBrace then Json.Primitive.Object
    else if peek == OpenBracket then Json.Primitive.Array
    else if peek == LowerT || peek == LowerF then Json.Primitive.Boolean
    else if peek == LowerN then Json.Primitive.Null
    else if peek == Minus || (peek >= Num0 && peek <= Num9) then Json.Primitive.Number
    else Unset

  // One number token, in the same `Raw` forms the AST parser produces for a
  // top-level number (`Long`, `Double` or `Bcd` under `bcdOnly = false`).
  private update def directNumber()(using Tactic[Parse.Error]): Raw =
    skip()
    val ch = must()

    if (ch & 0xF8) == Num0 || (ch & 0xFE) == 0x38 then
      advance()
      parseNumber(ch & 0x0F, false)
    else if ch == Minus then
      advance()
      val digit = must()

      if (digit & 0xF8) == Num0 || (digit & 0xFE) == 0x38 then
        advance()
        parseNumber(digit & 0x0F, true)
      else
        errorAt(Issue.ExpectedDigit(digit.toChar))
    else
      errorAt(Issue.ExpectedNumber(ch.toChar))

  // Buffer-local fast path: scan a sign and up to 18 digits against the
  // current window, without BCD packing — a bare digit loop, as Jsoniter
  // reads integers. Everything here reads the local snapshot directly and
  // never refills, so bailing out is a plain `pos` reset: the buffer cannot
  // have been compacted underneath it. Bails to the general path for
  // fractions and exponents, a 19th digit, a leading zero (which must
  // raise), and numbers touching the window's end (more digits may follow
  // in the next chunk).
  update def directLong()(using Tactic[Parse.Error]): Long =
    skip()
    val start = pos
    val limit = bufEnd
    var i = start
    var negative = false

    if i < limit && cells(i) == Minus then
      negative = true
      i += 1

    val first = i
    var value = 0L

    while i < limit && i - first < 18 && cells(i) >= Num0 && cells(i) <= Num9 do
      value = value*10 + (cells(i) - Num0)
      i += 1

    val digits = i - first

    if digits >= 1 && i < limit then
      val next = cells(i)

      val numberContinues =
        (next >= Num0 && next <= Num9) || next == Period || next == LowerE || next == UpperE

      if !numberContinues && !(digits > 1 && cells(first) == Num0) then
        pos = i
        return if negative then -value else value

    pos = start
    directLongGeneral()

  // The numeric coercions mirror the `Json.Ast` accessors (`long`, `double`,
  // `bcd`) exactly, so a direct read of a number yields the same value the
  // AST path would decode.
  private update def directLongGeneral()(using Tactic[Parse.Error]): Long =
    val raw: Any = directNumber()

    raw.asMatchable match
      case value: Long                           => value
      case value: Double                         => value.toLong
      case value: Int                            => Bcd.bcdIntToDouble(value).toLong
      case value: scala.Array[Double] @unchecked => Bcd.adopt(value).toLong.or(0L)
      // unreachable: only number forms are produced
      case _                                     => 0L

  // Buffer-local fast path for the overwhelmingly common double shape:
  // optional sign, up to fifteen mantissa digits with one optional decimal
  // point, an optional short exponent, closing inside the current window.
  // The value is composed exactly as `parseNumber`'s in-Long path composes
  // it — `mantissa.toDouble` scaled by `TenPow` within Clinger's exact range
  // (mantissa < 2^53, |exp| <= 22) — so the fast path is bit-identical to
  // the general path and bails out (a plain `pos` reset; nothing here
  // refills) for everything else: a sixteenth digit, a leading zero before
  // a digit, an out-of-range exponent, or the window's end.
  update def directDouble()(using Tactic[Parse.Error]): Double =
    skip()
    val start = pos
    val limit = bufEnd
    var i = start
    var negative = false

    if i < limit && cells(i) == Minus then
      negative = true
      i += 1

    val digitsStart = i
    var mantissa = 0L
    var digits = 0
    var decimalDigits = 0
    var ok = i < limit

    while i < limit && digits < 16 && cells(i) >= Num0 && cells(i) <= Num9 do
      mantissa = mantissa*10 + (cells(i) - Num0)
      digits += 1
      i += 1

    val integerDigits = digits

    // JSON forbids a leading zero before another digit, and requires at
    // least one integer digit; the general path raises the exact error.
    if integerDigits == 0 || digits >= 16 then ok = false
    if integerDigits > 1 && cells(digitsStart) == Num0 then ok = false

    if ok && i < limit && cells(i) == Period then
      i += 1
      val fractionStart = i

      while i < limit && digits < 16 && cells(i) >= Num0 && cells(i) <= Num9 do
        mantissa = mantissa*10 + (cells(i) - Num0)
        digits += 1
        decimalDigits += 1
        i += 1

      if i == fractionStart || digits >= 16 then ok = false

    var explicitExp = 0
    var expSign = 1
    var floating = decimalDigits > 0

    if ok && i < limit && (cells(i) == LowerE || cells(i) == UpperE) then
      floating = true
      i += 1

      if i < limit && (cells(i) == Minus || cells(i) == Plus) then
        if cells(i) == Minus then expSign = -1
        i += 1

      val expStart = i

      while i < limit && explicitExp < 1000 && cells(i) >= Num0 && cells(i) <= Num9 do
        explicitExp = explicitExp*10 + (cells(i) - Num0)
        i += 1

      if i == expStart || explicitExp >= 1000 then ok = false

    // The number must demonstrably end inside the window: at the window's
    // edge more digits may follow in the next chunk.
    if ok && i < limit then
      val next = cells(i)
      if next >= Num0 && next <= Num9 then ok = false
    else
      ok = false

    if ok then
      val totalExp = expSign*explicitExp - decimalDigits

      if !floating then
        pos = i
        val signed = if negative then -mantissa else mantissa
        return signed.toDouble
      else if totalExp >= -22 && totalExp <= 22 then
        pos = i

        val mag =
          if mantissa == 0L then 0.0
          else if totalExp >= 0 then mantissa.toDouble * TenPow.readUnchecked(totalExp)
          else mantissa.toDouble / TenPow.readUnchecked(-totalExp)

        return if negative then -mag else mag

    pos = start
    directDoubleGeneral()

  private update def directDoubleGeneral()(using Tactic[Parse.Error]): Double =
    val raw: Any = directNumber()

    raw.asMatchable match
      case value: Double                         => value
      case value: Long                           => value.toDouble
      case value: Int                            => Bcd.bcdIntToDouble(value)
      case value: scala.Array[Double] @unchecked => Bcd.adopt(value).toDouble
      // unreachable: only number forms are produced
      case _                                     => 0.0

  private[jacinta] update def directBcd()(using Tactic[Parse.Error]): Bcd =
    val raw: Any = directNumber()

    raw.asMatchable match
      case value: scala.Array[Double] @unchecked => Bcd.adopt(value)
      case value: Long                           => Bcd(BigDecimal(value))
      case value: Double                         => Bcd(BigDecimal(value))

      case value: Int =>
        Bcd.fromString(Bcd.bcdIntText(value).stripPrefix("-"), value < 0)

      case _ =>
        Bcd(BigDecimal(0L)) // unreachable

  update def directOpenObject()(using Tactic[Parse.Error]): Unit =
    skip()

    if must() == OpenBrace then
      advance()
      directPush()
    else
      errorAt(Issue.ExpectedObject(peek.toChar))

  // The next key of the current object (consuming any separator comma, the
  // key and its colon), or `null` after consuming the closing brace.
  private[jacinta] update def directKey()(using Tactic[Parse.Error]): String | Null =
    skip()

    if directSeen() then
      must() match
        case CloseBrace =>
          advance()
          directPop()
          null

        case Comma =>
          advance()
          skip()

          must() match
            case Quote      => advance() yet directKeyTail()
            case CloseBrace => errorAt(Issue.ExpectedSomeValue('}'))
            case ch         => errorAt(Issue.ExpectedString(ch.toChar))

        case ch => errorAt(Issue.UnexpectedChar(ch.toChar))
    else
      must() match
        case CloseBrace =>
          advance()
          directPop()
          null

        case Quote =>
          advance()
          directMark()
          directKeyTail()

        case ch => errorAt(Issue.ExpectedString(ch.toChar))

  // As `directKey`, but resolving the key against a precomputed table
  // instead of materializing it: `KeyTable.End` after consuming the closing
  // brace, `KeyTable.Unknown` for a key not in the table (the caller skips
  // its value), else the key's table index.
  private[jacinta] update def directKeyIndex(table: Json.KeyTable)(using Tactic[Parse.Error])
  :   Int =

    val fast = directKeyIndexFast(table)
    if fast != Int.MinValue then fast else directKeyIndexGeneral(table)

  // The key step for a key which is expected: the key at `expected` in `table`, written with
  // nothing between the separator before it and its quote, nor between it and its colon, as a
  // compact document has every key. Two words are read after the quote and compared, under
  // the key's masks, with the key, its closing quote and its colon. It returns `expected`,
  // with `pos` after the colon, or `Int.MinValue`, with nothing changed, for anything else:
  // another key, whitespace, the closing brace, a key too long to pack, or too few bytes left
  // in the window to read two words and two more bytes.
  private[jacinta] update def directKeyGuess(table: Json.KeyTable, expected: Int): Int =
    if expected < 0 || expected >= table.size then return Int.MinValue
    // `expected` is not negative and is less than the size of `table`, and so of each of its
    // arrays, which are read at it without a check.
    val size = table.guessSizes.readUnchecked(expected)
    val lowMask = table.guessLowMasks.readUnchecked(expected)
    val seen = directSeen()
    // The quote is at `pos` for the first key of an object, and after a comma for the rest.
    val quote = if seen then pos + 1 else pos
    val start = quote + 1

    // `start + 18 <= bufEnd` keeps both words and both further bytes within the window.
    if size == 0 || start + 18 > bufEnd then return Int.MinValue
    if seen && cells(pos) != Comma then return Int.MinValue
    if cells(quote) != Quote then return Int.MinValue

    val low: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start)

    if (low & lowMask) != table.guessLows.readUnchecked(expected) then return Int.MinValue

    if size > 8 then
      val high: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start + 8)

      if (high & table.guessHighMasks.readUnchecked(expected)) !=
        table.guessHighs.readUnchecked(expected)
      then return Int.MinValue

      // A key of fifteen bytes has its colon, and one of sixteen its quote and its colon,
      // beyond the two words.
      if size == 17 && cells(start + 16) != Colon then return Int.MinValue

      if size == 18 && (cells(start + 16) != Quote || cells(start + 17) != Colon)
      then return Int.MinValue

    if !seen then directMark()
    pos = start + size
    expected

  // The whole step — whitespace, separator, key, colon — as one scan of the
  // current window, committing no state until the outcome is certain, so
  // any interruption (the window's end, an escaped or oversized key, or
  // malformed input, which must raise the general path's exact issue) can
  // fall back by simply returning `MinValue`. Tactic-free, so `Json.Reader`
  // calls it directly on the hot path.
  private[jacinta] update def directKeyIndexFast(table: Json.KeyTable): Int =
    val limit = bufEnd
    var i = pos

    while
      i < limit && {
        val b = cells(i)
        b <= Space && (b == Space || b == Tab || b == Newline || b == Return)
      }
    do i += 1

    if i >= limit then return Int.MinValue
    val seen = directSeen()
    var b = cells(i)

    if b == CloseBrace then
      pos = i + 1
      directPop()
      return Json.KeyTable.End

    if seen then
      if b != Comma then return Int.MinValue
      i += 1

      while
        i < limit && {
          val b2 = cells(i)
          b2 <= Space && (b2 == Space || b2 == Tab || b2 == Newline || b2 == Return)
        }
      do i += 1

      if i >= limit then return Int.MinValue
      b = cells(i)

    if b != Quote then return Int.MinValue
    val start = i + 1

    // Fused scan-and-pack, as in `directKeyWordFast`: the words loaded to
    // find the closing quote are the packed form. Window-edge keys take the
    // general step.
    if start + 8 > limit then return Int.MinValue
    val word0: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start)
    val stops0 = stringStops(word0)
    var low = 0L
    var high = 0L
    var j = 0

    if stops0 != 0L then
      val length = java.lang.Long.numberOfTrailingZeros(stops0) >> 3
      j = start + length
      if ((word0 >>> (length*8)) & 0xFFL) != Quote || length == 0 then return Int.MinValue
      low = word0 & ((1L << (length*8)) - 1)
    else
      if start + 16 > limit then return Int.MinValue
      val word1: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start + 8)
      val stops1 = stringStops(word1)
      low = word0

      if stops1 != 0L then
        val length1 = java.lang.Long.numberOfTrailingZeros(stops1) >> 3
        j = start + 8 + length1
        if ((word1 >>> (length1*8)) & 0xFFL) != Quote then return Int.MinValue
        if length1 > 0 then high = word1 & ((1L << (length1*8)) - 1)
      else
        j = start + 16
        if j >= limit || cells(j) != Quote then return Int.MinValue
        high = word1

    var k = j + 1

    while
      k < limit && {
        val b3 = cells(k)
        b3 <= Space && (b3 == Space || b3 == Tab || b3 == Newline || b3 == Return)
      }
    do k += 1

    if k >= limit || cells(k) != Colon then return Int.MinValue

    if !seen then directMark()
    pos = k + 1
    table.indexOf(low, high)

  // High word of the key most recently scanned by `directKeyWordFast`.
  private var directKeyHigh: Long = 0L

  update def directKeyWordHigh: Long = directKeyHigh

  // As `directKeyIndexFast`, but exposing the key's packed form instead of
  // resolving it against a table, so generated (staged) parsers can compare
  // against literal constants. Returns the packed low word (the high word is
  // left in `directKeyHigh`), `-1L` after consuming the closing brace, or
  // `-2L` when the fast path cannot run here (window edge, escapes,
  // oversized or empty keys, or malformed input) — both sentinels are
  // impossible as packed keys, whose bytes are all printable ASCII. On
  // `-2L`, nothing is committed: the caller falls back to the general,
  // table-resolving step.
  private[jacinta] update def directKeyWordFast(): Long =
    val limit = bufEnd
    var i = pos

    while
      i < limit && {
        val b = cells(i)
        b <= Space && (b == Space || b == Tab || b == Newline || b == Return)
      }
    do i += 1

    if i >= limit then return -2L
    val seen = directSeen()
    var b = cells(i)

    if b == CloseBrace then
      pos = i + 1
      directPop()
      return -1L

    if seen then
      if b != Comma then return -2L
      i += 1

      while
        i < limit && {
          val b2 = cells(i)
          b2 <= Space && (b2 == Space || b2 == Tab || b2 == Newline || b2 == Return)
        }
      do i += 1

      if i >= limit then return -2L
      b = cells(i)

    if b != Quote then return -2L
    val start = i + 1

    // Fused scan-and-pack: the word loaded to find the key's closing quote
    // *is* its packed form, so a short key costs one load and a 16-byte key
    // two — where the two-pass shape re-loaded the same words to pack after
    // scanning. A key at the window's edge takes the general step, exactly
    // like an escaped or oversized one.
    if start + 8 > limit then return -2L
    val word0: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start)
    val stops0 = stringStops(word0)
    var low = 0L
    var high = 0L
    var j = 0

    if stops0 != 0L then
      val length = java.lang.Long.numberOfTrailingZeros(stops0) >> 3
      j = start + length
      // The stop byte is already in the loaded word: verify it there rather
      // than through a bounds-checked array read.
      if ((word0 >>> (length*8)) & 0xFFL) != Quote || length == 0 then return -2L
      low = word0 & ((1L << (length*8)) - 1)
    else
      if start + 16 > limit then return -2L
      val word1: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start + 8)
      val stops1 = stringStops(word1)
      low = word0

      if stops1 != 0L then
        val length1 = java.lang.Long.numberOfTrailingZeros(stops1) >> 3
        j = start + 8 + length1
        if ((word1 >>> (length1*8)) & 0xFFL) != Quote then return -2L
        if length1 > 0 then high = word1 & ((1L << (length1*8)) - 1)
      else
        // Exactly sixteen cells, or too long for the fast path.
        j = start + 16
        if j >= limit || cells(j) != Quote then return -2L
        high = word1

    var k = j + 1

    while
      k < limit && {
        val b3 = cells(k)
        b3 <= Space && (b3 == Space || b3 == Tab || b3 == Newline || b3 == Return)
      }
    do k += 1

    if k >= limit || cells(k) != Colon then return -2L

    if !seen then directMark()
    pos = k + 1
    directKeyHigh = high
    low

  // The split key protocol for generated parsers whose loop statically
  // knows which step is first: `directKeyWordFirst` expects no separator and
  // marks the depth's seen-bit; `directKeyWordNext` expects a comma and
  // consults no per-key state at all. Both preserve `directKeyWordFast`'s
  // exact sentinels and fallback discipline, so an opaque outcome still
  // resolves through the general, state-aware step.
  update def directKeyWordFirst(): Long =
    val limit = bufEnd
    var i = pos

    while
      i < limit && {
        val b = cells(i)
        b <= Space && (b == Space || b == Tab || b == Newline || b == Return)
      }
    do i += 1

    if i >= limit then return -2L
    val b = cells(i)

    if b == CloseBrace then
      pos = i + 1
      directPop()
      return -1L

    if b != Quote then return -2L
    val start = i + 1

    // Fused scan-and-pack: the word loaded to find the key's closing quote
    // *is* its packed form, so a short key costs one load and a 16-byte key
    // two — where the two-pass shape re-loaded the same words to pack after
    // scanning. A key at the window's edge takes the general step, exactly
    // like an escaped or oversized one.
    if start + 8 > limit then return -2L
    val word0: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start)
    val stops0 = stringStops(word0)
    var low = 0L
    var high = 0L
    var j = 0

    if stops0 != 0L then
      val length = java.lang.Long.numberOfTrailingZeros(stops0) >> 3
      j = start + length
      // The stop byte is already in the loaded word: verify it there rather
      // than through a bounds-checked array read.
      if ((word0 >>> (length*8)) & 0xFFL) != Quote || length == 0 then return -2L
      low = word0 & ((1L << (length*8)) - 1)
    else
      if start + 16 > limit then return -2L
      val word1: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start + 8)
      val stops1 = stringStops(word1)
      low = word0

      if stops1 != 0L then
        val length1 = java.lang.Long.numberOfTrailingZeros(stops1) >> 3
        j = start + 8 + length1
        if ((word1 >>> (length1*8)) & 0xFFL) != Quote then return -2L
        if length1 > 0 then high = word1 & ((1L << (length1*8)) - 1)
      else
        // Exactly sixteen cells, or too long for the fast path.
        j = start + 16
        if j >= limit || cells(j) != Quote then return -2L
        high = word1

    var k = j + 1

    while
      k < limit && {
        val b3 = cells(k)
        b3 <= Space && (b3 == Space || b3 == Tab || b3 == Newline || b3 == Return)
      }
    do k += 1

    if k >= limit || cells(k) != Colon then return -2L

    directMark()
    pos = k + 1
    directKeyHigh = high
    low

  update def directKeyWordNext(): Long =
    val limit = bufEnd
    var i = pos

    while
      i < limit && {
        val b = cells(i)
        b <= Space && (b == Space || b == Tab || b == Newline || b == Return)
      }
    do i += 1

    if i >= limit then return -2L
    var b = cells(i)

    if b == CloseBrace then
      pos = i + 1
      directPop()
      return -1L

    if b != Comma then return -2L
    i += 1

    while
      i < limit && {
        val b2 = cells(i)
        b2 <= Space && (b2 == Space || b2 == Tab || b2 == Newline || b2 == Return)
      }
    do i += 1

    if i >= limit then return -2L
    b = cells(i)

    if b != Quote then return -2L
    val start = i + 1

    // Fused scan-and-pack: the word loaded to find the key's closing quote
    // *is* its packed form, so a short key costs one load and a 16-byte key
    // two — where the two-pass shape re-loaded the same words to pack after
    // scanning. A key at the window's edge takes the general step, exactly
    // like an escaped or oversized one.
    if start + 8 > limit then return -2L
    val word0: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start)
    val stops0 = stringStops(word0)
    var low = 0L
    var high = 0L
    var j = 0

    if stops0 != 0L then
      val length = java.lang.Long.numberOfTrailingZeros(stops0) >> 3
      j = start + length
      // The stop byte is already in the loaded word: verify it there rather
      // than through a bounds-checked array read.
      if ((word0 >>> (length*8)) & 0xFFL) != Quote || length == 0 then return -2L
      low = word0 & ((1L << (length*8)) - 1)
    else
      if start + 16 > limit then return -2L
      val word1: Long = Words.load(Universal.cast[scala.Array[Byte]](cells), start + 8)
      val stops1 = stringStops(word1)
      low = word0

      if stops1 != 0L then
        val length1 = java.lang.Long.numberOfTrailingZeros(stops1) >> 3
        j = start + 8 + length1
        if ((word1 >>> (length1*8)) & 0xFFL) != Quote then return -2L
        if length1 > 0 then high = word1 & ((1L << (length1*8)) - 1)
      else
        // Exactly sixteen cells, or too long for the fast path.
        j = start + 16
        if j >= limit || cells(j) != Quote then return -2L
        high = word1

    var k = j + 1

    while
      k < limit && {
        val b3 = cells(k)
        b3 <= Space && (b3 == Space || b3 == Tab || b3 == Newline || b3 == Return)
      }
    do k += 1

    if k >= limit || cells(k) != Colon then return -2L

    pos = k + 1
    directKeyHigh = high
    low

  private[jacinta] update def directKeyIndexGeneral(table: Json.KeyTable)(using Tactic[Parse.Error])
  :   Int =

    skip()

    if directSeen() then
      must() match
        case CloseBrace =>
          advance()
          directPop()
          Json.KeyTable.End

        case Comma =>
          advance()
          skip()

          must() match
            case Quote      => advance() yet directKeyIndexTail(table)
            case CloseBrace => errorAt(Issue.ExpectedSomeValue('}'))
            case ch         => errorAt(Issue.ExpectedString(ch.toChar))

        case ch => errorAt(Issue.UnexpectedChar(ch.toChar))
    else
      must() match
        case CloseBrace =>
          advance()
          directPop()
          Json.KeyTable.End

        case Quote =>
          advance()
          directMark()
          directKeyIndexTail(table)

        case ch => errorAt(Issue.ExpectedString(ch.toChar))

  // After the opening quote: pack the key straight from the window and look
  // it up, falling back to a materialized key (escapes, long keys, or the
  // window's end) compared by string; then the trailing colon.
  private update def directKeyIndexTail(table: Json.KeyTable)(using Tactic[Parse.Error]): Int =
    val start = pos
    val limit = bufEnd
    var i = start

    while i < limit && StringScanContinue.readUnchecked(cells(i) & 0xFF) != 0 do i += 1

    val index =
      if i < limit && cells(i) == Quote && i - start <= 16 && i > start then
        val length = i - start
        val low = packBytes(cells, start, math.min(length, 8))
        val high = if length > 8 then packBytes(cells, start + 8, length - 8) else 0L
        pos = i + 1
        table.indexOf(low, high)
      else
        table.indexOfName(parseObjectKey())

    skip()

    if must() == Colon then
      advance()
      index
    else
      errorAt(Issue.ExpectedColon(peek.toChar))

  // After the opening quote: the key itself and its trailing colon.
  private update def directKeyTail()(using Tactic[Parse.Error]): String =
    val key = directKeyName()
    skip()

    if must() == Colon then
      advance()
      key
    else
      errorAt(Issue.ExpectedColon(peek.toChar))

  // Buffer-local fast path for an object key: scan to the closing quote
  // within the current window and probe the intern cache straight from the
  // local snapshot (same packed-Long scheme as `parseObjectKey`, which
  // handles escapes and window-crossing keys as the fallback). The cache
  // arrays are indexed through direct field paths only — binding one to a
  // local would hide the parser (see `reconcileLineation`).
  private update def directKeyName()(using Tactic[Parse.Error]): String =
    val start = pos
    val limit = bufEnd
    var i = start

    while i < limit && StringScanContinue.readUnchecked(cells(i) & 0xFF) != 0 do i += 1

    if i < limit && cells(i) == Quote then
      val length = i - start

      if length <= KeyCacheMaxBytes then
        val packedLow = packBytes(cells, start, math.min(length, 8))
        val packedHigh = if length > 8 then packBytes(cells, start + 8, length - 8) else 0L

        val index = ((packedLow.toInt ^ (packedLow >>> 32).toInt) ^
          (packedHigh.toInt ^ (packedHigh >>> 32).toInt)) & (KeyCacheSize - 1)

        val cached = keyCache(index)
        pos = i + 1

        if cached != null && keyCacheLow(index) == packedLow && keyCacheHigh(index) == packedHigh
        then cached
        else
          val fresh = new String(cells, start, length, java.nio.charset.StandardCharsets.ISO_8859_1)
          keyCache(index) = fresh
          keyCacheLow(index) = packedLow
          keyCacheHigh(index) = packedHigh
          fresh
      else
        val out = new String(cells, start, length, java.nio.charset.StandardCharsets.ISO_8859_1)
        pos = i + 1
        out
    else
      parseObjectKey()

  update def directOpenArray()(using Tactic[Parse.Error]): Unit =
    skip()

    if must() == OpenBracket then
      advance()
      directPush()
    else
      errorAt(Issue.ExpectedArray(peek.toChar))

  // True when another element follows (positioned at it, with any separator
  // comma consumed); false after consuming the closing bracket.
  update def directElement()(using Tactic[Parse.Error]): Boolean =
    // Buffer-local fast path, mirroring `directKeyIndexFast`.
    val limit = bufEnd
    var i = pos

    while
      i < limit && {
        val b = cells(i)
        b <= Space && (b == Space || b == Tab || b == Newline || b == Return)
      }
    do i += 1

    if i < limit then
      val b = cells(i)

      if b == CloseBracket then
        pos = i + 1
        directPop()
        return false

      if directSeen() then
        if b == Comma then
          pos = i + 1
          return true
      else
        directMark()
        pos = i
        return true

    directElementGeneral()

  // The split element protocol for generated collection loops that know
  // which step is first: `directElementFirst` expects a value or the closing
  // bracket and marks the depth; `directElementNext` expects a comma or the
  // closing bracket and consults no per-element state. Fallbacks preserve
  // `directElement`'s exact semantics.
  update def directElementFirst()(using Tactic[Parse.Error]): Boolean =
    val limit = bufEnd
    var i = pos

    while
      i < limit && {
        val b = cells(i)
        b <= Space && (b == Space || b == Tab || b == Newline || b == Return)
      }
    do i += 1

    if i < limit then
      val b = cells(i)

      if b == CloseBracket then
        pos = i + 1
        directPop()
        return false

      directMark()
      pos = i
      return true

    directElementGeneral()

  update def directElementNext()(using Tactic[Parse.Error]): Boolean =
    val limit = bufEnd
    var i = pos

    while
      i < limit && {
        val b = cells(i)
        b <= Space && (b == Space || b == Tab || b == Newline || b == Return)
      }
    do i += 1

    if i < limit then
      val b = cells(i)

      if b == CloseBracket then
        pos = i + 1
        directPop()
        return false

      if b == Comma then
        pos = i + 1
        return true

    directElementGeneral()

  private update def directElementGeneral()(using Tactic[Parse.Error]): Boolean =
    skip()

    if directSeen() then
      must() match
        case CloseBracket =>
          advance()
          directPop()
          false

        case Comma =>
          advance()
          true

        case ch => errorAt(Issue.ExpectedSomeValue(ch.toChar))
    else
      must() match
        case CloseBracket =>
          advance()
          directPop()
          false

        case _ =>
          directMark()
          true

  // Reposition at a previously-taken mark. Only valid inside the `holding`
  // block that produced the mark (which pins the buffer region).
  private update def rewind(using held: Cursor.Held)(start: Cursor.Mark in held.type): Unit =
    syncTo()

    // Block-scoped like `begin`; the parser snapshot is refreshed afterwards.
    locally:
      val current = cursor
      current.cue(start)

    syncFrom()

  // Scans the upcoming object for the given key and returns its string
  // value, leaving the reader where it started (the `hold` pins the region
  // so the whole object can be re-read afterwards). This is the dispatch
  // primitive for an internal discriminator field that may appear anywhere
  // in the object. `null` when the object ends without the key, or when its
  // value is not a string — mirroring `discriminate`'s `Unset` on the AST
  // path. Malformed content raises exactly as parsing it would.
  private[jacinta] update def directDiscriminant(key: String)(using Tactic[Parse.Error])
  :   String | Null =

    skip()
    val savedDepth = directDepth
    var result: String | Null = null

    holding:
      val start = begin()

      if must() != OpenBrace then errorAt(Issue.ExpectedObject(peek.toChar))
      advance()
      directPush()
      var name: String | Null = directKey()

      while name != null do
        if key == name then
          val raw: Any = directValue()

          raw.asMatchable match
            case tag: String => result = tag
            case _           => ()

          name = null
        else
          directSkipValue()
          name = directKey()

      rewind(start)

    directDepth = savedDepth
    result

  private[jacinta] update def directFail(issue: Issue)(using Tactic[Parse.Error]): Nothing =
    errorAt(issue)

  // ──────────────────────────────────────────────────────────────────────────
  // Fragments (see `Fragment`): one part of a document which has been cut at commas, read on
  // its own, and the parts joined. The loops above are left as they are; these are copies of
  // them, as the tracked ones are, which differ in two things. After each item they ask
  // whether the part has ended, and a container in which it has ended puts what it holds on
  // `fragmentHeads` and gives `Fragment.Suspended` in place of a value, as does every
  // container around it in turn. No token can run on past a comma which is outside a string,
  // so the scans of strings, numbers and keywords need no limit of their own; a part which
  // finds itself beyond its limit was cut where it should not have been, and fails.

  // Where the part ends, as a position in the document.
  private var fragmentLimit: Long = 0L

  // The containers the part has left open, innermost first.
  private val fragmentHeads: Scroll[Fragment.Piece] = Scroll()

  // A part or a join which fails is discarded for a parse of the whole document, which is
  // what reports the error; so the failure itself says nothing.
  private def fragmentFault()(using Tactic[Parse.Error]): Nothing =
    abort(Parse.Error(Json.Ast, Position(0, 0), Issue.PrematureEnd))

  // The node of an array which holds its items as they are, as `parseArray` makes it: of an
  // odd length, which its last place is there to make if its items are even in number, or
  // none.
  private def fragmentBoxed(items: Scroll[Any] | Null): Array[Any]^{} =
    val count = if items == null then 0 else items.nn.length
    val out = new scala.Array[Any](count | 1)
    if items != null then items.nn.copy(out, 0)
    if (count & 1) == 0 then out(count) = Json.Ast.arrayPad
    Universal.cast[Array[Any]^{}](out)

  // The node of an object, as `parseObject` makes it: with a table of its keys, if they are
  // many.
  private def fragmentPairs(items: Scroll[Any]): Array[Any]^{} =
    val out =
      if items.length > 2*Json.Ast.KeysLinear then keyed(items) else
        val pairs = new scala.Array[Any](items.length)
        items.copy(pairs, 0)
        pairs

    Universal.cast[Array[Any]^{}](out)

  private update def fragmentValue(bcdOnly: Boolean = false)(using Tactic[Parse.Error]): Any =
    if !more then errorAt(Issue.PrematureEnd)
    val ch = peek

    if (ch & 0xF8) == Num0 || (ch & 0xFE) == 0x38 then
      advance()
      parseNumber(ch & 0x0F, false, bcdOnly)
    else
      (ch: @switch) match
        case Quote       => advance() yet parseString()
        case Minus       => advance() yet parseValue(true, bcdOnly)
        case OpenBracket => advance() yet fragmentArray()
        case LowerF      => parseFalse()
        case LowerN      => parseNull()
        case LowerT      => parseTrue()
        case OpenBrace   => advance() yet fragmentObject()
        case other       => errorAt(Issue.ExpectedSomeValue(other.toChar))

  // `parseArray`, which may end with the part.
  private update def fragmentArray()(using Tactic[Parse.Error]): Any =
    var mode: Int = ModeUndecided
    var intItems:  Scroll[Int]  | Null = null
    var longItems: Scroll[Long] | Null = null
    var anyItems:  Scroll[Any]  | Null = null
    var first     = true
    var continue  = true
    var suspended = false

    inline def migrateIntToLong(): Unit =
      val src = intItems.nn
      val dst = getBcdLongBuffer()
      (0.z till src.length.z).each: index => dst.append(Bcd.repackBcdIntAsLong(src(index.n0)))
      relinquishBcdIntBuffer()
      intItems = null
      longItems = dst
      mode = ModeBcdLong

    inline def migrateIntToBoxed(): Unit =
      val src = intItems.nn
      val dst = getArrayBuffer()
      (0.z till src.length.z).each: index => dst.append(src(index.n0))
      relinquishBcdIntBuffer()
      intItems = null
      anyItems = dst
      mode = ModeBoxed

    inline def migrateLongToBoxed(): Unit =
      val src = longItems.nn
      val dst = getArrayBuffer()
      (0.z till src.length.z).each: index => dst.append(decodeBcdLongToScalar(src(index.n0)))
      relinquishBcdLongBuffer()
      longItems = null
      anyItems = dst
      mode = ModeBoxed

    inline def appendBcd(bcdLong: Long): Unit =
      val nibbles = ((bcdLong >>> 56) & 0x7FL).toInt

      if first then
        first = false

        if nibbles <= Bcd.MaxBcdIntNibbles then
          mode = ModeBcdInt
          val buf = getBcdIntBuffer()
          intItems = buf
          buf.append(Bcd.packBcdIntFromLong(bcdLong))
        else
          mode = ModeBcdLong
          val buf = getBcdLongBuffer()
          longItems = buf
          buf.append(bcdLong)
      else
        (mode: @switch) match
          case ModeBcdInt =>
            if nibbles <= Bcd.MaxBcdIntNibbles then
              intItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
            else
              migrateIntToLong()
              longItems.nn.append(bcdLong)

          case ModeBcdLong =>
            longItems.nn.append(bcdLong)

          case _ =>
            if nibbles <= Bcd.MaxBcdIntNibbles then
              anyItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
            else
              anyItems.nn.append(decodeBcdLongToScalar(bcdLong))

    inline def appendOther(value: Any): Unit =
      if first then
        first = false
        mode = ModeBoxed
        val buf = getArrayBuffer()
        anyItems = buf
        buf.append(value)
      else
        (mode: @switch) match
          case ModeBcdInt =>
            migrateIntToBoxed()
            anyItems.nn.append(value)

          case ModeBcdLong =>
            migrateLongToBoxed()
            anyItems.nn.append(value)

          case _ =>
            anyItems.nn.append(value)

    while continue do
      skip()

      must() match
        case CloseBracket =>
          if !first then errorAt(Issue.ExpectedSomeValue(']'))
          continue = false
          advance()

        case start =>
          var quick: Long = NotPlain
          val digit = start - Num0

          if digit >= 0 && digit <= 9 then
            pos += 1
            quick = plainNumber(digit)
            if quick == NotPlain then pos -= 1
          else if start == Minus && pos + 1 < bufEnd then
            val second = cells(pos + 1) - Num0

            if second >= 0 && second <= 9 then
              pos += 2
              quick = plainNumber(second)
              if quick == NotPlain then pos -= 2 else quick |= 0x8000_0000_0000_0000L

          val value: Any = if quick != NotPlain then Unset else fragmentValue(bcdOnly = true)

          if value.isInstanceOf[Fragment.Suspension] then
            suspended = true
            continue = false
          else
            skip()
            val ended = position >= fragmentLimit
            if position > fragmentLimit then fragmentFault()
            val terminator: Byte = if ended then Comma else must()

            terminator match
              case Comma | CloseBracket => ()
              case char                 => errorAt(Issue.ExpectedSomeValue(char.toChar))

            if quick != NotPlain then appendBcd(quick) else value match
              case bcdLong: Long => appendBcd(bcdLong)
              case _             => appendOther(value)

            if ended then
              suspended = true
              continue = false
            else
              if terminator == CloseBracket then continue = false
              advance()

    if suspended then
      val piece =
        (mode: @switch) match
          case ModeBcdInt =>
            val kept: Scroll[Int] = Scroll(intItems.nn.length)
            kept.append(intItems.nn)
            relinquishBcdIntBuffer()
            new Fragment.Piece(Fragment.Sequence, mode, kept, null, null, null, 0, false)

          case ModeBcdLong =>
            val kept: Scroll[Long] = Scroll(longItems.nn.length)
            kept.append(longItems.nn)
            relinquishBcdLongBuffer()
            new Fragment.Piece(Fragment.Sequence, mode, null, kept, null, null, 0, false)

          case ModeBoxed =>
            val kept: Scroll[Any] = Scroll(anyItems.nn.length)
            kept.append(anyItems.nn)
            relinquishArrayBuffer()
            new Fragment.Piece(Fragment.Sequence, mode, null, null, kept, null, 0, false)

          case _ =>
            new Fragment.Piece(Fragment.Sequence, mode, null, null, null, null, 0, false)

      fragmentHeads.append(piece)
      Fragment.Suspended
    else if first then
      fragmentBoxed(null)
    else
      (mode: @switch) match
        case ModeBcdInt =>
          val out = intItems.nn.freeze
          relinquishBcdIntBuffer()
          out

        case ModeBcdLong =>
          val out = longItems.nn.freeze
          relinquishBcdLongBuffer()
          out

        case _ =>
          val out = fragmentBoxed(anyItems.nn)
          relinquishArrayBuffer()
          out

  // `parseObject`, which may end with the part: after a member, or in the value of one, whose
  // key is then kept with the head.
  private update def fragmentObject()(using Tactic[Parse.Error]): Any =
    val items: Scroll[Any] = getArrayBuffer()
    var continue = true
    var suspended = false
    var pending: String | Null = null

    while continue do
      skip()

      must() match
        case Quote =>
          advance()
          val string = parseObjectKey()
          skip()

          must() match
            case Colon =>
              advance()
              skip()
              val value = fragmentValue()

              if value.isInstanceOf[Fragment.Suspension] then
                pending = string
                suspended = true
                continue = false
              else
                skip()

                if position >= fragmentLimit then
                  if position > fragmentLimit then fragmentFault()
                  items.append(string)
                  items.append(value)
                  suspended = true
                  continue = false
                else
                  must() match
                    case Comma =>
                      advance()
                      items.append(string)
                      items.append(value)
                      skip()

                    case CloseBrace =>
                      advance()
                      items.append(string)
                      items.append(value)
                      continue = false

                    case ch => errorAt(Issue.UnexpectedChar(ch.toChar))

            case ch => errorAt(Issue.ExpectedColon(ch.toChar))

        case CloseBrace =>
          if !items.isEmpty then errorAt(Issue.ExpectedSomeValue('}'))
          advance()
          continue = false

        case ch =>
          errorAt(Issue.ExpectedString(ch.toChar))

    if suspended then
      val kept: Scroll[Any] = Scroll(items.length)
      kept.append(items)
      relinquishArrayBuffer()
      val kind = Fragment.Record
      val mode = Fragment.Unpacked
      fragmentHeads.append(new Fragment.Piece(kind, mode, null, null, kept, pending, 0, false))
      Fragment.Suspended
    else
      val out = fragmentPairs(items)
      relinquishArrayBuffer()
      out

  // One part of a document, from `start` to `limit`. The first part starts with the document,
  // and holds its root or the start of it. Any other starts at a comma, in a container it
  // knows nothing of: it reads `, item` for as long as it can, taking the container for an
  // object if an item is a string and a colon, and for an array if not, and at a closing
  // bracket it has a tail, and goes on in the container around that one, of which it again
  // knows nothing. Its numbers are kept as the packed digits an array would be given, since
  // what an array makes of a number depends on the items before it, which are in another part.
  private[jacinta] update def parseFragment(start: Int, limit: Int, first: Boolean)
    ( using Tactic[Parse.Error] )
  :   Fragment =

    fragmentLimit = limit.toLong
    fragmentHeads.clear()
    val tails: Scroll[Fragment.Piece] = Scroll()
    val items: Scroll[Any] = getArrayBuffer()
    var kind = Fragment.Unknown
    var numbers = false
    var pending: String | Null = null
    var continue = true

    if first then
      bom()
      skip()
      if !more then abort(Parse.Error(Json.Ast, Position(0, 0), Issue.EmptyInput))
      kind = Fragment.Document
      val value = fragmentValue()

      if !value.isInstanceOf[Fragment.Suspension] then
        items.append(value)
        skip()
        if position > fragmentLimit then fragmentFault()
        if position < fragmentLimit then errorAt(Issue.SpuriousContent(peek.toChar))

      continue = false
    else
      pos = (start - base).toInt

    while continue do
      skip()

      if position >= fragmentLimit then
        if position > fragmentLimit then fragmentFault()
        continue = false
      else
        peek match
          case Comma =>
            advance()
            skip()
            val ch = must()

            if ch == Quote && kind != Fragment.Sequence then
              advance()
              val string = if kind == Fragment.Record then parseObjectKey() else parseString()
              skip()

              if more && peek == Colon then
                kind = Fragment.Record
                advance()
                skip()
                val value = fragmentValue()

                if value.isInstanceOf[Fragment.Suspension] then
                  pending = string
                  continue = false
                else
                  items.append(string)
                  items.append(value)
              else
                if kind == Fragment.Record then errorAt(Issue.ExpectedColon(must().toChar))
                kind = Fragment.Sequence
                items.append(string)
            else
              if kind == Fragment.Record then errorAt(Issue.ExpectedString(ch.toChar))
              kind = Fragment.Sequence
              val value = fragmentValue(bcdOnly = true)

              if value.isInstanceOf[Fragment.Suspension] then continue = false else
                if value.isInstanceOf[Long] then numbers = true
                items.append(value)

          case closer @ (CloseBracket | CloseBrace) =>
            if closer == CloseBracket && kind == Fragment.Record then fragmentFault()
            if closer == CloseBrace && kind == Fragment.Sequence then fragmentFault()
            advance()
            val kept: Scroll[Any] = Scroll(items.length)
            kept.append(items)
            val mode = Fragment.Unpacked
            tails.append(new Fragment.Piece(kind, mode, null, null, kept, null, closer, numbers))
            items.clear()
            kind = Fragment.Unknown
            numbers = false

          case ch =>
            errorAt(Issue.UnexpectedChar(ch.toChar))

    val kept: Scroll[Any] = Scroll(items.length)
    kept.append(items)
    relinquishArrayBuffer()
    val valley = new Fragment.Piece(kind, Fragment.Unpacked, null, null, kept, pending, 0, numbers)
    val heads: Scroll[Fragment.Piece] = Scroll(fragmentHeads.length)
    while !fragmentHeads.isEmpty do heads.append(fragmentHeads.pull())
    new Fragment(tails, valley, heads)

  // The join reads the parts' pieces in the order the document has them: for each part its
  // tails, then its valley, then its heads. `joinStep` moves to the next and says which it is.
  private inline val JoinEnd   = 0
  private inline val JoinClose = 1
  private inline val JoinItems = 2
  private inline val JoinChild = 3

  private var joinParts: Scroll[Fragment]      = Scroll()
  private var joinPart:  Int                   = 0
  private var joinTail:  Int                   = 0
  private var joinHead:  Int                   = 0
  private var joinSunk:  Boolean               = false
  private var joinPiece: Fragment.Piece | Null = null

  private update def joinStep(): Int =
    var event = -1

    while event < 0 do
      if joinPart >= joinParts.length then event = JoinEnd else
        val fragment = joinParts(joinPart)

        if !joinSunk then
          if joinTail < fragment.tails.length then
            joinPiece = fragment.tails(joinTail)
            joinTail += 1
            event = JoinClose
          else
            joinPiece = fragment.valley
            joinSunk = true
            event = JoinItems
        else if joinHead < fragment.heads.length then
          joinPiece = fragment.heads(joinHead)
          joinHead += 1
          event = JoinChild
        else
          joinPart += 1
          joinTail = 0
          joinHead = 0
          joinSunk = false

    event

  // The document the parts make. A head opens a container, which the pieces after it fill:
  // a head is a child, begun; a valley is more items; and a tail is the last of them, and
  // closes it. A container is closed by the same code as closes one in `parseArray` and
  // `parseObject`, from the same items in the same order, so it is the node they would have
  // made. Every way the pieces may fail to fit (a bracket with nothing open, or of the wrong
  // kind; a member in an array; a container never closed) is an error.
  private[jacinta] update def join(parts: Scroll[Fragment])(using Tactic[Parse.Error]): Any =
    joinParts = parts
    joinPart = 0
    joinTail = 0
    joinHead = 0
    joinSunk = false
    arrayBufferId = -1
    bcdLongBufferId = -1
    bcdIntBufferId = -1
    var root: Any = Unset
    var found = false
    var continue = true

    while continue do
      joinStep() match
        case JoinEnd =>
          continue = false

        case JoinChild =>
          if found then fragmentFault()
          root = joinContainer(joinPiece.nn)
          found = true

        case JoinItems =>
          val piece = joinPiece.nn
          val count = piece.values.nn.length

          if piece.kind == Fragment.Document then
            if count == 1 then
              root = piece.values.nn(0)
              found = true
          else if piece.kind != Fragment.Unknown || count > 0 then
            fragmentFault()

        case _ =>
          fragmentFault()

    joinParts = Scroll()
    joinPiece = null
    if !found then fragmentFault()
    root

  private update def joinContainer(head: Fragment.Piece)(using Tactic[Parse.Error]): Any =
    if head.kind == Fragment.Sequence then joinArray(head) else joinObject(head)

  private update def joinObject(head: Fragment.Piece)(using Tactic[Parse.Error]): Any =
    val items: Scroll[Any] = getArrayBuffer()
    items.append(head.values.nn)
    var pending: String | Null = head.key
    var continue = true

    while continue do
      val event = joinStep()

      if event == JoinEnd then fragmentFault()
      else if event == JoinChild then
        if pending == null then fragmentFault()
        val child = joinContainer(joinPiece.nn)
        items.append(pending.nn)
        items.append(child)
        pending = null
      else
        val piece = joinPiece.nn
        if pending != null then fragmentFault()
        if piece.kind == Fragment.Sequence || piece.kind == Fragment.Document then fragmentFault()
        items.append(piece.values.nn)

        if event == JoinClose then
          if piece.closer != CloseBrace then fragmentFault()
          continue = false
        else
          pending = piece.key

    val out = fragmentPairs(items)
    relinquishArrayBuffer()
    out

  // An array's items are given to the same three containers, by the same rules, as
  // `parseArray` gives them to, starting from the state its head was left in.
  private update def joinArray(head: Fragment.Piece)(using Tactic[Parse.Error]): Any =
    var mode: Int = head.mode
    var intItems:  Scroll[Int]  | Null = null
    var longItems: Scroll[Long] | Null = null
    var anyItems:  Scroll[Any]  | Null = null
    var first    = mode == ModeUndecided
    var continue = true

    (mode: @switch) match
      case ModeBcdInt =>
        val buf = getBcdIntBuffer()
        buf.append(head.ints.nn)
        intItems = buf

      case ModeBcdLong =>
        val buf = getBcdLongBuffer()
        buf.append(head.longs.nn)
        longItems = buf

      case ModeBoxed =>
        val buf = getArrayBuffer()
        buf.append(head.values.nn)
        anyItems = buf

      case _ =>
        ()

    inline def migrateIntToLong(): Unit =
      val src = intItems.nn
      val dst = getBcdLongBuffer()
      (0.z till src.length.z).each: index => dst.append(Bcd.repackBcdIntAsLong(src(index.n0)))
      relinquishBcdIntBuffer()
      intItems = null
      longItems = dst
      mode = ModeBcdLong

    inline def migrateIntToBoxed(): Unit =
      val src = intItems.nn
      val dst = getArrayBuffer()
      (0.z till src.length.z).each: index => dst.append(src(index.n0))
      relinquishBcdIntBuffer()
      intItems = null
      anyItems = dst
      mode = ModeBoxed

    inline def migrateLongToBoxed(): Unit =
      val src = longItems.nn
      val dst = getArrayBuffer()
      (0.z till src.length.z).each: index => dst.append(decodeBcdLongToScalar(src(index.n0)))
      relinquishBcdLongBuffer()
      longItems = null
      anyItems = dst
      mode = ModeBoxed

    def appendBcd(bcdLong: Long): Unit =
      val nibbles = ((bcdLong >>> 56) & 0x7FL).toInt

      if first then
        first = false

        if nibbles <= Bcd.MaxBcdIntNibbles then
          mode = ModeBcdInt
          val buf = getBcdIntBuffer()
          intItems = buf
          buf.append(Bcd.packBcdIntFromLong(bcdLong))
        else
          mode = ModeBcdLong
          val buf = getBcdLongBuffer()
          longItems = buf
          buf.append(bcdLong)
      else
        (mode: @switch) match
          case ModeBcdInt =>
            if nibbles <= Bcd.MaxBcdIntNibbles then
              intItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
            else
              migrateIntToLong()
              longItems.nn.append(bcdLong)

          case ModeBcdLong =>
            longItems.nn.append(bcdLong)

          case _ =>
            if nibbles <= Bcd.MaxBcdIntNibbles then
              anyItems.nn.append(Bcd.packBcdIntFromLong(bcdLong))
            else
              anyItems.nn.append(decodeBcdLongToScalar(bcdLong))

    def appendOther(value: Any): Unit =
      if first then
        first = false
        mode = ModeBoxed
        val buf = getArrayBuffer()
        anyItems = buf
        buf.append(value)
      else
        (mode: @switch) match
          case ModeBcdInt =>
            migrateIntToBoxed()
            anyItems.nn.append(value)

          case ModeBcdLong =>
            migrateLongToBoxed()
            anyItems.nn.append(value)

          case _ =>
            anyItems.nn.append(value)

    while continue do
      val event = joinStep()

      if event == JoinEnd then fragmentFault()
      else if event == JoinChild then appendOther(joinContainer(joinPiece.nn))
      else
        val piece = joinPiece.nn
        if piece.key != null then fragmentFault()
        if piece.kind == Fragment.Record || piece.kind == Fragment.Document then fragmentFault()
        val values = piece.values.nn

        if !piece.numbers && mode == ModeBoxed then anyItems.nn.append(values) else
          (0.z till values.length.z).each: index =>
            values(index.n0) match
              case bcdLong: Long => appendBcd(bcdLong)
              case value         => appendOther(value)

        if event == JoinClose then
          if piece.closer != CloseBracket then fragmentFault()
          continue = false

    if first then fragmentBoxed(null) else
      (mode: @switch) match
        case ModeBcdInt =>
          val out = intItems.nn.freeze
          relinquishBcdIntBuffer()
          out

        case ModeBcdLong =>
          val out = longItems.nn.freeze
          relinquishBcdLongBuffer()
          out

        case _ =>
          val out = fragmentBoxed(anyItems.nn)
          relinquishArrayBuffer()
          out
