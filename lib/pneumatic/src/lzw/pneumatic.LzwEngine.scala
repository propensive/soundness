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
package pneumatic

import scala.caps

import anticipation.*
import denominative.*
import prepositional.*
import zephyrine.*

// LZW, as used by TIFF and PDF: MSB-first codes of 9 to 12 bits, code 256 clearing the
// table and 257 ending the data. The algorithm lives in plain engine classes — the moral
// equivalent of `juz.Deflater`, so the lazy `Chain` drivers may close over them exactly
// as `Zlib`'s do over a deflater — and the `Duct` stages are thin wrappers.
//
// With `earlyChange` — the TIFF/PDF default — both sides widen their codes one table entry
// sooner. The decoder's table trails the encoder's by one entry, so the encoder widens (and
// clears) at a `nextCode` threshold one higher than the decoder's table-length threshold,
// which is what keeps the two in step.
private[pneumatic] trait LzwEngine extends caps.Mutable:
  // The engine's produced-but-undelivered output, staged flat (see `ByteSink`).
  protected val pending: ByteSink^ = ByteSink()

  update def accept(bytes: Array[Byte]^{caps.any.rd}, offset: Int, length: Int): Unit
  update def finish(): Unit

  update def deliver(target: scala.Array[Byte]^, offset: Int, space: Int): Int =
    pending.drainInto(target, offset, space)

  // Everything not yet delivered, drained in one immutable piece: the whole-value
  // counterpart of `deliver`.
  update def gather(): Data = Array.unsafeFrozen(pending.take())

private[pneumatic] class LzwEncoder(earlyChange: Boolean) extends LzwEngine:
  // The code for each sequence which has one, keyed by the code of all but its last byte and
  // that byte, packed into one `Int`: a code is less than 4096, so it sits above the byte's
  // eight bits. A table of primitives, read once for every byte of input.
  private val codes: Registry[Int, Int]^ = Registry[Int, Int]()

  private var nextCode = 258
  private var width = 9
  private var prefix = -1
  private var bits = 0L
  private var bitCount = 0
  private var begun = false
  private var ended = false

  private val early: Int = if earlyChange then 1 else 0

  private update def emit(code: Int): Unit =
    bits = (bits << width) | code
    bitCount += width

    while bitCount >= 8 do
      pending.append(((bits >> (bitCount - 8)) & 0xff).toByte)
      bitCount -= 8

  update def accept(bytes: Array[Byte]^{caps.any.rd}, offset: Int, length: Int): Unit =
    if !begun then
      emit(256)
      begun = true

    var i = 0

    while i < length do
      val byte = bytes.readUnchecked(offset + i)

      if prefix < 0 then prefix = byte & 0xff else
        val sequence = (prefix << 8) | (byte & 0xff)
        val code = codes.fetch(sequence, -1)

        if code >= 0 then prefix = code else
          emit(prefix)
          codes(sequence) = nextCode
          nextCode += 1

          // The decoder's table trails by one entry, so its thresholds sit one lower.
          if nextCode >= (1 << width) + 1 - early && width < 12 then width += 1

          if nextCode >= 4096 - early then
            emit(256)
            codes.clear()
            nextCode = 258
            width = 9

          prefix = byte & 0xff

      i += 1

  update def finish(): Unit =
    if !ended then
      if !begun then
        emit(256)
        begun = true

      if prefix >= 0 then
        emit(prefix)
        prefix = -1

      emit(257)
      if bitCount > 0 then emit(0) // pad the final code out to a byte boundary
      bitCount = 0
      ended = true

private[pneumatic] class LzwDecoder(earlyChange: Boolean) extends LzwEngine:
  // A code is at most twelve bits, so the table never needs more than 4096 entries: a flat
  // array and a count, which a decoder reads once for every code. (A `Sequence` here measured
  // a fifth slower, since each read walks a tree.)
  private var table: scala.Array[scala.Array[Byte]]^ = new scala.Array(4096)
  private var count: Int = 0

  private var width = 9
  private var bits = 0L
  private var bitCount = 0
  private var finished = false

  private var previous: scala.Array[Byte] = new scala.Array[Byte](0)

  private val early: Int = if earlyChange then 1 else 0

  reset()

  private update def reset(): Unit =
    var byte = 0

    while byte < 256 do
      table(byte) = scala.Array(byte.toByte)
      byte += 1

    table(256) = new scala.Array[Byte](0) // the clear code
    table(257) = new scala.Array[Byte](0) // the end-of-data code
    count = 258
    width = 9
    previous = new scala.Array[Byte](0)

  private update def interpret(): Unit =
    val code = ((bits >> (bitCount - width)) & ((1L << width) - 1)).toInt
    bitCount -= width

    code match
      case 256 =>
        reset()

      case 257 =>
        finished = true

      case code =>
        val entry: scala.Array[Byte] =
          if code < count then table(code)
          else if code == count && previous.length > 0 then previous :+ previous(0)
          else Corruption.corrupt("an LZW code is not in the table")

        pending.append(entry, 0, entry.length)

        // Entries past the last twelve-bit code could never be named, so they are not kept.
        if previous.length > 0 && count < 4096 then
          table(count) = previous :+ entry(0)
          count += 1

        previous = entry
        if count >= (1 << width) - early && width < 12 then width += 1

  update def accept(bytes: Array[Byte]^{caps.any.rd}, offset: Int, length: Int): Unit =
    var consumed = 0

    while consumed < length do
      while bitCount <= 56 && consumed < length do
        bits = (bits << 8) | (bytes.readUnchecked(offset + consumed) & 0xff)
        bitCount += 8
        consumed += 1

      while bitCount >= width && !finished do interpret()
      if finished then consumed = length // trailing bytes after end-of-data are noise

  update def finish(): Unit = while bitCount >= width && !finished do interpret()

// The `Duct` stages: thin wrappers presenting an engine to the streaming kernel. All output
// is staged through the engine's retained `pending` buffer, drained into whatever target
// space each step or flush offers. The engine is created by the by-name argument inside the
// stage, so the stage owns it exclusively.
private[pneumatic] class LzwStage(engine0: => LzwEngine^) extends Duct[Data, Data]:
  type Transport = Credit
  type Upstream = Credit

  private val engine: LzwEngine^ = engine0
  private var finishing = false

  def regulation: Credit is Regulation = summon[Credit is Regulation]
  def translate(demand: Credit): Credit = demand

  update def step(source: Region[Data]^{scala.caps.any.rd})(range: Interval in source.type)
    (target: Slate[Data])(space: Interval in target.type)
  :   Duct.Progress =

    val sourceInterval: Interval = range

    source.borrow(range): (bytes, offset, length) =>
      engine.accept(Universal.cast[Array[Byte]^{caps.any.rd}](bytes), offset, length)

    Duct.Progress(sourceInterval.size, target.borrow(space)(engine.deliver(_, _, _)))

  override update def flush(target: Slate[Data])(space: Interval in target.type): Int =
    if !finishing then
      engine.finish()
      finishing = true

    target.borrow(space)(engine.deliver(_, _, _))
