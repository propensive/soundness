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
package turbulence

import java.io as ji
import java.lang as jl

import scala.caps
import scala.compiletime
import scala.language.adhocExtensions

import anticipation.*
import denominative.*
import hieroglyph.*
import hypotenuse.*
import prepositional.*
import rudiments.*
import symbolism.*
import vacuous.*
import zephyrine.*
import LineSeparation.*

inline def more[value](using value: value aka "more"): value =
  // The explicit import outranks the deindexing `apply`, which would otherwise shadow the
  // `Tagged` unwrapping.
  value()

// A stream is read by consuming it: it is a capability and not a value which a `Streamable`
// instance could be asked to stream again, so it has a `read` of its own, which the compiler
// prefers to the generic one for its more specific receiver. This is what lets the stream of
// an open file, or of a pipeline over one, be read as text within the block which owns it.
extension (consume stream: (Stream[Data] over Credit)^)
  def read[result](using readable: (Chain[Data] is Readable to result)^, buffering: Buffering)
  :   result =

    readable.read(stream.chain)

extension [value](value: value)
  // A streamable value's pull endpoint: the fluent form of
  // `Streamable.stream` (`file.source`, `entry.source`). (Named `source`
  // because zephyrine's `.stream` constructor already owns that name under
  // the flat `soundness.*` re-export.)
  def source[element](using streamable: (value is Streamable by element over Credit)^)
  :   (Stream[element] over Credit)^ =

    streamable.stream(value)

  inline def read[result](using readable: (value is Readable to result)^): result =
    readable.read(value)


  def writeTo[target](target: target)[element]
    // Capture-polymorphic evidence: writers built from an `Emit[Truncation.Error]` capture it; the
    // write completes within this call, so nothing is retained and the result stays `Unit`.
    ( using streamable: (value is Streamable by element over Credit)^,
            writable:   (target is Writable by element)^ )
  :   Unit =

    writable.write(target, streamable.stream(value))

extension [value](value: value)
  // Loads a document from a source, preferring bytes as `read` does: a byte-streamable source
  // feeds a byte-native `Loadable` directly, or a text one through a `Charset`; a text source
  // feeds a text `Loadable` directly, or a byte one through a `Codepage`; and a source that is
  // not streamable but readable whole as `Data` (a filesystem path) is loaded from its bytes.
  // The cases are tried in that order, so no source-side typeclass is needed: `Loadable` is
  // the only one.
  inline def load[result <: Documentary]: Document[result] = compiletime.summonFrom:
    case streamable: ((`value` is Streamable by Data over Credit)^) =>
      Loadable.fromData[result](streamable.stream(value))

    case streamable: ((`value` is Streamable by Text over Credit)^) =>
      Loadable.fromText[result](streamable.stream(value))

    // A source that is not streamable is read whole as bytes, exactly as `value.read[Data]`
    // (galilei's `pathReadable`); a source with no such instance fails here with `read`'s
    // own missing-instance diagnostic. The consuming loader takes the fresh one-chunk stream.
    case _ =>
      // The instance is summoned here, at the expansion site, and handed over as a parameter:
      // a local binding of it would hide `value` from the separation checker.
      Loadable.fromData[result]
        ( Loadable.whole(value)(using compiletime.summonInline[((`value` is Readable to Data)^)]) )

extension (consume stream: (Stream[Text] over Credit)^)
  // Split a character stream into a record stream of its lines (each `Text`,
  // without its terminator), under the ambient `LineSeparation` policy. Drain
  // with `.records`/`.memoize`, or compose onward like any record stream.
  // (Named to steer clear of gossamer's value-level `lines` — same-named
  // extensions from different modules shadow, not overload, under the flat
  // `soundness.*` re-export.)
  def delineate(using lineSeparation: LineSeparation, buffering: Buffering)
  :   (Stream[Array[Text]^{}] over Credit)^ =

    stream.via(lineSeparation)

extension (text: Text)
  // Split a whole `Text` into its lines through the SAME `LineSeparation`
  // duct as the streaming form, driven directly over the value as a single
  // window (`Duct.feed`) — no stream endpoint, no credit machinery. One
  // implementation, two drivers.
  @targetName("delineateText")
  def delineate(using lineSeparation: LineSeparation, buffering: Buffering): Array[Text]^{} =
    Duct.feed(text, LineSeparation.lines.duct(lineSeparation))

extension (data: Data)
  // Split whole bytes into lines: whole-value character decoding, then the
  // lines duct as above.
  @targetName("delineateWholeData")
  def delineate
    ( using decoder: Charset, lineSeparation: LineSeparation, buffering: Buffering )
  :   Array[Text]^{} =

    decoder.decoded(data).delineate

extension (consume stream: (Stream[Data] over Credit)^)
  // Split a byte stream into its lines. Where the encoding is ASCII-transparent
  // — UTF-8 and the single-byte encodings, in which a `0x0A` byte can only be a
  // terminator — the separators are found in the raw bytes and each line is
  // decoded whole, in one fused JDK call, with no separate decoding stage and no
  // intermediate `char[]`. Any other encoding (UTF-16 above all, whose code
  // units contain `0x0A` bytes) decodes first and splits the characters.
  @targetName("delineateData")
  def delineate
    ( using decoder: Charset, lineSeparation: LineSeparation, buffering: Buffering )
  :   (Stream[Array[Text]^{}] over Credit)^ =

    val charset = decoder.encoding.charset

    if LineSeparation.asciiTransparent(charset)
    then stream.viaDuct(LineSeparation.byteLines(lineSeparation, charset))
    else stream.via(decoder).delineate

extension (consume stream: (Stream[Data] over Credit)^)
  // View a pull endpoint as a `java.io.InputStream` for handing to JDK APIs:
  // each `read` pulls through the window (one block of credit at a time) and
  // never materializes a chunk; `close` closes the endpoint. The kernel-native
  // replacement for `chain.inputStream`.
  def inputStream(using buffering: Buffering): ji.InputStream^ =
    val block = buffering.capacity(Substrate.Bytes)

    new ji.InputStream:
      // A JDK class cannot extend `Stateful`; the flag is this adapter's only state.
      // [field-purity] ended flag in JDK InputStream adapter
      @caps.unsafe.untrackedCaptures
      private var ended: Boolean = false

      // The count of bytes now readable in the window: refills (skipping
      // zero-credit grants) until data arrives or the stream ends.
      private def ensure(): Int =
        if ended then -1 else stream.refill(Credit(block)) match
          case count: Int => if count == 0 then ensure() else count

          case _ =>
            ended = true
            stream.close()
            -1

      override def read(): Int =
        val available = ensure()

        if available < 0 then -1 else
          var byte: Int = 0

          stream.lend: region => range =>
            region.visit(range.capped(1)): index => byte = region(index) & 0xff

          stream.skip(1)
          byte

      override def read(target: scala.Array[Byte] | Null, offset: Int, length: Int): Int =
        if length == 0 then 0 else
          val available = ensure()

          if available < 0 then -1 else
            val take = available.min(length)

            // The cast launders the Java-signature parameter's capture: the caller hands
            // this array over to be filled, so treating it as exclusive is sound.
            val buffer: scala.Array[Byte]^ = Universal.cast[scala.Array[Byte]^](target.nn)

            stream.lend: region =>
              range =>
                Slate.over[Data, Int](buffer, offset, offset + take): slate =>
                  space => region.transfer(range.capped(take))(slate)(space)

            stream.skip(take)
            take

      override def close(): Unit = if !ended then
        ended = true
        stream.close()

extension (consume stream: (Stream[Data] over Credit)^)
  // Adapt a pull endpoint to the HTTP-body interchange protocol: each `next`
  // refills with `limit` credit and materializes the delivered region. Internal plumbing
  // for HTTP backends, so deliberately not exported to `soundness`.
  def httpBody: HttpStreams.Body^ = limit =>
    stream.refill(Credit(limit)) match
      case count: Int =>
        val take = count.min(limit)
        val chunk = stream.lend: region => range => region.materialize(range.capped(take))
        stream.skip(take)
        chunk

      case _ =>
        null

extension (body: HttpStreams.Body)
  // View an HTTP-body interchange value as a pull endpoint, one chunk per
  // block-sized request. Not exported to `soundness`, where it would sit beside
  // zephyrine's `stream`.
  def stream(using buffering: Buffering): (Stream[Data] over Credit)^ =
    new Stream[Data]:
      type Transport = Credit

      private val block: Int = buffering.capacity(Substrate.Bytes)
      private var chunk: Data = Universal.cast[Data](Array.empty[Byte])
      private var start0: Int = 0
      private var limit0: Int = 0
      private var ended: Boolean = false

      // The chunk is immutable and only ever read through the window.
      protected def storage0: AnyRef = Universal.cast[AnyRef](chunk)
      def start: Int = start0
      def limit: Int = limit0
      update def skip(count: Int): Unit = start0 += count

      update def refill(demand: Credit): Optional[Int] =
        if limit0 > start0 then limit0 - start0
        else if ended then Unset
        else
          val granted = summon[Credit is Regulation].grant(demand)

          if granted == 0 then 0 else
            body.next(block.min(granted)) match
              case null =>
                ended = true
                Unset

              case data: Data @unchecked =>
                chunk = data
                start0 = 0
                limit0 = data.length
                if limit0 == 0 then refill(demand) else limit0

package lineSeparation:
  given carriageReturnLineSeparation
  :   LineSeparation(NewlineSeq.Cr, Action.Nl, Action.Skip, Action.Nl, Action.Nl)

  given strictCarriageReturnLineSeparation
  :   LineSeparation(NewlineSeq.Cr, Action.Nl, Action.Lf, Action.NlLf, Action.LfNl)

  given linefeedLineSeparation
  :   LineSeparation(NewlineSeq.Lf, Action.Skip, Action.Nl, Action.Nl, Action.Nl)

  given strictLinefeedsLineSeparation
  :   LineSeparation(NewlineSeq.Lf, Action.Cr, Action.Nl, Action.CrNl, Action.NlCr)

  given carriageReturnLinefeedLineSeparation
  :   LineSeparation(NewlineSeq.CrLf, Action.Skip, Action.Lf, Action.Nl, Action.LfNl)

  given adaptiveLinefeedLineSeparation
  :   LineSeparation(NewlineSeq.Lf, Action.Nl, Action.Nl, Action.Nl, Action.Nl)

  given javaBaseLineSeparation: LineSeparation = jl.System.lineSeparator.nn match
    case "\r\n"    => carriageReturnLinefeedLineSeparation
    case "\r"      => carriageReturnLineSeparation
    case "\n"      => linefeedLineSeparation
    case _: String => adaptiveLinefeedLineSeparation

extension [element](stream: Chain[element])
  // Collapses each run of consecutive equal elements to one, lazily; distinct from
  // `deduplicate`, which is the key-projected, whole-collection `distinctBy`.
  def condense(using element is Discernible): Chain[element] =
    def recur(last: element, stream: Chain[element]): Chain[element] =
      stream.flow(Chain()):
        if last == next then recur(last, more) else next #:: recur(next, more)

    stream.flow(Chain())(next #:: recur(next, more))

  // `next`/`more` are bound with `aka`-label refinements; under capture checking the
  // labelled singleton type does not simplify away in every position (the aka-Tagged/
  // castbox class), so use sites strip it with `next.asInstanceOf[element]`.
  inline def flow[result](inline termination: => result)
    ( inline proceed: (element aka "next", Chain[element] aka "more") ?=> result )
  :   result =

    stream match
      case next #:: more => proceed(using next.aka["next"], more.aka["more"])
      case _             => termination


extension (stream: Chain[Data])
  def drop(bytes: Memory): Chain[Data] =
    def recur(stream: Chain[Data], count: Memory): Chain[Data] = stream.flow(Chain()):
      if next.bytes < count
      then recur(more, count - next.bytes)
      else
        // hoisted: a fresh array built inside `#::`'s by-name operand (which would
        // capture the enclosing context) could not escape it.
        val head: Data =
          Universal.cast[Data](next.segment((count.long.toInt).z till (next.length).z))

        head #:: more

    recur(stream, bytes)

  // Re-chunk the stream into buffers whose sizes are drawn from `chunkSize`, evaluated afresh for
  // each buffer (so a caller may sample a distribution, or hand in a constant).
  def shred(chunkSize: => Int): Chain[Data]^{chunkSize} =
    // The size is drawn separately so that each fresh buffer can go straight into `recur`'s
    // `consume` parameter: binding it to a `val` first would alias the exclusive reference.
    def newSize(): Int = chunkSize.max(1)
    def newArray(size: Int): Array[Byte]^ = Array.allocate[Byte](size)

    // The buffer is threaded through `consume`, so each chunk emitted downstream is frozen
    // by the one producer that could still have written to it.
    def recur
      ( stream:    Chain[Data],
        sourcePos: Int,
        consume dest: Array[Byte]^,
        destSize:  Int,
        destPos:   Int )
    :   Chain[Data]^{chunkSize} =

      stream match
        case source #:: more =>
          val ready = source.length - sourcePos
          val free = destSize - destPos

          if ready < free then
            dest.place(source, sourcePos, destPos, ready)
            recur(more, 0, dest, destSize, destPos + ready)
          else if free < ready then
            dest.place(source, sourcePos, destPos, free)
            val chunk = Array.freeze(dest)
            val size = newSize()
            Universal.cast[Data](chunk) #:: recur(stream, sourcePos + free, newArray(size), size, 0)
          else // free == ready
            dest.place(source, sourcePos, destPos, free)
            val chunk = Array.freeze(dest)
            val size = newSize()
            Universal.cast[Data](chunk) #:: recur(more, 0, newArray(size), size, 0)

        case _ =>
          if destPos == 0 then Chain()
          else
            val out = Array.allocate[Byte](destPos)
            out.place(Array.freeze(dest), 0, 0, destPos)
            Chain(Universal.cast[Data](Array.freeze(out)))

    val size = newSize()
    recur(stream, 0, newArray(size), size, 0)

  def take(bytes: Memory): Chain[Data] =
    def recur(stream: Chain[Data], count: Memory): Chain[Data] =
      stream.flow(Chain()):
        if next.bytes < count then
          // hoisted, as in `drop`: the by-name tail would otherwise retain the flow's context
          val head: Data = next
          val rest: Chain[Data] = more
          val remaining: Memory = count - next.bytes
          head #:: recur(rest, remaining)
        else
          Chain(Universal.cast[Data](next.segment((0).z till (count.long.toInt).z)))

    recur(stream, bytes)

  def inputStream: ji.InputStream = new ji.InputStream:
    // A JDK adapter, not a capability class: its staging slots are untracked.
    // [field-purity] staging var in JDK InputStream adapter
    @caps.unsafe.untrackedCaptures private var current: Chain[Data] = stream
    // [field-purity]
    @caps.unsafe.untrackedCaptures private var offset: Int = 0
    // [field-purity]
    @caps.unsafe.untrackedCaptures private var focus: Data = Universal.cast[Data](Array.empty[Byte])

    override def available(): Int =
      val diff = focus.length - offset

      if diff > 0 then diff
      else if current.nil then 0
      else current match
        case first #:: rest =>
          focus = first
          current = rest
          offset = 0
          available()

        case _ =>
          0

    override def close(): Unit = ()

    def read(): Int =
      if available() == 0 then -1 else (focus.readUnchecked(offset) & 0xff).also(offset += 1)

    override def read(array: scala.Array[Byte] | Null, arrayOffset: Int, length: Int): Int =
      if length == 0 then 0 else
        val count = length.min(available())

        if count == 0 then -1 else
          if count > 0 then jl.System.arraycopy(focus, offset, array, arrayOffset, count)
          offset += count
          count

// `Truncation` moved to zephyrine, with `Stream.Source`, whose pull raises it; the name is kept
// here for the modules that import it from turbulence. It is exported from this file, and not
// from one named for it: a file with a dot in its name has a package object whose name is
// encoded, and Fury fails a module which has one (propensive/fury#52).
export zephyrine.Truncation
