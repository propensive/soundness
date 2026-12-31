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
package zephyrine

import scala.annotation.tailrec
import scala.caps

import anticipation.*
import denominative.*
import hieroglyph.*
import prepositional.*
import vacuous.*

// The ducts of character decoding and encoding for a platform where the JDK's character sets are
// better not named (#2815): `Ductile` has those the JVM uses. These go through an encoding's own
// `Transcription`, which for UTF-8, ASCII and ISO-8859-1 is arithmetic. They substitute what is
// malformed just as the JVM's do, and run on the JVM too, where the tests hold each to the other.
@unexported
object Transduction:
  private[zephyrine] def decoder(consume stage: Charset^)(using buffering: Buffering)
  :   (Duct[Data, Text] { type Transport = Credit; type Upstream = Credit })^ =

    new Duct[Data, Text]:
      type Transport = Credit
      type Upstream = Credit

      private val decoder: Transcription.Decoder = stage.encoding.decoding()

      // The bytes of a character which the last region left incomplete, with what followed it.
      private val staging: scala.Array[Byte]^ =
        new scala.Array[Byte](buffering.capacity(Substrate.Bytes).max(8))

      private var staged: Int = 0
      private var total: Int = 0
      private var ended: Boolean = false

      def regulation: Credit is Regulation = summon[Credit is Regulation]

      // At most one output char per input byte, so char-credit is a sound byte-credit.
      def translate(demand: Credit): Credit = demand

      // An astral character is two chars at once, so guaranteed progress needs both slots.
      override def quantum: Int = 2

      // Decodes `[start, end)` as far as it can, substituting through the sanitizer; `base` is
      // the offset in the stream of the array's first byte.
      private update def decode
        ( bytes: scala.Array[Byte],
          start: Int,
          end:   Int,
          chars: scala.Array[Char]^,
          first: Int,
          limit: Int,
          base:  Int,
          last:  Boolean )
      :   Transcoding.Step =

        @tailrec
        def recur(read: Int, written: Int): Transcoding.Step =
          val step = decoder.decode(bytes, read, end, chars, written, limit, last)

          if step.status == Transcoding.Underflow || step.status == Transcoding.Overflow
          then step
          else if step.written >= limit
          then Transcoding.Step(step.read, step.written, Transcoding.Overflow)
          else
            val next =
              stage.sanitizer.sanitize(base + step.read, stage.encoding).lay(step.written): char =>
                chars(step.written) = char
                step.written + 1

            recur(step.read + step.status, next)

        recur(start, first)

      // Decodes what is staged, and keeps what is still incomplete.
      private update def unstage(chars: scala.Array[Char]^, first: Int, limit: Int, last: Boolean)
      :   Transcoding.Step =

        val step = decode(staging, 0, staged, chars, first, limit, total, last)
        total += step.read
        staged -= step.read
        System.arraycopy(staging, step.read, staging, 0, staged)
        step

      update def step(source: Region[Data]^{scala.caps.any.rd})(range: Interval in source.type)
        (target: Slate[Text])(space: Interval in target.type)
      :   Duct.Progress =

        val sourceInterval: Interval = range
        val start = sourceInterval.start.n0
        val size = sourceInterval.size
        val targetInterval: Interval = space
        val first = targetInterval.start.n0
        val limit = first + targetInterval.size

        // The kernel's own index arithmetic: it takes responsibility for the bounds.
        given Unsafe = Unsafe
        val bytes = source.unsafeRaw

        // The exclusive cast is sound for the same reason as `Conduit.put`'s: the target is the
        // stage's single-owner output buffer.
        // [java-boundary] the kernel writes to the raw array of its own output buffer
        val chars = Universal.cast[scala.Array[Char]^](target.unsafeRaw)

        if staged == 0 then
          val end = start + size
          val step = decode(bytes, start, end, chars, first, limit, total - start, false)
          total += step.read - start

          if step.status == Transcoding.Overflow
          then Duct.Progress(step.read - start, step.written - first)
          else
            staged = end - step.read
            System.arraycopy(bytes, step.read, staging, 0, staged)
            Duct.Progress(size, step.written - first)
        else
          val copy = size.min(staging.length - staged)
          System.arraycopy(bytes, start, staging, staged, copy)
          staged += copy
          Duct.Progress(copy, unstage(chars, first, limit, false).written - first)

      override update def flush(target: Slate[Text])(space: Interval in target.type): Int =
        if ended then 0 else
          val targetInterval: Interval = space
          val first = targetInterval.start.n0
          // The kernel's own index arithmetic: it takes responsibility for the bounds.
          given Unsafe = Unsafe
          // [java-boundary] the kernel writes to the raw array of its own output buffer
          val chars = Universal.cast[scala.Array[Char]^](target.unsafeRaw)
          val step = unstage(chars, first, first + targetInterval.size, true)
          ended = step.status == Transcoding.Underflow
          step.written - first

  private[zephyrine] def encoder(consume stage: Codepage^)(using buffering: Buffering)
  :   (Duct[Text, Data] { type Transport = Credit; type Upstream = Credit })^ =

    new Duct[Text, Data]:
      type Transport = Credit
      type Upstream = Credit

      private val encoder: Transcription.Encoder = stage.encoding.encoding()
      private val replacement: Data = encoder.replacement
      private val worst: Int = encoder.worst.max(replacement.length)

      private val staging: scala.Array[Char]^ =
        new scala.Array[Char](buffering.capacity(Substrate.Chars).max(2))

      private var staged: Int = 0
      private var ended: Boolean = false

      def regulation: Credit is Regulation = summon[Credit is Regulation]

      // Requesting the byte demand divided by the worst case can never overflow the
      // downstream, and the floor of one prevents starvation.
      def translate(demand: Credit): Credit = Credit((demand.count/worst).max(1))

      // A surrogate pair in UTF-8 is four bytes at once, and `worst` counts a `Char`'s.
      override def quantum: Int = worst.max(4)

      // Encodes what is staged, and keeps a high surrogate which may yet be half of a pair.
      private update def unstage(bytes: scala.Array[Byte]^, first: Int, limit: Int, last: Boolean)
      :   Transcoding.Step =

        @tailrec
        def recur(read: Int, written: Int): Transcoding.Step =
          val step = encoder.encode(staging, read, staged, bytes, written, limit, last)

          if step.status == Transcoding.Underflow || step.status == Transcoding.Overflow
          then step
          else if step.written + replacement.length > limit
          then Transcoding.Step(step.read, step.written, Transcoding.Overflow)
          else
            System.arraycopy
              // [java-boundary] read by the copy
              ( Array.unsafeJvm(replacement), 0, bytes, step.written, replacement.length )

            recur(step.read + step.status, step.written + replacement.length)

        val step = recur(0, first)
        staged -= step.read
        System.arraycopy(staging, step.read, staging, 0, staged)
        step

      update def step(source: Region[Text]^{scala.caps.any.rd})(range: Interval in source.type)
        (target: Slate[Data])(space: Interval in target.type)
      :   Duct.Progress =

        val sourceInterval: Interval = range
        val targetInterval: Interval = space
        val first = targetInterval.start.n0

        // The kernel's own index arithmetic: it takes responsibility for the bounds.
        given Unsafe = Unsafe
        // [java-boundary] the kernel writes to the raw array of its own output buffer
        val bytes = Universal.cast[scala.Array[Byte]^](target.unsafeRaw)
        val copy = sourceInterval.size.min(staging.length - staged)
        System.arraycopy(source.unsafeRaw, sourceInterval.start.n0, staging, staged, copy)
        staged += copy

        val step = unstage(bytes, first, first + targetInterval.size, false)
        Duct.Progress(copy, step.written - first)

      override update def flush(target: Slate[Data])(space: Interval in target.type): Int =
        if ended then 0 else
          val targetInterval: Interval = space
          val first = targetInterval.start.n0
          // The kernel's own index arithmetic: it takes responsibility for the bounds.
          given Unsafe = Unsafe
          // [java-boundary] the kernel writes to the raw array of its own output buffer
          val bytes = Universal.cast[scala.Array[Byte]^](target.unsafeRaw)
          val step = unstage(bytes, first, first + targetInterval.size, true)
          ended = step.status == Transcoding.Underflow
          step.written - first
