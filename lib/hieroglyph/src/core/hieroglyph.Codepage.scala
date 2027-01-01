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
package hieroglyph

import java.nio.charset as jnc

import anticipation.*
import denominative.*
import fulminate.*
import rudiments.*
import vacuous.*

object Codepage:
  def system: Codepage = unapply(jnc.Charset.defaultCharset.nn.displayName.nn).get

  def unapply(name: Text): Option[Codepage] =
    Encoding.codecs.at(Primitive.toLowerCase(name)).let(Codepage(_)).option

  // CodepageError → Codepage.Error
  case class Error(char: Char, encoding: Encoding)(using Diagnostics)
  extends fulminate.Error(35, 1, 0)
    ( m"character $char cannot be encoded with the encoding $encoding" )

class Codepage
  ( val encoding:  Encoding { type CanEncode = true },
    val sanitizer: Encoding.Sanitizer = Encoding.Sanitizer.substitute )
extends Encodable:
  type Self = Text
  type Form = Data

  // The same codepage under another sanitizer; itself, if nothing would change.
  def sanitized(sanitizer: Encoding.Sanitizer): Codepage =
    if sanitizer.substitutes == this.sanitizer.substitutes && sanitizer.substitutes then this
    else Codepage(encoding, sanitizer)

  // A sanitizer which wants to hear of unmappable characters takes the reporting path below.
  def encoded(text: Text): Data =
    if sanitizer.substitutes then encoding.bytes(text) else
      val out = java.io.ByteArrayOutputStream(Primitive.length(text))
      // [java-boundary] read by the stream
      encoded(Chain(text)).each: block => out.write(Array.unsafeJvm(block), 0, block.length)
      Array.unsafeFrozen(out.toByteArray.nn)

  // Tells the sanitizer of the character the encoder stopped at, then, if the sanitizer returns
  // or does not want to hear of it, writes the replacement; and says where the output then ends.
  private def substitute(char: Char, replacement: Data, out: scala.Array[Byte]^, at: Int): Int =
    if !sanitizer.substitutes then sanitizer.unmappable(char, encoding)
    // [java-boundary] read by the copy
    System.arraycopy(Array.unsafeJvm(replacement), 0, out, at, replacement.length)
    at + replacement.length

  private inline val block = 4096

  // Chunk boundaries are not character boundaries: a surrogate pair may be
  // split across two chunks, so encoding each chunk independently (as this
  // method formerly did) corrupts any astral character on a boundary. What
  // one round leaves unread is carried into the next, as `Charset.decoded`
  // does, so pairs carry whole across chunks; malformed and unmappable input is
  // replaced, or reported to the sanitizer, matching the whole-value path above.
  def encoded(stream: Chain[Text]): Chain[Data] =
    val encoder = encoding.encoding()
    val replacement = encoder.replacement

    // Each round encodes at most `block` characters, those which the round before left unread,
    // `held`, going before the stream's own.
    def recur(todo: Chain[Text], offset: Int, held: String): Chain[Data] =
      // The stream is taken apart once for each round: what is left of its first text is how
      // far a full round would go.
      val head: String = todo match
        case head #:: _ => head
        case _          => ""

      val left = Primitive.length(head) - offset
      val taken = left.min(block - Primitive.length(held))
      val end = Primitive.length(held) + taken
      val in = new scala.Array[Char](end)
      Primitive.getChars(held, 0, Primitive.length(held), in, 0)
      Primitive.getChars(head, offset, offset + taken, in, Primitive.length(held))

      // The output is left with room for a replacement wherever the encoder may stop for one,
      // which is the only thing to be written beyond `limit`.
      val limit = end.max(16)
      val out = new scala.Array[Byte](limit + replacement.length)

      def encode(read: Int, written: Int): Transcoding.Step =
        val step =
          if written > limit then Transcoding.Step(read, written, Transcoding.Overflow)
          else encoder.encode(in, read, end, out, written, limit, todo.nil)

        if step.status <= 0 then step else
          encode
            ( step.read + step.status, substitute(in(step.read), replacement, out, step.written) )

      val step = encode(0, 0)
      val data: Data = Array.unsafeFrozen(java.util.Arrays.copyOf(out, step.written).nn)
      val rest = String(in, step.read, end - step.read)
      val finished = step.status == Transcoding.Underflow

      def continue = todo match
        case _ #:: more => if taken == left then recur(more, 0, rest)
                           else recur(todo, offset + taken, rest)
        case _          => if finished then Chain() else recur(todo, 0, rest)

      if data.length == 0 then continue else data #:: continue

    recur(stream, 0, "")
