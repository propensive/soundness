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

import scala.language.experimental.pureFunctions

import anticipation.*
import denominative.*
import fulminate.*
import rudiments.*
import vacuous.*

object Charset:
  case class Focus(position: Int) derives Discernible

  def system(using sanitizer: TextSanitizer): Charset =
    unapply(jnc.Charset.defaultCharset.nn.displayName.nn.tt).get

  def unapply(name: Text)(using sanitizer: TextSanitizer): Option[Charset] =
    Encoding.unapply(name).map(Charset(_))

  // CharsetError → Charset.Error
  case class Error(position: Int, encoding: Encoding)(using Diagnostics)
  extends fulminate.Error
    ( m"The byte sequence at position $position could not be decoded with the encoding $encoding" )
    derives Discernible

class Charset(val encoding: Encoding)(using val sanitizer: TextSanitizer):
  type Self = Text
  type Form = Data

  def decoded(bytes: Data, omit: Boolean): Text =
    val buffer: TextBuilder^ = TextBuilder()
    decoded(Chain(bytes)).each: text => buffer.append(text)
    buffer()

  def decoded(bytes: Data): Text = decoded(bytes, false)

  private inline val block = 4096

  def decoded(stream: Chain[Data]): Chain[Text] =
    val decoder = encoding.decoding()

    // Each round decodes at most `block` bytes: straight from the stream's own data, unless the
    // round before left the bytes of an incomplete character, `held`, which must go before them.
    // `total` counts the bytes which came before those of this round.
    def recur(todo: Chain[Data], offset: Int, total: Int, held: Data): Chain[Text] =
      // The stream is taken apart once for each round: what is left of its first block is how
      // far a full round would go.
      val head: Data = todo match
        case head #:: _ => head
        case _          => Data()

      val left = head.length - offset
      val taken = left.min(block - held.length)
      val direct = held.length == 0
      val size = held.length + taken

      // [java-boundary] read by the decoder and the copies, and not kept
      val in: scala.Array[Byte] = if direct then Array.unsafeJvm(head) else
        val in = java.util.Arrays.copyOf(Array.unsafeJvm(held), size).nn
        System.arraycopy(Array.unsafeJvm(head), offset, in, held.length, taken)
        in

      val start = if direct then offset else 0
      val end = start + size

      // No byte makes more than one character.
      val out = new scala.Array[Char](size.max(2))

      def decode(read: Int, written: Int): Transcoding.Step =
        val step = decoder.decode(in, read, end, out, written, out.length, todo.nil)

        if step.status <= 0 then step else
          val next =
            sanitizer.sanitize(total + step.read - start, encoding).lay(step.written): char =>
              out(step.written) = char
              step.written + 1

          decode(step.read + step.status, next)

      val step = decode(start, 0)
      val text = String(out, 0, step.written).tt
      val rest: Data = Array.unsafeFrozen(java.util.Arrays.copyOfRange(in, step.read, end).nn)
      val total2 = total + step.read - start
      val finished = step.status == Transcoding.Underflow

      def continue = todo match
        case _ #:: more => if taken == left then recur(more, 0, total2, rest)
                           else recur(todo, offset + taken, total2, rest)
        case _          => if finished then Chain() else recur(todo, 0, total2, rest)

      if text.nil then continue else text #:: continue

    recur(stream, 0, 0, Data())
