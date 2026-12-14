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

import java.nio as jn, jn.charset as jnc

import scala.language.experimental.pureFunctions

import anticipation.*
import beneficence.*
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

class Charset(val encoding: Encoding)(using val sanitizer: TextSanitizer) extends Findable:
  type Self = Text
  type Form = Data

  def decoded(bytes: Data, omit: Boolean): Text =
    val buffer: TextBuilder = TextBuilder()
    decoded(Chain(bytes)).each: text => buffer.append(text)
    buffer()

  def decoded(bytes: Data): Text = decoded(bytes, false)

  def decoded(stream: Chain[Data]): Chain[Text] =
    val decoder = encoding.charset.newDecoder().nn
    val out = jn.CharBuffer.allocate(4096).nn
    val in = jn.ByteBuffer.allocate(4096).nn

    // The stream stays `Data` (pure): mapping it to mutable arrays up front
    // would give every element a reach capability that leaks into `recur`. The
    // JVM view is taken at the single `put` site, which only reads from it.
    def recur(todo: Chain[Data], offset: Int = 0, total: Int = 0): Chain[Text] =
      val count = in.remaining

      // The stream is taken apart once for each buffer-load: what is left of its first block
      // is how far a full read of the buffer would go.
      val left: Optional[Int] = todo match
        case head #:: _ =>
          in.put(Array.unsafeJvm(head), offset, in.remaining.min(head.length - offset))
          head.length - offset

        case _ =>
          Unset

      in.flip()

      def decode(): jnc.CoderResult =
        val result = decoder.decode(in, out, todo.nil).nn

        if !result.isMalformed then result else
          sanitizer.sanitize(total + in.position, encoding).let(out.put(_))
          in.position(in.position + result.length)
          decode()

      val status = decode()
      val text = Universal.toString(out.flip().nn).tt
      in.compact()
      out.clear()

      def continue =
        if todo.nil && !status.isOverflow then Chain()
        else todo match
          case _ #:: rest if left.lay(false)(count >= _) => recur(rest, 0, total + left.or(0))
          case _                                         => recur(todo, offset + count, total + count)

      if text.nil then continue else text #:: continue

    recur(stream)
