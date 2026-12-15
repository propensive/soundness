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
package gesticulate

import scala.caps
import scala.reflect.*

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import turbulence.*
import vacuous.*
import zephyrine.*
import murmuration.to

object Multipart:
  enum Disposition derives Discernible:
    case Inline, Attachment, FormData

  // A multipart body is bulk by nature: let the cursor's fills grow from the staging block
  // towards 64 KiB once the input has proved long (see `Buffering#window`), so a large upload
  // is scanned and lent in large regions while a small form stays at the staging size. Lexical
  // to this object, so it applies to `parse`'s cursor and nothing else.
  private given multipartBuffering: Buffering = new Buffering:
    def capacity(substrate: Substrate): Int = Buffering.standard.capacity(substrate)
    def depth: Int = Buffering.standard.depth

    override def window(substrate: Substrate): Int = substrate match
      case Substrate.Bytes => 65536
      case _               => capacity(substrate)

  // The boundary a body announces: its first line, which must begin `--`. Leaves the cursor
  // after the `\r` which ends that line.
  private def inferred(cursor: Cursor[Data, {}]^)(using Tactic[Multipart.Error]): Data =
    inline def expected(char: Char): Diagnostics ?=> Multipart.Error =
      Multipart.Error(Multipart.Error.Reason.Expected(char))

    cursor.hold:
      val start = cursor.mark
      cursor.expect('-')(expected('-'))
      cursor.expect('-')(expected('-'))
      cursor.seek(Universal.cast[cursor.addressable.Operand]('\r'.toByte))
      cursor.grab(start, cursor.mark).also(cursor.next())

  // The evidence is a capturing `using` parameter rather than a context bound: a body's
  // instance retains the tactic its pull raises a cut-short read through.
  //
  // A `boundary` is the one the `Content-Type` header declares. With it, the first delimiter
  // is searched for, so a preamble before it is skipped (RFC 2046 §5.1.1) and a body which is
  // delimited by anything else is refused; without it, the boundary is whatever follows `--`
  // on the body's first line.
  def parse[input](input: input, boundary: Optional[Text] = Unset)
    ( using streamable: (input is Streamable by Data over Credit)^,
            tactic:     Tactic[Multipart.Error] )
  :   Multipart =

    val cursor = Cursor[Data](streamable.stream(input))

    inline def expected(char: Char): Diagnostics ?=> Multipart.Error =
      Multipart.Error(Multipart.Error.Reason.Expected(char))

    // Sealed as telekinesis seals a request's body: the cursor is single-owner and reachable
    // only through each part's spring, and the neutral carrier keeps the spring's result from
    // naming the non-local cursor.
    val cursorRef: AnyRef = Universal.cast[AnyRef](cursor)

    // The cursor, lent as far as the next occurrence of a delimiter.
    def lend(delimiter: Cursor.Delimiter): (Stream[Data] over Credit)^ =
      streamOf(Universal.cast[Cursor[Data, {}]^](cursorRef), delimiter)

    // The delimiter line less its line break: `--`, then the boundary. Reading it leaves the
    // cursor at the `\r` which ends the first delimiter line.
    val marker: Data = boundary.lay(inferred(cursor)): declared =>
      val marker: Data =
        Array.from(t"--$declared".s.getBytes(java.nio.charset.StandardCharsets.UTF_8).nn.iterator)

      // The bulk search which ends each part's body also finds the first delimiter: what it
      // lends is the preamble, which is skipped. It leaves the cursor after the delimiter, or
      // exhausted if the input ended first.
      lend(Cursor.Delimiter(marker)).drain: region => range => ()

      if cursor.finished then abort(Multipart.Error(Multipart.Error.Reason.NoBoundary(declared)))
      cursor.expect('\r')(expected('\r'))
      marker

    cursor.expect('\n')(expected('\n'))

    // The token as one `String` straight off the buffer, as telekinesis reads a request head:
    // not a `Data` copied out of it and then a `String` copied out of that.
    def ascii(using held: Cursor.Held)
      ( start: Cursor.Mark in held.type, end: Cursor.Mark in held.type )
    :   Text =

      cursor.slice(start, end): (bytes, offset, length) =>
        Text
          ( java.lang.String
              ( Universal.cast[scala.Array[Byte]](bytes), offset, length,
                java.nio.charset.StandardCharsets.US_ASCII ) )

    def headers(list: List[(Text, Text)]): Map[Text, Text] =
      if cursor.peek == '\r' then
        cursor.next()
        cursor.expect('\n')(expected('\n'))
        list.to[Map]

      else
        val key: Text = cursor.hold:
          val start = cursor.mark
          cursor.seek(Universal.cast[cursor.addressable.Operand](':'.toByte))
          ascii(start, cursor.mark)

        cursor.next()
        cursor.expect(' ')(expected(' '))

        val value: Text = cursor.hold:
          val start = cursor.mark
          cursor.seek(Universal.cast[cursor.addressable.Operand]('\r'.toByte))
          ascii(start, cursor.mark)

        cursor.next()
        cursor.expect('\n')(expected('\n'))
        // A tail-recursive re-entry over the same single-owner cursor; no aliased writer.
        // [closure-capture] local def re-entry over single-owner cursor
        scala.caps.unsafe.unsafeAssumeSeparate(headers((key, value) :: list))

    // What ends every body: a line break followed by the boundary line. Its skip table is
    // built once per message.
    val delimiter: Cursor.Delimiter =
      val bytes = Array.allocate[Byte](marker.length + 2)
      bytes(0) = '\r'.toByte
      bytes(1) = '\n'.toByte
      System.arraycopy(Array.unsafeJvm(marker), 0, bytes, 2, marker.length)
      Cursor.Delimiter(Array.freeze(bytes))

    // A part's body, lent from the cursor up to the delimiter (`streamOf`) for as long as
    // the part is the current one. Forcing the tail of the parts chain closes it: whatever
    // remains is skipped, and it reads as empty thereafter.
    final class Body extends Stream.Source[Data], caps.Mutable:
      private var open: Boolean = true
      update def close(): Unit = open = false

      // The one stream over this body, which every `body()` continues — the consumer's
      // reads and then the parse's own drain when the next part is forced. A fresh stream
      // per call would not do: a finished stream has stepped over the delimiter, and a new
      // one would take the next part for the rest of this body. Cast-erased like the cursor
      // it lends; the calls are sequential.
      // [registry-lifetime] cast-erased AnyRef stream handle field
      @caps.unsafe.untrackedCaptures
      private val stream: AnyRef = Universal.cast[AnyRef](lend(delimiter))

      private def current: (Stream[Data] over Credit)^ =
        Universal.cast[(Stream[Data] over Credit)^](stream)

      def apply()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
        if open then current else Stream(Chain[Data]())

      // Skips what remains of the body: the parse's own drain of the cursor's stream, which
      // pulls nothing a tactic could report.
      def skip(): Unit = if open then current.drain: region => range => ()

    def parsePart(headers: Map[Text, Text], stream: Stream.Source[Data])
    :   Part =

      headers.at(t"Content-Disposition").let: disposition =>
        // `form-data; name="field"; filename="f.bin"`: the token, then `key=value`
        // parameters, read in place rather than cut, trimmed and mapped. A quoted value loses
        // its quotes only when it has both, so a lone `"` is left as it is.
        val text: String = disposition.s
        val first = text.indexOf(';')
        val token = Text((if first < 0 then text else text.substring(0, first).nn).trim.nn)

        def params(from: Int, list: List[(Text, Text)]): Map[Text, Text] =
          if from < 0 then list.to[Map] else
            val next = text.indexOf(';', from)

            val param =
              (if next < 0 then text.substring(from).nn else text.substring(from, next).nn).trim.nn

            val equals = param.indexOf('=')
            if equals < 0 then abort(Multipart.Error(Multipart.Error.Reason.BadDisposition))
            val value = param.substring(equals + 1).nn

            val unquoted =
              if value.length >= 2 && value.startsWith("\"") && value.endsWith("\"")
              then value.substring(1, value.length - 1).nn
              else value

            params
              ( if next < 0 then -1 else next + 1,
                (param.substring(0, equals).nn.tt, unquoted.tt) :: list )

        val dispositionValue = token match
          case t"inline"     => Multipart.Disposition.Inline
          case t"form-data"  => Multipart.Disposition.FormData
          case t"attachment" => Multipart.Disposition.Attachment

          case _ =>
            abort(Multipart.Error(Multipart.Error.Reason.BadDisposition))

        val parameters = params(if first < 0 then -1 else first + 1, Nil)
        val filename = parameters.at(t"filename")
        val name = parameters.at(t"name")

        Part(dispositionValue, headers, name, filename, stream)

      . or(Part(Multipart.Disposition.FormData, Map(), Unset, Unset, stream))

    def parts(): Chain[Part] =
      val body: Body^ = Body()
      // [construction-fresh] fresh Body capability laundered into part
      val part = parsePart(headers(Nil), caps.unsafe.unsafeAssumePure(body))

      // Forced once the consumer has read the body, or chosen not to: skip what remains of
      // it, close it, consume the boundary and read what follows — the next part's headers
      // or the closing `--`.
      def rest(): Chain[Part] =
        body.skip()
        body.close()

        // The body's stream leaves the cursor after the delimiter, or exhausted if the input
        // ended first.
        if cursor.finished then
          raise(expected('-'))
          Chain()
        else if cursor.peek == '\r' then
          cursor.next()
          cursor.expect('\n')(expected('\n'))
          // A re-entry over the same single-owner cursor; no aliased writer.
          // [closure-capture] local def parts() re-entry over single-owner cursor
          scala.caps.unsafe.unsafeAssumeSeparate(parts())
        else if cursor.peek == '-' then
          cursor.next()
          cursor.expect('-')(expected('-'))
          cursor.expect('\r')(expected('\r'))
          cursor.expect('\n')(expected('\n'))
          Chain()
        else
          raise(expected('-'))
          Chain()

      // [chain-bridge] the parts after this one are read when they are asked for, from the
      // cursor and through the tactic, which `Multipart`'s chain of parts does not say
      scala.caps.unsafe.unsafeAssumePure(part #:: rest())

    Multipart(parts())

  // MultipartError → Multipart.Error
  object Error:
    enum Reason(val number: Int) extends Clarification derives Discernible:
      case Expected(char: Char) extends Reason(1)
      case StreamContinues      extends Reason(2)
      case BadBoundaryEnding    extends Reason(3)
      case MediaType            extends Reason(4)
      case BadDisposition       extends Reason(5)
      case Truncated            extends Reason(6)
      case NoBoundary(boundary: Text) extends Reason(7)

    given communicable: Reason is Communicable =
      case Multipart.Error.Reason.Expected(char)    => m"the character '$char' was expected"
      case Multipart.Error.Reason.StreamContinues   => m"the stream continues beyond the last part"
      case Multipart.Error.Reason.BadBoundaryEnding => m"unexpected content followed the boundary"
      case Multipart.Error.Reason.MediaType         => m"the media type is invalid"
      case Multipart.Error.Reason.Truncated         => m"the body ended before its closing boundary"

      case Multipart.Error.Reason.NoBoundary(boundary) =>
        m"the boundary $boundary which was declared does not delimit the body"

      case Multipart.Error.Reason.BadDisposition =>
        m"the `Content-Disposition` header has the wrong format"

  import Multipart.Error.Reason

  case class Error(reason: Multipart.Error.Reason)(using Diagnostics)
  extends fulminate.Error(81, 2, reason.number)(m"multipart data could not be read because $reason")

  object Part:
    import anticipation.*
    import contingency.*
    import prepositional.*
    import turbulence.*
    import vacuous.*
    import zephyrine.{Credit, Stream}

    given streamable: (tactic: Tactic[Truncation.Error])
    =>  ( (Part is Streamable by Data over Credit)^{tactic} ) =
      _.body()

  // `body` is lent from the input being parsed, zero-copy: it is readable until the next part
  // is read (which skips whatever remains of it), after which it reads as empty. Each `body()`
  // continues from wherever the previous one stopped.
  case class Part
    ( disposition: Optional[Multipart.Disposition],
      headers:     Map[Text, Text],
      name:        Optional[Text],
      filename:    Optional[Text],
      body:        Stream.Source[Data] )

case class Multipart(parts: Chain[Multipart.Part]):
  import Multipart.Part

  def at(name: Text): Optional[Part] = parts.seek(_.name == name)
