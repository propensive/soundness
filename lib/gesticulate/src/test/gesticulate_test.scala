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

import scala.math

import soundness.*
import proscenium.dysasymptotics.unboundedSize // the suites measure parsed chains; the cost is irrelevant here

import codepages.utf8Codepage
import strategies.throwUnsafely
import errorDiagnostics.stackTracesDiagnostics

object Tests extends Suite("mime", m"Gesticulate tests"):
  def run(): Unit =
    suite(m"Multipart parsing"):
      // Fixtures use the standard HTTP multipart format: each boundary
      // delimiter line is "--<name>\r\n", with a final terminating line of
      // "--<name>--\r\n". Tests are parameterised over a variety of block
      // sizes including very small ones to exercise cross-block detection.

      def chunks(text: Text, size: Int): Chain[Data] =
        val data: Data = text.in[Data]
        def go(offset: Int): Chain[Data] =
          if offset >= data.length then Chain() else
            val end = math.min(offset + size, data.length)
            data.segment(offset.z till end.z) #:: go(end)
        go(0)

      def bodyText[cap^](part: Multipart.Part[cap]): Text = part.read[Data].utf8

      val blockSizes = List(1, 2, 3, 7, 13, 32, 4096)

      val singlePart =
        "--xyz\r\n" +
        "Content-Disposition: form-data; name=\"field1\"\r\n" +
        "\r\n" +
        "value1\r\n" +
        "--xyz--\r\n"

      val twoParts =
        "--xyz\r\n" +
        "Content-Disposition: form-data; name=\"field1\"\r\n" +
        "\r\n" +
        "value1\r\n" +
        "--xyz\r\n" +
        "Content-Disposition: form-data; name=\"field2\"\r\n" +
        "\r\n" +
        "value2\r\n" +
        "--xyz--\r\n"

      val partsWithFilename =
        "--xyz\r\n" +
        "Content-Disposition: form-data; name=\"file\"; filename=\"hello.txt\"\r\n" +
        "Content-Type: text/plain\r\n" +
        "\r\n" +
        "file content\r\n" +
        "--xyz--\r\n"

      for blockSize <- blockSizes do
        test(m"Single part: count at block size $blockSize"):
          Multipart.parse(chunks(singlePart, blockSize)).parts.size

        . assert(_ == 1)

        test(m"Single part: name at block size $blockSize"):
          Multipart.parse(chunks(singlePart, blockSize)).parts.head.let(_.name.or(""))

        . assert(_ == "field1")

        test(m"Single part: body at block size $blockSize"):
          Multipart.parse(chunks(singlePart, blockSize)).parts.head.let(bodyText(_))

        . assert(_ == "value1")

        test(m"Two parts: count at block size $blockSize"):
          Multipart.parse(chunks(twoParts, blockSize)).parts.size

        . assert(_ == 2)

        test(m"Two parts: names at block size $blockSize"):
          Multipart.parse(chunks(twoParts, blockSize)).parts.map(_.name.or(""))

        . assert(_.to[List] == List("field1", "field2"))

        test(m"Two parts: bodies at block size $blockSize"):
          Multipart.parse(chunks(twoParts, blockSize)).parts.map(bodyText)

        . assert(_.to[List] == List("value1", "value2"))

      test(m"Filename extraction"):
        Multipart.parse(chunks(partsWithFilename, 4096)).parts.head.let(_.filename.or(""))

      . assert(_ == "hello.txt")

      test(m"Disposition is FormData"):
        Multipart.parse(chunks(singlePart, 4096)).parts.head.let(_.disposition)

      . assert(_ == Multipart.Disposition.FormData)

      test(m"Headers map preserved"):
        Multipart.parse(chunks(partsWithFilename, 4096)).parts.head.let(_.headers.at("Content-Type").or(""))

      . assert(_ == "text/plain")

      test(m"Body containing CR but not boundary"):
        val body =
          "--xyz\r\n" +
          "Content-Disposition: form-data; name=\"field\"\r\n" +
          "\r\n" +
          "line1\rline2\r\n" +
          "--xyz--\r\n"
        Multipart.parse(chunks(body, 4096)).parts.head.let(bodyText(_))

      . assert(_ == "line1\rline2")

      test(m"Body containing CRLF but not boundary"):
        val body =
          "--xyz\r\n" +
          "Content-Disposition: form-data; name=\"field\"\r\n" +
          "\r\n" +
          "line1\r\nstill body\r\n" +
          "--xyz--\r\n"
        Multipart.parse(chunks(body, 4096)).parts.head.let(bodyText(_))

      . assert(_ == "line1\r\nstill body")

      test(m"Body containing partial boundary prefix"):
        val body =
          "--xyz\r\n" +
          "Content-Disposition: form-data; name=\"field\"\r\n" +
          "\r\n" +
          "--xy not the boundary\r\n" +
          "--xyz--\r\n"
        Multipart.parse(chunks(body, 4096)).parts.head.let(bodyText(_))

      . assert(_ == "--xy not the boundary")

      test(m"Empty input throws"):
        capture[Multipart.Error]({ Multipart.parse(Chain[Data]()); () }).reason

      . assert:
          case Multipart.Error.Reason.Expected(_) => true
          case _                                 => false

      test(m"Non-dash leading byte throws Expected('-')"):
        val body = "X--xyz\r\n\r\n\r\n--xyz--\r\n"
        capture[Multipart.Error]({ Multipart.parse(Chain(body.in[Data])); () }).reason

      . assert(_ == Multipart.Error.Reason.Expected('-'))

      test(m"Single-dash leading sequence throws Expected('-')"):
        val body =
          "-xyz\r\nContent-Disposition: form-data; name=\"a\"\r\n\r\nv\r\n-xyz--\r\n"
        capture[Multipart.Error]({ Multipart.parse(Chain(body.in[Data])); () }).reason

      . assert(_ == Multipart.Error.Reason.Expected('-'))

      // The boundary which the `Content-Type` header declares (issue #2403).
      val preamble = "This is a message in MIME format.\r\nIt has two parts.\r\n"

      for blockSize <- blockSizes do
        test(m"Declared boundary, block size $blockSize: both parts are read"):
          Multipart.parse(chunks(twoParts, blockSize), "xyz").parts.map(bodyText)

        . assert(_.to[List] == List("value1", "value2"))

        test(m"Declared boundary, block size $blockSize: a preamble is skipped"):
          Multipart.parse(chunks(preamble + twoParts, blockSize), "xyz").parts.map(bodyText)

        . assert(_.to[List] == List("value1", "value2"))

      test(m"Undeclared boundary: a preamble is refused"):
        capture[Multipart.Error]({ Multipart.parse(chunks(preamble + twoParts, 4096)); () }).reason

      . assert(_ == Multipart.Error.Reason.Expected('-'))

      test(m"Declared boundary which does not delimit the body is refused"):
        capture[Multipart.Error]({ Multipart.parse(chunks(twoParts, 4096), "abc"); () }).reason

      . assert(_ == Multipart.Error.Reason.NoBoundary("abc"))

      test(m"Declared boundary which only begins the first delimiter is refused"):
        capture[Multipart.Error]({ Multipart.parse(chunks(twoParts, 4096), "xy"); () }).reason

      . assert(_ == Multipart.Error.Reason.Expected('\r'))

      test(m"Declared boundary of an empty body is refused"):
        capture[Multipart.Error]({ Multipart.parse(Chain[Data](), "xyz"); () }).reason

      . assert(_ == Multipart.Error.Reason.NoBoundary("xyz"))

      // Binary bodies larger than the cursor's buffer: emitted as several blocks, each
      // found by the bulk delimiter search, with pseudo-random content that contains `\r`,
      // `\r\n` and `\r\n--` fragments for it to reject.
      def binary(size: Int, seed: Int): Data =
        val bytes = new scala.Array[Byte](size)
        java.util.Random(seed).nextBytes(bytes)
        Array.unsafeFrozen(bytes)

      def bytesChunks(data: Data, size: Int): Chain[Data] =
        def go(offset: Int): Chain[Data] =
          if offset >= data.length then Chain() else
            val end = math.min(offset + size, data.length)
            data.segment(offset.z till end.z) #:: go(end)
        go(0)

      def binaryWire(body: Data, rest: Text = "--xyz--\r\n"): Data =
        val head =
          "--xyz\r\nContent-Disposition: form-data; name=\"file\"; filename=\"f.bin\"\r\n\r\n"
          . in[Data]

        val tail = ("\r\n" + rest).in[Data]
        val wire = new scala.Array[Byte](head.length + body.length + tail.length)
        java.lang.System.arraycopy(head, 0, wire, 0, head.length)
        java.lang.System.arraycopy(body, 0, wire, head.length, body.length)
        java.lang.System.arraycopy(tail, 0, wire, head.length + body.length, tail.length)
        Array.unsafeFrozen(wire)

      def same(left: Data, right: Data): Boolean =
        java.util.Arrays.equals(Array.unsafeJvm(left), Array.unsafeJvm(right))

      val large = binary(100000, 1)

      for blockSize <- List(1, 7, 50, 4095, 4096, 65536) do
        test(m"100 KB binary body round-trips at block size $blockSize"):
          Multipart.parse(bytesChunks(binaryWire(large), blockSize)).parts.head.lay(false): part =>
            same(part.read[Data], large)

        . assert(_ == true)

      // The parts are read as they are asked for, through the tactic `parse` was given, so
      // what `parse` returns is typed by that tactic and cannot outlive it (#2894).
      test(m"A multipart body cannot be kept beyond the tactic it is read through"):
        demilitarize:
          def attempt(body: Chain[Data]): Optional[Multipart[{}]] = safely(Multipart.parse(body))
        . map(_.message)
      . assert(!_.nil)

      test(m"A multipart body is read within the tactic it is parsed through"):
        demilitarize:
          def attempt(body: Chain[Data]): Optional[Int] = safely(Multipart.parse(body).parts.size)
        . map(_.message)
      . assert(_ == Nil)

      test(m"A body larger than the cursor's window is lent as several regions"):
        var regions = 0
        val upload = Multipart.parse(bytesChunks(binaryWire(large), 4096))
        upload.parts.head.let(_.body().drain { region => range => regions += 1 })
        regions

      . assert(_ > 1)

      test(m"A part's body reads as empty once the next part has been read"):
        val parts = Multipart.parse(chunks(twoParts, 4096)).parts
        parts.size
        parts.head.let(bodyText(_))

      . assert(_ == "")

      test(m"A body may be read in two pieces"):
        Multipart.parse(bytesChunks(binaryWire(large), 4096)).parts.head.lay(0): part =>
          val first = part.body()
          val piece = first.refill(Credit(1000)).or(0)
          first.skip(piece)
          piece + part.read[Data].length

      . assert(_ == 100000)

      test(m"A field after a 100 KB binary body is still read"):
        val rest =
          "--xyz\r\nContent-Disposition: form-data; name=\"after\"\r\n\r\nvalue2\r\n--xyz--\r\n"
        Multipart.parse(bytesChunks(binaryWire(large, rest), 4096)).parts.map(bodyText).last

      . assert(_ == "value2")

      // Bodies whose delimiter lands on or straddles a window edge: multiples of the cursor's
      // 4 KiB fill, give or take the delimiter's length.
      for base <- List(4096, 8192); delta <- -16 to 16 do
        val size = base + delta

        test(m"Body of $size bytes, delimiter at a window edge, round-trips"):
          val body = binary(size, size)
          Multipart.parse(bytesChunks(binaryWire(body), 4096)).parts.head.lay(false): part =>
            same(part.read[Data], body)

        . assert(_ == true)

    test(m"parse media type's type"):
      "application/json".as[MediaType].group
    . assert(_ == Media.Group.Application)

    test(m"parse a haptics media type's type"):
      "haptics/ivs".as[MediaType].group
    . assert(_ == Media.Group.Haptics)

    test(m"a haptics media type literal compiles"):
      media"haptics/hjif"
    . assert(_ == MediaType(Media.Group.Haptics, Media.Subtype.Standard("hjif")))

    test(m"parse media type's subtype"):
      "application/json".as[MediaType].subtype
    . assert(_ == Media.Subtype.Standard("json"))

    test(m"parse media type suffix"):
      "application/epub+zip".as[MediaType].suffixes
    . assert(_ == List(Media.Suffix.Zip))

    test(m"parse full media type"):
      "application/json".as[MediaType]
    . assert(_ == MediaType(Media.Group.Application, Media.Subtype.Standard("json")))

    test(m"parse full media type with parameter"):
      "application/json; charset=UTF-8".as[MediaType]
    . assert(_ == MediaType(Media.Group.Application, Media.Subtype.Standard("json"),
        parameters = List(("charset", "UTF-8"))))

    // Every suffix must survive being written and read back: the hyphenated ones did not,
    // because the whole suffix was capitalized (`Json-seq`) rather than each word.
    test(m"every suffix round-trips through its rendered form"):
      Array.unsafeFrozen(Media.Suffix.values).to[List].map: suffix =>
        t"application/thing+${suffix.name}".as[MediaType].suffixes
    . assert(_ == Array.unsafeFrozen(Media.Suffix.values).to[List].map(List(_)))

    test(m"parse a hyphenated suffix"):
      "application/thing+json-seq".as[MediaType].suffixes
    . assert(_ == List(Media.Suffix.JsonSeq))

    test(m"parse a multi-word suffix registered without a hyphen"):
      "application/soap+fastinfoset".as[MediaType].suffixes
    . assert(_ == List(Media.Suffix.FastInfoset))

    test(m"a suffix shows as it is written in a media type"):
      (Media.Suffix.JsonSeq.show, Media.Suffix.FastInfoset.show, Media.Suffix.Zip.show)
    . assert(_ == ("json-seq", "fastinfoset", "zip"))

    test(m"parse several suffixes"):
      "application/thing+xml+gzip".as[MediaType].suffixes
    . assert(_ == List(Media.Suffix.Xml, Media.Suffix.Gzip))

    test(m"an unknown suffix is rejected"):
      capture[MediaType.Error]("application/thing+wobble".as[MediaType]).reason
    . assert(_ == MediaType.Error.Reason.InvalidSuffix("wobble"))

    test(m"a parameter without a value is rejected"):
      capture[MediaType.Error]("text/plain; verse".as[MediaType]).reason
    . assert(_ == MediaType.Error.Reason.MissingParam)

    test(m"a media type with parameters round-trips"):
      "application/json; charset=UTF-8".as[MediaType].show
    . assert(_ == "application/json; charset=UTF-8")

    test(m"a vendor subtype round-trips"):
      "application/vnd.api+json".as[MediaType].pipe: mediaType =>
        (mediaType.subtype, mediaType.show)
    . assert(_ == (Media.Subtype.Vendor("api"), "application/vnd.api+json"))

    test(m"a personal subtype round-trips"):
      "application/prs.thing".as[MediaType].subtype
    . assert(_ == Media.Subtype.Personal("thing"))

    test(m"an experimental subtype round-trips"):
      "application/x-tar".as[MediaType].pipe: mediaType =>
        (mediaType.subtype, mediaType.show)
    . assert(_ == (Media.Subtype.X("tar"), "application/x-tar"))

    suite(m"File extensions"):
      test(m"a known extension is recognised"):
        Extensions.guess("png")
      . assert(_ == media"image/png")

      test(m"an unknown extension falls back to octet-stream"):
        Extensions.guess("wobble")
      . assert(_ == media"application/octet-stream")

      test(m"every extension maps to a parsable media type"):
        Extensions.mediaTypes.values.map(_.show).map(_.as[MediaType])
      . assert(_ == Extensions.mediaTypes.values)

    test(m"invalid media type"):
      capture("applicationjson".as[MediaType])
    . assert(_ == MediaType.Error("applicationjson",
        MediaType.Error.Reason.NotOneSlash))
