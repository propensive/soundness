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
package octogenarian

import java.nio.ByteBuffer

import anticipation.*
import contingency.*
import gossamer.*
import rudiments.*
import symbolism.*
import vacuous.*

import gossamer.collationComparable, gossamer.collations.codepointCollation
import sortingAlgorithms.timsort

// The serialized forms of git's objects. Parsing is shared by both backends; serialization is
// used when a commit or tag is authored here, which is what keeps signing in-process.
private[octogenarian] object Objects:
  import Git.Error.Reason as Reason

  def bytes(text: Text): Data = Strings.utf8Bytes(text)
  def text(data: Data): Text = Strings.utf8(Universal.cast[scala.Array[Byte]](data))

  def parse(hash: Git.Hash, content: (Git.Object.Kind, Data))(using Tactic[Git.Error]): Git.Object =
    content match
      case (Git.Object.Kind.Blob, data)   => Git.Object.Blob(data)
      case (Git.Object.Kind.Tree, data)   => Git.Object.Tree(parseTree(data))
      case (Git.Object.Kind.Commit, data) => Git.Object.Commit(parseCommit(hash, data))
      case (Git.Object.Kind.Tag, data)    => Git.Object.Tag(parseTag(data))

  // Header lines run until the first blank line; a line starting with a space continues the
  // previous header (the `gpgsig` block). The rest is the message.
  private def split(data: Data): (List[(Text, Text)], Text) =
    val whole = text(data)
    val boundary = Primitive.indexOf(whole, "\n\n")

    val (headerText, message) =
      if boundary < 0 then (whole, "") else (whole.keep(boundary), whole.skip(boundary + 2))

    val headers: Buffer[(Text, Text)]^ = Buffer()

    def continue(line: Text): Unit =
      val (key, value) = headers.read(headers.size - 1)
      headers(headers.size - 1) = (key, t"$value\n${line.skip(1)}")

    def start(line: Text): Unit =
      val space = Primitive.indexOf(line, ' ')
      if space > 0 then headers.add((line.keep(space), line.skip(space + 1)))

    headerText.cut("\n").each: line =>
      if line.starts(" ") && headers.size > 0 then continue(line) else start(line)

    (List.build[(Text, Text)] { list => headers.each(list.add(_)) }, message)

  def parseCommit(hash: Git.Hash, data: Data)(using Tactic[Git.Error]): Git.Commit =
    val (headers, message) = split(data)
    def header(name: Text): Optional[Text] = headers.reap { case (`name`, value) => value }

    def signature(name: Text): Git.Signature =
      header(name).let(Git.Signature.parse(_)).or(abort(Git.Error(Reason.NoSuchObject(hash.text))))

    Git.Commit
      ( hash,
        Git.Hash.unsafe(header("tree").or(abort(Git.Error(Reason.NoSuchObject(hash.text))))),
        headers.sweep { case ("parent", value) => Git.Hash.unsafe(value) },
        signature("author"),
        signature("committer"),
        header("gpgsig"),
        trimMessage(message) )

  def parseTag(data: Data)(using Tactic[Git.Error]): Git.Tag.Annotation =
    val (headers, body) = split(data)
    def header(name: Text): Optional[Text] = headers.reap { case (`name`, value) => value }
    val (message, signature) = splitTagSignature(body)

    Git.Tag.Annotation
      ( Git.Hash.unsafe(header("object").or("")),
        header("type").let(Git.Object.Kind.parse(_)).or(Git.Object.Kind.Commit),
        Git.Tag.unsafe(header("tag").or("")),
        header("tagger").let(Git.Signature.parse(_)),
        trimMessage(message),
        signature )

  private def splitTagSignature(body: Text): (Text, Optional[Text]) =
    val marker = Primitive.indexOf(body, "-----BEGIN ")
    if marker < 0 then (body, Unset) else (body.keep(marker), body.skip(marker))

  private def trimMessage(message: Text): Text =
    if message.ends("\n") then message.skip(1, Rtl) else message

  // `<mode> <name>\0<20 raw bytes>`, repeated. Read positionally through a byte buffer.
  def parseTree(data: Data): List[Git.Object.Tree.Entry] =
    val array = Universal.cast[scala.Array[Byte]](data)
    val buffer = ByteBuffer.wrap(array).nn
    val length = array.length

    def indexOf(byte: Byte, from: Int): Int =
      if from >= length || buffer.get(from) == byte then from else indexOf(byte, from + 1)

    def slice(from: Int, until: Int): Text =
      Strings.utf8(array, from, until - from)

    def recur(index: Int, entries: List[Git.Object.Tree.Entry]): List[Git.Object.Tree.Entry] =
      if index >= length then entries.reverse else
        val space = indexOf(' '.toByte, index)
        val nul = indexOf(0.toByte, space)

        if nul + 21 > length then entries.reverse else
          val mode = Git.Object.Tree.Mode.parse(slice(index, space))
          val name = slice(space + 1, nul)
          val hash = Git.Hash.unsafe(hex(array, nul + 1, 20))
          val next = mode.lay(entries): mode => Git.Object.Tree.Entry(mode, name, hash) :: entries
          recur(nul + 21, next)

    recur(0, Nil)

  private def parentLine(parent: Git.Hash): Text = t"parent ${parent.text}"

  def serializeCommit
    ( tree: Git.Hash, parents: List[Git.Hash], author: Git.Signature, committer: Git.Signature,
      message: Text )
  :   Data =

    val headers =
      List(t"tree ${tree.text}") + parents.map(parentLine(_)) +
        List(t"author ${author.text}", t"committer ${committer.text}")

    bytes(t"${headers.join("\n")}\n\n$message\n")

  // Inserts an armoured signature as the `gpgsig` header, its continuation lines indented by
  // one space, immediately before the blank line that ends the headers.
  def signCommit(payload: Data, signature: Text): Data =
    val whole = text(payload)
    val boundary = Primitive.indexOf(whole, "\n\n")
    val lines = signature.trim.cut("\n")
    val block = t"gpgsig ${lines.join("\n ")}\n"
    bytes(t"${whole.keep(boundary + 1)}$block${whole.skip(boundary + 1)}")

  // The signed payload and the signature of a signed commit: the object with its `gpgsig`
  // header removed, and that header's content.
  def commitSignature(data: Data): Optional[(Data, Text)] =
    val whole = text(data)
    val boundary = Primitive.indexOf(whole, "\n\n")

    if boundary < 0 then Unset else
      val headerLines = whole.keep(boundary).cut("\n")
      val signature: Buffer[Text]^ = Buffer()
      val kept: Buffer[Text]^ = Buffer()
      var inSignature = false

      val gpgsig = "gpgsig "
      val space = " "

      def consider(line: Text): Unit =
        if line.starts(gpgsig) then
          inSignature = true
          signature.add(line.skip(7))
        else if inSignature && line.starts(space) then
          signature.add(line.skip(1))
        else
          inSignature = false
          kept.add(line)

      headerLines.each(consider(_))

      if signature.size == 0 then Unset
      else
        val payload = bytes(t"${Sequence.freeze(kept).join("\n")}${whole.skip(boundary)}")
        (payload, Sequence.freeze(signature).join("\n"))

  def serializeTag
    ( target: Git.Hash, kind: Git.Object.Kind, name: Git.Tag, tagger: Git.Signature, message: Text )
  :   Data =

    val headers =
      List
        ( t"object ${target.text}",
          t"type ${kind.text}",
          t"tag ${name.text}",
          t"tagger ${tagger.text}" )

    bytes(t"${headers.join("\n")}\n\n$message\n")

  // Entries sorted as git sorts them — by name, a directory's name compared as if it ended in a
  // slash — each `<mode> <name>\0` followed by the twenty raw bytes of the hash.
  def serializeTree(entries: List[Git.Object.Tree.Entry]): Data =
    def sortKey(entry: Git.Object.Tree.Entry): Text =
      if entry.mode == Git.Object.Tree.Mode.Directory then t"${entry.name}/" else entry.name

    def prefix(entry: Git.Object.Tree.Entry): scala.Array[Byte] =
      Universal.cast[scala.Array[Byte]](bytes(t"${entry.mode.octal} ${entry.name}\u0000"))

    val out = java.io.ByteArrayOutputStream()
    val sorted = entries.order(sortKey(_))

    sorted.each: entry =>
      out.write(prefix(entry))
      out.write(unhex(entry.hash.text))

    Array.unsafeFrozen(out.toByteArray.nn)

  def unhex(text: Text): scala.Array[Byte] = java.util.HexFormat.of().nn.parseHex(text).nn

  def hex(array: scala.Array[Byte], from: Int, length: Int): Text =
    java.util.HexFormat.of().nn.formatHex(array, from, from + length).nn

  def signTag(payload: Data, signature: Text): Data =
    bytes(t"${text(payload)}${signature.trim}\n")

  def tagSignature(data: Data): Optional[(Data, Text)] =
    val whole = text(data)
    val marker = Primitive.indexOf(whole, "-----BEGIN ")
    if marker < 0 then Unset else (bytes(whole.keep(marker)), whole.skip(marker))
