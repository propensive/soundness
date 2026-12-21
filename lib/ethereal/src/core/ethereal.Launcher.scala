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
package ethereal

import java.io as ji
import java.lang as jl

import anticipation.*
import contingency.*
import distillate.*
import fulminate.*
import gossamer.*
import hellenism.*
import hieroglyph.*, codepages.utf8Codepage
import rudiments.*
import spectacular.*
import stratiform.*
import turbulence.*
import vacuous.*
import murmuration.to

// The contract between an Ethereal launcher (the Rust runner published by `propensive/xek`,
// in its `src/runner`) and its daemon. An invocation is one connection: it opens with an
// `init` document and then carries, in both directions, the documents of a session — `data`
// chunks of every stream, `end`, `credit`, `open`, `signal`/`signal-ack`, `mode` and
// `closed` — until the daemon's `exit-status` ends it. `verify` and `shutdown` are asked on
// short connections of their own. The session's rules are in xek's `spec/launcher.md`, and
// `Session` is their daemon half.
//
// The schema is the specification: the runner's `bintel.rs` encodes and decodes exactly its
// keyword order, and carries the schema's 33-byte signature as a constant, so a launcher and
// a daemon built against different schemas refuse each other at the first document rather
// than misreading fields. The TEL text is the source of truth — the resource
// `ethereal/ethereal-launcher.tel`, byte for byte xek's `spec/ethereal-launcher.tel` — and the
// enum mirrors it member for member; the tests pin the signature and the wire bytes of a sample
// of messages against the values the runner's unit tests pin.
object Launcher:
  // Read through ethereal's own classloader, since the resource is in its jar and the first
  // thread to need the schema may carry any context classloader.
  lazy val schemaText: Text =
    import charsets.utf8Charset
    import textSanitizers.strictSanitizer
    given classloader: Classloader = Classloader[Launcher.type]
    // The resource is in ethereal's own jar; its absence is a packaging error.
    unsafely(cp"/ethereal/ethereal-launcher.tel".read[Text])

  // A file descriptor the client holds, as `init` advertises it: its number, `r`/`w`/`rw`,
  // its kind (`file`, `pipe`, `tty`, `socket`, `other`) and, for a regular file, its real path.
  case class Descriptor(fd: Int, direction: Text, kind: Text, path: Optional[Text] = Unset)
  derives Discernible

  // A value of `init` as the operating system gave it, where its text form lost something:
  // `argument`, `environment` or `pwd`; the position among the arguments or entries, from 0,
  // or none for the working directory; and the platform's own bytes.
  case class Raw(kind: Text, index: Optional[Int], bytes: anticipation.Data)
  derives Discernible

  enum Message derives Discernible:
    case Init
      ( pid:            Int,
        uid:            Text,
        username:       Text,
        script:         Text,
        pwd:            Text,
        stdinTty:       Boolean,
        stdoutTty:      Boolean,
        stderrTty:      Boolean,
        arguments:      List[Text],
        environment:    List[Text],
        invokedAs:      Optional[Text] = Unset,
        umask:          Optional[Text] = Unset,
        columns:        Optional[Int]  = Unset,
        rows:           Optional[Int]  = Unset,
        inputCodepage:  Optional[Int]  = Unset,
        outputCodepage: Optional[Int]  = Unset,
        descriptors:    List[Descriptor] = Nil,
        raws:           List[Raw] = Nil )

    case Data(stream: Text, bytes: anticipation.Data)
    case End(stream: Text)
    case Credit(stream: Text, bytes: Long)
    case Open(stream: Text)

    case Signal
      ( name:     Text,
        columns:  Optional[Int]  = Unset,
        rows:     Optional[Int]  = Unset,
        deadline: Optional[Long] = Unset )

    case SignalAck(accept: Boolean)
    case Mode(canonical: Boolean, echo: Boolean = false, interrupts: Boolean = false)
    case Closed(stream: Text)
    case ExitStatus(code: Int)
    case Verify
    case Verdict(fresh: Boolean)
    case Shutdown
    case Run(command: Text, arguments: List[Text] = Nil, pwd: Optional[Text] = Unset)
    case Exited(code: Int)

  // Parsed once; a malformed schema text is a programming error, not a runtime condition.
  private lazy val declared: Tels =
    unsafely(Tels.Validation.validate(schemaText.read[Tel].as[Tels]))

  // The hashes of the schema's components (BinTEL §8.1): its base, and each layer in order.
  private lazy val hashes: (Data, List[Data]) =
    unsafely(SchemaSignature.componentHashes(schemaText.read[Tel], Tels.Axiom.tels))

  // What a document is written under: the schema's base with some of its layers, and the §8
  // palimpsest signature of that, which every such document carries and which is compared
  // byte for byte on receipt. A launcher chooses the composition, from the acceptance this
  // daemon publishes, and the daemon answers under the one it was written to under (xek's
  // `spec/layout.md`, *Negotiating the composition*).
  case class Composition(schema: Tels, signature: Data, interrupts: Boolean)

  // The base alone: what a launcher that holds no layer, or predates them, writes under.
  lazy val base: Composition =
    Composition
      ( unsafely(Tels.Layers.compose(declared, Nil)),
        unsafely(SchemaSignature.encode(List(hashes(0)))),
        false )

  // The base with the `interrupts` layer, under which the launcher leaves the keys that
  // generate signals with the terminal until it is asked for them (`Session.reading`).
  lazy val layered: Composition =
    Composition
      ( unsafely(Tels.Layers.compose(declared)),
        unsafely(SchemaSignature.encode(hashes(0) :: hashes(1))),
        true )

  // The base's schema and signature: the composition every launcher can write under.
  def schema: Tels = base.schema
  def signature: Data = base.signature

  // What this daemon reads, for a launcher to consult before it connects: a BinTEL §8.4
  // acceptance in its bare form, with one alternative. Its requirement is the base alone, and
  // it names each layer held by the first four bytes of the layer's hash: one root child, the
  // `accept` member, with its 33-byte `schema` and a `component` for each layer.
  lazy val acceptance: Data =
    val out = ji.ByteArrayOutputStream(64)
    var layers = 0
    hashes(1).each { _ => layers += 1 }
    out.write(1); out.write(0); out.write(1 + layers)
    out.write(0); out.write(base.signature.length); out.write(Array.unsafeJvm(base.signature))

    hashes(1).each: hash =>
      out.write(3)
      out.write(4)
      out.write(Array.unsafeJvm(hash), 0, 4)

    Array.unsafeFrozen(out.toByteArray.nn)

  // The variant indices of `Message` in the document root's keyword order — a single
  // `SelectRef`, so its variants occupy indices 0 to 14 in declaration order.
  private object Variant:
    val init = 0; val data = 1; val end = 2; val credit = 3; val open = 4; val signal = 5
    val signalAck = 6; val mode = 7; val closed = 8; val exitStatus = 9; val verify = 10
    val verdict = 11; val shutdown = 12; val run = 13; val exited = 14

  private val scalar: Tels.Scalar = Tels.Scalar(Array.empty)

  // The `Bytes` scalar carries raw bytes under the `base-256` codec (§21.7): on the wire the
  // bytes themselves, framed as any scalar is; in the element tree, a BASE-256 text.
  private val bytes: Tels.Scalar = Tels.Scalar(Array.empty, t"base-256")

  private def record(name: Text)(using composition: Composition): Tels.Struct =
    val definition =
      composition.schema.records.seek(_.name == name).or(panic(m"the schema declares $name"))

    Tels.Struct(definition.members, definition.validators)

  private def value(index: Int, text: Text): Tel.Element = Tel.Element.Value(index, scalar, text)
  private def raw(index: Int, text: Text): Tel.Element = Tel.Element.Value(index, bytes, text)
  private def flag(index: Int): Tel.Element = Tel.Element.Node(index, Tels.Flag, Array.empty)

  private def node(variant: Int, name: Text, children: Array[Tel.Element]^{})
    ( using composition: Composition )
  :   Tel.Element =

    Tel.Element.Node
      ( Unset,
        composition.schema.document,
        Array(Tel.Element.Node(variant, record(name), children)) )

  private def stream(variant: Int, name: Text, stream: Text)(using Composition): Tel.Element =
    node(variant, name, Array(value(0, stream)))

  private def element(message: Message)(using Composition): Tel.Element = message match
    case Message.Init(pid, uid, username, script, pwd, stdinTty, stdoutTty, stderrTty,
                      arguments, environment, invokedAs, umask, columns, rows, inputCodepage,
                      outputCodepage, descriptors, raws) =>
      val elements = Array.gather[Tel.Element]: children =>
        children.add(value(0, pid.show))
        children.add(value(1, uid))
        children.add(value(2, username))
        children.add(value(3, script))
        children.add(value(4, pwd))
        if stdinTty then children.add(flag(5))
        if stdoutTty then children.add(flag(6))
        if stderrTty then children.add(flag(7))
        arguments.each: argument => children.add(value(8, argument))
        environment.each: variable => children.add(value(9, variable))
        invokedAs.let: name => children.add(value(10, name))
        umask.let: mask => children.add(value(11, mask))
        columns.let: count => children.add(value(12, count.show))
        rows.let: count => children.add(value(13, count.show))
        inputCodepage.let: page => children.add(value(14, page.show))
        outputCodepage.let: page => children.add(value(15, page.show))

        descriptors.each: descriptor =>
          val members = Array.gather[Tel.Element]: fields =>
            fields.add(value(0, descriptor.fd.show))
            fields.add(value(1, descriptor.direction))
            fields.add(value(2, descriptor.kind))

            descriptor.path match
              case path: Text => fields.add(value(3, path))
              case _          => ()

          children.add(Tel.Element.Node(16, record(t"Descriptor"), members))

        raws.each: raw =>
          val members = Array.gather[Tel.Element]: fields =>
            fields.add(value(0, raw.kind))

            raw.index match
              case index: Int => fields.add(value(1, index.show))
              case _          => ()

            fields.add(this.raw(2, Base256.encode(raw.bytes)))

          children.add(Tel.Element.Node(17, record(t"Raw"), members))

      node(Variant.init, t"Init", elements)

    case Message.Data(name, data) =>
      node(Variant.data, t"Data", Array(value(0, name), raw(1, Base256.encode(data))))

    case Message.End(name)         => stream(Variant.end, t"End", name)
    case Message.Open(name)        => stream(Variant.open, t"Open", name)
    case Message.Closed(name)      => stream(Variant.closed, t"Closed", name)
    case Message.Verify            => node(Variant.verify, t"Verify", Array.empty)

    case Message.ExitStatus(code) =>
      node(Variant.exitStatus, t"ExitStatus", Array(value(0, code.show)))

    case Message.Shutdown          => node(Variant.shutdown, t"Shutdown", Array.empty)

    case Message.Credit(name, count) =>
      node(Variant.credit, t"Credit", Array(value(0, name), value(1, count.show)))

    case Message.Signal(name, columns, rows, deadline) =>
      val elements = Array.gather[Tel.Element]: children =>
        children.add(value(0, name))
        columns.let: count => children.add(value(1, count.show))
        rows.let: count => children.add(value(2, count.show))
        deadline.let: millis => children.add(value(3, millis.show))

      node(Variant.signal, t"Signal", elements)

    case Message.SignalAck(accept) =>
      node(Variant.signalAck, t"SignalAck", if accept then Array(flag(0)) else Array.empty)

    case Message.Verdict(fresh) =>
      node(Variant.verdict, t"Verdict", if fresh then Array(flag(0)) else Array.empty)

    // `interrupts` is the layer's member, which only a layered composition can carry.
    case Message.Mode(canonical, echo, interrupts) =>
      val elements = Array.gather[Tel.Element]: children =>
        if canonical then children.add(flag(0))
        if echo then children.add(flag(1))
        if interrupts && summon[Composition].interrupts then children.add(flag(2))

      node(Variant.mode, t"Mode", elements)

    case Message.Exited(code) => node(Variant.exited, t"Exited", Array(value(0, code.show)))

    case Message.Run(command, arguments, pwd) =>
      val elements = Array.gather[Tel.Element]: children =>
        children.add(value(0, command))
        arguments.each: argument => children.add(value(1, argument))

        pwd match
          case pwd: Text => children.add(value(2, pwd))
          case _         => ()

      node(Variant.run, t"Run", elements)

  // A message as one framed BinTEL document (§6.1): magic, length, signature, body. A `data`
  // document is framed by hand: its bytes go straight into the frame, with no BASE-256 text
  // in between, since every chunk of every stream passes this way.
  // Library-built elements against the library's own schema: a frame cannot fail to encode.
  def encode(message: Message): Data = encode(message, base)

  def encode(message: Message, composition: Composition): Data = unsafely:
    given Composition = composition

    message match
      case Message.Data(stream, chunk) =>
        Bintel.frame(dataBody(stream, chunk), composition.signature)

      case other =>
        Bintel.frame
          ( Bintel.encode(element(other), composition.schema, Tel.Codec.Bindings.builtins),
            composition.signature )

  // The body of a `data` document: the root's one child, the `data` variant, its two fields.
  private def dataBody(stream: Text, chunk: Data): Data =
    val name: scala.Array[Byte] = Array.unsafeJvm(stream.in[Data])
    val out = ji.ByteArrayOutputStream(chunk.length + name.length + 16)

    def varint(value: Long): Unit =
      var n = value

      while n >= 0x80 do
        out.write(((n & 0x7f) | 0x80).toInt)
        n >>= 7

      out.write(n.toInt)

    varint(1); varint(Variant.data); varint(2)
    varint(0); varint(name.length); out.write(name)
    varint(1); varint(chunk.length); out.write(Array.unsafeJvm(chunk))
    Array.unsafeFrozen(out.toByteArray.nn)

  private def sameBytes(left: Data, right: Data): Boolean =
    left.length == right.length && {
      var i = 0
      var same = true

      while same && i < left.length do
        if left.readUnchecked(i) != right.readUnchecked(i) then same = false
        i += 1

      same
    }

  // The message a framed document carries, or `Unset` if the document is malformed, carries
  // another schema's signature, or does not fit the enum. A `data` document is read by hand,
  // as it is written.
  def decode(data: Data): Optional[Message] = decode(data, base)

  // The message of a session's first document, and the composition it was written under,
  // which is the one the rest of the session is read and written under: the richest first.
  def recognize(data: Data): Optional[(Message, Composition)] =
    decode(data, layered).let((_, layered)).or(decode(data, base).let((_, base)))

  def decode(data: Data, composition: Composition): Optional[Message] = safely:
    val document =
      Bintel.decodeDocument(data, composition.schema, Tel.Codec.Bindings.builtins)

    if !sameBytes(document.signature, composition.signature) then abort(Launcher.Mismatch())

    document.root match
      case Tel.Element.Node(_, _, Array(Tel.Element.Node(index, _, children))) =>
        def optional(field: Int): Optional[Text] = children.reap:
          case Tel.Element.Value(`field`, _, text) => text

        def text(field: Int): Text = optional(field).or(abort(Launcher.Mismatch()))

        def texts(field: Int): List[Text] =
          children.to[List].sweep { case Tel.Element.Value(`field`, _, text) => text }

        def flag(field: Int): Boolean = children.exists:
          case Tel.Element.Node(key, Tels.Flag, _) if key == field => true
          case _                                                   => false

        def int(field: Int): Int = text(field).as[Int]
        def long(field: Int): Long = text(field).as[Long]
        def optionalInt(field: Int): Optional[Int] = optional(field).let(_.as[Int])
        def optionalLong(field: Int): Optional[Long] = optional(field).let(_.as[Long])

        def descriptors: List[Descriptor] =
          children.to[List].sweep:
            case Tel.Element.Node(16, _, fields) =>
              def field(index: Int): Optional[Text] = fields.reap:
                case Tel.Element.Value(`index`, _, text) => text

              Descriptor
                ( field(0).or(abort(Launcher.Mismatch())).as[Int],
                  field(1).or(abort(Launcher.Mismatch())),
                  field(2).or(abort(Launcher.Mismatch())),
                  field(3) )

        def raws: List[Raw] =
          children.to[List].sweep:
            case Tel.Element.Node(17, _, fields) =>
              def field(index: Int): Optional[Text] = fields.reap:
                case Tel.Element.Value(`index`, _, text) => text

              Raw
                ( field(0).or(abort(Launcher.Mismatch())),
                  field(1).let(_.as[Int]),
                  Base256.decodeStrict(field(2).or(abort(Launcher.Mismatch()))) )

        index.or(-1) match
          case Variant.init =>
            Message.Init
              ( int(0), text(1), text(2), text(3), text(4), flag(5), flag(6), flag(7),
                texts(8), texts(9), optional(10), optional(11), optionalInt(12), optionalInt(13),
                optionalInt(14), optionalInt(15), descriptors, raws )

          case Variant.data       => Message.Data(text(0), Base256.decodeStrict(text(1)))
          case Variant.end        => Message.End(text(0))
          case Variant.credit     => Message.Credit(text(0), long(1))
          case Variant.open       => Message.Open(text(0))
          case Variant.signalAck  => Message.SignalAck(flag(0))
          case Variant.mode       => Message.Mode(flag(0), flag(1), flag(2))
          case Variant.run        => Message.Run(text(0), texts(1), optional(2))
          case Variant.exited     => Message.Exited(int(0))
          case Variant.closed     => Message.Closed(text(0))
          case Variant.exitStatus => Message.ExitStatus(int(0))
          case Variant.verify     => Message.Verify
          case Variant.verdict    => Message.Verdict(flag(0))
          case Variant.shutdown   => Message.Shutdown

          case Variant.signal =>
            Message.Signal(text(0), optionalInt(1), optionalInt(2), optionalLong(3))

          case _                  => abort(Launcher.Mismatch())

      case _ => abort(Launcher.Mismatch())

  // §11: the daemon reads documents from an untrusted peer, so a declared length is bounded
  // before it is acted on. One mebibyte, as the launcher bounds it: a chunk is at most 64 KiB,
  // and an invocation's environment and arguments fit comfortably.
  val maximumLength: Int = 1024*1024

  // The most bytes one `data` document carries.
  val maximumChunk: Int = 65536

  // Reads exactly one framed document from `in` — the magic number, the length varint and
  // then the declared number of bytes — leaving whatever follows unread. `Unset` at end of
  // input or on a malformed header.
  def readDocument(in: ji.InputStream): Optional[Data] =
    val header = ji.ByteArrayOutputStream(16)

    def readByte(): Int =
      val byte = in.read()
      if byte >= 0 then header.write(byte)
      byte

    var magic = 0
    while magic < 4 && readByte() >= 0 do magic += 1

    if magic < 4 then Unset else
      var declared = 0L
      var shift = 0
      var done = false
      var ok = true

      while ok && !done && shift <= 63 do
        val byte = readByte()

        if byte < 0 then ok = false
        else
          declared |= (byte & 0x7fL) << shift
          shift += 7
          if (byte & 0x80) == 0 then done = true

      if !ok || !done || declared > maximumLength.toLong then Unset
      else
        in.readNBytes(declared.toInt) match
          case null => Unset

          case body: scala.Array[Byte] =>
            if body.length < declared.toInt then Unset else
              val prefix: scala.Array[Byte] = header.toByteArray.nn
              val whole = Array.allocate[Byte](prefix.length + body.length)
              jl.System.arraycopy(prefix, 0, whole, 0, prefix.length)
              jl.System.arraycopy(body, 0, whole, prefix.length, body.length)
              Array.freeze(whole)

  // Raised internally to turn any structural surprise into `Unset`.
  private case class Mismatch()(using Diagnostics)
  extends fulminate.Error(m"the document is not a launcher message")
