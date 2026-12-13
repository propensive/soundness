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
package vivisection

import java.io as ji
import java.lang as jl
import java.nio.charset as jnc
import java.util.concurrent as juc

import scala.caps

import anticipation.*
import coaxial.*

// Selective, as `rudiments.each` is: JDWP marshalling indexes frozen byte arrays by `Int`, which a
// wildcard import would capture. Every JDWP command writing a list prefixes it with the list's
// length, so `size` — and its linear-cost acknowledgment — is unavoidable here; the lists are the
// caller's argument lists, of a handful of elements.
import proscenium.dysasymptotics.linearSize
import denominative.size
import rudiments.{Atomic, at, collect, each}
import contingency.*
import fulminate.*
import gossamer.*
import parasite.*
import proscenium.*
import spectacular.*
import turbulence.*
import vacuous.*
import zephyrine.*

// A Scala-native model of the Java Debug Wire Protocol (JDWP). The names mirror the specification's
// so that this file can be read against it: command sets and commands keep their published numbers,
// event and error kinds keep their published names, and the identifier types keep the sizes the VM
// negotiates. Nothing here touches a socket — `Jdwp.Reader` and `Jdwp.Writer` marshal to and from a
// materialised `Data` payload, and `Jdwp.Connection` (elsewhere) frames and correlates packets.
object Jdwp:
  // The 14 bytes each end sends, and expects back, before any packet flows.
  val Handshake: Data =
    Array.unsafeFrozen("JDWP-Handshake".getBytes(jnc.StandardCharsets.US_ASCII).nn)

  // Every JDWP identifier is an integer that fits a `Long`, but the wire width of each *kind* of
  // identifier is negotiated per connection (`VirtualMachine.IDSizes`). `Ref` is one opaque
  // integer tagged by a phantom kind, so a `ThreadId` can never be passed where a `FieldId` is
  // wanted, while a `ThreadId` still widens to an `ObjectId` (a thread *is* an object in JDWP).
  opaque type Ref[+kind <: Ref.Kind] = Long

  object Ref:
    given discernible: [kind <: Ref.Kind] => (Ref[kind] is Discernible) = summon[Long is Discernible]

    sealed trait Kind
    sealed trait Object extends Kind
    sealed trait Thread extends Object
    sealed trait Group extends Object
    sealed trait Str extends Object
    sealed trait Loader extends Object
    sealed trait Type extends Kind
    sealed trait Method extends Kind
    sealed trait Field extends Kind
    sealed trait Frame extends Kind

    def apply[kind <: Kind](long: Long): Ref[kind] = long

    // The JDWP null object: identifier zero. The `empty` extension tests for it.
    def empty[kind <: Kind]: Ref[kind] = 0L

    given showable: [kind <: Kind] => Ref[kind] is Showable = ref => ref.long.show

    given equality: [kind <: Kind] => CanEqual[Ref[kind], Ref[kind]] = CanEqual.derived

  extension [kind <: Ref.Kind](ref: Ref[kind])
    def long: Long = ref
    def empty: Boolean = ref == 0L

  // The five negotiated identifier widths, in bytes (each 1..8). `objectId` also sizes strings,
  // threads, thread groups, class loaders, class objects and arrays; `referenceTypeId` sizes
  // class, interface and array-type identifiers.
  object IdSizes:
    // Used only to decode the fixed-layout IDSizes reply itself, which carries no identifiers.
    val bootstrap: IdSizes = IdSizes(8, 8, 8, 8, 8)

  case class IdSizes(field: Int, method: Int, objectId: Int, referenceType: Int, frame: Int)

  // A byte tag classifying a reference type as a class, interface or array.
  object TypeTag:
    def apply(id: Byte): TypeTag = id match
      case 1 => Class
      case 2 => Interface
      case 3 => Array
      case _ => Class

  enum TypeTag(val id: Byte) derives Discernible:
    case Class     extends TypeTag(1)
    case Interface extends TypeTag(2)
    case Array     extends TypeTag(3)

  // How much of the VM to suspend when an event fires.
  object SuspendPolicy:
    def apply(id: Byte): SuspendPolicy = id match
      case 0 => None
      case 1 => EventThread
      case 2 => All
      case _ => None

  enum SuspendPolicy(val id: Byte):
    case None        extends SuspendPolicy(0)
    case EventThread extends SuspendPolicy(1)
    case All         extends SuspendPolicy(2)

  // The kinds of event a request may ask for, and that a composite event reports.
  object EventKind:
    def apply(id: Int): EventKind = id match
      case 1   => SingleStep
      case 2   => Breakpoint
      case 3   => FramePop
      case 4   => Exception
      case 5   => UserDefined
      case 6   => ThreadStart
      case 7   => ThreadDeath
      case 8   => ClassPrepare
      case 9   => ClassUnload
      case 10  => ClassLoad
      case 20  => FieldAccess
      case 21  => FieldModified
      case 40  => MethodEntry
      case 41  => MethodExit
      case 90  => VmStart
      case 99  => VmDeath
      case id0 => Other(id0)

  enum EventKind(val id: Int):
    case SingleStep    extends EventKind(1)
    case Breakpoint    extends EventKind(2)
    case FramePop      extends EventKind(3)
    case Exception     extends EventKind(4)
    case UserDefined   extends EventKind(5)
    case ThreadStart   extends EventKind(6)
    case ThreadDeath   extends EventKind(7)
    case ClassPrepare  extends EventKind(8)
    case ClassUnload   extends EventKind(9)
    case ClassLoad     extends EventKind(10)
    case FieldAccess   extends EventKind(20)
    case FieldModified extends EventKind(21)
    case MethodEntry   extends EventKind(40)
    case MethodExit    extends EventKind(41)
    case VmStart       extends EventKind(90)
    case VmDeath       extends EventKind(99)
    case Other(id0: Int) extends EventKind(id0)

  // The direction and grain of a single-step request.
  enum StepDepth(val id: Int) derives Discernible:
    case Into extends StepDepth(0)
    case Over extends StepDepth(1)
    case Out  extends StepDepth(2)

  enum StepSize(val id: Int):
    case Min  extends StepSize(0)
    case Line extends StepSize(1)

  // A tag byte identifying the runtime type of a value on the wire.
  object Tag:
    def apply(id: Char): Tag = id match
      case '[' => ArrayTag
      case 'B' => ByteTag
      case 'C' => CharTag
      case 'L' => ObjectTag
      case 'F' => FloatTag
      case 'D' => DoubleTag
      case 'I' => IntTag
      case 'J' => LongTag
      case 'S' => ShortTag
      case 'V' => VoidTag
      case 'Z' => BooleanTag
      case 's' => StringTag
      case 't' => ThreadTag
      case 'g' => GroupTag
      case 'l' => LoaderTag
      case 'c' => ClassTag0
      case _   => ObjectTag

    // The tags whose wire payload is an objectID rather than an inline primitive.
    def isObject(tag: Tag): Boolean = tag match
      case ArrayTag | ObjectTag | StringTag | ThreadTag | GroupTag | LoaderTag | ClassTag0 => true
      case _                                                                               => false

  enum Tag(val id: Char) derives Discernible:
    case ArrayTag   extends Tag('[')
    case ByteTag    extends Tag('B')
    case CharTag    extends Tag('C')
    case ObjectTag  extends Tag('L')
    case FloatTag   extends Tag('F')
    case DoubleTag  extends Tag('D')
    case IntTag     extends Tag('I')
    case LongTag    extends Tag('J')
    case ShortTag   extends Tag('S')
    case VoidTag    extends Tag('V')
    case BooleanTag extends Tag('Z')
    case StringTag  extends Tag('s')
    case ThreadTag  extends Tag('t')
    case GroupTag   extends Tag('g')
    case LoaderTag  extends Tag('l')
    case ClassTag0  extends Tag('c')

  // An executable location: a reference type, one of its methods, and a code index within it.
  case class Location(tag: TypeTag, cls: ReferenceTypeId, method: MethodId, index: Long)
  derives Discernible

  object Value:
    // Primitives delegate to their own notation; a reference — undecoded at this level — shows
    // its wire tag character and object identifier, joined by the fullwidth `＠` which marks
    // every remote identity in this library's renderings. Parameterised over subtypes because
    // `Inspectable`'s `Self` is invariant, so an instance for `Value` alone would not cover the
    // enumeration's case types (`OfInt`, `Reference`, …), which would silently fall through to
    // the derived rendering.
    given inspectable: [value <: Value] => value is Inspectable =
      case OfByte(byte)       => byte.inspect
      case OfChar(char)       => char.inspect
      case OfDouble(double)   => double.inspect
      case OfFloat(float)     => float.inspect
      case OfInt(int)         => int.inspect
      case OfLong(long)       => long.inspect
      case OfShort(short)     => short.inspect
      case OfBoolean(boolean) => boolean.inspect
      case Void               => t"()"

      case Reference(tag, id) =>
        if id.empty then t"null" else (tag.id.tt.s+"＠"+id.long).tt

  // A tagged value read from or written to a frame slot, field, or array. Primitives are decoded
  // eagerly; references stay as identifiers for the semantics layer to interpret.
  enum Value derives Discernible:
    case OfByte(byte: Byte)
    case OfChar(char: Char)
    case OfDouble(double: Double)
    case OfFloat(float: Float)
    case OfInt(int: Int)
    case OfLong(long: Long)
    case OfShort(short: Short)
    case OfBoolean(boolean: Boolean)
    case Reference(tag: Tag, id: ObjectId)
    case Void

  // The modifiers that constrain an event request. The trailing number is the JDWP modkind.
  enum Modifier(val kind: Byte):
    case Count(count: Int) extends Modifier(1)
    case ThreadOnly(thread: ThreadId) extends Modifier(3)
    case ClassOnly(cls: ReferenceTypeId) extends Modifier(4)
    case ClassMatch(pattern: Text) extends Modifier(5)
    case ClassExclude(pattern: Text) extends Modifier(6)
    case LocationOnly(location: Location) extends Modifier(7)
    case ExceptionOnly(cls: ReferenceTypeId, caught: Boolean, uncaught: Boolean) extends Modifier(8)
    case FieldOnly(cls: ReferenceTypeId, field: FieldId) extends Modifier(9)
    case Step(thread: ThreadId, size: StepSize, depth: StepDepth) extends Modifier(10)
    case SourceNameMatch(pattern: Text) extends Modifier(12)

  // Selected reply structures, decoded by the command methods on `Jdwp.Connection`.
  case class Version(description: Text, major: Int, minor: Int, vmVersion: Text, vmName: Text)
  case class ClassInfo(tag: TypeTag, cls: ReferenceTypeId, signature: Text, status: Int)
  case class MethodInfo(method: MethodId, name: Text, signature: Text, modifiers: Int)
  case class FieldInfo(field: FieldId, name: Text, signature: Text, modifiers: Int)
  case class LineEntry(index: Long, line: Int)
  case class LineTable(start: Long, end: Long, lines: List[LineEntry])
  case class SlotInfo(index: Long, name: Text, signature: Text, length: Int, slot: Int)
  case class VariableTable(argCount: Int, slots: List[SlotInfo])
  case class ThreadStatus(threadStatus: Int, suspendStatus: Int)

  // The outcome of an invoked method: its return value, and the exception it threw (the null
  // reference when it returned normally).
  case class Invocation(result: Value, exception: Value)

  // The capabilities a VM advertises (`VirtualMachine.CapabilitiesNew`); only the flags this
  // library consults are named, the rest are discarded on decoding.
  case class Capabilities
    ( canWatchFieldModification:  Boolean,
      canWatchFieldAccess:        Boolean,
      canGetBytecodes:            Boolean,
      canGetSyntheticAttribute:   Boolean,
      canPopFrames:               Boolean,
      canGetSourceDebugExtension: Boolean,
      canUseSourceNameFilters:    Boolean,
      canGetConstantPool:         Boolean )

  // JDWP strings are JNI *modified* UTF-8: the null character is `C0 80`, and characters outside
  // the basic multilingual plane arrive as two three-byte sequences (a surrogate pair), which we
  // pass through as the two chars they encode. A strict UTF-8 decoder would reject both forms.
  private[vivisection] def decodeModifiedUtf8(bytes: Data, offset: Int, length: Int): Text =
    val builder = TextBuilder()
    var index = offset
    val end = offset + length

    while index < end do
      val first = bytes.readUnchecked(index) & 0xff

      if first < 0x80 then
        builder.append(first.toChar)
        index += 1
      else if (first & 0xe0) == 0xc0 then
        val second = bytes.readUnchecked(index + 1) & 0xff
        builder.append((((first & 0x1f) << 6) | (second & 0x3f)).toChar)
        index += 2
      else
        val second = bytes.readUnchecked(index + 1) & 0xff
        val third = bytes.readUnchecked(index + 2) & 0xff
        builder.append((((first & 0x0f) << 12) | ((second & 0x3f) << 6) | (third & 0x3f)).toChar)
        index += 3

    builder()

  private[vivisection] def encodeModifiedUtf8(text: Text): scala.Array[Byte] =
    val string = text.s

    val encoded = Array.collect[Byte](string.length): buffer =>
      var index = 0

      while index < string.length do
        val char = string.charAt(index).toInt

        if char >= 0x01 && char <= 0x7f then buffer.append(char.toByte)
        else if char <= 0x7ff then
          buffer.append((0xc0 | (char >> 6)).toByte)
          buffer.append((0x80 | (char & 0x3f)).toByte)
        else
          buffer.append((0xe0 | (char >> 12)).toByte)
          buffer.append((0x80 | ((char >> 6) & 0x3f)).toByte)
          buffer.append((0x80 | (char & 0x3f)).toByte)

        index += 1

    Array.unsafeJvm(encoded)

  // Decodes a JDWP packet payload. Big-endian throughout; identifier reads consult the negotiated
  // `sizes`. Stateful and single-threaded — one reader decodes one reply or one event, in order.
  class Reader(data: Data, sizes: IdSizes) extends scala.caps.Mutable:
    private var position: Int = 0

    def remaining: Int = data.length - position

    private update def next(): Int =
      val byte = data.readUnchecked(position) & 0xff
      position += 1
      byte

    update def byte(): Byte = next().toByte
    update def boolean(): Boolean = next() != 0
    update def short(): Short = ((next() << 8) | next()).toShort
    update def char(): Char = ((next() << 8) | next()).toChar
    update def int(): Int = (next() << 24) | (next() << 16) | (next() << 8) | next()
    update def long(): Long = (int().toLong << 32) | (int().toLong & 0xffffffffL)
    update def float(): Float = jl.Float.intBitsToFloat(int())
    update def double(): Double = jl.Double.longBitsToDouble(long())

    update def id(width: Int): Long =
      var accumulator = 0L
      var count = 0

      while count < width do
        accumulator = (accumulator << 8) | next().toLong
        count += 1

      accumulator

    update def objectId(): ObjectId = Ref(id(sizes.objectId))
    update def threadId(): ThreadId = Ref(id(sizes.objectId))
    update def threadGroupId(): ThreadGroupId = Ref(id(sizes.objectId))
    update def stringId(): StringId = Ref(id(sizes.objectId))
    update def classLoaderId(): ClassLoaderId = Ref(id(sizes.objectId))
    update def referenceTypeId(): ReferenceTypeId = Ref(id(sizes.referenceType))
    update def methodId(): MethodId = Ref(id(sizes.method))
    update def fieldId(): FieldId = Ref(id(sizes.field))
    update def frameId(): FrameId = Ref(id(sizes.frame))

    update def string(): Text =
      val length = int()
      val text = Jdwp.decodeModifiedUtf8(data, position, length)
      position += length
      text

    // A modified-UTF-8 run whose length the caller has already read — the classfile constant
    // pool's `u2`-prefixed form, as opposed to JDWP's own `int`-prefixed strings.
    update def modifiedUtf8(length: Int): Text =
      val text = Jdwp.decodeModifiedUtf8(data, position, length)
      position += length
      text

    update def skip(length: Int): Unit = position += length

    update def location(): Location =
      Location(TypeTag(byte()), referenceTypeId(), methodId(), long())

    update def value(): Value = untaggedValue(Tag(next().toChar))

    update def untaggedValue(tag: Tag): Value = tag match
      case Tag.ByteTag    => Value.OfByte(byte())
      case Tag.CharTag    => Value.OfChar(char())
      case Tag.DoubleTag  => Value.OfDouble(double())
      case Tag.FloatTag   => Value.OfFloat(float())
      case Tag.IntTag     => Value.OfInt(int())
      case Tag.LongTag    => Value.OfLong(long())
      case Tag.ShortTag   => Value.OfShort(short())
      case Tag.BooleanTag => Value.OfBoolean(boolean())
      case Tag.VoidTag    => Value.Void
      case reference      => Value.Reference(reference, objectId())

    // An arrayregion (`ArrayReference.GetValues`): one tag byte for the whole region, then a
    // count. A primitive region packs untagged values of that one type; an object region carries
    // ordinarily tagged values, since the elements' runtime types may differ.
    update def arrayRegion(): List[Value] =
      val tag = Tag(next().toChar)
      val count = int()

      def recur(remaining: Int): List[Value] =
        if remaining <= 0 then Nil else
          val head = if Tag.isObject(tag) then value() else untaggedValue(tag)
          head :: recur(remaining - 1)

      recur(count)

  // Marshals a JDWP packet payload. Fluent: each write returns the writer. `data` snapshots the
  // accumulated bytes.
  class Writer(sizes: IdSizes):
    // Field-held, like the reader's accumulator below and `turbulence.LineSeparation`'s partial
    // line: `Array.collect` lends a scribe and freezes it when the lender returns, which is what
    // makes the freeze sound, so a buffer that outlives a single expression cannot use it.
    private val out = ji.ByteArrayOutputStream()

    def byte(value: Byte): Writer = { out.write(value.toInt & 0xff); this }
    def boolean(value: Boolean): Writer = byte(if value then 1 else 0)

    def short(value: Short): Writer =
      out.write((value >> 8) & 0xff)
      out.write(value & 0xff)
      this

    def char(value: Char): Writer =
      out.write((value >> 8) & 0xff)
      out.write(value & 0xff)
      this

    def int(value: Int): Writer =
      out.write((value >> 24) & 0xff)
      out.write((value >> 16) & 0xff)
      out.write((value >> 8) & 0xff)
      out.write(value & 0xff)
      this

    def long(value: Long): Writer =
      int((value >>> 32).toInt)
      int(value.toInt)

    def float(value: Float): Writer = int(jl.Float.floatToIntBits(value))
    def double(value: Double): Writer = long(jl.Double.doubleToLongBits(value))

    def id(width: Int, value: Long): Writer =
      var shift = (width - 1)*8

      while shift >= 0 do
        out.write(((value >>> shift) & 0xff).toInt)
        shift -= 8

      this

    def objectId(ref: ObjectId): Writer = id(sizes.objectId, ref.long)
    def threadId(ref: ThreadId): Writer = id(sizes.objectId, ref.long)
    def threadGroupId(ref: ThreadGroupId): Writer = id(sizes.objectId, ref.long)
    def stringId(ref: StringId): Writer = id(sizes.objectId, ref.long)
    def classLoaderId(ref: ClassLoaderId): Writer = id(sizes.objectId, ref.long)
    def referenceTypeId(ref: ReferenceTypeId): Writer = id(sizes.referenceType, ref.long)
    def methodId(ref: MethodId): Writer = id(sizes.method, ref.long)
    def fieldId(ref: FieldId): Writer = id(sizes.field, ref.long)
    def frameId(ref: FrameId): Writer = id(sizes.frame, ref.long)

    def string(text: Text): Writer =
      val encoded = Jdwp.encodeModifiedUtf8(text)
      int(encoded.length)
      out.write(encoded)
      this

    def location(location: Location): Writer =
      byte(location.tag.id)
      referenceTypeId(location.cls)
      methodId(location.method)
      long(location.index)

    def value(value: Value): Writer = value match
      case Value.OfByte(byte0)       => byte(Tag.ByteTag.id.toByte).byte(byte0)
      case Value.OfChar(char0)       => byte(Tag.CharTag.id.toByte).char(char0)
      case Value.OfDouble(double0)   => byte(Tag.DoubleTag.id.toByte).double(double0)
      case Value.OfFloat(float0)     => byte(Tag.FloatTag.id.toByte).float(float0)
      case Value.OfInt(int0)         => byte(Tag.IntTag.id.toByte).int(int0)
      case Value.OfLong(long0)       => byte(Tag.LongTag.id.toByte).long(long0)
      case Value.OfShort(short0)     => byte(Tag.ShortTag.id.toByte).short(short0)
      case Value.OfBoolean(boolean0) => byte(Tag.BooleanTag.id.toByte).boolean(boolean0)
      case Value.Void                => byte(Tag.VoidTag.id.toByte)
      case Value.Reference(tag, id0) => byte(tag.id.toByte).objectId(id0)

    // Writes a value with no tag byte, for the commands whose receiver already knows the type: a
    // field write (the field's signature fixes it) or a primitive array region.
    def untaggedValue(value: Value): Writer = value match
      case Value.OfByte(byte0)       => byte(byte0)
      case Value.OfChar(char0)       => char(char0)
      case Value.OfDouble(double0)   => double(double0)
      case Value.OfFloat(float0)     => float(float0)
      case Value.OfInt(int0)         => int(int0)
      case Value.OfLong(long0)       => long(long0)
      case Value.OfShort(short0)     => short(short0)
      case Value.OfBoolean(boolean0) => boolean(boolean0)
      case Value.Void                => this
      case Value.Reference(_, id0)   => objectId(id0)

    def modifier(modifier: Modifier): Writer =
      byte(modifier.kind)

      modifier match
        case Modifier.Count(count)          => int(count)
        case Modifier.ThreadOnly(thread)    => threadId(thread)
        case Modifier.ClassOnly(cls)        => referenceTypeId(cls)
        case Modifier.ClassMatch(pattern)   => string(pattern)
        case Modifier.ClassExclude(pattern) => string(pattern)
        case Modifier.LocationOnly(loc)     => location(loc)
        case Modifier.SourceNameMatch(pat)  => string(pat)

        case Modifier.ExceptionOnly(cls, caught, uncaught) =>
          referenceTypeId(cls).boolean(caught).boolean(uncaught)

        case Modifier.FieldOnly(cls, field) =>
          referenceTypeId(cls).fieldId(field)

        case Modifier.Step(thread, size, depth) =>
          threadId(thread).int(size.id).int(depth.id)

    def bytes(data: Data): Writer =
      out.write(Array.unsafeJvm(data))
      this

    def data: Data = Array.unsafeFrozen(out.toByteArray.nn)

  // The events a suspended (or running) VM sends back, decoded from a Composite command. Only the
  // kinds this debugger requests are modelled in full; an unrecognized kind terminates decoding of
  // the enclosing composite, since its payload length is unknown and the stream cannot be resynced
  // within the packet (the next packet is unaffected, being length-framed).
  object Event:
    case class Composite(policy: SuspendPolicy, events: List[Event])

    def composite(reader: Reader^): Composite =
      val policy = SuspendPolicy(reader.byte())
      val count = reader.int()

      // Builds the list in order; an unrecognized event kind ends the list, since its unknown
      // payload length prevents locating the next event within this composite.
      def decode(remaining: Int): List[Event] =
        if remaining <= 0 then Nil else
          val event = one(reader)

          event match
            case Unknown(_, _) => event :: Nil
            case _             => event :: decode(remaining - 1)

      Composite(policy, decode(count))

    private def one(reader: Reader^): Event =
      val kind = EventKind(reader.byte() & 0xff)
      val request = reader.int()

      kind match
        case EventKind.VmStart      => VmStart(request, reader.threadId())
        case EventKind.VmDeath      => VmDeath(request)
        case EventKind.ThreadStart  => ThreadStart(request, reader.threadId())
        case EventKind.ThreadDeath  => ThreadDeath(request, reader.threadId())
        case EventKind.Breakpoint   => Breakpoint(request, reader.threadId(), reader.location())
        case EventKind.SingleStep   => SingleStep(request, reader.threadId(), reader.location())
        case EventKind.MethodEntry  => MethodEntry(request, reader.threadId(), reader.location())
        case EventKind.MethodExit   => MethodExit(request, reader.threadId(), reader.location())

        case EventKind.Exception =>
          val thread = reader.threadId()
          val location = reader.location()
          reader.byte() // the exception reference arrives tagged; it is always an object
          val exception = reader.objectId()
          val catchLocation = reader.location()
          Thrown(request, thread, location, exception, catchLocation)

        case EventKind.FieldAccess =>
          val thread = reader.threadId()
          val location = reader.location()
          val tag = TypeTag(reader.byte())
          val cls = reader.referenceTypeId()
          val field = reader.fieldId()
          reader.byte() // the target reference arrives tagged; it is always an object
          val obj = reader.objectId()
          FieldAccess(request, thread, location, tag, cls, field, obj)

        case EventKind.FieldModified =>
          val thread = reader.threadId()
          val location = reader.location()
          val tag = TypeTag(reader.byte())
          val cls = reader.referenceTypeId()
          val field = reader.fieldId()
          reader.byte() // the target reference arrives tagged; it is always an object
          val obj = reader.objectId()
          val incoming = reader.value()
          FieldModified(request, thread, location, tag, cls, field, obj, incoming)

        case EventKind.ClassPrepare =>
          val thread = reader.threadId()
          val tag = TypeTag(reader.byte())
          val cls = reader.referenceTypeId()
          val signature = reader.string()
          val status = reader.int()
          ClassPrepared(request, thread, tag, cls, signature, status)

        case other => Unknown(other.id, request)

  enum Event:
    case VmStart(request: Int, thread: ThreadId)
    case VmDeath(request: Int)
    case ThreadStart(request: Int, thread: ThreadId)
    case ThreadDeath(request: Int, thread: ThreadId)
    case Breakpoint(request: Int, thread: ThreadId, location: Location)
    case SingleStep(request: Int, thread: ThreadId, location: Location)
    case MethodEntry(request: Int, thread: ThreadId, location: Location)
    case MethodExit(request: Int, thread: ThreadId, location: Location)

    case Thrown(request: Int, thread: ThreadId, location: Location, exception: ObjectId,
        catchLocation: Location)

    case FieldAccess(request: Int, thread: ThreadId, location: Location, tag: TypeTag,
        cls: ReferenceTypeId, field: FieldId, obj: ObjectId)

    case FieldModified(request: Int, thread: ThreadId, location: Location, tag: TypeTag,
        cls: ReferenceTypeId, field: FieldId, obj: ObjectId, incoming: Value)

    case ClassPrepared(request: Int, thread: ThreadId, tag: TypeTag, cls: ReferenceTypeId,
        signature: Text, status: Int)

    case Unknown(kind: Int, request: Int)

  // A complete JDWP packet. The 4-byte length prefix counts the whole packet, header included; the
  // `flags` high bit marks a reply, which carries a 2-byte error code where a command carries a
  // 1-byte command set and a 1-byte command.
  object Packet:
    val headerLength: Int = 11

    private def payload(bytes: Data): Data =
      val length = bytes.length - headerLength
      val array = Array.scratch[Byte](length)
      var index = 0

      while index < length do
        array(index) = bytes.readUnchecked(headerLength + index)
        index += 1

      Array.unsafeFrozen(array)

    // Frames an outgoing command packet.
    def command(id: Int, set: Int, command: Int, body: Data): Data =
      val writer = Writer(IdSizes.bootstrap)
      writer.int(headerLength + body.length)
      writer.int(id)
      writer.byte(0)
      writer.byte(set.toByte)
      writer.byte(command.toByte)
      writer.bytes(body)
      writer.data

    // Frames a reply packet (used by the test harness's fake VM). A non-zero `code` is an error.
    def reply(id: Int, code: Int, body: Data): Data =
      val writer = Writer(IdSizes.bootstrap)
      writer.int(headerLength + body.length)
      writer.int(id)
      writer.byte(0x80.toByte)
      writer.short(code.toShort)
      writer.bytes(body)
      writer.data

    // Decodes one complete packet (exactly its own `length` bytes).
    def decode(bytes: Data): Packet =
      val reader: Reader^ = Reader(bytes, IdSizes.bootstrap)
      reader.int()
      val id = reader.int()
      val flags = reader.byte() & 0xff
      val body = payload(bytes)

      if (flags & 0x80) != 0 then Packet(id, flags, reader.short() & 0xffff, 0, 0, body)
      else Packet(id, flags, 0, reader.byte() & 0xff, reader.byte() & 0xff, body)

  case class Packet(id: Int, flags: Int, code: Int, commandSet: Int, command: Int, body: Data):
    def reply: Boolean = (flags & 0x80) != 0

  // A live JDWP connection: the wire-level client that frames and correlates packets over a duplex
  // byte channel. Not itself the debug session capability — `Debug` owns one of these — but sealed
  // (`ExclusiveCapability`) so it cannot be shared past the session it serves. The reader task only
  // fulfils promises and enqueues composites; command handlers run elsewhere, so a handler issuing
  // a further command never blocks the reader that must deliver its reply.
  object Connection:
    // The outcome of a command, as a dedicated type rather than an `Either[Int, Data]`: a `Left`
    // with `Nothing` in the payload slot flows into the mutable-classified `Data` position and
    // crashes the fork's read-only capture adaptation, so the reply channel avoids it entirely.
    enum Reply:
      case Ok(data: Data)
      case Failed(code: Int)

    // Holds a breakpoint handler out of the capture-tracked world: the function captures the
    // session, which no `TrieMap` value type can name, but it lives and dies with the session.
    // [registry-lifetime] breakpoint handler held untracked in TrieMap slot
    class Slot(@scala.caps.unsafe.untrackedCaptures val run: Halt => Unit)

    // Likewise for a class-prepare handler, which receives the raw event rather than a `Halt`:
    // the prepared class has no stopped frame to inspect. It carries no error channel; a handler
    // wanting one opens it inline with `safely`.
    // [registry-lifetime] prepare handler held untracked in TrieMap slot
    class PrepareSlot(@scala.caps.unsafe.untrackedCaptures val run: Event.ClassPrepared => Unit)

    // The queue sentinel which ends the dispatcher's pump when the channel closes.
    private[vivisection] object Terminate

    // Opens a connection over an already-connected duplex: exchanges the handshake, starts the
    // writer and reader pumps, negotiates identifier sizes, lends the connection, and tears
    // everything down afterwards. Modelled on `exegesis.LspSessional.exchange`.
    private[vivisection] def exchange[result](duplex: Duplex)(lambda: Connection => result)
      ( using monitor: Monitor, probate: Probate, diagnostics: Diagnostics )
      ( using Tactic[Debugger.Error] )
    :   result =

      duplex.send(Stream(Jdwp.Handshake))

      // Sealed: the connection captures this session's monitor and diagnostics, which an honest
      // `Connection^` would hide from the pumps that serve it. It is a local of this method, lent
      // to `lambda` and dead once `lambda` returns.
      // [construction-fresh] fresh Connection capturing monitor sealed at creation
      val connection: Connection = caps.unsafe.unsafeAssumePure(Connection(monitor, diagnostics))

      // A single writer drains outgoing packets so writes never interleave.
      val writer: Task[Unit] & Cancellable = async:
        @scala.annotation.tailrec
        def drain(packets: Chain[Data]): Unit = packets match
          case packet #:: rest =>
            duplex.send(Stream(packet))
            drain(rest)

          case _ =>
            ()

        drain(connection.outgoing.chain)
        relent()

      // The reader owns the read side: it is minted and consumed here, which also keeps the caller
      // thread off the channel's first (blocking) refill before the writer has started.
      val reader: Task[Unit] & Cancellable = async:
        val source = duplex.source
        // Reset and refilled with the leftover of each partial packet, so field-held; see
        // `Writer` above.
        val accumulator = ji.ByteArrayOutputStream()
        var handshaken = false

        // `chunks` is the kernel's own chunk-at-a-time terminal: one materialized chunk per
        // refill, closing the endpoint at exhaustion — the same traversal the memoizing `Chain`
        // bridge gave, without retaining every chunk read.
        source.chunks.each: chunk =>
          accumulator.write(Array.unsafeJvm(chunk))
          val bytes = accumulator.toByteArray.nn
          var offset = 0
          var advancing = true

          while advancing do
            advancing = false

            if !handshaken then
              if bytes.length - offset >= Jdwp.Handshake.length then
                offset += Jdwp.Handshake.length
                handshaken = true
                advancing = true
            else if bytes.length - offset >= Packet.headerLength then
              // The packet's length, a big-endian word: the JDK's own load, since the
              // accumulator's bytes are a JDK array, not `Data`.
              val length = java.nio.ByteBuffer.wrap(bytes).nn.getInt(offset)

              if length >= Packet.headerLength && bytes.length - offset >= length then
                val packet = Array.scratch[Byte](length)
                java.lang.System.arraycopy(bytes, offset, packet, 0, length)
                connection.dispatch(Packet.decode(Array.unsafeFrozen(packet)))
                offset += length
                advancing = true

          accumulator.reset()
          accumulator.write(bytes, offset, bytes.length - offset)

        connection.disconnect()
        relent()

      // The dispatcher: the sole consumer of composites. Handlers run here, never on the reader
      // task — a handler's first command would otherwise wait on the very task that must deliver
      // its reply. Started with this session's clean monitor, capturing the laundered connection.
      val dispatcher: Task[Unit] & Cancellable = async(relent(connection.pump()))

      try
        connection.negotiate()
        lambda(connection)
      finally
        reader.cancel()
        writer.cancel()
        // The dispatcher blocks in a queue `take`, which cooperative cancellation cannot
        // unstick, so the terminate sentinel is delivered first; when the reader observed the
        // channel close it already sent one, and a second is harmless.
        connection.disconnect()
        dispatcher.cancel()

  // A shared capability: the connection is driven by its writer, reader and dispatcher tasks
  // and by the session's own thread at once, and every piece of its state is synchronised
  // (the counter, the pending map, the relays).
  class Connection private[vivisection] (monitor: Monitor, note: Diagnostics)
  extends anticipation.Durable:
    private val counter: Atomic[Int] = Atomic(0)
    private val pending: Registry.Shared[Int, Promise[Connection.Reply]] = Registry.Shared()
    private[vivisection] val outgoing: Relay[Data] = Relay()

    // Composite events queue here for the dispatcher: a plain blocking queue rather than a relay,
    // because `submit` must be able to pump it *re-entrantly* while awaiting a reply on the
    // dispatcher task (see `submit`), and a relay admits only one consumer position. The
    // dispatcher's thread is recorded when the pump starts, so `submit` can recognise itself.
    private val composites: juc.LinkedBlockingQueue[Event.Composite | Connection.Terminate.type] =
      juc.LinkedBlockingQueue()

    private val dispatcher0: Atomic[Optional[Thread]] = Atomic(Unset)
    private val closed0: Atomic[Boolean] = Atomic(false)

    // Registered breakpoint handlers, keyed by (event kind, request id), and the composites no
    // handler claimed. A handler captures session capabilities, which the map cannot carry, so it
    // is held behind an untracked field; every handler dies with this sealed session anyway.
    private val handlers: Registry.Shared[(Int, Int), Connection.Slot] = Registry.Shared()
    private val preparers: Registry.Shared[Int, Connection.PrepareSlot] = Registry.Shared()
    private val smaps: Registry.Shared[Long, Optional[digression.Smap]] = Registry.Shared()
    private val pools: Registry.Shared[Long, Plumbing.Pool] = Registry.Shared()
    private[vivisection] val unclaimed: Relay[Event.Composite] = Relay()

    // [synchronized] negotiated id-sizes var in Connection
    @scala.caps.unsafe.untrackedCaptures
    private var sizes0: IdSizes = IdSizes.bootstrap

    def sizes: IdSizes = sizes0

    private[vivisection] def register(kind: EventKind, request: Int)(handler: Halt => Unit): Unit =
      val slot = Connection.Slot(handler)
      handlers(_((kind.id, request)) = slot)

    private[vivisection] def unregister(kind: EventKind, request: Int): Unit =
      handlers(_.remove((kind.id, request)))

    private[vivisection] def registerPrepare(request: Int)(handler: Event.ClassPrepared => Unit)
    :   Unit =

      val slot = Connection.PrepareSlot(handler)
      preparers(_(request) = slot)

    private[vivisection] def unregisterPrepare(request: Int): Unit =
      preparers(_.remove(request))

    // Drains composites until the connection closes, then closes the unclaimed stream that
    // `Debug.events` reads. The wait is a bounded poll re-checking `closed0`, never an unbounded
    // block: an unbounded `take` proved able to outlive teardown when a cancellation interrupt
    // or the terminate sentinel was lost to a racing nested pump, so the pump's exit must not
    // *depend* on either arriving — the sentinel only makes it prompt.
    private[vivisection] def pump(): Unit =
      dispatcher0() = Thread.currentThread.nn

      def recur(): Unit =
        if !closed0() then
          composites.poll(100, juc.TimeUnit.MILLISECONDS) match
            case composite: Event.Composite =>
              process(composite)
              recur()

            case _ =>
              recur()

      recur()
      unclaimed.stop()

    // Runs the handlers a composite's events claim, then settles its suspension. JDWP suspends
    // once per *composite*, not per event, so it is resumed exactly once, by its policy — unless a
    // handler asked to `remain()`, or no event was claimed, in which case the composite belongs to
    // the raw `unclaimed` stream and its consumer owns any resumption.
    private def process(composite: Event.Composite): Unit =
      val retention = Halt.Retention()
      var claimed = false
      var suspended: Optional[ThreadId] = Unset

      def run
        ( request:  Int,
          kind:     EventKind,
          thread:   ThreadId,
          location: Location,
          cause:    Halt.Cause = Halt.Cause.Stopped )
      :   Unit =

        handlers(_.at((kind.id, request))).let: slot =>
          claimed = true
          suspended = thread

          val outcome: Optional[Unit] = contingency.safely[Debugger.Error]:
            val halt =
              new Halt(this, thread, location, cause, retention)

            slot.run(halt)

          outcome.let(identity)

      composite.events.each:
        case Event.Breakpoint(request, thread, location) =>
          run(request, EventKind.Breakpoint, thread, location)

        case Event.SingleStep(request, thread, location) =>
          run(request, EventKind.SingleStep, thread, location)

        case Event.MethodEntry(request, thread, location) =>
          run(request, EventKind.MethodEntry, thread, location)

        case Event.MethodExit(request, thread, location) =>
          run(request, EventKind.MethodExit, thread, location)

        case Event.Thrown(request, thread, location, exception, catchLocation) =>
          val caught: Optional[Location] =
            if catchLocation.cls.empty then Unset else catchLocation

          run(request, EventKind.Exception, thread, location,
              Halt.Cause.Thrown(exception, caught))

        case Event.FieldAccess(request, thread, location, _, cls, field, obj) =>
          val target: Optional[ObjectId] = if obj.empty then Unset else obj

          run(request, EventKind.FieldAccess, thread, location,
              Halt.Cause.Access(cls, field, target))

        case Event.FieldModified(request, thread, location, _, cls, field, obj, incoming) =>
          val target: Optional[ObjectId] = if obj.empty then Unset else obj

          run(request, EventKind.FieldModified, thread, location,
              Halt.Cause.Modification(cls, field, target, incoming))

        case event: Event.ClassPrepared =>
          preparers(_.at(event.request)).let: slot =>
            claimed = true
            suspended = event.thread
            slot.run(event)

        case _ =>
          ()

      if !claimed then unclaimed.put(composite)
      else if !retention.retained then
        contingency.safely[Debugger.Error]:
          composite.policy match
            case SuspendPolicy.None        => ()
            case SuspendPolicy.EventThread => suspended.let(resumeThread(_))
            case SuspendPolicy.All         => resumeAll()

    // Routes a decoded packet: a reply fulfils its pending promise (with the error code, or the
    // payload); a Composite command (command set 64, command 100) is enqueued for the dispatcher.
    private[vivisection] def dispatch(packet: Packet): Unit =
      if packet.reply then
        val settled = pending: promises =>
          promises.pull(packet.id, Unset)

        settled.let: promise =>
          promise.offer:
            if packet.code != 0 then Connection.Reply.Failed(packet.code)
            else Connection.Reply.Ok(packet.body)
      else if packet.commandSet == 64 && packet.command == 100 then
        composites.put(Event.composite(Reader(packet.body, sizes0)))

    // Fails every in-flight request and ends the event stream when the channel closes. The
    // in-flight failures come first, so a nested pump blocked on a reply observes its promise
    // settled before (or without) meeting the sentinel.
    private[vivisection] def disconnect(): Unit =
      closed0() = true
      val unsettled = pending: promises =>
        val all = promises.values
        promises.clear()
        all

      unsettled.each(_.offer(Connection.Reply.Failed(-1)))
      composites.put(Connection.Terminate)

    // The seam beneath every command: allocate an id, frame the request, and await the raw reply.
    // Most commands go through `request`, which raises the VM's error code; the few that read a
    // particular error code as data (absent debug information) call this directly.
    private def submit(set: Int, command: Int)(write: Writer => Unit): Connection.Reply =
      val id = counter.ere(_ + 1)
      val writer = Writer(sizes0)
      write(writer)
      val promise = Promise[Connection.Reply]()
      pending(_(id) = promise)
      outgoing.put(Packet.command(id, set, command, writer.data))

      // On the dispatcher itself — a handler issuing a command — the reply is awaited by pumping
      // the composite queue re-entrantly. An invoked method can trigger an event (typically a
      // class prepare during linking) which suspends the very thread running the invoke; only
      // the dispatcher can settle that suspension, so blocking here without pumping would
      // deadlock the invoke against its own event. Any composite processed here runs its
      // handlers nested within the current one, exactly as the top-level pump would.
      val nested = dispatcher0().lay(false)(Universal.eq(_, Thread.currentThread.nn))

      if nested then
        while !promise.ready && !closed0() do
          composites.poll(10, juc.TimeUnit.MILLISECONDS) match
            case composite: Event.Composite => process(composite)
            case Connection.Terminate       => composites.put(Connection.Terminate)
            case null                       => ()

        promise().or(Connection.Reply.Failed(-1))

      // Elsewhere, the monitor is passed to `await` explicitly, not as a `given` (which would
      // hide `this`). A cancelled await becomes a lost connection.
      else
        safely(promise.await()(using monitor)).or(Connection.Reply.Failed(-1))

    // Frames and issues a command, handing back a reader over the reply's payload. On failure, an
    // error is raised recoverably and an empty reader returned, so no `Nothing`-typed expression
    // reaches the reply position.
    def request(set: Int, command: Int)(write: Writer => Unit)
      ( using Tactic[Debugger.Error] )
    :   Reader^ =

      given Diagnostics = note

      submit(set, command)(write) match
        case Connection.Reply.Ok(data) =>
          Reader(data, sizes0)

        case Connection.Reply.Failed(code) =>
          raise(Debugger.Error(Debugger.Error.Reason(code), t"command ($set, $command)"))
          Reader(Array.empty[Byte], sizes0)

    // VirtualMachine (command set 1): negotiate the identifier sizes the rest of the session needs.
    private[vivisection] def negotiate()(using Tactic[Debugger.Error]): Unit =
      val reader: Reader^ = request(1, 7)(_ => ())
      sizes0 = IdSizes(reader.int(), reader.int(), reader.int(), reader.int(), reader.int())

    // Reads `count` items in sequence. A helper rather than `map` over a range, because the reads
    // are ordered side effects and must run strictly left to right.
    private def list[element](count: Int)(read: () => element): List[element] =
      def recur(remaining: Int): List[element] =
        if remaining <= 0 then Nil else
          val head = read()
          head :: recur(remaining - 1)

      recur(count)

    // Issues a command whose reply carries no data of interest, discarding the reader.
    private def command(set: Int, cmd: Int)(write: Writer => Unit)
      ( using Tactic[Debugger.Error] )
    :   Unit =

      request(set, cmd)(write)
      ()

    // VirtualMachine (command set 1).
    def version()(using Tactic[Debugger.Error]): Version =
      val reader: Reader^ = request(1, 1)(_ => ())
      Version(reader.string(), reader.int(), reader.int(), reader.string(), reader.string())

    def allClasses()(using Tactic[Debugger.Error]): List[ClassInfo] =
      val reader: Reader^ = request(1, 3)(_ => ())

      list(reader.int()): () =>
        ClassInfo(TypeTag(reader.byte()), reader.referenceTypeId(), reader.string(), reader.int())

    // Finds the loaded classes with exactly the given JNI signature (one per defining loader),
    // without enumerating every class in the VM — so, unlike `allClasses`, it is safe to call
    // while a thread is suspended holding a class-loading lock.
    def classesBySignature(signature: Text)(using Tactic[Debugger.Error]): List[ClassInfo] =
      val reader: Reader^ = request(1, 2)(_.string(signature))

      list(reader.int()): () =>
        ClassInfo(TypeTag(reader.byte()), reader.referenceTypeId(), signature, reader.int())

    def allThreads()(using Tactic[Debugger.Error]): List[ThreadId] =
      val reader: Reader^ = request(1, 4)(_ => ())
      list(reader.int()): () => reader.threadId()

    def suspendAll()(using Tactic[Debugger.Error]): Unit = command(1, 8)(_ => ())
    def resumeAll()(using Tactic[Debugger.Error]): Unit = command(1, 9)(_ => ())
    def dispose()(using Tactic[Debugger.Error]): Unit = command(1, 6)(_ => ())

    // Interns a string in the debuggee and returns its identifier, for passing to invoked methods.
    def createString(text: Text)(using Tactic[Debugger.Error]): StringId =
      request(1, 11)(_.string(text)).stringId()

    // The reply is a fixed sequence of 32 booleans (the last eleven reserved); the flags this
    // library consults are picked out by their published one-based positions, and a short reply
    // from an old VM leaves the missing flags false.
    def capabilitiesNew()(using Tactic[Debugger.Error]): Capabilities =
      val reader: Reader^ = request(1, 17)(_ => ())
      var canWatchFieldModification = false
      var canWatchFieldAccess = false
      var canGetBytecodes = false
      var canGetSyntheticAttribute = false
      var canPopFrames = false
      var canGetSourceDebugExtension = false
      var canUseSourceNameFilters = false
      var canGetConstantPool = false
      var index = 1

      while reader.remaining > 0 do
        val flag = reader.boolean()
        if index == 1 then canWatchFieldModification = flag
        if index == 2 then canWatchFieldAccess = flag
        if index == 3 then canGetBytecodes = flag
        if index == 4 then canGetSyntheticAttribute = flag
        if index == 11 then canPopFrames = flag
        if index == 13 then canGetSourceDebugExtension = flag
        if index == 19 then canUseSourceNameFilters = flag
        if index == 20 then canGetConstantPool = flag
        index += 1

      Capabilities
        ( canWatchFieldModification,
          canWatchFieldAccess,
          canGetBytecodes,
          canGetSyntheticAttribute,
          canPopFrames,
          canGetSourceDebugExtension,
          canUseSourceNameFilters,
          canGetConstantPool )

    // ReferenceType (command set 2).
    def signature(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): Text =
      request(2, 1)(_.referenceTypeId(cls)).string()

    def sourceFile(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): Text =
      request(2, 7)(_.referenceTypeId(cls)).string()

    // The class loader that defined a type, or the null reference for a bootstrap-loaded class.
    def classLoader(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): ClassLoaderId =
      Ref(request(2, 2)(_.referenceTypeId(cls)).objectId().long)

    // The class's parsed SMAP, memoized for the session — including its absence, so a class
    // with no debug extension (or a VM without the capability) costs one round trip, ever.
    def smap(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): Optional[digression.Smap] =
      if smaps(_.defines(cls.long)) then smaps(_.fetch(cls.long, Unset)) else
        val parsed = safely(sourceDebugExtension(cls)).let(digression.Smap.parse(_))
        smaps(_(cls.long) = parsed)
        parsed

    def sourceDebugExtension(cls: ReferenceTypeId)
      ( using Tactic[Debugger.Error] )
    :   Text =

      request(2, 12)(_.referenceTypeId(cls)).string()

    def methods(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): List[MethodInfo] =
      val reader: Reader^ = request(2, 5)(_.referenceTypeId(cls))

      list(reader.int()): () =>
        MethodInfo(reader.methodId(), reader.string(), reader.string(), reader.int())

    def fields(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): List[FieldInfo] =
      val reader: Reader^ = request(2, 4)(_.referenceTypeId(cls))

      list(reader.int()): () =>
        FieldInfo(reader.fieldId(), reader.string(), reader.string(), reader.int())

    // The class's constant pool in classfile form, parsed for the names its method references
    // carry, and memoized: the step filter consults it for every class it first lands in. Needs
    // `canGetConstantPool`; without it the pool is empty and no forwarder is recognised.
    def constantPool(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): Plumbing.Pool =
      pools(_.at(cls.long)).or:
        val pool = safely(constantPool0(cls)).or(Plumbing.Pool.empty)
        pools(_(cls.long) = pool)
        pool

    private def constantPool0(cls: ReferenceTypeId)(using Tactic[Debugger.Error])
    :   Plumbing.Pool =

      val reader: Reader^ = request(2, 18)(_.referenceTypeId(cls))
      val count = reader.int()
      reader.int() // the byte length; the entries are self-delimiting
      Plumbing.Pool.parse(count, reader)

    // A method's bytecode, as a reader positioned at its first opcode. Needs `canGetBytecodes`.
    def bytecodes(cls: ReferenceTypeId, method: MethodId)(using Tactic[Debugger.Error]): Reader^ =
      val reader: Reader^ = request(6, 3)(_.referenceTypeId(cls).methodId(method))
      reader.int() // the byte length, which is what remains of the reply
      reader

    // ClassType (command set 3): the immediate superclass, or the empty reference for
    // `java.lang.Object`; walking it reaches inherited fields, which `referenceType.fields` omits.
    def superclass(cls: ReferenceTypeId)(using Tactic[Debugger.Error]): ReferenceTypeId =
      request(3, 1)(_.referenceTypeId(cls)).referenceTypeId()

    // Both calls below invoke on a suspended thread, single-threaded and timeout-bounded, exactly
    // as `objectReference.invokeMethod`.
    def invokeStatic
      ( cls: ReferenceTypeId, thread: ThreadId, method: MethodId, args: List[Value] )
      ( using Tactic[Debugger.Error] )
    :   Invocation =

      val reader: Reader^ = request(3, 3): writer =>
        writer.referenceTypeId(cls).threadId(thread).methodId(method).int(args.size)
        args.each(writer.value)
        writer.int(1)

      Invocation(reader.value(), reader.value())

    def newInstance
      ( cls: ReferenceTypeId, thread: ThreadId, constructor: MethodId, args: List[Value] )
      ( using Tactic[Debugger.Error] )
    :   Invocation =

      val reader: Reader^ = request(3, 4): writer =>
        writer.referenceTypeId(cls).threadId(thread).methodId(constructor).int(args.size)
        args.each(writer.value)
        writer.int(1)

      Invocation(reader.value(), reader.value())

    // ArrayType (command set 4): allocates a fresh array of the given length in the debuggee.
    def newArray(arrayType: ReferenceTypeId, length: Int)
      ( using Tactic[Debugger.Error] )
    :   ObjectId =

      request(4, 1)(_.referenceTypeId(arrayType).int(length)).value() match
        case Value.Reference(_, id) => id
        case _                      => Ref.empty

    // Method (command set 6).
    def lineTable(cls: ReferenceTypeId, method: MethodId)
      ( using Tactic[Debugger.Error] )
    :   LineTable =

      val reader: Reader^ = request(6, 1)(_.referenceTypeId(cls).methodId(method))
      val start = reader.long()
      val end = reader.long()
      val lines = list(reader.int()): () => LineEntry(reader.long(), reader.int())

      LineTable(start, end, lines)

    // The local-variable table is optional debug information: a class compiled without it makes
    // the VM report ABSENT_INFORMATION (101), which decodes here as `Unset` rather than an error,
    // since callers degrade to showing captured and field state only.
    def variableTable(cls: ReferenceTypeId, method: MethodId)
      ( using Tactic[Debugger.Error] )
    :   Optional[VariableTable] =

      given Diagnostics = note

      submit(6, 2)(_.referenceTypeId(cls).methodId(method)) match
        case Connection.Reply.Ok(data) =>
          val reader: Reader^ = Reader(data, sizes0)
          val argCount = reader.int()

          val slots = list(reader.int()): () =>
            SlotInfo(reader.long(), reader.string(), reader.string(), reader.int(), reader.int())

          VariableTable(argCount, slots)

        case Connection.Reply.Failed(101) =>
          Unset

        case Connection.Reply.Failed(code) =>
          raise(Debugger.Error(Debugger.Error.Reason(code), t"command (6, 2)"))
          Unset

    // ObjectReference (command set 9).
    def referenceType(obj: ObjectId)(using Tactic[Debugger.Error]): (TypeTag, ReferenceTypeId) =
      val reader: Reader^ = request(9, 1)(_.objectId(obj))
      (TypeTag(reader.byte()), reader.referenceTypeId())

    def fieldValues(obj: ObjectId, fields: List[FieldId])
      ( using Tactic[Debugger.Error] )
    :   List[Value] =

      val reader: Reader^ = request(9, 2): writer =>
        writer.objectId(obj).int(fields.size)
        fields.each(writer.fieldId)

      list(reader.int()): () => reader.value()

    // The values are written untagged: each field's declared signature already fixes its type.
    def setFieldValues(obj: ObjectId, assignments: List[(FieldId, Value)])
      ( using Tactic[Debugger.Error] )
    :   Unit =

      command(9, 3): writer =>
        writer.objectId(obj).int(assignments.size)
        assignments.each: (field, value) => writer.fieldId(field).untaggedValue(value)

    // Invokes an instance method on a suspended thread and reads back its return value and any
    // exception. `INVOKE_SINGLE_THREADED` (0x01) keeps every other thread suspended for the
    // duration, so the call cannot progress another debugged thread; the caller bounds it with a
    // timeout, since a method needing another thread would otherwise deadlock.
    def invokeMethod
      ( obj:    ObjectId,
        thread: ThreadId,
        cls:    ReferenceTypeId,
        method: MethodId,
        args:   List[Value] )
      ( using Tactic[Debugger.Error] )
    :   Invocation =

      val reader: Reader^ = request(9, 6): writer =>
        writer.objectId(obj).threadId(thread).referenceTypeId(cls).methodId(method)
        writer.int(args.size)
        args.each(writer.value)
        writer.int(1)

      Invocation(reader.value(), reader.value())

    // The reference type a `java.lang.Class` instance stands for — how a class object handed back
    // by `ClassLoader.defineClass` is turned into the reference type its methods are read from.
    def reflectedType(classObject: ObjectId)(using Tactic[Debugger.Error]): ReferenceTypeId =
      val reader: Reader^ = request(17, 1)(_.objectId(classObject))
      reader.byte()
      reader.referenceTypeId()

    // StringReference (command set 10).
    def stringValue(string: StringId)(using Tactic[Debugger.Error]): Text =
      request(10, 1)(_.stringId(string)).string()

    // ThreadReference (command set 11).
    def threadName(thread: ThreadId)(using Tactic[Debugger.Error]): Text =
      request(11, 1)(_.threadId(thread)).string()

    def suspendThread(thread: ThreadId)(using Tactic[Debugger.Error]): Unit =
      command(11, 2)(_.threadId(thread))

    def resumeThread(thread: ThreadId)(using Tactic[Debugger.Error]): Unit =
      command(11, 3)(_.threadId(thread))

    def threadStatus(thread: ThreadId)(using Tactic[Debugger.Error]): ThreadStatus =
      val reader: Reader^ = request(11, 4)(_.threadId(thread))
      ThreadStatus(reader.int(), reader.int())

    def frameCount(thread: ThreadId)(using Tactic[Debugger.Error]): Int =
      request(11, 7)(_.threadId(thread)).int()

    def frames(thread: ThreadId, start: Int, length: Int)
      ( using Tactic[Debugger.Error] )
    :   List[(FrameId, Location)] =

      val reader: Reader^ = request(11, 6): writer => writer.threadId(thread).int(start).int(length)
      list(reader.int()): () => (reader.frameId(), reader.location())

    // ArrayReference (command set 13).
    def arrayLength(array: ObjectId)(using Tactic[Debugger.Error]): Int =
      request(13, 1)(_.objectId(array)).int()

    def arrayValues(array: ObjectId, first: Int, length: Int)
      ( using Tactic[Debugger.Error] )
    :   List[Value] =

      request(13, 2)(_.objectId(array).int(first).int(length)).arrayRegion()

    // A primitive region is written untagged, like the reply's arrayregion: the array's component
    // type already fixes each element's encoding.
    def setArrayValues(array: ObjectId, first: Int, values: List[Value])
      ( using Tactic[Debugger.Error] )
    :   Unit =

      command(13, 3): writer =>
        writer.objectId(array).int(first).int(values.size)
        values.each(writer.untaggedValue)

    // EventRequest (command set 15). `set` returns the request id used to `clear` it later.
    def eventRequestSet(kind: EventKind, policy: SuspendPolicy, modifiers: List[Modifier])
      ( using Tactic[Debugger.Error] )
    :   Int =

      request(15, 1): writer =>
        writer.byte(kind.id.toByte).byte(policy.id).int(modifiers.size)
        modifiers.each(writer.modifier)

      . int()

    def eventRequestClear(kind: EventKind, request0: Int)
      ( using Tactic[Debugger.Error] )
    :   Unit =

      command(15, 2)(_.byte(kind.id.toByte).int(request0))

    // StackFrame (command set 16). Slots are requested with the tag byte of their declared type,
    // which the caller derives from the variable table's signatures.
    def slotValues(thread: ThreadId, frame: FrameId, slots: List[(Int, Tag)])
      ( using Tactic[Debugger.Error] )
    :   List[Value] =

      val reader: Reader^ = request(16, 1): writer =>
        writer.threadId(thread).frameId(frame).int(slots.size)
        slots.each: (slot, tag) => writer.int(slot).byte(tag.id.toByte)

      list(reader.int()): () => reader.value()

    def setSlotValues(thread: ThreadId, frame: FrameId, assignments: List[(Int, Value)])
      ( using Tactic[Debugger.Error] )
    :   Unit =

      command(16, 2): writer =>
        writer.threadId(thread).frameId(frame).int(assignments.size)
        assignments.each: (slot, value) => writer.int(slot).value(value)

    // The frame's `this`, as a tagged reference; a static or native frame answers the null object
    // (identifier zero).
    def thisObject(thread: ThreadId, frame: FrameId)(using Tactic[Debugger.Error]): Value =
      request(16, 3)(_.threadId(thread).frameId(frame)).value()

    // Discards all frames up to and including the given frame, leaving the thread suspended at
    // the instruction which called the popped frame — so resuming re-executes the call. Requires
    // the `canPopFrames` capability and a thread suspended by an event.
    def popFrames(thread: ThreadId, frame: FrameId)(using Tactic[Debugger.Error]): Unit =
      command(16, 4)(_.threadId(thread).frameId(frame))
