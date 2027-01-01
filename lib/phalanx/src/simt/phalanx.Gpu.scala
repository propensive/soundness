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
package phalanx

import java.lang.foreign as jlf
import java.nio as jn
import java.util.concurrent.atomic as juca

import scala.caps
import scala.reflect.ClassTag

import anticipation.*
import contingency.*
import fulminate.*
import gossamer.*
import prepositional.*
import rudiments.*
import vacuous.*
import xenophile.*
import zephyrine.{Holding, Offheap, Segment, u8}

// A device which runs loops: a GPU, reached through OpenCL. It is lent for a scope by
// `Gpu.session`, and everything made on it, its buffers above all, captures it, so that
// capture checking keeps them from outliving the scope, at whose end the device's memory is
// given back.
//
// A loop does not run where it is written. A `simt` loop is put in the device's queue, and
// the next is put behind it without waiting, so a chain of loops over buffers which stay on
// the device costs one wait, which is made when something is read back from it: by
// `Buffer#array`, or by the end of the session.
object Gpu:
  object Error:
    enum Reason(val number: Int) extends Clarification:
      case Unavailable                         extends Reason(1)
      case Refused(operation: Text, code: Int) extends Reason(2)
      case Unbuilt(log: Text)                  extends Reason(3)
      case Apart                               extends Reason(4)
      case Overlapping                         extends Reason(5)

    given communicable: Reason is Communicable =
      case Reason.Unavailable =>
        m"no device could be found through OpenCL"

      case Reason.Refused(operation, code) =>
        m"$operation gave the OpenCL status $code"

      case Reason.Unbuilt(log) =>
        m"the device's compiler did not build its kernel: $log"

      case Reason.Apart =>
        m"its buffers are not all of one device"

      case Reason.Overlapping =>
        m"a buffer whose neighbors it reads is one it stores into too, by another name"

  // A loop could not be run on a device. What a device can do is known only when the loop
  // gets there: one without numbers of sixty-four bits does not build a kernel of doubles.
  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(151, 14, reason.number)
    ( m"the loop could not be run on a device because $reason" )

  // The size, in bytes, which the memory of a buffer is a multiple of and is aligned to: a
  // page of the largest size which a machine these run on has. Memory which is so can be the
  // device's own where the two share it, with nothing copied either way.
  private inline val Page = 16384L

  // An element which a buffer can hold: one of the six primitives, with the layout its
  // values have in memory.
  object Storable:
    given bytes: Byte is Storable:
      def layout: jlf.ValueLayout = jlf.ValueLayout.JAVA_BYTE.nn

    given shorts: Short is Storable:
      def layout: jlf.ValueLayout = jlf.ValueLayout.JAVA_SHORT.nn

    given ints: Int is Storable:
      def layout: jlf.ValueLayout = jlf.ValueLayout.JAVA_INT.nn

    given longs: Long is Storable:
      def layout: jlf.ValueLayout = jlf.ValueLayout.JAVA_LONG.nn

    given floats: Float is Storable:
      def layout: jlf.ValueLayout = jlf.ValueLayout.JAVA_FLOAT.nn

    given doubles: Double is Storable:
      def layout: jlf.ValueLayout = jlf.ValueLayout.JAVA_DOUBLE.nn

  trait Storable extends Typeclass:
    def layout: jlf.ValueLayout

  object Buffer:
    // A buffer is the collection of a `simt` loop, which reads it and stores into it where
    // it lies.
    given vectorizable: [element] => Buffer[element] is Vectorizable.Resident:
      type Operand = element

    // A buffer of `length` elements, each nought.
    def apply[element](length: Int)
      ( using gpu: Gpu^, storable: element is Storable, tag: ClassTag[element] )
    :   Buffer[element]^{gpu} =

      gpu.allocate[element](length, storable.layout, tag): memory => ()

    // A buffer which begins as a copy of an array.
    def apply[element <: AnyVal](array: Array[element]^{caps.any.rd})
      ( using gpu: Gpu^, storable: element is Storable, tag: ClassTag[element] )
    :   Buffer[element]^{gpu} =

      val layout: jlf.ValueLayout = storable.layout

      Vectorizable.primitives[element].lend[Buffer[element]^{gpu}](array):
        (source, offset, length) =>
          gpu.allocate[element](length, layout, tag): memory =>
            jlf.MemorySegment.copy(source, offset, memory, layout, 0L, length)

  // Elements in the memory of a device. A loop reads them and stores into them there, and
  // they come back only when they are asked for, as an array.
  //
  // The memory is the program's own, off the heap and aligned to a page, which the device
  // is given to use; where the device shares the machine's memory, as the GPU of one chip
  // with the processor does, it is the same memory, and nothing is copied to reach the device
  // or to come back from it.
  final class Buffer[element] private[phalanx]
    ( val gpu:    Gpu^,
      val handle: Address,
      memory:     jlf.MemorySegment,
      val length: Int,
      layout:     jlf.ValueLayout,
      tag:        ClassTag[element] ):

    // The elements as they are once every loop which was queued before this has run: the
    // wait for those loops is made here.
    def array: Array[element]^{} =
      val mapped: Address = gpu.map(handle, OpenCl.Reading, length.toLong*layout.byteSize)
      val made: Array[element]^ = Array.allocate[element](length)(using tag)
      jlf.MemorySegment.copy(memory, layout, 0L, made.raw, 0, length)
      gpu.unmap(handle, mapped)
      Array.freeze(made)

    // Lends the buffer's memory to be read and changed where the program is, as a holding of
    // its bytes: those of its elements, each with its least significant byte first. The
    // wait for every loop which was queued before this is made here, and the device has the
    // memory back when `body` has done; a loop which is queued inside `body` must not be
    // over this buffer. A `simd` loop runs over the holding as over any other, so
    // one stage of a calculation can be done here and the next on the device, with nothing
    // copied between them where the two share their memory.
    def entrust[result](body: Holding^ => result): result =
      val size: Long = length.toLong*layout.byteSize
      val mapped: Address = gpu.map(handle, OpenCl.Reading | OpenCl.Writing, size)
      try body(new Held(memory.asSlice(0L, size).nn)) finally gpu.unmap(handle, mapped)

  // The memory of a buffer, while it is lent. It is as long as the buffer is, and no longer:
  // to `expand` it beyond that is an error of the program's, as an offset outside it is.
  private final class Held(segment: jlf.MemorySegment) extends Holding:
    private def short: jlf.ValueLayout.OfShort =
      jlf.ValueLayout.JAVA_SHORT_UNALIGNED.nn.withOrder(jn.ByteOrder.LITTLE_ENDIAN).nn

    private def int: jlf.ValueLayout.OfInt =
      jlf.ValueLayout.JAVA_INT_UNALIGNED.nn.withOrder(jn.ByteOrder.LITTLE_ENDIAN).nn

    private def long: jlf.ValueLayout.OfLong =
      jlf.ValueLayout.JAVA_LONG_UNALIGNED.nn.withOrder(jn.ByteOrder.LITTLE_ENDIAN).nn

    private def byte: jlf.ValueLayout.OfByte = jlf.ValueLayout.JAVA_BYTE.nn

    private def within(offset: Long, width: Long): Unit =
      if offset < 0L || width < 0L || offset > size - width
      then throw IndexOutOfBoundsException(s"$width bytes at $offset of $size")

    def size: Long = segment.byteSize
    override def memory: Optional[Segment] = segment

    def u8(offset: Long): Int = segment.get(byte, offset) & 0xff
    def u16(offset: Long): Int = segment.get(short, offset) & 0xffff
    def i32(offset: Long): Int = segment.get(int, offset)
    def u32(offset: Long): Long = segment.get(int, offset) & 0xffffffffL
    def u64(offset: Long): Long = segment.get(long, offset)

    def slice(offset: Long, length: Long): Offheap^{this} =
      within(offset, length)
      Holding.window(this, offset, length)

    def read(offset: Long, length: Int): Data =
      val array: Array[Byte]^ = Array.allocate[Byte](length)
      jlf.MemorySegment.copy(segment, byte, offset, array.raw, 0, length)
      Array.freeze(array)

    def same(offset: Long, data: Data): Boolean =
      offset >= 0L && offset <= size - data.length && compare(offset, data.length.toLong, data) == 0

    def compare(offset: Long, length: Long, data: Data): Int =
      within(offset, length)
      val common: Int = Math.min(length, data.length.toLong).toInt

      @tailrec
      def recur(index: Int): Int =
        if index == common then java.lang.Long.compare(length, data.length.toLong) else
          val left: Int = u8(offset + index)
          val right: Int = data.u8(index)
          if left == right then recur(index + 1) else left - right

      recur(0)

    def set8(offset: Long, value: Int): Unit = segment.set(byte, offset, value.toByte)
    def set16(offset: Long, value: Int): Unit = segment.set(short, offset, value.toShort)
    def set32(offset: Long, value: Long): Unit = segment.set(int, offset, value.toInt)
    def set64(offset: Long, value: Long): Unit = segment.set(long, offset, value)

    def write(offset: Long, data: Data): Unit =
      Vectorizable.primitives[Byte].lend[Unit](data): (source, start, length) =>
        jlf.MemorySegment.copy(source, start, segment, byte, offset, length)

    def zero(offset: Long, length: Long): Unit = segment.asSlice(offset, length).nn.fill(0.toByte)

    def move(from: Long, to: Long, length: Long): Unit =
      jlf.MemorySegment.copy(segment, from, segment, to, length)

    def expand(size: Long): Unit =
      if size > this.size
      then throw IndexOutOfBoundsException(s"$size bytes of a buffer of ${this.size}")

    def flush(): Unit = ()

  object Call:
    def apply(source: Text): Call =
      new Call
        ( source, 0L, false, List(), List(), List(), 0, Int.MaxValue, List(), 0, List(), 0,
          List() )

  // How the parts of a reduction, each made of one stretch of a loop's positions, are made one:
  // the numbers which `Call#reduction` takes. The parts are in the order of their stretches,
  // which is the order a sum of floats or doubles is added in.
  object Fold:
    inline val Sum = 0
    inline val FloatSum = 1
    inline val DoubleSum = 2
    inline val And = 3
    inline val Or = 4
    inline val Xor = 5
    inline val Least = 6
    inline val Greatest = 7
    inline val Lowest = 8
    inline val Highest = 9
    inline val FloatLeast = 10
    inline val FloatGreatest = 11
    inline val DoubleLeast = 12
    inline val DoubleGreatest = 13
    inline val Tally = 14
    inline val First = 15
    inline val Last = 16

  // What a loop's reductions came to. Each has a value, as the bits of a `Long`, and a count:
  // of the elements a least or a greatest was taken of, of the elements which satisfied a
  // condition, or the position which a search found, which is -1 if it found none.
  final class Reduced private[phalanx] (slots: juca.AtomicLongArray):
    def value(index: Int): Long = slots.get(index*2)
    def count(index: Int): Long = slots.get(index*2 + 1)

  // One run of a loop, as the code which a `simt` loop is compiled into describes it before
  // it is run: the kernel's source, the buffers in the order of its lanes, and the operands
  // which are evaluated before the loop. It holds handles and numbers, and no buffer.
  final class Call private
    ( val source:   Text,
      context:      Long,
      apart:        Boolean,
      val handles:  List[Address],
      neighbored:   List[Long],
      stored:       List[Long],
      val buffers:  Int,
      val length:   Int,
      val operands: List[(Long, Int)],
      val scalars:  Int,
      val folds:    List[Int],
      val reduced:  Int,
      val tables:   List[jlf.MemorySegment] ):

    // The next buffer, which the loop takes `stride` elements of at each position. Its
    // `role` says whether the loop reads the neighbors of its elements, which is 1, or
    // stores into it, which is 2.
    def buffer(buffer: Buffer[?]^, stride: Int, role: Int): Call =
      val device: Long = buffer.gpu.identity
      val handle: Long = buffer.handle.address

      new Call
        ( source,
          if context == 0L then device else context,
          apart || context != 0L && context != device,
          buffer.handle :: handles,
          if role == 1 then handle :: neighbored else neighbored,
          if role == 2 then handle :: stored else stored,
          buffers + 1,
          Math.min(length, buffer.length/stride),
          operands,
          scalars,
          folds,
          reduced,
          tables )

    // The next operand: the low `width` bytes of `bits`.
    def scalar(bits: Long, width: Int): Call =
      new Call
        ( source, context, apart, handles, neighbored, stored, buffers, length,
          (bits, width) :: operands, scalars + 1, folds, reduced, tables )

    // The next table: the first `2^bits` entries of an array of bytes, or as many as it has,
    // with noughts after them. They are copied as they are now, off the heap, where the
    // device can be given them.
    def table[element <: AnyVal](table: Array[element]^{}, bits: Int): Call =
      val size: Int = 1 << bits
      val held: jlf.MemorySegment = jlf.Arena.ofAuto().nn.allocate(size.toLong).nn

      Vectorizable.primitives[element].lend[Unit](table): (source, offset, length) =>
        jlf.MemorySegment.copy
          ( source, offset, held, jlf.ValueLayout.JAVA_BYTE, 0L, Math.min(size, length) )

      new Call
        ( source, context, apart, handles, neighbored, stored, buffers, length, operands,
          scalars, folds, reduced, held :: tables )

    // The next reduction, and how its parts are made one: a member of `Fold`.
    def reduction(fold: Int): Call =
      new Call
        ( source, context, apart, handles, neighbored, stored, buffers, length, operands,
          scalars, fold :: folds, reduced + 1, tables )

    def separate: Boolean = !apart

    def disjoint: Boolean =
      @tailrec
      def among(handle: Long, rest: List[Long]): Boolean = rest match
        case head :: tail => head == handle || among(handle, tail)
        case _            => false

      @tailrec
      def recur(rest: List[Long]): Boolean = rest match
        case head :: tail => !among(head, stored) && recur(tail)
        case _            => true

      recur(neighbored)

    // Puts the loop in the queue of the device which the first of its buffers is on.
    def run(first: Buffer[?]^): Unit = first.gpu.run(this)

    // Runs a loop which reduces, on that device, and waits for what it comes to.
    def reduce(first: Buffer[?]^): Reduced = first.gpu.reduce(this)

  // Lends a device for as long as `body` runs: the first GPU which OpenCL has, or, where it
  // has none, the first device of any kind. Every loop which was queued has run by the time
  // this returns.
  def session[result](body: Gpu^ ?=> result)(using tactic: Tactic[Error]): result =
    val gpu: Gpu^ = open()
    try body(using gpu) finally gpu.close()

  // A device which is not lent, and is the caller's to close: what a benchmark measures its
  // loops on, call after call.
  private[phalanx] def open()(using tactic: Tactic[Error]): Gpu^ =
    if !OpenCl.found then tactic.abort(Error(Error.Reason.Unavailable))
    val arena: jlf.Arena = jlf.Arena.ofShared().nn
    val cells: jlf.MemorySegment = arena.allocate(64L, 8L).nn
    val status: Address = Address(cells.address)
    val device: Address = Address(cells.address + 8L)

    def found(kind: Long): Boolean =
      val platform: Address = Address(cells.get(jlf.ValueLayout.JAVA_LONG, 16L))
      val listed: Int = OpenCl.devices(platform, kind, 1, device, status)
      listed == 0 && cells.get(jlf.ValueLayout.JAVA_INT, 0L) > 0

    def refused(operation: Text, code: Int): Nothing =
      arena.close()
      tactic.abort(Error(Error.Reason.Refused(operation, code)))

    val listed: Int = OpenCl.platforms(1, Address(cells.address + 16L), status)
    val platforms: Int = cells.get(jlf.ValueLayout.JAVA_INT, 0L)

    if listed != 0 || platforms == 0 || !(found(OpenCl.Gpus) || found(OpenCl.Every)) then
      arena.close()
      tactic.abort(Error(Error.Reason.Unavailable))

    val context: Address = OpenCl.context(device, status)
    val made: Int = cells.get(jlf.ValueLayout.JAVA_INT, 0L)
    if made != 0 then refused(t"clCreateContext", made)

    val queue: Address =
      OpenCl.queue(context, Address(cells.get(jlf.ValueLayout.JAVA_LONG, 8L)), status)

    val queued: Int = cells.get(jlf.ValueLayout.JAVA_INT, 0L)
    if queued != 0 then refused(t"clCreateCommandQueue", queued)

    new Gpu(context, queue, arena, cells, tactic)

final class Gpu private[phalanx]
  ( context: Address,
    queue:   Address,
    arena:   jlf.Arena,
    cells:   jlf.MemorySegment,
    tactic:  Tactic[Gpu.Error] ):

  // The kernel which each loop's source was built into, so that a loop is built once for
  // this device, when it first runs here.
  private val kernels: Registry.Shared[Text, Address] = Registry.Shared()

  // What is to be released when the session ends.
  private val buffers: juca.AtomicReference[List[Address]] = juca.AtomicReference(List())
  private val programs: juca.AtomicReference[List[Address]] = juca.AtomicReference(List())

  // The tables of the loop which is being put in the queue, which are the device's to keep
  // until that loop has run, and are let go of here as soon as it is queued.
  private val lookups: juca.AtomicReference[List[Address]] = juca.AtomicReference(List())

  // The cells are memory which calls fill and read: a status, at 0; the device, at 8; a
  // value, at 16; and a size, at 24. One call uses them at a time, which `synchronized` sees
  // to.
  private def cell(offset: Long): Address = Address(cells.address + offset)
  private def status: Int = cells.get(jlf.ValueLayout.JAVA_INT, 0L)
  private def device: Address = Address(cells.get(jlf.ValueLayout.JAVA_LONG, 8L))

  private def check(operation: Text, code: Int): Unit =
    if code != 0 then tactic.abort(Gpu.Error(Gpu.Error.Reason.Refused(operation, code)))

  // What tells this device from another.
  def identity: Long = context.address

  private[phalanx] def allocate[element]
    ( length: Int, layout: jlf.ValueLayout, tag: ClassTag[element] )
    ( fill: jlf.MemorySegment => Unit )
  :   Gpu.Buffer[element]^{this} =

    Universal.synchronized(this):
      val bytes: Long = Math.max(1L, length.toLong*layout.byteSize)
      val size: Long = (bytes + Gpu.Page - 1L)/Gpu.Page*Gpu.Page
      val memory: jlf.MemorySegment = arena.allocate(size, Gpu.Page).nn
      fill(memory)
      val handle: Address = OpenCl.buffer(context, size, Address(memory.address), cell(0L))
      check(t"clCreateBuffer", status)
      val prior: List[Address] = buffers.get.nn
      buffers.set(handle :: prior)
      new Gpu.Buffer[element](this, handle, memory, length, layout, tag)

  // Waits for every loop which was queued to run, and for the buffer's memory to be what
  // they left.
  private[phalanx] def map(handle: Address, access: Long, size: Long): Address =
    Universal.synchronized(this):
      val mapped: Address = OpenCl.map(queue, handle, access, Math.max(1L, size), cell(0L))
      check(t"clEnqueueMapBuffer", status)
      mapped

  private[phalanx] def unmap(handle: Address, mapped: Address): Unit = Universal.synchronized(this):
    check(t"clEnqueueUnmapMemObject", OpenCl.unmap(queue, handle, mapped))

  private def compile(source: Text): Address =
    val scratch: jlf.Arena = jlf.Arena.ofConfined().nn

    try
      val text: jlf.MemorySegment = scratch.allocateFrom(source.s).nn
      val strings: jlf.MemorySegment = scratch.allocate(8L, 8L).nn
      strings.set(jlf.ValueLayout.JAVA_LONG, 0L, text.address)
      val program: Address = OpenCl.program(context, Address(strings.address), cell(0L))
      check(t"clCreateProgramWithSource", status)
      val prior: List[Address] = programs.get.nn
      programs.set(program :: prior)

      if OpenCl.build(program, cell(8L)) != 0 then
        val log: jlf.MemorySegment = scratch.allocate(16384L).nn
        OpenCl.log(program, device, 16383L, Address(log.address))
        tactic.abort(Gpu.Error(Gpu.Error.Reason.Unbuilt(log.getString(0L).nn.tt)))

      val kernel: Address = OpenCl.kernel(program, t"loop", cell(0L))
      check(t"clCreateKernel", status)
      kernel

    finally scratch.close()

  private def kernel(source: Text): Address =
    kernels(_.at(source)).or:
      val made: Address = compile(source)
      kernels(_(source) = made)
      made

  // Gives a kernel the arguments every loop has: its buffers, then its operands, then the
  // number of positions it has, which is as many as its shortest buffer gives. What is given
  // back is the number of the argument after those.
  private def prepare(kernel: Address, call: Gpu.Call): Int =
    if !call.separate then tactic.abort(Gpu.Error(Gpu.Error.Reason.Apart))
    if !call.disjoint then tactic.abort(Gpu.Error(Gpu.Error.Reason.Overlapping))

    // Both lists have the last of their entries first.
    @tailrec
    def handles(rest: List[Address], index: Int): Unit = rest match
      case head :: tail =>
        cells.set(jlf.ValueLayout.JAVA_LONG, 16L, head.address)
        check(t"clSetKernelArg", OpenCl.argument(kernel, index, 8L, cell(16L)))
        handles(tail, index - 1)

      case _ =>
        ()

    @tailrec
    def operands(rest: List[(Long, Int)], index: Int): Unit = rest match
      case (bits, width) :: tail =>
        cells.set(jlf.ValueLayout.JAVA_LONG, 16L, bits)
        check(t"clSetKernelArg", OpenCl.argument(kernel, index, width.toLong, cell(16L)))
        operands(tail, index - 1)

      case _ =>
        ()

    // Each table is given to the device as a buffer of its own, made as a copy.
    @tailrec
    def tables(rest: List[jlf.MemorySegment], index: Int): Unit = rest match
      case head :: tail =>
        val handle: Address =
          OpenCl.constant(context, head.byteSize, Address(head.address), cell(0L))

        check(t"clCreateBuffer", status)
        val prior: List[Address] = lookups.get.nn
        lookups.set(handle :: prior)
        cells.set(jlf.ValueLayout.JAVA_LONG, 16L, handle.address)
        check(t"clSetKernelArg", OpenCl.argument(kernel, index, 8L, cell(16L)))
        tables(tail, index - 1)

      case _ =>
        ()

    @tailrec
    def count(rest: List[jlf.MemorySegment], total: Int): Int = rest match
      case _ :: tail => count(tail, total + 1)
      case _         => total

    val looked: Int = count(call.tables, 0)
    handles(call.handles, call.buffers - 1)
    tables(call.tables, call.buffers + looked - 1)
    java.lang.ref.Reference.reachabilityFence(call)
    operands(call.operands, call.buffers + looked + call.scalars - 1)
    word(kernel, call.buffers + looked + call.scalars, call.length)
    call.buffers + looked + call.scalars + 1

  // Lets go of the tables of the loop which was queued last.
  private def unburden(): Unit =
    @tailrec
    def recur(rest: List[Address]): Unit = rest match
      case head :: tail =>
        OpenCl.releaseBuffer(head)
        recur(tail)

      case _ =>
        ()

    val held: List[Address] = lookups.get.nn
    lookups.set(List())
    recur(held)

  private def word(kernel: Address, index: Int, value: Int): Unit =
    cells.set(jlf.ValueLayout.JAVA_INT, 16L, value)
    check(t"clSetKernelArg", OpenCl.argument(kernel, index, 4L, cell(16L)))

  private def enqueue(kernel: Address, size: Long): Unit =
    cells.set(jlf.ValueLayout.JAVA_LONG, 24L, size)
    val queued: Int = OpenCl.enqueue(queue, kernel, cell(24L))
    unburden()
    check(t"clEnqueueNDRangeKernel", queued)

  // Puts a loop in the queue.
  private[phalanx] def run(call: Gpu.Call): Unit = Universal.synchronized(this):
    if call.length > 0 then
      val kernel: Address = this.kernel(call.source)
      prepare(kernel, call)
      enqueue(kernel, call.length.toLong)

  // Runs a loop which reduces, and waits for it. The positions are divided into stretches,
  // each of which one thread of the device goes through in order, leaving what its reductions
  // came to: a value and a count for each. Those parts are then made one here, in the order
  // of their stretches. There are at most some thousands of them, whatever the length.
  private[phalanx] def reduce(call: Gpu.Call): Gpu.Reduced = Universal.synchronized(this):
    val stretch: Int = Math.max(64, (call.length + 8191)/8192)
    val parts: Int = if call.length <= 0 then 0 else (call.length + stretch - 1)/stretch
    val width: Long = call.reduced*16L
    val slots: juca.AtomicLongArray = juca.AtomicLongArray(call.reduced*2)

    // What each reduction is before any part of it: nothing, for most; every bit, for `&`;
    // and no position, for a search.
    @tailrec
    def begin(rest: List[Int], index: Int): Unit = rest match
      case fold :: tail =>
        if fold == Gpu.Fold.And then slots.set(index*2, -1L)
        if fold == Gpu.Fold.First || fold == Gpu.Fold.Last then slots.set(index*2 + 1, -1L)
        begin(tail, index - 1)

      case _ =>
        ()

    begin(call.folds, call.reduced - 1)

    if parts > 0 then
      val scratch: jlf.Arena = jlf.Arena.ofConfined().nn

      try
        val size: Long = (parts*width + Gpu.Page - 1L)/Gpu.Page*Gpu.Page
        val memory: jlf.MemorySegment = scratch.allocate(size, Gpu.Page).nn
        val handle: Address = OpenCl.buffer(context, size, Address(memory.address), cell(0L))
        check(t"clCreateBuffer", status)

        try
          val kernel: Address = this.kernel(call.source)
          val next: Int = prepare(kernel, call)
          word(kernel, next, stretch)
          cells.set(jlf.ValueLayout.JAVA_LONG, 16L, handle.address)
          check(t"clSetKernelArg", OpenCl.argument(kernel, next + 1, 8L, cell(16L)))
          enqueue(kernel, parts.toLong)
          val mapped: Address = OpenCl.map(queue, handle, OpenCl.Reading, size, cell(0L))
          check(t"clEnqueueMapBuffer", status)

          def value(part: Int, index: Int): Long =
            memory.get(jlf.ValueLayout.JAVA_LONG, part*width + index*16L)

          def count(part: Int, index: Int): Long =
            memory.get(jlf.ValueLayout.JAVA_LONG, part*width + index*16L + 8L)

          def float(bits: Long): Float = java.lang.Float.intBitsToFloat(bits.toInt)
          def double(bits: Long): Double = java.lang.Double.longBitsToDouble(bits)
          def floated(value: Float): Long = java.lang.Float.floatToRawIntBits(value).toLong
          def doubled(value: Double): Long = java.lang.Double.doubleToRawLongBits(value)

          // The least or the greatest of what was so far and a part, which is nothing if
          // the part was of no elements.
          def extreme(fold: Int, index: Int, part: Int): Unit =
            val taken: Long = count(part, index)

            if taken > 0L then
              val held: Long = slots.get(index*2)
              val next: Long = value(part, index)

              val chosen: Long =
                if slots.get(index*2 + 1) == 0L then next
                else if fold == Gpu.Fold.Least then Math.min(held, next)
                else if fold == Gpu.Fold.Greatest then Math.max(held, next)
                else if fold == Gpu.Fold.Lowest
                then (if java.lang.Long.compareUnsigned(held, next) <= 0 then held else next)
                else if fold == Gpu.Fold.Highest
                then (if java.lang.Long.compareUnsigned(held, next) >= 0 then held else next)
                else if fold == Gpu.Fold.FloatLeast
                then floated(Math.min(float(held), float(next)))
                else if fold == Gpu.Fold.FloatGreatest
                then floated(Math.max(float(held), float(next)))
                else if fold == Gpu.Fold.DoubleLeast
                then doubled(Math.min(double(held), double(next)))
                else doubled(Math.max(double(held), double(next)))

              slots.set(index*2, chosen)
              slots.set(index*2 + 1, slots.get(index*2 + 1) + taken)

          def combine(fold: Int, index: Int, part: Int): Unit =
            val held: Long = slots.get(index*2)
            val next: Long = value(part, index)

            if fold == Gpu.Fold.Sum then slots.set(index*2, held + next)
            else if fold == Gpu.Fold.FloatSum
            then slots.set(index*2, floated(float(held) + float(next)))
            else if fold == Gpu.Fold.DoubleSum
            then slots.set(index*2, doubled(double(held) + double(next)))
            else if fold == Gpu.Fold.And then slots.set(index*2, held & next)
            else if fold == Gpu.Fold.Or then slots.set(index*2, held | next)
            else if fold == Gpu.Fold.Xor then slots.set(index*2, held ^ next)
            else if fold == Gpu.Fold.Tally
            then slots.set(index*2 + 1, slots.get(index*2 + 1) + count(part, index))
            else if fold == Gpu.Fold.First then
              if slots.get(index*2 + 1) < 0L then slots.set(index*2 + 1, count(part, index))
            else if fold == Gpu.Fold.Last then
              if count(part, index) >= 0L then slots.set(index*2 + 1, count(part, index))
            else
              extreme(fold, index, part)

          @tailrec
          def each(rest: List[Int], index: Int, part: Int): Unit = rest match
            case fold :: tail =>
              combine(fold, index, part)
              each(tail, index - 1, part)

            case _ =>
              ()

          @tailrec
          def all(part: Int): Unit =
            if part < parts then
              each(call.folds, call.reduced - 1, part)
              all(part + 1)

          all(0)
          check(t"clEnqueueUnmapMemObject", OpenCl.unmap(queue, handle, mapped))
          check(t"clFinish", OpenCl.finish(queue))

        finally OpenCl.releaseBuffer(handle)

      finally scratch.close()

    new Gpu.Reduced(slots)

  // Waits for every loop which was queued to have run: what a measurement of one has to do.
  private[phalanx] def finish(): Unit = Universal.synchronized(this):
    check(t"clFinish", OpenCl.finish(queue))

  // Waits for what was queued, and gives back everything the session made.
  private[phalanx] def close(): Unit = Universal.synchronized(this):
    @tailrec
    def release(rest: List[Address])(free: Address => Int): Unit = rest match
      case head :: tail =>
        free(head)
        release(tail)(free)

      case _ =>
        ()

    OpenCl.finish(queue)
    unburden()
    val held: List[Address] = buffers.get.nn
    val built: List[Address] = programs.get.nn
    release(held)(OpenCl.releaseBuffer(_))
    kernels(_.snapshot()).each: (source, kernel) => OpenCl.releaseKernel(kernel)
    release(built)(OpenCl.releaseProgram(_))
    OpenCl.releaseQueue(queue)
    OpenCl.releaseContext(context)
    arena.close()
