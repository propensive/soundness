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
      val mapped: Address = gpu.map(handle, length.toLong*layout.byteSize)
      val made: Array[element]^ = Array.allocate[element](length)(using tag)
      jlf.MemorySegment.copy(memory, layout, 0L, made.raw, 0, length)
      gpu.unmap(handle, mapped)
      Array.freeze(made)

  object Call:
    def apply(source: Text): Call =
      new Call(source, 0L, false, List(), List(), List(), 0, Int.MaxValue, List(), 0)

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
      val scalars:  Int ):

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
          scalars )

    // The next operand: the low `width` bytes of `bits`.
    def scalar(bits: Long, width: Int): Call =
      new Call
        ( source, context, apart, handles, neighbored, stored, buffers, length,
          (bits, width) :: operands, scalars + 1 )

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

  // Lends a device for as long as `body` runs: the first GPU which OpenCL has, or, where it
  // has none, the first device of any kind. Every loop which was queued has run by the time
  // this returns.
  def session[result](body: Gpu^ ?=> result)(using tactic: Tactic[Error]): result =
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

    val gpu: Gpu^ = new Gpu(context, queue, arena, cells, tactic)
    try body(using gpu) finally gpu.close()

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
  private[phalanx] def map(handle: Address, size: Long): Address = Universal.synchronized(this):
    val mapped: Address = OpenCl.map(queue, handle, Math.max(1L, size), cell(0L))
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

  // Puts a loop in the queue. Its arguments are its buffers, then its operands, then the
  // number of positions it has, which is as many as its shortest buffer gives.
  private[phalanx] def run(call: Gpu.Call): Unit = Universal.synchronized(this):
    if !call.separate then tactic.abort(Gpu.Error(Gpu.Error.Reason.Apart))
    if !call.disjoint then tactic.abort(Gpu.Error(Gpu.Error.Reason.Overlapping))

    if call.length > 0 then
      val kernel: Address = this.kernel(call.source)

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

      handles(call.handles, call.buffers - 1)
      operands(call.operands, call.buffers + call.scalars - 1)
      cells.set(jlf.ValueLayout.JAVA_INT, 16L, call.length)
      check(t"clSetKernelArg", OpenCl.argument(kernel, call.buffers + call.scalars, 4L, cell(16L)))
      cells.set(jlf.ValueLayout.JAVA_LONG, 24L, call.length.toLong)
      check(t"clEnqueueNDRangeKernel", OpenCl.enqueue(queue, kernel, cell(24L)))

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
    val held: List[Address] = buffers.get.nn
    val built: List[Address] = programs.get.nn
    release(held)(OpenCl.releaseBuffer(_))
    kernels(_.snapshot()).each: (source, kernel) => OpenCl.releaseKernel(kernel)
    release(built)(OpenCl.releaseProgram(_))
    OpenCl.releaseQueue(queue)
    OpenCl.releaseContext(context)
    arena.close()
