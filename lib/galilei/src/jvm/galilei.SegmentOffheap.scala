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
package galilei

import java.lang.foreign as jlf
import java.nio as jn
import java.nio.channels as jnc
import java.util.concurrent.atomic as juca

import anticipation.*
import rudiments.{Mutex, at}
import vacuous.*
import zephyrine.u8

private[galilei] object SegmentOffheap:
  private val littleEndian: jn.ByteOrder = jn.ByteOrder.LITTLE_ENDIAN.nn

  // Unaligned layouts: a format decides where its integers lie, not the platform's ABI.
  val Byte: jlf.ValueLayout.OfByte = jlf.ValueLayout.JAVA_BYTE.nn

  val Short: jlf.ValueLayout.OfShort =
    jlf.ValueLayout.JAVA_SHORT_UNALIGNED.nn.withOrder(littleEndian).nn

  val Int: jlf.ValueLayout.OfInt =
    jlf.ValueLayout.JAVA_INT_UNALIGNED.nn.withOrder(littleEndian).nn

  val Long: jlf.ValueLayout.OfLong =
    jlf.ValueLayout.JAVA_LONG_UNALIGNED.nn.withOrder(littleEndian).nn

// A `zephyrine.Offheap` over a `MemorySegment`: every load is the segment's own, so it is
// bounds-checked, and fails once the arena which owns the memory has been closed.
private[galilei] class SegmentOffheap(initial: jlf.MemorySegment) extends zephyrine.Offheap:
  // The segment which is read: the one this was made over, unless it is one which is remapped.
  protected def segment: jlf.MemorySegment = initial

  def size: Long = segment.byteSize

  // The segment is the platform's own type for memory wherever that type is a segment, which
  // is on the JVM. This source is compiled for Scala Native too, where it is not, and where
  // the test below says so without a cast.
  override def memory: Optional[zephyrine.Segment] = (segment: Any) match
    case memory: zephyrine.Segment => memory
    case _                         => Unset

  def u8(offset: Long): Int = segment.get(SegmentOffheap.Byte, offset) & 0xff
  def u16(offset: Long): Int = segment.get(SegmentOffheap.Short, offset) & 0xffff
  def i32(offset: Long): Int = segment.get(SegmentOffheap.Int, offset)
  def u32(offset: Long): Long = segment.get(SegmentOffheap.Int, offset) & 0xffffffffL
  def u64(offset: Long): Long = segment.get(SegmentOffheap.Long, offset)

  def slice(offset: Long, length: Long): zephyrine.Offheap =
    new SegmentOffheap(segment.asSlice(offset, length).nn)

  def read(offset: Long, length: Int): Data =
    val array = Array.allocate[Byte](length)
    jlf.MemorySegment.copy(segment, SegmentOffheap.Byte, offset, array.raw, 0, length)
    Array.freeze(array)

  // [java-boundary] the heap side of a comparison is read, never written or retained
  protected def heap(data: Data): jlf.MemorySegment =
    jlf.MemorySegment.ofArray(Array.unsafeJvm(data)).nn

  def same(offset: Long, data: Data): Boolean =
    val length = data.length.toLong

    offset >= 0L && offset + length <= size &&
      jlf.MemorySegment.mismatch(segment, offset, offset + length, heap(data), 0L, length) == -1L

  def compare(offset: Long, length: Long, data: Data): Int =
    val other = data.length.toLong

    val differ =
      jlf.MemorySegment.mismatch(segment, offset, offset + length, heap(data), 0L, other)

    if differ == -1L then 0
    else if differ == length || differ == other then java.lang.Long.compare(length, other)
    else u8(offset + differ) - data.u8(differ.toInt)

// A whole-file mapping for changing in place: the JVM's `FilesystemBackend.Hold`. The
// channel stays open, and its lock held, for as long as the file is mapped; the arena and the
// segment are each in a cell, since `expand` extends the file and maps it again, in an arena
// of its own, before the old one is closed.
private[galilei] class SegmentHolding
  ( channel: jnc.FileChannel, lock: jnc.FileLock, first: jlf.Arena, initial: jlf.MemorySegment )
extends SegmentOffheap(initial), FilesystemBackend.Hold:
  private val arena: juca.AtomicReference[jlf.Arena] = juca.AtomicReference(first)
  private val mapped: juca.AtomicReference[jlf.MemorySegment] = juca.AtomicReference(initial)

  override protected def segment: jlf.MemorySegment = mapped.get.nn

  override def slice(offset: Long, length: Long): zephyrine.Offheap =
    if offset < 0L || length < 0L || offset > size - length
    then throw IndexOutOfBoundsException(s"$length bytes at $offset of $size")

    zephyrine.Holding.window(this, offset, length)

  def set8(offset: Long, value: Int): Unit = segment.set(SegmentOffheap.Byte, offset, value.toByte)

  def set16(offset: Long, value: Int): Unit =
    segment.set(SegmentOffheap.Short, offset, value.toShort)

  def set32(offset: Long, value: Long): Unit = segment.set(SegmentOffheap.Int, offset, value.toInt)
  def set64(offset: Long, value: Long): Unit = segment.set(SegmentOffheap.Long, offset, value)

  def write(offset: Long, data: Data): Unit =
    jlf.MemorySegment.copy(heap(data), 0L, segment, offset, data.length.toLong)

  def zero(offset: Long, length: Long): Unit = segment.asSlice(offset, length).nn.fill(0.toByte)

  def move(from: Long, to: Long, length: Long): Unit =
    jlf.MemorySegment.copy(segment, from, segment, to, length)

  // The file is extended by writing its last byte, and mapped afresh at its new size.
  def expand(size: Long): Unit = if size > this.size then
    segment.force()
    channel.write(jn.ByteBuffer.wrap(scala.Array[Byte](0)).nn, size - 1)
    val grown = jlf.Arena.ofShared().nn
    val mode = jnc.FileChannel.MapMode.READ_WRITE.nn
    mapped.set(channel.map(mode, 0L, size, grown).nn)
    arena.getAndSet(grown).nn.close()

  def flush(): Unit = segment.force()

  def close(): Unit =
    try segment.force() finally
      try arena.get.nn.close() finally try lock.release() finally channel.close()

// A whole-file, read-only mapping: the segment's memory belongs to `arena`, and is unmapped
// -- deterministically, rather than whenever the garbage collector notices -- by closing it.
private[galilei] class SegmentMapping
  ( arena: jlf.Arena, segment: jlf.MemorySegment, release: () => Unit = () => () )
extends SegmentOffheap(segment), FilesystemBackend.Mapping:
  def unmap(): Unit = try arena.close() finally release()

// The shared locks which readers in this process hold on files they have mapped. A lock is
// the process's, not a thread's or a channel's, and the operating system may give up every
// lock the process has on a file when any channel on it is closed: so each file has one
// channel and one lock here, whatever the number of its readers, which are counted; and each
// reader maps the file through that channel.
private[galilei] object SharedLocks:
  private final class Held(val channel: jnc.FileChannel, val lock: jnc.FileLock, var count: Int)

  private val held: Registry.Shared[String, Held] = Registry.Shared()
  private val mutex: Mutex = Mutex()

  // The channel through which a file is mapped by its readers, or nothing if another has the
  // file for changing.
  def acquire(key: String, path: java.nio.file.Path): Option[jnc.FileChannel] = mutex:
    val found: Optional[Held] = held(_.at(key))

    found.let: found =>
      found.count += 1
      Some(found.channel)

    . or:
      val channel = jnc.FileChannel.open(path, java.nio.file.StandardOpenOption.READ).nn

      val lock: jnc.FileLock | Null =
        try channel.tryLock(0L, Long.MaxValue, true) catch
          case _: jnc.OverlappingFileLockException => null

      if lock == null then
        channel.close()
        None
      else
        val holding = Held(channel, lock, 1)
        held(_(key) = holding)
        Some(channel)

  def release(key: String): Unit = mutex:
    held(_.at(key)).let: found =>
      found.count -= 1

      if found.count == 0 then
        held(_.remove(key))
        try found.lock.release() finally found.channel.close()
