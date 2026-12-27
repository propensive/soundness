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
package bitumen

import scala.caps

import anticipation.*
import contingency.*
import fulminate.*
import galilei.*
import gossamer.*
import gossamer.collationComparable, gossamer.collations.codepointCollation
import prepositional.*
import rudiments.*
import rudiments.sortingAlgorithms.timsort
import serpentine.*
import turbulence.*
import vacuous.*
import zephyrine.*
import murmuration.to

// What the sequential archive formats share: the memoizing entry body a streaming read lends
// to its consumer, and the reader plumbing that pulls it off a shared cursor. `Tar` and `Ar`
// each parse their own headers; the lookahead, draining and chunked pulling are the same.
object Archive:
  object Flag:
    object Mtime:
      def apply[instant: Abstractable across Instants to Long](instant: instant): Mtime =
        Mtime(instant.generic/1000L)

  // Flags common to archiving a directory tree in any of bitumen's formats, `directory
  // .archive[Tar](flags*)`: the knobs that make an archive reproducible, as `tar --owner`,
  // `--group` and `--mtime` do. Each replaces what the filesystem reports for every entry.
  enum Flag:
    case Owner(user: UnixUser, group: UnixGroup)
    case Mtime(seconds: Long)

  // The walk every format's `Archivable` shares: the entries beneath `root`, pre-order, each
  // directory's children in codepoint order. A sorted pre-order is what makes the archive
  // reproducible — two runs over the same tree produce the same bytes — and it is what `tar`
  // and `zip` consumers expect, a directory's entry preceding the entries beneath it. The root
  // itself is not an entry; names are relative to it, joined with `/`.
  private[bitumen] object Tree:
    case class Member[plane](path: Path on plane, name: Text, stat: Stat)

    def members[plane: Filesystem](root: Path on plane, follow: Boolean)
      ( using backend: FilesystemBackend on plane )
    :   List[Member[plane]] raises Io.Error =

      given DereferenceSymlinks:
        def dereference: Boolean = follow

      given TraversalOrder = TraversalOrder.PreOrder

      val prefix: Text = root.encode
      val separator: Text = Tar.filesystem.separator

      root.descendants.to[List].order(_.encode).map: path =>
        val encoded = path.encode
        val name = encoded.skip(prefix.length + separator.length)
        Member(path, name, backend.stat(path, follow))

    // The whole of a regular file, read through the backend.
    def contents[plane: Filesystem](path: Path on plane)(using backend: FilesystemBackend on plane)
    :   Data raises Io.Error =

      mitigate:
        case error: Truncation.Error =>
          given Diagnostics = error.diagnostics
          Io.Error(path, Io.Error.Operation.Read, Io.Error.Reason.Physical)

      . protect:
        backend.open(path, List(OpenFlag.Read), Unset): handle =>
          summon[Data is Aggregable by Data].accept(Stream(handle.reader()))

    // The owner and timestamp an entry records, after the flags have had their say.
    def owner(stat: Stat, flags: List[Flag]): (UnixUser, UnixGroup) =
      flags.reap { case Flag.Owner(user, group) => (user, group) }.or:
        (UnixUser(stat.user.or(0)), UnixGroup(stat.group.or(0)))

    def mtime(stat: Stat, flags: List[Flag]): Long =
      flags.reap { case Flag.Mtime(seconds) => seconds }.or(stat.modified/1000L)

  object Body:
    // An in-memory body: its chunks are given up front, and nothing pulls lazily.
    def apply(chunks: Data*): Archive.Body =
      new Archive.Body(chunks.filter(_.length > 0), () => Unset)

    val empty: Archive.Body = Archive.Body()

    // A body fed lazily from a source the producer still owns (the shared cursor
    // of a streaming read, or an unread source stream): `pull` yields the next
    // chunk, or `Unset` when the body is complete. The producer's captures are
    // erased at this audited point — exactly the laundering the memoizing
    // `LazyList` chain this replaces performed implicitly through its cells —
    // and the producer must remain valid until the body is drained.
    private[bitumen] def deferred(pull: () => Optional[Data]): Archive.Body =
      // [by-name-capture] producer thunk laundered to pure function
      new Archive.Body(Nil, caps.unsafe.unsafeAssumePure(pull))

  // The replayable body of an archive entry. Chunks pull lazily from the
  // producer and memoize, so the underlying region is read exactly once however
  // many consumers stream it, and each `stream` replays from the first chunk.
  // An in-order consumer of a streaming read holds memory bounded by the entries
  // it retains: a body's memoized chunks are reclaimed with its entry.
  class Body private (initial: List[Data], pull: () -> Optional[Data]):
    private val memo: scala.collection.mutable.ArrayBuffer[Data] =
      // `ArrayBuffer.from` demands an `IterableOnce`, which the opaque `List` is not.
      scala.collection.mutable.ArrayBuffer.from(initial.stdlib)

    // A body is a value which every holder of its entry may read, so the memo is extended and
    // read under the body's lock, and whether the producer is spent is an atomic cell.
    private val exhausted: Atomic.Bool = Atomic(false)
    private val mutex: Mutex = Mutex()

    // Extend the memo by one chunk, or record exhaustion.
    private def fetch(): Boolean = mutex:
      if exhausted() then false else
        // `lay` dispatches on presence, avoiding a runtime type test against the opaque `Data`.
        pull().lay:
          exhausted() = true
          false

        . apply: chunk =>
          if chunk.length > 0 then memo += chunk
          chunk.length > 0 || fetch()

    // Read the remainder of the body from its producer, so the producer may move
    // past it. Memoized chunks are never re-read.
    private[bitumen] def drain(): Unit = while fetch() do ()

    def size: Long =
      drain()
      mutex(memo.foldLeft(0L)(_ + _.length))

    // The chunk at `index`, pulling it from the producer if it is not yet memoized.
    private def chunk(index: Int): Optional[Data] = mutex:
      if index < memo.length || fetch() then memo(index) else Unset

    // The body's chunks, replayed from the start; unread chunks pull from the
    // producer as the iterator advances.
    def chunks: Iterator[Data]^{this, caps.any} = new Iterator[Data]:
      private var index: Int = 0
      private var chunk: Data = Array.empty[Byte]

      update def advance(): Boolean = Body.this.chunk(index).lay(false): next =>
        chunk = next
        index += 1
        true

      def current: Data = chunk

    // A fresh stream over the body's chunks, replayed from the start.
    def stream: (Stream[Data] over Credit)^ = Stream(chunks)

    // The whole body as a single value.
    def memoize: Data =
      drain()

      mutex:
        if memo.length == 1 then memo(0) else
          val whole = Array.allocate[Byte](size.toInt)
          var offset = 0

          memo.each: chunk =>
            whole.place(chunk, 0, offset, chunk.length)
            offset += chunk.length

          Array.freeze(whole)

  // A lookahead iterator over a sequential archive. The subclass's `parse()` either `emit`s
  // the next entry — with its lazily-pulled body, if the entry lends one — or `finish`es;
  // before each parse, whatever of the previous entry's body was not yet read is drained, so
  // the cursor stands at the next header.
  private[bitumen] abstract class Lookahead[entry] extends Iterator[entry]:
    private var lookahead: Optional[entry] = Unset
    private var unread: Optional[Archive.Body] = Unset
    private var finished: Boolean = false
    private var head: entry = Universal.cast[entry](null)

    // Parse forward from the cursor to the next entry, or to the end of the archive.
    protected update def parse(): Unit

    protected update def emit(entry: entry, body: Optional[Archive.Body] = Unset): Unit =
      lookahead = entry
      unread = body

    protected update def finish(): Unit = finished = true
    protected def pending: Boolean = lookahead.present
    protected def done: Boolean = finished

    private update def refresh(): Unit =
      unread.let(_.drain())
      unread = Unset
      parse()

    // A parse may emit nothing without finishing (a skipped record), so it is retried until an
    // entry is at hand or the archive has ended.
    update def advance(): Boolean =
      while lookahead.absent && !finished do refresh()

      lookahead.lay(false): entry =>
        head = entry
        lookahead = Unset
        true

    def current: entry = head

  // Exactly `count` bytes off the cursor, or the caller's abort.
  private[bitumen] def takeExactly[cap^](cursor: Cursor[Data, cap]^, count: Int)
    ( truncated: (Int, Int) => Nothing )
  :   Data =

    cursor.take(truncated(count, cursor.available))(count)

  // Pulls an entry's `size` bytes off the shared cursor in bounded chunks, consuming the
  // trailing padding after the final one. The closure is handed to `Body.deferred`, whose
  // memoization guarantees the region is read exactly once, in order. `truncated` is the
  // caller's abort, so no error type or tactic crosses this boundary: its capture rides in
  // the closure's set.
  private[bitumen] def bodyPull[cap^](cursor: Cursor[Data, cap]^, size: Long, padded: Long)
    ( truncated: (Int, Int) => Nothing )
  :   () ->{cursor, truncated} Optional[Data] =

    // An atomic cell rather than a `var`: the returned closure may only capture `cursor` and
    // `truncated`, and a cell is pure, where a captured local `var` is a capability.
    val consumed = Atomic.Long(0L)

    val chunkSize: Int = 65536

    () =>
      if consumed() >= size then
        if consumed() < padded then
          val remainder = (padded - consumed()).toInt
          cursor.take(truncated(remainder, cursor.available))(remainder)
          consumed() = padded

        Unset
      else
        val count = (size - consumed()).min(chunkSize.toLong).toInt

        val data = cursor.take(truncated(count, cursor.available))(count)

        consumed() = consumed() + count
        data
