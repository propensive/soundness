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

import scala.annotation.nowarn
import scala.caps

import Io.Error.{Operation, Reason}
import anticipation.*
import contingency.*
import fulminate.*
import gossamer.*
import hellenism.*
import hypotenuse.*
import prepositional.*
import rudiments.*
import serpentine.*
import soundness.{call, dispose}
import symbolism.*
import turbulence.*
import turbulence.Aggregable
import vacuous.*
import xenophile.*

// The WIT definitions the navigation below is typechecked against, and which the `call`
// materializer consults (at its downstream expansion site) for module ids, resource methods and
// parameter types.
type WasiFilesystemApi = Interface in Wit at "/galilei/filesystem.wit"

// The first `length` bytes of `data`, as a new array. Not inlined into `wasiFilesystem`, whose body
// expands at the summoning site: since Proscala 1.6.0 (upstream Scala `main` at def595b764), a
// site compiled with capture checking but without separation checking, such as the WASI test
// guest in `tests/wasm`, takes `proscenium.Array` to be pure and rejects the capture set of the
// mutable array this copy allocates ("a pure type, it makes no sense to add a capture set to it").
private[galilei] object WasiData:
  def prefix(data: Data, length: Int): Data =
    val buffer = Array.allocate[Byte](length)
    buffer.place(data, 0, 0, length)
    Array.freeze(buffer)

package wasiApis:
  given wasiFilesystemApi: WasiFilesystemApi = Interface[Wit](cp"/galilei/filesystem.wit")

package filesystemBackends:
  // A `FilesystemBackend` over `wasi:filesystem`. WASI filesystems are capability-based: the host
  // grants access as *preopened directory descriptors* (`wasmtime run --dir …`), and every
  // operation resolves its path against the preopen with the longest matching prefix — a path
  // outside every preopen raises `PermissionDenied`, which is the capability model speaking.
  // `inline`, so the `call`s expand at the downstream summoning site: the Wasm Component
  // imports only materialize in code compiled for a Wasm target. Summoning it requires
  // `wasiFilesystemApi` (and this module's WIT resource) to be visible at that site.
  //
  // WASI error codes are recovered from the `Wasm.Error` raised by `call`'s decoder and mapped
  // onto `Io.Error.Reason` — so a quota failure reports `QuotaExceeded`, not a generic error.
  //
  // The per-site duplication the compiler warns about is the point: the instance must
  // materialize at the downstream summoning site, and a WASI-linked application summons it once.
  @nowarn("msg=New anonymous class definition will be duplicated at each inline site")
  inline given wasiFilesystem: [plane: Filesystem] => FilesystemBackend on plane =
    new FilesystemBackend:
      type Plane = plane

      private def reason(error: Wasm.Error): Reason = error.name.s match
        case "no-entry"                                    => Reason.Nonexistent
        case "exist"                                       => Reason.AlreadyExists
        case "not-directory"                               => Reason.IsNotDirectory
        case "is-directory"                                => Reason.IsDirectory
        case "not-empty"                                   => Reason.DirectoryNotEmpty
        case "access" | "not-permitted"                    => Reason.PermissionDenied
        case "loop"                                        => Reason.Cycle
        case "cross-device"                                => Reason.NotSameVolume
        case "busy" | "would-block" | "text-file-busy"     => Reason.Busy
        case "read-only"                                   => Reason.ReadOnly
        case "too-many-links"                              => Reason.TooManyLinks
        case "name-too-long"                               => Reason.NameTooLong
        case "quota"                                       => Reason.QuotaExceeded
        case "insufficient-space"                          => Reason.StorageFull
        case "illegal-byte-sequence"                       => Reason.InvalidData
        case "interrupted"                                 => Reason.Interrupted
        case "io"                                          => Reason.Physical
        case _                                             => Reason.Unsupported

      // The block's by-name thunk carries a capture set: it closes over the backend instance
      // and the `Tactic`, which a plain (pure) `=> result` rejects when the enclosing
      // `inline given` expands at a downstream summoning site under capture checking.
      private def protect[result](path: Path on Plane, operation: Operation)
        ( block: ->{caps.any} result )
        ( using Tactic[Io.Error] )
      :   result =

        try block catch case error: Wasm.Error => abort(Io.Error(path, operation, reason(error)))

      // The preopened directory granted by the host that covers `path` — by longest prefix —
      // paired with the path's remainder, relative to it (WASI paths are preopen-relative and
      // never begin with `/`).
      private def resolve(path: Path on Plane, operation: Operation)(using Tactic[Io.Error])
      :   (Wasm.Handle of "descriptor", Text) =

        val target: Text = Path.encodable.encode(path)

        val preopens =
          Foreign["preopens", Wit].`get-directories`
          . call[List[(Wasm.Handle of "descriptor", Text)]]()

        def covers(preopen: Text): Boolean =
          target == preopen || preopen == t"/" || target.starts(t"$preopen/")

        val covering = preopens.filter: entry => covers(entry(1))

        // Named, not anonymous, so `most` orders the covering preopens by prefix length.
        given longestPrefix: (Wasm.Handle of "descriptor", Text) is Comparable =
          Comparable.int.on: entry => entry(1).s.length

        // `most` is `Unset` exactly when nothing covers the path.
        val (descriptor, prefix) = covering.maximum.or:
          preopens.each(_(0).dispose())
          abort(Io.Error(path, operation, Reason.PermissionDenied))

        preopens.each: entry => if entry(0) != descriptor then entry(0).dispose()

        val remainder =
          if target == prefix then t"."
          else if prefix == t"/" then target.keep(target.length - 1, Rtl)
          else target.keep(target.length - prefix.length - 1, Rtl)

        (descriptor, remainder)

      private def follow(dereference: Boolean): U32 = U32(if dereference then 1.bits else 0.bits)

      // The `descriptor-stat` record's fields, as its ABI-equivalent tuple: type, link count,
      // size, and the access/modification/status-change timestamps.
      private type StatFields =
        (U8, U64, U64, Optional[(U64, U32)], Optional[(U64, U32)], Optional[(U64, U32)])

      private def statOf
        ( descriptor: Wasm.Handle of "descriptor", relative: Text, dereference: Boolean )
      :   Stat =

        val directory: Foreign of "descriptor" from Wit = descriptor

        val fields = directory.`stat-at`(follow(dereference), relative).call[StatFields]()

        // `descriptor-type`'s cases, by declaration order: unknown, block-device,
        // character-device, directory, fifo, symbolic-link, regular-file, socket.
        val entry: Entry = fields(0).byte.toInt match
          case 1 => BlockDevice
          case 2 => CharDevice
          case 3 => Directory
          case 4 => Fifo
          case 5 => Symlink
          case 7 => Sock
          case _ => File

        def millis(time: Optional[(U64, U32)]): Optional[Long] =
          time.let: time => time(0).bits.s64.long*1000L + time(1).bits.s32.int/1000000L

        Stat
          ( entry,
            fields(2).bits.s64.long,
            millis(fields(4)).or(0L),
            millis(fields(3)).or(0L),
            Unset )

      def stat(path: Path on Plane, dereference: Boolean)(using Tactic[Io.Error]): Stat =
        protect(path, Operation.Metadata):
          val (descriptor, relative) = resolve(path, Operation.Metadata)
          try statOf(descriptor, relative, dereference) finally descriptor.dispose()

      def linkTarget(path: Path on Plane)(using Tactic[Io.Error]): Text =
        protect(path, Operation.Metadata):
          val (descriptor, relative) = resolve(path, Operation.Metadata)
          val directory: Foreign of "descriptor" from Wit = descriptor
          try directory.`readlink-at`(relative).call[Text]() finally descriptor.dispose()

      // `wasi:filesystem` has no `realpath`: a guest sees only preopened directories, and a
      // link's target is text it cannot resolve against them in general.
      def realPath(path: Path on Plane)(using Tactic[Io.Error]): Text =
        abort(Io.Error(path, Operation.Metadata, Reason.Unsupported))

      def exists(path: Path on Plane, dereference: Boolean): Boolean =
        safely(stat(path, dereference) yet true).or(false)

      def children(path: Path on Plane)(using Tactic[Io.Error]): Chain[Text] =
        protect(path, Operation.Read):
          val (descriptor, relative) = resolve(path, Operation.Read)
          val directory: Foreign of "descriptor" from Wit = descriptor

          try
            val listing =
              directory.`open-at`(follow(true), relative, U32(2.bits), U32(1.bits))
              . call[Wasm.Handle of "descriptor"]()

            val target: Foreign of "descriptor" from Wit = listing

            try
              val streamHandle =
                target.`read-directory`.call[Wasm.Handle of "directory-entry-stream"]()

              val stream: Foreign of "directory-entry-stream" from Wit = streamHandle

              var names: List[Text] = Nil
              var done: Boolean = false

              while !done do
                val entry = stream.`read-directory-entry`.call[Optional[(U8, Text)]]()
                entry.lay({ done = true }): pair => names = pair(1) :: names

              streamHandle.dispose()
              names.reverse.to[Chain]
            finally listing.dispose()
          finally descriptor.dispose()

      private def act(path: Path on Plane, operation: Operation)
        ( block: (Foreign of "descriptor" from Wit, Text) => Unit )
        ( using Tactic[Io.Error] )
      :   Unit =

        protect(path, operation):
          val (descriptor, relative) = resolve(path, operation)
          val directory: Foreign of "descriptor" from Wit = descriptor

          try block(directory, relative) finally descriptor.dispose()

      // `wasi:filesystem` has no permission bits, so a requested mode is ignored.
      def createDirectory(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit =
        act(path, Operation.Create): (directory, relative) =>
          directory.`create-directory-at`(relative).call[Unit]()

      def createFile(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit =
        act(path, Operation.Create): (directory, relative) =>
          // open-flags: create (1) | exclusive (4); descriptor-flags: write (2)
          val created =
            directory.`open-at`(follow(true), relative, U32(5.bits), U32(2.bits))
            . call[Wasm.Handle of "descriptor"]()

          created.dispose()

      def createFifo(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit =
        abort(Io.Error(path, Operation.Create, Reason.Unsupported))

      def delete(path: Path on Plane)(using Tactic[Io.Error]): Unit =
        act(path, Operation.Delete): (directory, relative) =>
          val directoryEntry =
            try statOf(resolve(path, Operation.Delete)(0), relative, false).entry == Directory
            catch case error: Wasm.Error => false

          if directoryEntry then directory.`remove-directory-at`(relative).call[Unit]()
          else directory.`unlink-file-at`(relative).call[Unit]()

      def deleteIfExists(path: Path on Plane)(using Tactic[Io.Error]): Unit =
        if exists(path, false) then delete(path)

      def symlink(link: Path on Plane, target: Path on Plane)(using Tactic[Io.Error]): Unit =
        act(link, Operation.Create): (directory, relative) =>
          directory.`symlink-at`(Path.encodable.encode(target), relative).call[Unit]()

      def hardLink(link: Path on Plane, target: Path on Plane)(using Tactic[Io.Error]): Unit =
        protect(link, Operation.Create):
          val (source, sourceRelative) = resolve(target, Operation.Create)
          val directory: Foreign of "descriptor" from Wit = source

          try
            val (destination, linkRelative) = resolve(link, Operation.Create)

            try
              directory.`link-at`(follow(false), sourceRelative, destination, linkRelative)
              . call[Unit]()
            finally destination.dispose()
          finally source.dispose()

      def copy(source: Path on Plane, destination: Path on Plane, dereference: Boolean)
        ( using Tactic[Io.Error] )
      :   Unit =

        // A read or write the file cuts short is the operation's failure.
        val content =
          given Tactic[Truncation.Error] = summon[Tactic[Io.Error]].contramap: error =>
            given Diagnostics = error.diagnostics
            Io.Error(source, Operation.Read, Reason.Physical)

          open(source, List(OpenFlag.Read), Unset)(_.reader())

        val flags = List(OpenFlag.Write, OpenFlag.Create, OpenFlag.Truncate)

        given Tactic[Truncation.Error] = summon[Tactic[Io.Error]].contramap: error =>
          given Diagnostics = error.diagnostics
          Io.Error(destination, Operation.Write, Reason.Physical)

        open(destination, flags, Unset): handle => handle.writer(content)

      def move
        ( source:      Path on Plane,
          destination: Path on Plane,
          atomic:      Boolean,
          dereference: Boolean )
        ( using Tactic[Io.Error] )
      :   Unit =

        protect(source, Operation.Move):
          val (from, fromRelative) = resolve(source, Operation.Move)
          val directory: Foreign of "descriptor" from Wit = from

          try
            val (to, toRelative) = resolve(destination, Operation.Move)

            try directory.`rename-at`(fromRelative, to, toRelative).call[Unit]()
            finally to.dispose()
          finally from.dispose()

      def touch(path: Path on Plane)(using Tactic[Io.Error]): Unit =
        act(path, Operation.Metadata): (directory, relative) =>
          directory.`set-times-at`
            ( follow(true),
              relative,
              Wasm.Case["new-timestamp"](t"now"),
              Wasm.Case["new-timestamp"](t"now") )

          . call[Unit]()

      def hidden(path: Path on Plane)(using Tactic[Io.Error]): Boolean =
        path.descent.to(List).head.let(_.starts(t".")).or(false)

      def volume(path: Path on Plane)(using Tactic[Io.Error]): Volume =
        abort(Io.Error(path, Operation.Metadata, Reason.Unsupported))

      def hardLinkCount(path: Path on Plane, dereference: Boolean)(using Tactic[Io.Error]): Int =
        stat2(path, dereference)

      private def stat2(path: Path on Plane, dereference: Boolean)(using Tactic[Io.Error]): Int =
        protect(path, Operation.Metadata):
          val (descriptor, relative) = resolve(path, Operation.Metadata)
          val directory: Foreign of "descriptor" from Wit = descriptor

          try
            val fields = directory.`stat-at`(follow(dereference), relative).call[StatFields]()
            fields(1).bits.s64.long.toInt
          finally descriptor.dispose()

      // WASI has no per-path permission query or `chmod`: readability and writability are
      // capability-scoped (a path is accessible exactly if a preopen covers it), so existence is
      // the best answer available; updates are honestly unsupported.
      def attribute(path: Path on Plane, attribute: FilesystemBackend.Attribute): Boolean =
        attribute match
          case FilesystemBackend.Attribute.Executable => false
          case _                                      => exists(path, true)

      def update(path: Path on Plane, attribute: FilesystemBackend.Attribute, value: Boolean)
        ( using Tactic[Io.Error] )
      :   Unit =

        abort(Io.Error(path, Operation.Metadata, Reason.Unsupported))

      // WASI has no memory mapping: a component's linear memory is its own.
      def mapping(path: Path on Plane)(using Tactic[Io.Error]): FilesystemBackend.Mapping^ =
        abort(Io.Error(path, Operation.Open, Reason.Unsupported))

      // Nor can a file be held for changing: besides the mapping, that takes a lock on the
      // file, and `wasi:filesystem` has no call for one.
      def holding(path: Path on Plane, reserve: Long, mode: Optional[Int])
        ( using Tactic[Io.Error] )
      :   FilesystemBackend.Hold^ =

        abort(Io.Error(path, Operation.Open, Reason.Unsupported))

      def expanse[result](path: Path on Plane)(lambda: zephyrine.Expanse^ => result)
        ( using Tactic[Io.Error] )
      :   result =

        protect(path, Operation.Open):
          val (descriptor, relative) = resolve(path, Operation.Open)
          val directory: Foreign of "descriptor" from Wit = descriptor

          // open-flags none; descriptor-flags: read (1).
          val opened =
            directory
            . `open-at`(follow(true), relative, U32(0.bits), U32(1.bits))
            . call[Wasm.Handle of "descriptor"]()

          try
            val target: Foreign of "descriptor" from Wit = opened

            val view = new zephyrine.Expanse:
              def size: Long = statOf(descriptor, relative, true).size

              // WASI has no single positional-read call in this binding, but
              // `read-via-stream` takes an offset, so each read drains a stream opened
              // there; a read overlapping the end of the file returns the bytes which
              // exist.
              def read(offset: Long, length: Int): Data =
                val streamHandle =
                  target.`read-via-stream`(U64(offset.bits)).call[Wasm.Handle of "input-stream"]()

                val stream: Foreign of "input-stream" from Wit = streamHandle
                var chunks: List[Data] = Nil
                var remaining = length

                try
                  while remaining > 0 do
                    val chunk = stream.`blocking-read`(U64(remaining.toLong.bits)).call[Data]()

                    if chunk.length == 0 then remaining = 0 else
                      chunks = chunk :: chunks
                      remaining -= chunk.length
                catch case error: Wasm.Error => ()

                streamHandle.dispose()
                summon[Data is Aggregable by Data]
                . accept(zephyrine.Stream(chunks.reverse.to[Chain]))

            lambda(view)
          finally opened.dispose()

      def attributes(path: Path on Plane)(using Tactic[Io.Error]): List[Text] =
        abort(Io.Error(path, Operation.Metadata, Reason.Unsupported))

      def attribute(path: Path on Plane, name: Text)(using Tactic[Io.Error]): Optional[Data] =
        abort(Io.Error(path, Operation.Metadata, Reason.Unsupported))

      def attribute(path: Path on Plane, name: Text, value: Data)(using Tactic[Io.Error]): Unit =
        abort(Io.Error(path, Operation.Metadata, Reason.Unsupported))

      // `wasi:filesystem`'s `descriptor-stat` carries neither a device nor an inode number —
      // `metadata-hash-at` offers only an opaque 128-bit identity, which cannot answer the
      // device-number question subvolume detection asks — so the identity is unavailable.
      def identity(path: Path on Plane, dereference: Boolean): Optional[Stat.Identity] = Unset

      def slice[result]
        ( path: Path on Plane, offset: Long, extent: Long, flags: List[OpenFlag] )
        ( lambda: Slice.Window => result )
        ( using Tactic[Io.Error] )
      :   result =

        // WASI has no file-locking call, so a locked slice is refused; an unlocked slice is
        // a windowed positional view, whose writes go through `write-via-stream` at the
        // window-adjusted offset (issue #1878).
        if flags.has(OpenFlag.Lock) || flags.has(OpenFlag.LockShared)
        then abort(Io.Error(path, Operation.Open, Reason.Unsupported))
        else protect(path, Operation.Open):
          val (descriptor, relative) = resolve(path, Operation.Open)
          val directory: Foreign of "descriptor" from Wit = descriptor
          val writing = flags.has(OpenFlag.Write)

          // open-flags none; descriptor-flags: read (1) | write (2).
          val descriptorFlags = 1 | (if writing then 2 else 0)

          val opened =
            directory
            . `open-at`(follow(true), relative, U32(0.bits), U32(descriptorFlags.bits))
            . call[Wasm.Handle of "descriptor"]()

          try
            val target: Foreign of "descriptor" from Wit = opened

            val view = new Slice.Window:
              def size: Long =
                (statOf(descriptor, relative, true).size - offset).max(0L).min(extent)

              def readFrom(readOffset: Long, length: Int): Data =
                val available = (extent - readOffset).max(0L).min(length.toLong).toInt

                val streamHandle =
                  target.`read-via-stream`(U64((offset + readOffset).bits))
                  . call[Wasm.Handle of "input-stream"]()

                val stream: Foreign of "input-stream" from Wit = streamHandle
                var chunks: List[Data] = Nil
                var remaining = available

                try
                  while remaining > 0 do
                    val chunk = stream.`blocking-read`(U64(remaining.toLong.bits)).call[Data]()

                    if chunk.length == 0 then remaining = 0 else
                      chunks = chunk :: chunks
                      remaining -= chunk.length
                catch case error: Wasm.Error => ()

                streamHandle.dispose()
                summon[Data is Aggregable by Data]
                . accept(zephyrine.Stream(chunks.reverse.to[Chain]))

              def writeTo(writeOffset: Long, data: Data): Int =
                if writeOffset >= extent then 0 else
                  val available = (extent - writeOffset).min(data.length.toLong).toInt

                  val limited =
                    if available == data.length then data else WasiData.prefix(data, available)

                  val streamHandle =
                    target.`write-via-stream`(U64((offset + writeOffset).bits))
                    . call[Wasm.Handle of "output-stream"]()

                  val stream: Foreign of "output-stream" from Wit = streamHandle
                  stream.`blocking-write-and-flush`(limited).call[Unit]()
                  streamHandle.dispose()
                  available

            lambda(view)
          finally opened.dispose()

      def open[result](path: Path on Plane, flags: List[OpenFlag], mode: Optional[Int])
        ( lambda: Handle => result )
        ( using Tactic[Io.Error] )
      :   result =

        protect(path, Operation.Open):
          // WASI has no file-locking call, so a requested lock is refused rather than
          // silently not taken (issue #566).
          if flags.has(OpenFlag.Lock) || flags.has(OpenFlag.LockShared)
          then abort(Io.Error(path, Operation.Open, Reason.Unsupported))

          val (descriptor, relative) = resolve(path, Operation.Open)
          val directory: Foreign of "descriptor" from Wit = descriptor

          // open-flags: create (1) | exclusive (4) | truncate (8); descriptor-flags: read (1) |
          // write (2).
          val create = if flags.has(OpenFlag.Create) then 1 else 0
          val exclusive = if flags.has(OpenFlag.Exclusive) then 4 else 0
          val truncate = if flags.has(OpenFlag.Truncate) then 8 else 0
          val openFlags = create | exclusive | truncate

          val writing = flags.has(OpenFlag.Write) || flags.has(OpenFlag.Append)

          val descriptorFlags =
            (if flags.has(OpenFlag.Read) then 1 else 0) | (if writing then 2 else 0)

          val pathFlags = follow(!flags.has(OpenFlag.NoFollow))

          try
            val opened =
              directory
              . `open-at`(pathFlags, relative, U32(openFlags.bits), U32(descriptorFlags.bits))
              . call[Wasm.Handle of "descriptor"]()

            val target: Foreign of "descriptor" from Wit = opened

            def content(): Chain[Data] =
              val streamHandle =
                target.`read-via-stream`(U64(0L.bits)).call[Wasm.Handle of "input-stream"]()

              val stream: Foreign of "input-stream" from Wit = streamHandle
              var chunks: List[Data] = Nil

              try
                while true do
                  chunks = stream.`blocking-read`(U64(65536L.bits)).call[Data]() :: chunks
              catch case error: Wasm.Error => ()

              streamHandle.dispose()
              chunks.reverse.to[Chain]

            def write(data: Chain[Data]): Unit =
              val streamHandle =
                if flags.has(OpenFlag.Append)
                then target.`append-via-stream`.call[Wasm.Handle of "output-stream"]()
                else target.`write-via-stream`(U64(0L.bits)).call[Wasm.Handle of "output-stream"]()

              val stream: Foreign of "output-stream" from Wit = streamHandle

              data.each: chunk => stream.`blocking-write-and-flush`(chunk).call[Unit]()

              streamHandle.dispose()

            val handle =
              new Handle:
                def reader()(using Tactic[Truncation.Error]): Chain[Data] = content()
                def writer(data: Chain[Data])(using Emit[Truncation.Error]): Unit = write(data)

                def source()(using Tactic[Truncation.Error])
                :   (zephyrine.Stream[Data] over zephyrine.Credit)^ =

                  zephyrine.Stream(content())

                def intake()(using Emit[Truncation.Error])
                :   zephyrine.Intake[Data] over zephyrine.Credit =

                  turbulence.Sink.buffered((), (_, stream) => write(stream))

            try lambda(handle) finally opened.dispose()
          finally descriptor.dispose()
