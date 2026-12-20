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

import java.io as ji
import java.nio.channels as jnc
import java.nio.file as jnf
import java.nio.file.attribute as jnfa

import anticipation.*
import contingency.*
import gossamer.*
import murmuration.{has, filter, foreach, sweep}
import prepositional.*
import serpentine.*
import symbolism.*
import turbulence.*
import vacuous.*
import Io.Error.{Operation, Reason}

package filesystemBackends:
  given javaBaseFilesystem: [plane: Filesystem] => FilesystemBackend on plane =
    new FilesystemBackend:
      type Plane = plane

      private def javaPath(path: Path on Plane): jnf.Path =
        jnf.Path.of(Path.encodable.encode(path).s).nn

      // The text of a file's real path: it is absolute, so its generic text is the path as it
      // stands.
      private def realText(path: jnf.Path): Text =
        import anticipation.pathInterfaces.javaNioPath
        path.toRealPath().nn.generic

      private def dereferenceOptions(dereference: Boolean): List[jnf.LinkOption] =
        if dereference then Nil else List(jnf.LinkOption.NOFOLLOW_LINKS)

      // Maps `java.nio`'s failure exceptions onto the common `Reason` vocabulary, as informatively
      // as their types (and, for `FileSystemException`, their `getReason` texts) permit.
      private def protect[result](path: Path on Plane, operation: Operation)(block: => result)
        ( using Tactic[Io.Error] )
      :   result =

        import Reason.*

        def filesystemReason(error: jnf.FileSystemException): Reason =
          val message = Optional(error.getReason).let(_.tt.lower).or(t"")

          if message.contains(t"not a directory") then IsNotDirectory
          else if message.contains(t"is a directory") then IsDirectory
          else if message.contains(t"cross-device") || message.contains(t"different disk")
          then NotSameVolume
          else if message.contains(t"too many links") then TooManyLinks
          else if message.contains(t"name too long") then NameTooLong
          else if message.contains(t"quota") then QuotaExceeded
          else if message.contains(t"no space") then StorageFull
          else if message.contains(t"read-only") then ReadOnly
          else if message.contains(t"busy") then Busy
          else if message.contains(t"operation not permitted") then PermissionDenied
          else Unsupported

        def fail(reason: Reason): Nothing = abort(Io.Error(path, operation, reason))

        try block catch
          case break: boundary.Break[?]               => throw break
          case _: jnf.NoSuchFileException             => fail(Nonexistent)
          case _: jnf.FileAlreadyExistsException      => fail(AlreadyExists)
          case _: jnf.DirectoryNotEmptyException      => fail(DirectoryNotEmpty)
          case _: jnf.AccessDeniedException           => fail(PermissionDenied)
          case _: jnf.NotDirectoryException           => fail(IsNotDirectory)
          case _: jnf.AtomicMoveNotSupportedException => fail(Unsupported)
          case _: SecurityException                   => fail(PermissionDenied)
          case _: jnf.FileSystemLoopException         => fail(Cycle)
          case error: ji.InterruptedIOException       => fail(Interrupted)
          case error: jnf.FileSystemException         => fail(filesystemReason(error))
          case error: ji.IOException                  => fail(Physical)
          case other                                  => fail(Unsupported)

      def stat(path: Path on Plane, dereference: Boolean)(using Tactic[Io.Error]): Stat =
        protect(path, Operation.Metadata):
          val options = dereferenceOptions(dereference)

          val attributes =
            jnf.Files.readAttributes(javaPath(path), classOf[jnfa.BasicFileAttributes], options*)
            . nn

          // The `unix` attribute view is absent on Windows and on some mounted filesystems; its
          // fields are then `Unset`, and an entry that is neither file, directory nor link
          // cannot be told apart from a file.
          def unixInt(name: String): Optional[Int] =
            try jnf.Files.getAttribute(javaPath(path), name, options*).nn.absolve match
              case value: java.lang.Integer => value.intValue
              case _                        => Unset
            catch case _: Exception => Unset

          def unixLong(name: String): Optional[Long] =
            try jnf.Files.getAttribute(javaPath(path), name, options*).nn.absolve match
              case value: java.lang.Long    => value.longValue
              case value: java.lang.Integer => value.longValue
              case _                        => Unset
            catch case _: Exception => Unset

          val mode: Optional[Int] = unixInt("unix:mode")

          val entry: Entry =
            if attributes.isSymbolicLink then Symlink
            else if attributes.isRegularFile then File
            else if attributes.isDirectory then Directory
            else mode.lay(File): mode =>
              (mode & 61440) match
                case  4096 => Fifo
                case  8192 => CharDevice
                case 24576 => BlockDevice
                case 49152 => Sock
                case _     => File

          val created: Optional[Long] =
            val time = attributes.creationTime().nn.toInstant.nn.toEpochMilli
            if time == 0L then Unset else time

          Stat
            ( entry,
              attributes.size(),
              attributes.lastModifiedTime().nn.toInstant.nn.toEpochMilli,
              attributes.lastAccessTime().nn.toInstant.nn.toEpochMilli,
              created,
              mode,
              unixInt("unix:uid"),
              unixInt("unix:gid"),
              unixLong("unix:rdev") )

      def linkTarget(path: Path on Plane)(using Tactic[Io.Error]): Text =
        protect(path, Operation.Metadata):
          pathText(jnf.Files.readSymbolicLink(javaPath(path)).nn)

      def realPath(path: Path on Plane)(using Tactic[Io.Error]): Text =
        protect(path, Operation.Metadata):
          realText(javaPath(path))

      def exists(path: Path on Plane, dereference: Boolean): Boolean =
        jnf.Files.exists(javaPath(path), dereferenceOptions(dereference)*)

      def children(path: Path on Plane)(using Tactic[Io.Error]): Chain[Text] =
        protect(path, Operation.Read):
          if !jnf.Files.isDirectory(javaPath(path)) then Chain()
          else
            // `Files.list` holds the directory's file descriptor until the stream is
            // closed — exhausting its iterator does not release it, and a `Chain` would
            // defer even that — so the names are materialized strictly and the stream
            // closed before returning. Left unclosed, each directory listed leaks a
            // descriptor until its stream is garbage-collected, which a low-allocation
            // process may never do: a long traversal-heavy run then exhausts the process's
            // file-descriptor limit.
            val stream = jnf.Files.list(javaPath(path)).nn

            try
              stream.iterator().nn.asScala
              . map(_.getFileName.nn)
              . map(pathText(_))
              . toList
              . to(Chain)
            finally stream.close()

      // Whether the default filesystem has POSIX permission bits at all (it does not on
      // Windows), in which case a requested mode is ignored.
      private lazy val posix: Boolean =
        jnf.FileSystems.getDefault.nn.supportedFileAttributeViews.nn.contains("posix")

      private def permissions(mode: Int): java.util.Set[jnfa.PosixFilePermission] =
        val set = java.util.HashSet[jnfa.PosixFilePermission]()
        val all = jnfa.PosixFilePermission.values.nn

        // `PosixFilePermission`'s declaration order is owner, group, others, each read, write,
        // execute: the bit order of the mode, from the most significant bit down.
        for i <- 0 until 9 do if (mode & (1 << (8 - i))) != 0 then set.add(all(i).nn)
        set

      // The mode is requested at creation, so the entry never exists more permissive than
      // asked; the process's own mask is applied on top by the operating system, which cannot
      // be disabled, so the exact bits are set afterwards — which can only widen what
      // creation withheld, never widen beyond the request.
      private def attributes(mode: Optional[Int]): Array[jnfa.FileAttribute[?]] =
        mode.let: mode =>
          if posix then
            Array[jnfa.FileAttribute[?]]
              ( jnfa.PosixFilePermissions.asFileAttribute(permissions(mode)).nn )
          else
            Array[jnfa.FileAttribute[?]]()

        . or(Array[jnfa.FileAttribute[?]]())

      private def apply(path: Path on Plane, mode: Optional[Int]): Unit =
        mode.let: mode =>
          if posix then jnf.Files.setPosixFilePermissions(javaPath(path), permissions(mode))

      def createDirectory(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit =
        protect(path, Operation.Create):
          jnf.Files.createDirectory(javaPath(path), attributes(mode)*)
          apply(path, mode)

      def createFile(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit =
        protect(path, Operation.Create):
          jnf.Files.createFile(javaPath(path), attributes(mode)*)
          apply(path, mode)

      def createFifo(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit =
        protect(path, Operation.Create):
          val command = java.util.ArrayList[String]()
          command.add("mkfifo")

          mode.let: mode =>
            command.add("-m")
            command.add(Integer.toOctalString(mode).nn)

          command.add(Path.encodable.encode(path).s)
          val process = new ProcessBuilder(command).start().nn

          if process.waitFor() != 0 then abort(Io.Error(path, Operation.Create, Reason.Unsupported))

      def delete(path: Path on Plane)(using Tactic[Io.Error]): Unit =
        protect(path, Operation.Delete)(jnf.Files.delete(javaPath(path)))

      def deleteIfExists(path: Path on Plane)(using Tactic[Io.Error]): Unit =
        protect(path, Operation.Delete)(jnf.Files.deleteIfExists(javaPath(path)))

      def symlink(link: Path on Plane, target: Path on Plane)(using Tactic[Io.Error]): Unit =
        protect(link, Operation.Create):
          jnf.Files.createSymbolicLink(javaPath(link), javaPath(target))

      def hardLink(link: Path on Plane, target: Path on Plane)(using Tactic[Io.Error]): Unit =
        protect(link, Operation.Create)(jnf.Files.createLink(javaPath(link), javaPath(target)))

      def copy(source: Path on Plane, destination: Path on Plane, dereference: Boolean)
        ( using Tactic[Io.Error] )
      :   Unit =

        protect(source, Operation.Copy):
          jnf.Files.copy(javaPath(source), javaPath(destination), dereferenceOptions(dereference)*)

      def move
        ( source:      Path on Plane,
          destination: Path on Plane,
          atomic:      Boolean,
          dereference: Boolean )
        ( using Tactic[Io.Error] )
      :   Unit =

        protect(source, Operation.Move):
          val atomically: List[jnf.CopyOption] =
            if atomic then List(jnf.StandardCopyOption.ATOMIC_MOVE) else Nil

          val options: List[jnf.CopyOption] = dereferenceOptions(dereference) + atomically

          jnf.Files.move(javaPath(source), javaPath(destination), options*)

      def touch(path: Path on Plane)(using Tactic[Io.Error]): Unit =
        protect(path, Operation.Metadata):
          jnf.Files.setLastModifiedTime
            ( javaPath(path),
              jnfa.FileTime.fromMillis(java.lang.System.currentTimeMillis) )

      def hidden(path: Path on Plane)(using Tactic[Io.Error]): Boolean =
        protect(path, Operation.Metadata)(jnf.Files.isHidden(javaPath(path)))

      def volume(path: Path on Plane)(using Tactic[Io.Error]): Volume =
        protect(path, Operation.Metadata):
          val fileStore = jnf.Files.getFileStore(javaPath(path)).nn
          Volume(fileStore.name.nn.tt, fileStore.`type`.nn.tt)

      def hardLinkCount(path: Path on Plane, dereference: Boolean)(using Tactic[Io.Error]): Int =
        protect(path, Operation.Metadata):
          jnf.Files.getAttribute(javaPath(path), "unix:nlink", dereferenceOptions(dereference)*)
          . nn.absolve match
            case count: Int => count

      def attribute(path: Path on Plane, attribute: FilesystemBackend.Attribute): Boolean =
        attribute match
          case FilesystemBackend.Attribute.Readable   => jnf.Files.isReadable(javaPath(path))
          case FilesystemBackend.Attribute.Writable   => jnf.Files.isWritable(javaPath(path))
          case FilesystemBackend.Attribute.Executable => jnf.Files.isExecutable(javaPath(path))

      def update(path: Path on Plane, attribute: FilesystemBackend.Attribute, value: Boolean)
        ( using Tactic[Io.Error] )
      :   Unit =

        protect(path, Operation.Metadata):
          val file = javaPath(path).toFile.nn

          val success = attribute match
            case FilesystemBackend.Attribute.Readable   => file.setReadable(value)
            case FilesystemBackend.Attribute.Writable   => file.setWritable(value)
            case FilesystemBackend.Attribute.Executable => file.setExecutable(value)

          if !success then abort(Io.Error(path, Operation.Metadata, Reason.PermissionDenied))

      def expanse[result](path: Path on Plane)(lambda: zephyrine.Expanse => result)
        ( using Tactic[Io.Error] )
      :   result =

        val channel = protect(path, Operation.Open):
          val optionSet = java.util.HashSet[jnf.OpenOption]()
          optionSet.add(jnf.StandardOpenOption.READ)
          jnc.FileChannel.open(javaPath(path), optionSet).nn

        try
          val view = new zephyrine.Expanse:
            def size: Long = channel.size

            // A read overlapping the end of the file returns the bytes which exist.
            def read(offset: Long, length: Int): Data =
              val buffer = java.nio.ByteBuffer.allocate(length).nn
              var position = offset
              var count = 0

              while count >= 0 && buffer.hasRemaining do
                count = channel.read(buffer, position)
                if count > 0 then position += count

              val filled = buffer.position
              val array = Array.allocate[Byte](filled)
              buffer.flip()
              buffer.get(array.raw, 0, filled)
              Array.freeze(array)

          lambda(view)
        finally channel.close()

      def mapping(path: Path on Plane)(using Tactic[Io.Error]): FilesystemBackend.Mapping =
        protect(path, Operation.Open):
          val optionSet = java.util.HashSet[jnf.OpenOption]()
          optionSet.add(jnf.StandardOpenOption.READ)
          val channel = jnc.FileChannel.open(javaPath(path), optionSet).nn

          // The mapping outlives the channel, which is needed only to establish it. A shared
          // arena, since a read-only view may be loaded from any thread.
          try
            val arena = java.lang.foreign.Arena.ofShared().nn

            rescind(arena.close()):
              val mode = jnc.FileChannel.MapMode.READ_ONLY.nn
              val segment = channel.map(mode, 0L, channel.size, arena).nn
              new SegmentMapping(arena, segment.asReadOnly.nn)
          finally channel.close()

      override def sharing(path: Path on Plane)(using Tactic[Io.Error])
      :   FilesystemBackend.Mapping =

        protect(path, Operation.Open):
          val file = javaPath(path)
          val key = realText(file).s

          SharedLocks.acquire(key, file) match
            case None =>
              abort(Io.Error(path, Operation.Open, Reason.Busy))

            case Some(channel) =>
              rescind(SharedLocks.release(key)):
                val arena = java.lang.foreign.Arena.ofShared().nn

                rescind(arena.close()):
                  val mode = jnc.FileChannel.MapMode.READ_ONLY.nn
                  val segment = channel.map(mode, 0L, channel.size, arena).nn
                  new SegmentMapping(arena, segment.asReadOnly.nn, () => SharedLocks.release(key))

      def holding(path: Path on Plane, reserve: Long, mode: Optional[Int])
        ( using Tactic[Io.Error] )
      :   FilesystemBackend.Hold =

        protect(path, Operation.Open):
          val optionSet = java.util.HashSet[jnf.OpenOption]()
          optionSet.add(jnf.StandardOpenOption.READ)
          optionSet.add(jnf.StandardOpenOption.WRITE)
          optionSet.add(jnf.StandardOpenOption.CREATE)
          val created = !jnf.Files.exists(javaPath(path))
          val channel = jnc.FileChannel.open(javaPath(path), optionSet).nn
          if created then apply(path, mode)

          // One owner at a time: another process which holds the lock, or another scope of
          // this one, is `Busy`.
          val lock: Option[jnc.FileLock] =
            try Option(channel.tryLock()) catch
              case _: jnc.OverlappingFileLockException => None

          lock match
            case None =>
              channel.close()
              abort(Io.Error(path, Operation.Open, Reason.Busy))

            case Some(held) =>
              rescind(try held.release() finally channel.close()):
                if channel.size < reserve
                then channel.write(java.nio.ByteBuffer.wrap(scala.Array[Byte](0)).nn, reserve - 1)

                val arena = java.lang.foreign.Arena.ofShared().nn

                rescind(arena.close()):
                  val mapMode = jnc.FileChannel.MapMode.READ_WRITE.nn
                  val mapping = channel.map(mapMode, 0L, channel.size, arena).nn
                  new SegmentHolding(channel, held, arena, mapping)

      private def attributeView(path: Path on Plane)(using Tactic[Io.Error])
      :   jnf.attribute.UserDefinedFileAttributeView =

        Optional(jnf.Files.getFileAttributeView
            ( javaPath(path), classOf[jnf.attribute.UserDefinedFileAttributeView] ))

        . or(abort(Io.Error(path, Operation.Metadata, Reason.Unsupported)))

      def attributes(path: Path on Plane)(using Tactic[Io.Error]): List[Text] =
        protect(path, Operation.Metadata):
          val view = attributeView(path)
          scala.List.from(view.list().nn.iterator().nn.asScala).map(_.nn.tt).to(List)

      def attribute(path: Path on Plane, name: Text)(using Tactic[Io.Error]): Optional[Data] =
        protect(path, Operation.Metadata):
          val view = attributeView(path)

          if !view.list().nn.contains(name.s) then Unset else
            val buffer = java.nio.ByteBuffer.allocate(view.size(name.s)).nn
            view.read(name.s, buffer)
            buffer.flip()
            val array = Array.allocate[Byte](buffer.remaining)
            buffer.get(array.raw, 0, buffer.remaining)
            Array.freeze(array)

      def attribute(path: Path on Plane, name: Text, value: Data)(using Tactic[Io.Error]): Unit =
        protect(path, Operation.Metadata):
          attributeView(path).write(name.s, java.nio.ByteBuffer.wrap(Array.unsafeJvm(value)))
          ()

      // Read through the `unix` attribute view rather than `BasicFileAttributes#fileKey`, whose
      // `UnixFileKey` exposes the same two numbers only through its `toString`.
      def identity(path: Path on Plane, dereference: Boolean): Optional[Stat.Identity] =
        val options = dereferenceOptions(dereference)

        try
          val device = jnf.Files.getAttribute(javaPath(path), "unix:dev", options*).nn.absolve
          val inode = jnf.Files.getAttribute(javaPath(path), "unix:ino", options*).nn.absolve

          (device, inode) match
            case (device: Long, inode: Long) => Stat.Identity(device, inode)
            case _                           => Unset

        catch case _: Exception => Unset

      def slice[result]
        ( path: Path on Plane, offset: Long, extent: Long, flags: List[OpenFlag] )
        ( lambda: Slice.Window => result )
        ( using Tactic[Io.Error] )
      :   result =

        // A writable channel is needed for writes through the window, and for an exclusive
        // range lock — degrading, like whole-file locking on a read-only open, to a
        // read-only channel and a *shared* OS lock where the file cannot be opened
        // writable; the register still provides in-process exclusivity.
        var writable =
          flags.has(OpenFlag.Lock) || flags.has(OpenFlag.Write)

        val channel = protect(path, Operation.Open):
          val optionSet = java.util.HashSet[jnf.OpenOption]()
          optionSet.add(jnf.StandardOpenOption.READ)
          if writable then optionSet.add(jnf.StandardOpenOption.WRITE)

          try jnc.FileChannel.open(javaPath(path), optionSet).nn
          catch case error: Exception =>
            import scala.unsafeExceptions.canThrowAny

            if !writable then throw error else
              writable = false
              optionSet.remove(jnf.StandardOpenOption.WRITE)
              jnc.FileChannel.open(javaPath(path), optionSet).nn

        try
          val shared = flags.has(OpenFlag.LockShared) || !writable
          val await = flags.has(OpenFlag.Await)

          val lock =
            if flags.has(OpenFlag.Lock) || flags.has(OpenFlag.LockShared)
            then
              // As for whole-file locks: an in-JVM shared overlap is benign, since the
              // register has already admitted this open.
              try Option:
                if await then channel.lock(offset, extent, shared).nn
                else channel.tryLock(offset, extent, shared).nn
              catch case _: jnc.OverlappingFileLockException => if shared then Some(null) else None
            else
              Some(null)

          if lock.isEmpty then abort(Io.Error(path, Operation.Open, Reason.Busy))

          try
            val view = new Slice.Window:
              def size: Long = (channel.size - offset).max(0L).min(extent)

              def readFrom(readOffset: Long, length: Int): Data =
                val available = (extent - readOffset).max(0L).min(length.toLong).toInt
                val buffer = java.nio.ByteBuffer.allocate(available).nn
                var position = offset + readOffset
                var count = 0

                while count >= 0 && buffer.hasRemaining do
                  count = channel.read(buffer, position)
                  if count > 0 then position += count

                val filled = buffer.position
                val array = Array.allocate[Byte](filled)
                buffer.flip()
                buffer.get(array.raw, 0, filled)
                Array.freeze(array)

              def writeTo(writeOffset: Long, data: Data): Int =
                if writeOffset >= extent then 0 else
                  val available = (extent - writeOffset).min(data.length.toLong).toInt
                  val buffer = java.nio.ByteBuffer.wrap(Array.unsafeJvm(data), 0, available).nn
                  var position = offset + writeOffset

                  while buffer.hasRemaining do position += channel.write(buffer, position)

                  available

            lambda(view)
          finally lock.foreach: held =>
            if held != null then
              try held.release() catch case _: jnc.ClosedChannelException => ()
        finally channel.close()

      def open[result](path: Path on Plane, flags: List[OpenFlag], mode: Optional[Int])
        ( lambda: Handle => result )
        ( using Tactic[Io.Error] )
      :   result =

        // The mode applies only when this open creates the file.
        val creating: Boolean =
          (flags.has(OpenFlag.Create) || flags.has(OpenFlag.Exclusive)) &&
            !jnf.Files.exists(javaPath(path), jnf.LinkOption.NOFOLLOW_LINKS)

        // Every option is a constant of one of the JDK's enumerations, and is itself.
        given openOption: (jnf.OpenOption is Discernible) =
          scala.Universal.cast[jnf.OpenOption is Discernible]
            ( proscenium.equalities.identityEquality[AnyRef] )

        // `Lock`, `LockShared` and `Await` have no `OpenOption`, so they are swept away.
        val options: List[jnf.OpenOption] = flags.sweep[jnf.OpenOption, List[jnf.OpenOption]]:
          case OpenFlag.Read      => jnf.StandardOpenOption.READ
          case OpenFlag.Write     => jnf.StandardOpenOption.WRITE
          case OpenFlag.Append    => jnf.StandardOpenOption.APPEND
          case OpenFlag.Create    => jnf.StandardOpenOption.CREATE
          case OpenFlag.Exclusive => jnf.StandardOpenOption.CREATE_NEW
          case OpenFlag.Truncate  => jnf.StandardOpenOption.TRUNCATE_EXISTING
          case OpenFlag.Sync      => jnf.StandardOpenOption.SYNC
          case OpenFlag.Dsync     => jnf.StandardOpenOption.DSYNC
          case OpenFlag.NoFollow  => jnf.LinkOption.NOFOLLOW_LINKS

        // `READ` and `APPEND` cannot be combined on a `FileChannel`.
        val appending = options.has(jnf.StandardOpenOption.APPEND)

        val options2 =
          if appending && options.has(jnf.StandardOpenOption.READ)
          then options.filter(_ != jnf.StandardOpenOption.READ)
          else options

        val channel =
          protect(path, Operation.Open):
            val optionSet = java.util.HashSet[jnf.OpenOption]()

            options2.foreach: option =>
              optionSet.add(option)
              ()

            val channel =
              jnc.FileChannel
              . open(javaPath(path), optionSet, attributes(if creating then mode else Unset)*)
              . nn

            if creating then apply(path, mode)
            channel

        try
          // The advisory lock for the duration of the open (issue #566): exclusive when the
          // channel is writable; a read-only channel cannot take an exclusive lock, so a
          // shared lock is taken instead — in-process exclusivity is already arbitrated by
          // the access register, and a shared lock still excludes any cross-process
          // exclusive locker.
          val lock =
            if flags.has(OpenFlag.Lock) || flags.has(OpenFlag.LockShared)
            then
              val writable = options2.has(jnf.StandardOpenOption.WRITE) || appending
              val shared = flags.has(OpenFlag.LockShared) || !writable

              val await = flags.has(OpenFlag.Await)

              // An overlapping lock held by this JVM throws even when both are shared; the
              // register has already admitted this open, and the first holder's OS lock
              // covers the cross-process case, so a shared overlap is benign. With `Await`,
              // the blocking variants wait for the cross-process lock instead of failing.
              try Option:
                if shared then
                  if await then channel.lock(0L, Long.MaxValue, true).nn
                  else channel.tryLock(0L, Long.MaxValue, true).nn
                else if await then
                  channel.lock().nn
                else
                  channel.tryLock().nn
              catch case _: jnc.OverlappingFileLockException => if shared then Some(null) else None
            else
              Some(null)

          if lock.isEmpty then abort(Io.Error(path, Operation.Open, Reason.Busy))

          try
            lambda:
              new Handle:
                def reader()(using Tactic[Truncation.Error]): Chain[Data] =
                  zephyrine.chain(Streamable.channel.stream(channel))

                def writer(data: Chain[Data])(using Emit[Truncation.Error]): Unit =
                  Writable.channel.write(channel, zephyrine.Stream(data))

                def source()(using Tactic[Truncation.Error])
                :   zephyrine.Stream[Data] over zephyrine.Credit =

                  Streamable.channel.stream(channel)

                def intake()(using Emit[Truncation.Error])
                :   zephyrine.Intake[Data] over zephyrine.Credit =

                  Sink.channel.intake(channel)
          finally lock.foreach: held =>
            // Closing the channel already releases the lock, and a fully-consumed stream
            // closes the channel itself, so release after that is a no-op.
            if held != null then
              try held.release() catch case _: jnc.ClosedChannelException => ()
        finally channel.close()
