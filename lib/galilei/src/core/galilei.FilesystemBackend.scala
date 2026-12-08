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

import anticipation.*
import contingency.*
import prepositional.*
import serpentine.*
import vacuous.*

// The pluggable low-level filesystem backend for a plane: the complete set of primitive
// operations that galilei's user-facing API is defined in terms of, expressed without reference
// to any platform API. `galilei.jvm` provides the `java.nio` implementation
// (`filesystemBackends.javaBaseFilesystem`); other platforms (e.g. WASI's `wasi:filesystem`) supply
// their own.
//
// Operations that compose several primitives (recursive deletion, copy-into, creating parents)
// live in the user-facing API, not here; an operation a backend cannot support raises an
// `Io.Error` with `Reason.Unsupported` rather than approximating. `dereference` selects whether a
// final-component symlink is followed. Errors are raised as `Io.Error`s, with each backend
// responsible for mapping its native failures (exceptions, error codes) to the common
// `Io.Error.Reason` vocabulary — as informatively as it can.
object FilesystemBackend:
  enum Attribute:
    case Readable, Writable, Executable

  // A file's content mapped into memory, read-only, until `unmap` is called: what a backend's
  // `mapping` answers. The view must not be used after `unmap`; the user-facing `mapped`
  // scope, which calls it, is what guarantees that it is not.
  trait Mapping extends zephyrine.Offheap:
    def unmap(): Unit

  // A file mapped into memory for changing, under an exclusive lock, until `close` is called:
  // what a backend's `holding` answers. As with a `Mapping`, the user-facing `hold` scope
  // is what guarantees that it is not used afterwards.
  trait Hold extends zephyrine.Holding:
    def close(): Unit

trait FilesystemBackend extends Planar:
  // The entry's type, size, timestamps and Unix inode fields, in one read. (`created` is
  // `Unset` on filesystems that do not record creation times; the inode fields where the
  // platform has none.)
  def stat(path: Path on Plane, dereference: Boolean)(using Tactic[Io.Error]): Stat

  // The text a symbolic link points at, exactly as stored: relative links stay relative.
  def linkTarget(path: Path on Plane)(using Tactic[Io.Error]): Text

  // The path as the filesystem knows it: absolute, normalized, every symbolic link in it
  // resolved — `realpath(3)`. The entry must exist.
  def realPath(path: Path on Plane)(using Tactic[Io.Error]): Text

  def exists(path: Path on Plane, dereference: Boolean): Boolean

  // The names (not paths) of the directory's immediate children.
  def children(path: Path on Plane)(using Tactic[Io.Error]): Chain[Text]

  // `mode`, where present, is the exact permission bits the new entry should have — an
  // invocation's umask already applied to the conventional bits (`Umask.mode`) — and a backend
  // whose platform has permission bits sets them on creation; `Unset` leaves the process's
  // own mask to apply, and a platform without POSIX permissions ignores the request.
  def createDirectory(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit
  def createFile(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit
  def createFifo(path: Path on Plane, mode: Optional[Int])(using Tactic[Io.Error]): Unit
  def delete(path: Path on Plane)(using Tactic[Io.Error]): Unit
  def deleteIfExists(path: Path on Plane)(using Tactic[Io.Error]): Unit

  def symlink(link: Path on Plane, target: Path on Plane)(using Tactic[Io.Error]): Unit
  def hardLink(link: Path on Plane, target: Path on Plane)(using Tactic[Io.Error]): Unit

  def copy(source: Path on Plane, destination: Path on Plane, dereference: Boolean)
    ( using Tactic[Io.Error] )
  :   Unit

  def move(source: Path on Plane, destination: Path on Plane, atomic: Boolean, dereference: Boolean)
    ( using Tactic[Io.Error] )
  :   Unit

  // Sets the modification time to the present moment.
  def touch(path: Path on Plane)(using Tactic[Io.Error]): Unit

  def hidden(path: Path on Plane)(using Tactic[Io.Error]): Boolean
  def volume(path: Path on Plane)(using Tactic[Io.Error]): Volume
  def hardLinkCount(path: Path on Plane, dereference: Boolean)(using Tactic[Io.Error]): Int

  // Coarse-grained permission flags on the entry, from the perspective of the current user.
  // These express the *current* model; a richer permissions API can be layered on later without
  // touching the primitives above.
  def attribute(path: Path on Plane, attribute: FilesystemBackend.Attribute): Boolean

  def update(path: Path on Plane, attribute: FilesystemBackend.Attribute, value: Boolean)
    ( using Tactic[Io.Error] )
  :   Unit

  // Opens the entry's content for streaming, applies `lambda` to the open handle, and closes it,
  // whatever the outcome.
  // Scoped positional (random-access) reading (issue #1608): opens the file for reading and
  // passes a positional view, valid for the scope of the call, to `lambda`. Reads are
  // pread-style — each independent of any sequential position, and no whole-file mapping is
  // taken; `mapping`, below, is the zero-copy alternative.
  def expanse[result](path: Path on Plane)(lambda: zephyrine.Expanse^ => result)
    ( using Tactic[Io.Error] )
  :   result

  // Maps the whole of a file into memory, read-only (issue #2471): a `zephyrine.Offheap` whose
  // loads are served from the page cache with no copy, where `expanse`'s reads each copy into
  // a fresh array. The mapping lasts until its `unmap` is called, independently of any open
  // descriptor, and addresses files of any size. A backend with no memory mapping (WASI)
  // raises `Unsupported`.
  def mapping(path: Path on Plane)(using Tactic[Io.Error]): FilesystemBackend.Mapping^

  // As `mapping`, under a shared operating-system lock on the file, which is held until the
  // mapping is unmapped: a reader of a file which its owner changes in place excludes the
  // owner, whose `holding` is `Busy` meanwhile, and is itself `Busy` while an owner has the
  // file. Any number of readers share the lock. A backend which has no such lock maps the
  // file without one.
  def sharing(path: Path on Plane)(using Tactic[Io.Error]): FilesystemBackend.Mapping^ =
    mapping(path)

  // Maps the whole of a file into memory for changing in place, creating it with `mode` if it
  // is not there, and extending it to `reserve` bytes if it is shorter. An exclusive
  // operating-system lock is taken on the file itself, and held until the holding is closed:
  // `Busy` if another holds it. A backend with no writable mapping raises `Unsupported`.
  def holding(path: Path on Plane, reserve: Long, mode: Optional[Int])
    ( using Tactic[Io.Error] )
  :   FilesystemBackend.Hold^

  // Extended (user-defined) attributes (issue #567). Support depends on the storage
  // filesystem, so the typed accessors are gated on the `Attributed` axis marker; at the
  // backend seam the operations are plain, and a backend or filesystem without extended
  // attributes reports `Unsupported`.
  def attributes(path: Path on Plane)(using Tactic[Io.Error]): List[Text]
  def attribute(path: Path on Plane, name: Text)(using Tactic[Io.Error]): Optional[Data]
  def attribute(path: Path on Plane, name: Text, value: Data)(using Tactic[Io.Error]): Unit

  // The entry's identity on its storage device (issue #567). Total, and `Unset` where the
  // platform does not expose it: WASI's `descriptor-stat` carries neither number, and the
  // JVM's `unix` attribute view is absent off POSIX. It is separate from `stat` because the
  // two platforms which cannot answer it are precisely the two for which every other `Stat`
  // field is cheap, so folding it in would make the common call fallible for nothing.
  def identity(path: Path on Plane, dereference: Boolean): Optional[Stat.Identity]

  // Range-scoped positional access (issues #566, #1878): like `expanse`, but the view is a
  // `Slice.Window` confined to `[offset, offset + extent)` — its `size` is the window's,
  // reads are relative to the window's start and clamped to it, and writes store as much as
  // fits and return the count, `pwrite`-style. When `flags` request it, an OS advisory lock
  // over exactly that byte range is held for the scope; a write is only meaningful when
  // `flags` include `OpenFlag.Write`.
  def slice[result]
    ( path: Path on Plane, offset: Long, extent: Long, flags: List[OpenFlag] )
    ( lambda: Slice.Window => result )
    ( using Tactic[Io.Error] )
  :   result

  protected def window(view: zephyrine.Expanse, offset: Long, extent: Long): zephyrine.Expanse =
    new zephyrine.Expanse:
      def size: Long = (view.size - offset).max(0L).min(extent)

      def read(readOffset: Long, length: Int): Data =
        val available = (size - readOffset).max(0L).min(length.toLong).toInt
        view.read(offset + readOffset, available)

  // `mode` applies only when the open creates the file (`Create` or `Exclusive`), as for
  // `createFile`.
  def open[result](path: Path on Plane, flags: List[OpenFlag], mode: Optional[Int])
    ( lambda: Handle => result )
    ( using Tactic[Io.Error] )
  :   result
