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

import java.nio.file as jnf

import scala.caps

import anticipation.*
import aperture.*
import contingency.*
import fulminate.*
import gastronomy.*
import gigantism.Every
import gossamer.*
import inimitable.*
import prepositional.*
import rudiments.*
import serpentine.*
import turbulence.*
import turbulence.Aggregable
import turbulence.Eof
import turbulence.Readable
import turbulence.Writable
import vacuous.*
import Io.Error.Operation
import zephyrine.Stream
import murmuration.to

// `Platform` is the common base of galilei's OS filesystem platform types (`Posix`/`Linux`/`MacOs`/
// `Windows`/`Local`). It exists so that givens placed in its companion — notably the whole-file
// `Readable` instance — are in the implicit scope of every `Path on <platform>`, making
// `path.read` discoverable without an explicit import.
object Platform:
  // Numbers the spare files which this process makes, so that no two have one name.
  private val spares: java.util.concurrent.atomic.AtomicLong =
    java.util.concurrent.atomic.AtomicLong(0L)

  given uuid: [uuid <: Uuid, filesystem <: Platform] => uuid is Admissible on filesystem =
    Admissible.unchecked[uuid, filesystem]

  given uuidNavigable: [uuid <: Uuid, filesystem <: Platform] => uuid is Navigable on filesystem =
    _.text

  // What a path's `checksum` digests. A file contributes its bytes, so its checksum is its
  // content's. A directory contributes its regular files in the order of their paths relative to
  // it, each as its relative path and its content, every part preceded by its length, so that a
  // rename, a move or a change of content changes the digest, two directories holding the same
  // files digest alike wherever they are, and an empty directory has the digest of nothing.
  // Symbolic links are followed, or not, as the `DereferenceSymlinks` in scope decides, which
  // the same policy reads through `descendants`.
  given pathChecksummable: [plane <: Platform: Filesystem, path <: Path on plane]
  =>  ( backend:  FilesystemBackend on plane,
        symlinks: DereferenceSymlinks,
        tactic:   Tactic[Io.Error],
        fdtables: Every[Fdtable] )
  =>  ( (path is Checksummable)^{tactic} ) =
    (digestion, path) =>
      import gossamer.collationComparable, gossamer.collations.codepointCollation
      import rudiments.sortingAlgorithms.timsort
      given TraversalOrder = TraversalOrder.PreOrder

      def part(text: Text): Unit =
        summon[Int is Digestible].digest(digestion, text.length)
        summon[Text is Digestible].digest(digestion, text)

      def content(file: Path on plane): Data =
        Platform.pathReadable[plane, Path on plane, Data].read(file)

      if path.entry() == Directory then
        val prefix: Int = path.encode.length + summon[plane is Filesystem].separator.length

        path.descendants.strict.to[List].order(_.encode).each: file =>
          if file.entry() == File then
            part(file.encode.skip(prefix))
            val bytes: Data = content(file)
            summon[Int is Digestible].digest(digestion, bytes.length)
            digestion.append(bytes)
      else
        digestion.append(content(path))

  // Read a path in its entirety as a single, direct operation: the whole file is read into memory
  // at once, holding no handle and needing no scope — unlike streaming a path, which must be
  // `open`ed and consumed within a scope. The whole `Data` is handed to a `Data is Readable to
  // result`, which decodes it directly when a direct instance exists (e.g. `Text`/`Data`) and
  // otherwise falls back to composing `Streamable` with `Aggregable`. Placing it here (rather than
  // as a `read` extension, which would be ambiguous with turbulence's generic one) makes
  // `path.read[…]` resolve through turbulence's `read` with no extra import for any `Path on …`.
  // A path the fd table governs (`Fdtable`) is read through its descriptor
  // rather than from this process's filesystem.
  // The subject is a bounded type parameter, `path <: Path on plane`, rather than `Path on
  // plane` itself: `Self` is invariant, and a `p"…"` literal or an `.on[…]` has the richer type
  // `Path of … under … on plane`, which would otherwise never match.
  given pathReadable: [plane <: Platform: Filesystem, path <: Path on plane, result]
  =>  ( readable: (Data is Readable to result)^ )
  =>  ( tactic: Tactic[Io.Error], fdtables: Every[Fdtable] )
  =>  ( (path is Readable to result)^{readable, tactic} ) =
    path =>
      val encoded: Text = summon[Path on plane is Encodable in Text].encode(path)

      val bytes: Data = Fdtable.resolve(fdtables, encoded) match
        case descriptor: Fdtable.Descriptor =>
          try
            mitigate:
              case error: Truncation.Error =>
                given Diagnostics = error.diagnostics
                Io.Error(path, Operation.Read, Io.Error.Reason.Physical)

            . protect:
              descriptor.open(List(OpenFlag.Read)): handle =>
                summon[Data is Aggregable by Data].accept(Stream(handle.reader()))
          catch case refusal: Fdtable.Refusal =>
            abort(Io.Error(path, Operation.Read, refusal.reason))

        case _ =>
          path.protect(Operation.Read):
            Array.unsafeFrozen(jnf.Files.readAllBytes(path.nioPath).nn)

      readable.read(bytes)

  // Write a path in its entirety as a single, direct operation, replacing any existing
  // content: the typeclass counterpart of the eager `path.write(...)` extension, so that
  // generic writers — such as the write-back of `open[Tel]` — resolve for any
  // `Path on <platform>` with no import.
  given pathWritable: [plane <: Platform: Filesystem, path <: Path on plane]
  =>  ( tactic: Tactic[Io.Error], fdtables: Every[Fdtable] )
  =>  ( (path is Writable by Data)^{tactic} ) =
    (path, stream) =>
      val bytes: Data = summon[Data is Aggregable by Data].accept(stream)
      val encoded: Text = summon[Path on plane is Encodable in Text].encode(path)

      Fdtable.resolve(fdtables, encoded) match
        case descriptor: Fdtable.Descriptor =>
          try
            mitigate:
              case error: Truncation.Error =>
                given Diagnostics = error.diagnostics
                Io.Error(path, Operation.Write, Io.Error.Reason.Physical)

            . protect:
              descriptor.open(List(OpenFlag.Write)): handle => handle.writer(Chain(bytes))
          catch case refusal: Fdtable.Refusal =>
            abort(Io.Error(path, Operation.Write, refusal.reason))

        case _ =>
          path.protect(Operation.Write)(jnf.Files.write(path.nioPath, Array.unsafeJvm(bytes)))

  // The `Openable` instance for the `File` form. Placed here (rather than in `File`'s
  // companion) so that it is anchored by the *path* type: `path.open[File](...)` resolves with
  // no import, and while `File` is a path's only form, `path.open(...)` can infer it.
  given openable: [filesystem: Filesystem, path <: Path on filesystem]
  =>  ( backend:  FilesystemBackend on filesystem,
        tactic:   Tactic[Io.Error],
        umask:    Umask,
        fdtables: Every[Fdtable] )
  =>  ( FileOpenable[filesystem, path]^{tactic} ) =
    FileOpenable[filesystem, path]

  // A path is `Viewable`: its file is mapped for the length of the block which is lent the
  // view. Anchored here, as the `Openable` instances are, so that a format read in place is
  // opened from a path with no import.
  given viewable: [filesystem: Filesystem, path <: Path on filesystem]
  =>  ( backend: FilesystemBackend on filesystem,
        umask:   Umask,
        tactic:  Tactic[Io.Error] )
  =>  ( (path is zephyrine.Viewable)^{tactic} ) =
    new zephyrine.Viewable:
      type Self = path

      // The file is mapped under a shared lock, for the length of the block: what is read in
      // place from a path may be a file which its owner changes in place, and the lock keeps
      // the two apart. A file which is published by being replaced is read without one, by
      // `observe`.
      def view[result](value: path)(lambda: zephyrine.Offheap^ => result): result =
        val mapping = backend.sharing(value)
        try lambda(mapping) finally mapping.unmap()

      // The file is mapped for changing, under an exclusive lock, for the length of the block.
      override def hold[result](value: path)(lambda: zephyrine.Holding^ => result)
        ( otherwise: => result )
      :   result =

        val holding = backend.holding(value, 0L, umask.mode(Umask.fileBits))
        try lambda(holding) finally holding.close()

      // The holdings to spare are siblings of the file, `.<name>.<n>.spare`, which are
      // deleted when the block ends, as any which an earlier block left behind is first.
      override def rebuild[result](value: path)
        ( lambda: (zephyrine.Holding^, zephyrine.Holding^, zephyrine.Holding^) => result )
        ( otherwise: => result )
      :   result =

        def sibling(): Path on filesystem =
          val name = t".${value.name}.${spares.incrementAndGet()}.spare"

          safely(value.parent).let(_.unsafeChild(name)(using Unsafe))
          . or(abort(Io.Error(value, Operation.Open, Io.Error.Reason.Unsupported)))

        val first = sibling()
        val second = sibling()
        val mode = umask.mode(Umask.fileBits)
        val holding = backend.holding(value, 0L, mode)

        try
          backend.deleteIfExists(first)
          val scratch = backend.holding(first, 0L, mode)

          try
            backend.deleteIfExists(second)
            val spill = backend.holding(second, 0L, mode)

            try lambda(holding, scratch, spill) finally
              try spill.close() finally backend.deleteIfExists(second)
          finally
            try scratch.close() finally backend.deleteIfExists(first)
        finally holding.close()

  // The `Openable` instance for the `Directory` form: anchored here for the same reason as
  // the `File` instance above. With both in scope, a bare `path.open(...)` is ambiguous, and
  // the form must be stated: `path.open[File](...)` or `path.open[Directory](...)`.
  given directoryOpenable: [filesystem <: Platform: Filesystem, path <: Path on filesystem]
  =>  ( backend: FilesystemBackend on filesystem,
        tactic:  Tactic[Io.Error] )
  =>  ( Directory.Openable[filesystem, path]^{tactic} ) =
    Directory.Openable[filesystem, path]

  // The `Creatable` instances for filesystem entries, anchored here for the same reason as
  // the `Openable` instances above: resolvable, with the form inferred where unique, from
  // any `Path on <platform>` with no import.
  inline given directoryCreatable: [filesystem <: Platform: Filesystem, path <: Path on filesystem]
  =>  ( backend:  FilesystemBackend on filesystem,
        tactic:   Tactic[Io.Error],
        loggable: (Io.Event is Loggable)^,
        umask:    Umask )
  =>  ( Creation.DirectoryCreatable[filesystem, path]^{tactic, loggable} ) =
    Creation.DirectoryCreatable[filesystem, path](Creation.policy[filesystem])

  inline given fileCreatable: [filesystem <: Platform: Filesystem, path <: Path on filesystem]
  =>  ( backend:  FilesystemBackend on filesystem,
        tactic:   Tactic[Io.Error],
        loggable: (Io.Event is Loggable)^,
        umask:    Umask )
  =>  ( Creation.FileCreatable[filesystem, path]^{tactic, loggable} ) =
    Creation.FileCreatable[filesystem, path](Creation.policy[filesystem])

  inline given fifoCreatable: [filesystem <: Platform: Filesystem, path <: Path on filesystem]
  =>  ( backend:  FilesystemBackend on filesystem,
        tactic:   Tactic[Io.Error],
        loggable: (Io.Event is Loggable)^,
        umask:    Umask )
  =>  ( Creation.FifoCreatable[filesystem, path]^{tactic, loggable} ) =
    Creation.FifoCreatable[filesystem, path](Creation.policy[filesystem])

  // Opening `Eof(path)` opens the file's content for appending: the instance prepends the
  // `Append` flag and delegates to the file's own instance. Named capturing evidence and an
  // honest result: the instance retains `openable`, which a pure context bound cannot accept.
  given eof: [file]
  =>  ( openable: (file is Openable in File by OpenFlag)^ )
  =>  ( ((Eof[file] is Openable in File by OpenFlag) { type Result = openable.Result })
        ^{openable, caps.any} ) =

    new Openable:
      type Self = Eof[file]
      type Form = File
      type Operand = OpenFlag
      type Result = openable.Result

      def open[grants <: Grant, result]
        ( value: Eof[file], mode: Mode granting grants, flags: List[OpenFlag] )
        ( block: ((openable.Result & Granting[grants])^) ?=> result )
      :   result =

        openable.open(value.file, mode, OpenFlag.Append :: flags)(block)

// Pure: platforms are phantom plane markers, so capture checking never freshens them
// (keeping `=:=`-based plane unification exact through the `soundness` export aliases).
trait Platform extends caps.Pure
