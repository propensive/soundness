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
import aperture.*
import contingency.*
import inimitable.*
import prepositional.*
import rudiments.*
import serpentine.*
import spectacular.*
import symbolism.*
import turbulence.*
import vacuous.*
import zephyrine.*

import Io.Error.{Operation, Reason}

object Scratch:
  class ScratchOpenable[filesystem <: Platform: Filesystem, path <: Path on filesystem]
    ( using backend: FilesystemBackend on filesystem, ioError: Tactic[Io.Error] )
  extends Openable:

    type Self = path
    type Form = Scratch
    type Operand = Nothing
    type Result = Directory.Handle { type Under = filesystem }

    def open[grants <: Grant, result]
      ( value: path, mode: Mode granting grants, flags: List[Nothing] )
      ( block: (((Directory.Handle { type Under = filesystem }) & Granting[grants])^) ?=> result )
    :   result =

      if backend.stat(value, true).entry != Directory
      then abort(Io.Error(value, Operation.Open, Reason.IsNotDirectory))

      // A fresh name under `value`: no other scope can denote it, so unlike opening an
      // existing directory, a scratch scope needs no access-register arbitration.
      val name: Text = Uuid()(using capricious.Random.secure).show
      val child: Path on filesystem = value.unsafeChild(name)(using Unsafe)
      backend.createDirectory(child, Unset)

      // An entry which has gone by the time it is reached — deleted by a process which was still
      // finishing its work in the directory as the scope ended — is passed over, not an error.
      def wipe(path: Path on filesystem): Unit = if backend.exists(path, false) then
        if backend.stat(path, false).entry == Directory
        then backend.children(path).each: name => wipe(path.unsafeChild(name)(using Unsafe))

        backend.deleteIfExists(path)

      try
        val handle =
          new Directory.Handle with Granting[grants]:
            type Under = filesystem
            val stem: Path on filesystem = child
            val atoms: Set[Mode] = mode.atoms

        block(using handle)
      finally wipe(child)

  given openable: [filesystem <: Platform: Filesystem, path <: Path on filesystem]
  =>  ( backend: FilesystemBackend on filesystem,
        tactic:  Tactic[Io.Error] )
  =>  ( ScratchOpenable[filesystem, path]^{tactic} ) =
    ScratchOpenable[filesystem, path]

  // The file form: `directory.open[Scratch.File](Read & Write)` creates a fresh, uniquely-named
  // file beneath `directory`, provides its handle for the scope, and deletes it when the scope
  // ends, however it ends. The handle also knows its `path`, for a tool that must be told where
  // the file is: a throwaway index, a fixture. The path is a value, and is not confined to the
  // scope as the handle is; after the scope it names a file which is no longer there.
  trait File

  trait Located[filesystem]:
    val path: Path on filesystem

  class ScratchFileOpenable[filesystem <: Platform: Filesystem, path <: Path on filesystem]
    ( using backend: FilesystemBackend on filesystem, ioError: Tactic[Io.Error], umask: Umask )
  extends Openable:

    type Self = path
    type Form = Scratch.File
    type Operand = OpenFlag
    type Result = Handle & Located[filesystem]

    def open[grants <: Grant, result]
      ( value: path, mode: Mode granting grants, flags: List[OpenFlag] )
      ( block: (((Handle & Located[filesystem]) & Granting[grants])^) ?=> result )
    :   result =

      if backend.stat(value, true).entry != Directory
      then abort(Io.Error(value, Operation.Open, Reason.IsNotDirectory))

      val child: Path on filesystem =
        value.unsafeChild(Uuid()(using capricious.Random.secure).show)(using Unsafe)

      val modeFlags: List[OpenFlag] =
        (if mode.atoms.has(Read) then List(OpenFlag.Read) else Nil) +
          (if mode.atoms.has(Write) then List(OpenFlag.Write) else Nil)

      try
        backend.open(child, OpenFlag.Create :: modeFlags + flags, umask.mode(Umask.fileBits)):
          handle =>
            val located =
              new Handle with Located[filesystem] with Granting[grants]:
                val path: Path on filesystem = child
                def reader()(using Tactic[Truncation.Error]): Chain[Data] = handle.reader()

                def writer(data: Chain[Data])(using Emit[Truncation.Error]): Unit =
                  handle.writer(data)

                def source()(using Tactic[Truncation.Error]): (Stream[Data] over Credit)^ =
                  handle.source()

                def intake()(using Emit[Truncation.Error]): (Intake[Data] over Credit)^ =
                  handle.intake()

            block(using located)
      finally safely(backend.deleteIfExists(child))

  given fileOpenable: [filesystem <: Platform: Filesystem, path <: Path on filesystem]
  =>  ( backend: FilesystemBackend on filesystem,
        tactic:  Tactic[Io.Error],
        umask:   Umask )
  =>  ( ScratchFileOpenable[filesystem, path]^{tactic} ) =
    ScratchFileOpenable[filesystem, path]

// The form for transient working directories: `parent.open[Scratch](Read & Write)` creates a
// fresh, uniquely-named directory beneath `parent`, provides a `Directory.Handle` over it for
// the scope, and deletes it — and everything created within it — when the scope ends, however
// it ends. The lifetime of the directory *is* the scope: the handle cannot leave it, and a path
// on the handle's fresh plane means nothing without the handle. A path on the real filesystem
// is an ordinary value, though, and the handle gives two: its `stem`, and what `resolve` makes
// of a path within it. Either may be kept after the scope, as a scratch file's `path` may, and
// then names something which has been deleted (#2697). That is deliberate: a path is where a
// file would be, and says nothing of whether one is there.
trait Scratch
