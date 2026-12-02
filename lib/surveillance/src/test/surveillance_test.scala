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
package surveillance

import soundness.*

import errorDiagnostics.emptyDiagnostics
import filesystemOptions.createParents
import filesystemOptions.failOnPreexisting
import strategies.throwUnsafely
import systems.javaBaseSystem
import temporaryDirectories.systemTemporaryDirectory

import filesystemBackends.javaBaseFilesystem

object Tests extends Suite("watch", m"Surveillance tests") uses surveillance.Watcher:
  def run(): Unit =
    test(m"Watching a path beneath a nonexistent directory raises a Watch.Error"):
      val target: Path on Local = % / "surveillance-nonexistent-parent-9d3f17" / "child"
      capture[Watch.Error](target.open[Watch]() { () }).reason

    // `check`, not `assert`: the body reaches the global default `Watcher`, a capability, so it
    // runs inline rather than deferred (see `probably.Test`).
    . check(_ == Watch.Error.Reason.Nonexistent)

    test(m"Watching a path whose parent is a regular file raises a Watch.Error"):
      temporaryDirectory[Path on Local].open[Scratch.File](Read & Write): file ?=>
        capture[Watch.Error]((file.path/Uuid()(using capricious.Random.global).show).open[Watch]() { () }).reason

    . check(_ == Watch.Error.Reason.NotDirectory)

    test(m"A scoped watch on an untouched directory yields a terminating, empty stream"):
      temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
        // Before `unregister` stopped the spool this `to(List)` would block forever. The scoped
        // form cannot express a post-scope read (the handle is confined), so this exercises the
        // `Watch` layer directly.
        val watchSet = Watch(List(handle.stem))
        watchSet.unregister()
        watchSet.stream.to[List]

    . check(_ == Nil)

    test(m"The polling watcher reports a newly-created file"):
      given Watcher = watchers.polling(0.05*Second)
      val leaf: Text = Uuid()(using capricious.Random.global).show

      temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
        val directory = handle.stem

        directory.open[Watch](): watcher ?=>
          (directory/leaf).create[File]()

          watcher.stream.head match
            case NewFile(_, file) => file == leaf
            case _                => false

    . assert(_ == true)

    test(m"A batch reports each affected path once"):
      val batch = Watch.Batch(List(NewFile(t"/x", t"a"), Modify(t"/x", t"a"), NewFile(t"/x", t"b")))
      batch.paths[Path on Local]

    . assert(_ == List[Path on Local](% / "x" / "a", % / "x" / "b"))

    // `check`, not `assert`: an `assert` may be deferred to run after the loan has wiped the
    // scratch directory, and `check` always runs inline, within it.
    temporaryDirectory[Path on Local].open[Scratch](Read & Write): handle ?=>
      val burstDirectory = handle.stem

      val leaves: List[Path on Local] =
        List(burstDirectory/Uuid()(using capricious.Random.global).show, burstDirectory/Uuid()(using capricious.Random.global).show, burstDirectory/Uuid()(using capricious.Random.global).show)

      test(m"A burst of creations coalesces into one batch"):
        given Watcher = watchers.polling(0.05*Second)

        burstDirectory.open[Watch](): watcher ?=>
          leaves.each(_.create[File]())
          watcher.batches(0.5*Second).head.let(_.paths[Path on Local].to[Set])

      . check(_ == leaves.to[Set])
