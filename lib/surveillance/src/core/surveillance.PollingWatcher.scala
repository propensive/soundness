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

import java.nio.file as jnf

import scala.caps

import anticipation.*
import contingency.*
import denominative.*
import nomenclature.n
import parasite.*, threads.platformThreads, Async.nominative
import prepositional.*
import rudiments.*
import spectacular.*
import turbulence.*
import vacuous.*
import murmuration.to

// The polling backend detects changes by snapshotting each watched directory's entries (their
// kind, modification time and size) on a fixed interval and diffing successive snapshots. It needs
// no operating-system filewatching support, at the cost of latency bounded by the interval and the
// inability to observe changes that leave size and modification time unchanged. A single background
// task per registration does the scanning; cancelling the registration interrupts it.
class PollingWatcher[duration: Abstractable across Durations to Long](interval: duration)
extends Watcher uses parasite.unsupervised:

  import probates.awaitProbate

  private case class Entry(directory: Boolean, modified: Long, size: Long) derives Discernible

  private def scan(directory: jnf.Path, filter: Text -> Boolean): Map[Text, Entry] =
    Optional(directory.toFile.nn.listFiles()).let: files =>
      Array.unsafeFrozen(files).to[List].bind: file =>
        val entry = file.nn
        val name = entry.getName.nn.tt

        if filter(name)
        then List(name -> Entry(entry.isDirectory, entry.lastModified, entry.length))
        else List()

      . to[Map]

    . or(Map())

  private def diff
    ( directory: jnf.Path,
      previous:  Map[Text, Entry],
      current:   Map[Text, Entry],
      spool:     Relay[Watch.Event] )
  :   Unit =

    val base = pathText(directory)

    current.each: (name, entry) =>
      previous(name) match
        case last: Entry =>
          if !entry.directory && last != entry then spool.put(Watch.Event.Modify(base, name))

        case _ =>
          if entry.directory then spool.put(Watch.Event.NewDirectory(base, name))
          else spool.put(Watch.Event.NewFile(base, name))

    previous.each: (name, _) =>
      if !current.defines(name) then spool.put(Watch.Event.Delete(base, name))

  def watch(directories: Map[jnf.Path, Text -> Boolean], spool: Relay[Watch.Event])
    ( using Tactic[Watch.Error] )
  :   Watcher.Registration^ =

    directories.each: (directory, _) =>
      val file = directory.toFile.nn

      if !file.exists then abort(Watch.Error(Watch.Error.Reason.Nonexistent))
      else if !file.isDirectory then abort(Watch.Error(Watch.Error.Reason.NotDirectory))

    val snapshots: Registry.Shared[jnf.Path, Map[Text, Entry]] = Registry.Shared()

    directories.each: (directory, filter) =>
      val first = scan(directory, filter)
      snapshots(_(directory) = first)

    // The poll task lives as long as the registration, not as long as any block, so — like
    // `JavaBaseWatcher`'s — it is started under the orphan monitor, and the registration's
    // `cancel` ends it. Its handle is sealed per the pure-façade convention (D6).
    import unsupervised.orphanMonitor

    val async: Task[Unit] & Cancellable =
      // [registry-lifetime] poll task handle held for registration lifetime
      caps.unsafe.unsafeAssumePure:
        task(n"surveillance-poll"):
          try
            while true do
              snooze(interval)

              directories.each: (directory, filter) =>
                val current = scan(directory, filter)
                diff(directory, snapshots(_.at(directory)).or(Map()), current, spool)
                snapshots(_(directory) = current)

          catch case _: InterruptedException => ()

          relent()

    Registration(async)

  private class Registration(async: Optional[Task[Unit] & Cancellable])
  extends Watcher.Registration:

    def cancel(): Unit = async.let(_.cancel())
