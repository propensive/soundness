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

import java.io as ji
import java.nio.file as jnf, jnf.StandardWatchEventKinds.*

import scala.caps
import scala.collection.mutable as scm

import anticipation.*
import contingency.*
import denominative.*
import nomenclature.n
import parasite.*, threads.platformThreads, Async.nominative
import rudiments.*
import spectacular.*
import turbulence.*
import vacuous.*

// The native backend wraps the operating system's filewatching service (`java.nio.file
// .WatchService`). A single service and a single polling thread are shared across every
// registration; keys are reference-counted so the service is closed only once nothing is being
// watched.
object JavaBaseWatcher extends Watcher uses parasite.unsupervised:
  private case class WatchService
    (watchService: jnf.WatchService, pollLoop: Loop^{}) uses parasite.unsupervised:
    import probates.awaitProbate

    def stop(): Unit =
      pollLoop.stop()
      try watchService.close() catch case _: ji.IOException => ()

    // The poll task lives as long as the service, not as long as any block, so it has no
    // supervision scope to belong to: it is started under the orphan monitor, and `stop` ends
    // it. Its handle is sealed, per the pure-façade convention (D6 ruling).
    val async: Optional[Task[Unit]] =
      import unsupervised.orphanMonitor
      // [registry-lifetime] poll task handle held for registry lifetime
      safely(caps.unsafe.unsafeAssumePure(task(n"surveillance")(pollLoop.run())))

  private val serviceMutex: Mutex = Mutex()
  private val watchesMutex: Mutex = Mutex()
  // [synchronized] volatile WatchService var in watcher
  @volatile @scala.caps.unsafe.untrackedCaptures
  private var serviceValue: Optional[WatchService^{parasite.unsupervised}] = Unset

  private def service: WatchService^{parasite.unsupervised} = serviceValue.or:
    serviceMutex:
      serviceValue.or:
        jnf.FileSystems.getDefault.nn.newWatchService().nn.pipe: watchService =>
          WatchService(watchService, pollLoop(watchService)).tap: service => serviceValue = service

  // Deliberately stdlib: `PathWatch` elements capture the spool, and capture-carrying
  // elements do not flow through the opaque `Set` combinators (boxing).
  private val watches: scm.HashMap[jnf.WatchKey, scala.collection.immutable.Set[PathWatch]] =
    scm.HashMap()

  private def pollLoop(service: jnf.WatchService): Loop^{} = loop:
    try
      service.take().nn match
        case key: jnf.WatchKey =>
          // `watches` is bound to a local first: summoning the `at` extension's evidence
          // against the object-field singleton path inside the inline mutex block fails to
          // unify under capture checking.
          val pathWatches = watchesMutex:
            val watches0 = watches
            watches0.at(key).or(scala.collection.immutable.Set())

          key.pollEvents().nn.iterator.nn.each: event => pathWatches.each(_.put(event))

          // `reset` returns `false` once the key is no longer valid (e.g. the watched
          // directory was deleted); drop it so the map doesn't retain dead keys.
          if !key.reset() then watchesMutex(watches.remove(key))

    catch case _: jnf.ClosedWatchServiceException => ()

  private def registerKey(directory: jnf.Path): jnf.WatchKey raises Watch.Error =
    try directory.register(service.watchService, ENTRY_CREATE, ENTRY_MODIFY, ENTRY_DELETE).nn
    catch
      case _: jnf.NoSuchFileException   => abort(Watch.Error(Watch.Error.Reason.Nonexistent))
      case _: jnf.NotDirectoryException => abort(Watch.Error(Watch.Error.Reason.NotDirectory))
      case _: jnf.AccessDeniedException => abort(Watch.Error(Watch.Error.Reason.PermissionDenied))
      case _: SecurityException         => abort(Watch.Error(Watch.Error.Reason.PermissionDenied))

      // `register` on an existing, accessible directory has essentially one remaining
      // failure mode: the operating system's watch limit (e.g. inotify `max_user_watches`).
      case _: ji.IOException            => abort(Watch.Error(Watch.Error.Reason.LimitExceeded))

  def watch(directories: Map[jnf.Path, Text -> Boolean], spool: Relay[Watch.Event])
    ( using Tactic[Watch.Error] )
  :   Watcher.Registration^ =

    val pathWatches: scala.collection.immutable.Set[PathWatch] = watchesMutex:
      val watches0 = watches

      directories.stdlib.map:
        case (directory, filter) =>
          val key = registerKey(directory)

          new PathWatch(key, directory, spool, filter).tap: pathWatch =>
            watches0(key) = watches0.at(key).or(scala.collection.immutable.Set()) + pathWatch

      . toSet

    Registration(pathWatches)

  private class PathWatch
    ( private[JavaBaseWatcher] val key:    jnf.WatchKey,
      private[JavaBaseWatcher] val base:   jnf.Path,
                             val spool:  Relay[Watch.Event],
                             val filter: Text -> Boolean ):

    private val directory: Text = pathText(base)

    def put(event: jnf.WatchEvent[?]): Unit =
      event.context.nn.absolve match
        case path: jnf.Path =>
          val name = pathText(path)

          if filter(name) then
            try
              event.kind match
                case ENTRY_CREATE =>
                  if base.resolve(path).nn.toFile.nn.isDirectory
                  then spool.put(Watch.Event.NewDirectory(directory, name))
                  else spool.put(Watch.Event.NewFile(directory, name))

                case ENTRY_MODIFY =>
                  spool.put(Watch.Event.Modify(directory, name))

                case ENTRY_DELETE =>
                  spool.put(Watch.Event.Delete(directory, name))

                case _ =>
                  ()

            catch case error: Exception => ()

  private class Registration(pathWatches: scala.collection.immutable.Set[PathWatch])
  extends Watcher.Registration:
    def cancel(): Unit =
      watchesMutex:
        pathWatches.each: pathWatch =>
          watches(pathWatch.key) =
            watches.at(pathWatch.key).or(scala.collection.immutable.Set()) - pathWatch

          if watches.at(pathWatch.key).or(scala.collection.immutable.Set()).isEmpty then
            pathWatch.key.cancel()
            watches.remove(pathWatch.key)

        if watches.nil then serviceMutex:
          serviceValue.absolve match
            case Unset                => ()

            case service: WatchService =>
              service.stop()
              serviceValue = Unset
