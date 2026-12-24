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
package aperture

import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import scala.annotation.tailrec
import scala.caps
import scala.language.experimental.pureFunctions

import anticipation.*
import contingency.*
import digression.*
import fulminate.*
import parasite.*
import prepositional.*

import unsafeExceptions.canThrowAny

// A session manager: several sessions with targets of one kind, each of which outlives any one
// block, and is nevertheless confined.
//
//     Manager[Ssh.Endpoint].scope: manager ?=>
//       val elsinore = manager.open(endpoint)
//       manager.request(elsinore)(_.execute(t"uptime"))
//       manager.close(elsinore)
//
// `target.session(block)` ties a session's lifetime to a block, which is what confines its
// handle; but two sessions opened that way must nest, and a session cannot be kept between two
// events of a loop. A manager separates the two things the block did. The *bound* on every
// session's lifetime is the manager's own scope, which is static: no session outlives it. The
// lifetime itself is dynamic: `open` starts a session and `close` ends one, in any order.
//
// Nothing is reimplemented to do this. Each session is an ordinary `target.session` block,
// running on a task of its own, which waits there for requests; `request` sends it a block to
// run against the handle and waits for the answer. So the handle is confined by the same
// lambda parameter which confines it in the single-session form, and the manager holds only
// pure values: a queue of requests for each session.
//
// What that costs is what a task costs. A request's block runs on the session's task, so like
// the body of an `async` it may capture only `Durable` capabilities, and raises through a
// tactic of its own, whose error is delivered to the caller of `request`. The manager is not
// `Durable`, so a request cannot make a request: no cycle of sessions waiting upon each other
// can be written.
object Manager:
  def apply[target]: Factory[target] = Factory()

  // A `Sessional` instance is not held as a value but as a function of the tactic it raises
  // through, and resolved on each session's task with that task's tactic: a tactic of the
  // caller's would be a return point on the caller's stack, which a task cannot use. What
  // else it retains from where the manager was made must be `Durable`, as for anything a task
  // retains; `caps.fresh` is for what is made as the instance is resolved.
  type Instance[target, handle] =
    (tactic: Tactic[Hazard]) ?->{caps.any.only[Durable]} Host[target, handle]^{caps.fresh}

  // The instance as its session's task holds it. An instance may be built from several
  // capabilities which are made as it is resolved (a permission, a logger, the tactic), and a
  // function's result can stand for only one such; so the instance is found through this
  // given, whose own result is one capability which hides them all.
  object Host:
    given host: [target, handle] => (consume sessional: (target is Sessional to handle)^)
    =>  ( Host[target, handle]^ ) =
      new Host(sessional)

  final class Host[target, handle] private
    ( val sessional: (target is Sessional to handle)^ )

  final class Factory[target] private[aperture] ():
    def scope[handle, result](using sessional: Instance[target, handle])
      ( block: (manager: Manager[target, handle]^) ?=> result )
    :   result =

      val manager = new Manager[target, handle](sessional)
      try block(using manager) finally manager.shutdown()

  object Error:
    given communicable: Reason is Communicable =
      case Reason.Closed        => m"it has been closed"
      case Reason.Failed(cause) => m"it failed: ${cause.message}"

    enum Reason:
      // The ticket's session was closed, by `close` or because it failed.
      case Closed

      // The session raised an error of its own: when it was being established, or from an
      // operation of its handle.
      case Failed(cause: fulminate.Error)

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(m"the session could not be used because $reason")

  // What a request's own tactic throws, so that an error raised by the block can be told from
  // one raised by the session, and raised again with its type where `request` was called.
  private final class Raised(val error: Exception) extends Exception(null, null, false, false)

  private final class Relay[error <: Hazard]() extends Tactic[error]:
    def diagnostics: Diagnostics = Diagnostics.capture
    def record(error: Diagnostics ?=> error): Unit = throw Raised(error(using diagnostics))
    def abort(error: Diagnostics ?=> error): Nothing = throw Raised(error(using diagnostics))
    def certify(): Unit = ()

  private enum Outcome:
    case Returned(value: Any)
    case Raised(error: Exception)
    case Failed(error: fulminate.Error)
    case Thrown(error: Throwable)
    case Closed

  // One request, as the session's task sees it. It answers whether the session is to go on:
  // the end of a session is a job too, since a queue cannot hold `null`.
  private abstract class Job[handle]:
    val outcome: juc.CompletableFuture[Outcome] = juc.CompletableFuture()
    def run(session: handle^): Boolean

  private final class Stop[handle]() extends Job[handle]:
    def run(session: handle^): Boolean = false

  // A session as the manager holds it: the requests waiting for it, and the two events its
  // task reports.
  private final class Entry[handle]():
    val jobs: juc.LinkedBlockingQueue[Job[handle]] = juc.LinkedBlockingQueue()
    val established: juc.CompletableFuture[Outcome] = juc.CompletableFuture()
    val finished: juc.CompletableFuture[Unit] = juc.CompletableFuture()
    val closed: juca.AtomicBoolean = juca.AtomicBoolean(false)

    @tailrec
    def serve(session: handle^): Unit = if jobs.take().nn.run(session) then serve(session)

    // A request which arrives as the session ends is refused by whichever of the two sees
    // the other: the end drains the queue after `closed` is set, and a request looks at
    // `closed` again after it has joined the queue.
    def finish(): Unit =
      closed.set(true)
      established.complete(Outcome.Closed)
      refuse()
      finished.complete(())

    @tailrec
    def refuse(): Unit =
      val job = jobs.poll()

      if job != null then
        job.outcome.complete(Outcome.Closed)
        refuse()

final class Manager[target, handle] private[aperture]
  ( sessional: Manager.Instance[target, handle] )
extends caps.ExclusiveCapability:

  import Manager.{Entry, Job, Outcome}

  // A session of this manager, as its user holds it: a pure value, which may be kept in a
  // collection, sent in an event, or held after the session has closed, when it is refused.
  final class Ticket private[Manager] (private[Manager] val serial: Int)

  private val entries: juc.ConcurrentHashMap[Int, Entry[handle]] = juc.ConcurrentHashMap()
  private val serials: juca.AtomicInteger = juca.AtomicInteger(0)

  // Starts a session with `target`, and returns when it is established, or has failed to be.
  def open(target: target)(using monitor: Monitor^, probate: Probate.Shared, codepoint: Codepoint)
  :   Ticket raises Manager.Error =

    val entry: Entry[handle] = Entry()
    val sessional0: Manager.Instance[target, handle] = sessional

    // The session is the manager's from before its task starts, so that the end of the scope
    // stops it, however this method ends.
    val serial = serials.incrementAndGet()
    entries.put(serial, entry)

    async:
      try
        val tactic: Tactic[Hazard] = AsyncTactic[Hazard]()
        val host = sessional0(using tactic)

        host.sessional.session(target): session ?=>
          entry.established.complete(Outcome.Returned(()))
          entry.serve(session)
      catch
        case error: fulminate.Error => entry.established.complete(Outcome.Failed(error))
        case error: Throwable       => entry.established.complete(Outcome.Thrown(error))
      finally
        entry.finish()

    entry.established.get().nn match
      case Outcome.Returned(_) => Ticket(serial)

      case outcome =>
        entries.remove(serial)

        outcome match
          case Outcome.Failed(error) =>
            abort(Manager.Error(Manager.Error.Reason.Failed(error)))

          case Outcome.Thrown(error) => throw error
          case _                     => abort(Manager.Error(Manager.Error.Reason.Closed))

  // Runs `block` against the session's handle, on the session's task, and returns its result.
  // The requests of one session run one at a time, in the order they were made.
  def request[result, error <: Hazard](ticket: Ticket)
    ( block: (tactic: Tactic[error]) ?->{caps.any.only[Durable]} (handle^)
                ->{tactic, caps.any.only[Durable]} result )
  :   result raises error raises Manager.Error =

    val entry: Entry[handle] = entries.get(ticket.serial) match
      case null                 => abort(Manager.Error(Manager.Error.Reason.Closed))
      case entry: Entry[handle] => entry

    if entry.closed.get() then abort(Manager.Error(Manager.Error.Reason.Closed))

    // The one assertion the manager makes. A job retains the block, and so the `Durable`
    // capabilities the block captures, which the elements of a Java queue cannot be typed as
    // doing. It is called pure because it does not outlive this call: `request` returns only
    // when the job has run, or been refused, and the queue has let go of it by then.
    // [transfer] request job retains its block until request returns
    val job: Job[handle] =
      caps.unsafe.unsafeAssumePure:
        new Job[handle]:
          def run(session: handle^): Boolean =
            outcome.complete:
              try Outcome.Returned(block(using Manager.Relay[error]())(session))
              catch
                case raised: Manager.Raised => Outcome.Raised(raised.error)
                case error: fulminate.Error => Outcome.Failed(error)
                case error: Throwable       => Outcome.Thrown(error)

            true

    entry.jobs.put(job)
    if entry.closed.get() then job.outcome.complete(Outcome.Closed)

    job.outcome.get().nn match
      case Outcome.Returned(value) => Universal.cast[result](value)
      case Outcome.Raised(error)   => abort(Universal.cast[error](error))
      case Outcome.Failed(error)   => abort(Manager.Error(Manager.Error.Reason.Failed(error)))
      case Outcome.Thrown(error)   => throw error
      case Outcome.Closed          => abort(Manager.Error(Manager.Error.Reason.Closed))

  // Ends a session, once the requests already made of it have run. Its ticket is refused from
  // now on; closing it again does nothing.
  def close(ticket: Ticket): Unit =
    stop(entries.remove(ticket.serial))

  private def stop(entry: Entry[handle] | Null): Unit =
    if entry != null then
      entry.closed.set(true)
      entry.jobs.put(Manager.Stop())
      entry.finished.get()

  private[aperture] def shutdown(): Unit =
    entries.values.nn.forEach(stop(_))
    entries.clear()
