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

import java.util.concurrent.atomic as juca

import scala.caps

import soundness.*

// A sessional fixture for the manager. A `Castle` keeps its own annals of the sessions held
// with it; its `Keep` counts the visits made in one session, so that a session is seen to
// persist between requests. The instance raises `Siege`: for Dunsinane when the session is
// opened, and from `sortie` during one.
case class Castle(name: Text):
  private val annals: juca.AtomicReference[List[Text]] = juca.AtomicReference(Nil)

  def record(event: Text): Unit = annals.updateAndGet: events =>
    val prior: List[Text] = events.nn
    event :: prior

  def history: List[Text] = annals.get.nn.reverse

case class Siege(castle: Text)(using Diagnostics) extends Error(m"$castle is under siege")
case class Famine(castle: Text)(using Diagnostics) extends Error(m"$castle has no bread")

class Keep(val castle: Castle)(using tactic: Tactic[Siege]) extends caps.ExclusiveCapability:
  private val visits: juca.AtomicInteger = juca.AtomicInteger(0)
  def visit(): Int = visits.incrementAndGet()
  def sortie(): Unit = abort(Siege(castle.name))

class CastleSessional()(using tactic: Tactic[Siege]) extends Sessional:
  type Self = Castle
  type Result = Keep

  def session[result](target: Castle)(lambda: (session: Keep^) ?=> result): result =
    if target.name == t"Dunsinane" then abort(Siege(target.name))
    target.record(t"open")
    try lambda(using Keep(target)) finally target.record(t"close")

given castleSessional: (tactic: Tactic[Siege]) => (CastleSessional^{tactic}) = CastleSessional()

// An instance which retains a capability that is not durable, which a manager must refuse. A
// `Courier` lends an `Errand`, and its instance is built from `Daylight`, as `Relay`'s is from
// `Tick` in the suite every platform runs. It is declared again here, under other names,
// because a block whose errors are checked is compiled with this file alone.
case class Courier(name: Text)

class Errand(val name: Text) extends caps.ExclusiveCapability

class Daylight extends caps.SharedCapability

class CourierSessional(using daylight: Daylight) extends Sessional:
  type Self = Courier
  type Result = Errand

  def session[result](target: Courier)(lambda: (session: Result^) ?=> result): result =
    val light = daylight
    lambda(using Errand(target.name))

given courierSessional: (daylight: Daylight) => (CourierSessional^{daylight}) = CourierSessional()

// The tests of the session manager, which is built for the JVM alone: a session is held by a
// task which parks between its requests.
object JvmTests extends Suite("open-jvm", m"Aperture tests of the session manager") uses soundness.threads:
  def run(): Unit =
    import threads.virtualThreads
    import probates.awaitProbate
    import strategies.throwUnsafely
    import errorDiagnostics.emptyDiagnostics

    test(m"A request returns a value from its session"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.request(elsinore)(_.castle.name)
    . check(_ == t"Elsinore")

    test(m"A session persists between requests"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.request(elsinore)(_.visit())
          manager.request(elsinore)(_.visit())
          manager.request(elsinore)(_.visit())
    . check(_ == 3)

    test(m"Sessions need not nest: the first opened may close first"):
      val elsinore = Castle(t"Elsinore")
      val inverness = Castle(t"Inverness")

      supervise:
        Manager[Castle].scope: manager ?=>
          val first = manager.open(elsinore)
          val second = manager.open(inverness)
          manager.close(first)
          val visits = manager.request(second)(_.visit())
          (elsinore.history, inverness.history, visits)
    . check(_ == (List(t"open", t"close"), List(t"open"), 1))

    test(m"Tickets held in a collection address their own sessions"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val castles = List(t"Elsinore", t"Inverness", t"Glamis").map: name =>
            name -> manager.open(Castle(name))

          castles.map: (name, ticket) =>
            manager.request(ticket)(_.castle.name)
    . check(_ == List(t"Elsinore", t"Inverness", t"Glamis"))

    test(m"Every open session is closed when the scope ends"):
      val elsinore = Castle(t"Elsinore")
      val inverness = Castle(t"Inverness")

      supervise:
        Manager[Castle].scope: manager ?=>
          manager.open(elsinore)
          manager.open(inverness)
          ()

      (elsinore.history, inverness.history)
    . check(_ == (List(t"open", t"close"), List(t"open", t"close")))

    test(m"A closed session's ticket is refused"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.close(elsinore)
          capture[Manager.Error](manager.request(elsinore)(_.visit())).reason match
            case Manager.Error.Reason.Closed => t"closed"
            case _                           => t"open"
    . check(_ == t"closed")

    test(m"Closing a session twice does nothing"):
      val elsinore = Castle(t"Elsinore")

      supervise:
        Manager[Castle].scope: manager ?=>
          val ticket = manager.open(elsinore)
          manager.close(ticket)
          manager.close(ticket)

      elsinore.history
    . check(_ == List(t"open", t"close"))

    test(m"An error the block raises is raised where the request was made"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))

          capture[Famine]:
            manager.request(elsinore) { keep => abort(Famine(keep.castle.name)) }
          . castle
    . check(_ == t"Elsinore")

    test(m"A session survives an error its block raised"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.request(elsinore)(_.visit())
          safely(manager.request(elsinore) { keep => abort(Famine(keep.castle.name)) })
          manager.request(elsinore)(_.visit())
    . check(_ == 2)

    test(m"A session which cannot be established fails where it was opened"):
      supervise:
        Manager[Castle].scope: manager ?=>
          capture[Manager.Error](manager.open(Castle(t"Dunsinane"))).reason match
            case Manager.Error.Reason.Failed(Siege(castle)) => castle
            case _                                          => t"no siege"
    . check(_ == t"Dunsinane")

    test(m"An error the session raises fails the request"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))

          capture[Manager.Error](manager.request(elsinore)(_.sortie())).reason match
            case Manager.Error.Reason.Failed(Siege(castle)) => castle
            case _                                          => t"no siege"
    . check(_ == t"Elsinore")

    test(m"The handle cannot be a request's result"):
      demilitarize:
        supervise:
          Manager[Castle].scope: manager ?=>
            val elsinore = manager.open(Castle(t"Elsinore"))
            val kept: Keep^ = manager.request(elsinore) { keep => keep }
      . map(_.message.tt)
    . check(_.exists(_.contains(t"outlives its scope")))

    test(m"A closure over the handle cannot be a request's result"):
      demilitarize:
        supervise:
          Manager[Castle].scope: manager ?=>
            val elsinore = manager.open(Castle(t"Elsinore"))
            val kept: () => Int = manager.request(elsinore) { keep => () => keep.visit() }
      . map(_.message.tt)
    . check(_.exists(_.contains(t"outlives its scope")))

    test(m"The manager cannot be its scope's result"):
      demilitarize:
        supervise:
          val kept = Manager[Castle].scope { manager ?=> manager }
      . map(_.message.tt)
    . check(_.exists(_.contains(t"Capability `manager` outlives its scope")))

    test(m"A ticket cannot be its scope's result"):
      demilitarize:
        supervise:
          val kept = Manager[Castle].scope { manager ?=> manager.open(Castle(t"Elsinore")) }
      . map(_.message.tt)
    . check(_.exists(_.contains(t"Capability `manager` outlives its scope")))

    test(m"A request cannot make a request"):
      demilitarize:
        supervise:
          Manager[Castle].scope: manager ?=>
            val elsinore = manager.open(Castle(t"Elsinore"))
            val inverness = manager.open(Castle(t"Inverness"))

            manager.request(elsinore): keep =>
              manager.request(inverness)(_.visit())
      . map(_.message.tt)
    . check(_.exists(_.contains(t"Reference `manager` is not included in the allowed capture set")))

    test(m"A ticket of another manager is not accepted"):
      demilitarize:
        supervise:
          Manager[Castle].scope: north ?=>
            Manager[Castle].scope: south ?=>
              val elsinore = north.open(Castle(t"Elsinore"))
              south.request(elsinore)(_.visit())
      . map(_.message.tt)
    . check(_.exists(_.contains(t"Required: south.Ticket")))

    test(m"An instance retaining a capability which is not durable cannot be managed"):
      demilitarize:
        given Daylight = Daylight()
        supervise(Manager[Courier].scope { manager ?=> manager.open(Courier(t"alpha")) })
      . map(_.message.tt)
    . check(_.exists(_.contains(t"Reference `given_Daylight` is not included")))
