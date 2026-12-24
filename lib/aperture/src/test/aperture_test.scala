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

// Openable instances for testing: an in-memory "document" openable in two different forms
// from the same target type (to exercise form selection and its ambiguity), and in a unique
// form from another (to exercise form inference).
trait Doc
trait Bin

case class Ref(name: Text)
case class Sole(name: Text)

enum TestFlag derives Discernible:
  case Fast, Careful

class DocHandle(val name: Text, val flags: List[TestFlag]) extends caps.ExclusiveCapability:
  // [test-harness] test DocHandle fixture's appended-lines var
  @scala.caps.unsafe.untrackedCaptures
  private var appended: List[Text] = Nil
  def titleOf: Text = t"doc:$name"
  def appendedText: Text = appended.reverse.join

extension (handle: (DocHandle & Granting[Grant.Read])^)
  def title: Text = handle.titleOf

extension (handle: (DocHandle & Granting[Grant.Write])^)
  def append(text: Text): Unit = ()

// Named classes rather than anonymous given instances: instantiating an anonymous subclass
// freshens the handle's capability type in the inferred `Result` member (see the equivalent
// comment on galilei's `FileOpenable`).
class DocOpenable extends Openable:
  type Self = Ref
  type Form = Doc
  type Operand = TestFlag
  type Result = DocHandle

  def open[grants <: Grant, result]
    ( value: Ref, mode: Mode granting grants, flags: List[TestFlag] )
    ( block: ((DocHandle & Granting[grants])^) ?=> result )
  :   result =

    block(using new DocHandle(value.name, flags) with Granting[grants] {})

class BinOpenable extends Openable:
  type Self = Ref
  type Form = Bin
  type Operand = TestFlag
  type Result = DocHandle

  def open[grants <: Grant, result]
    ( value: Ref, mode: Mode granting grants, flags: List[TestFlag] )
    ( block: ((DocHandle & Granting[grants])^) ?=> result )
  :   result =

    block(using new DocHandle(t"bin:"+value.name, flags) with Granting[grants] {})

class SoleOpenable extends Openable:
  type Self = Sole
  type Form = Doc
  type Operand = TestFlag
  type Result = DocHandle

  def open[grants <: Grant, result]
    ( value: Sole, mode: Mode granting grants, flags: List[TestFlag] )
    ( block: ((DocHandle & Granting[grants])^) ?=> result )
  :   result =

    block(using new DocHandle(value.name, flags) with Granting[grants] {})

given docOpenable: DocOpenable = DocOpenable()
given binOpenable: BinOpenable = BinOpenable()
given soleOpenable: SoleOpenable = SoleOpenable()

// A creatable counterpart: an in-memory "vault" of documents, committed on scope close so
// that rollback semantics are observable.
class Vault:
  // [test-harness] test Vault fixture's committed var
  @scala.caps.unsafe.untrackedCaptures
  var committed: Optional[List[Text]] = Unset
  // [test-harness] test Vault fixture's made flag
  @scala.caps.unsafe.untrackedCaptures
  var made: Boolean = false

case class VaultRef(vault: Vault)

// [test-harness] annotation on test VaultScribe fixture class
@scala.caps.unsafe.untrackedCaptures
// [test-harness]
@scala.caps.unsafe.untrackedCaptures
// [test-harness]
@scala.caps.unsafe.untrackedCaptures
// [test-harness] test VaultScribe's lines var parameter
class VaultScribe private[aperture] (@scala.caps.unsafe.untrackedCaptures var lines: List[Text])
extends caps.ExclusiveCapability:
  def append(line: Text): Unit = lines = line :: lines

class VaultCreatable extends Creatable:
  type Self = VaultRef
  type Form = Doc
  type Operand = TestFlag
  type Grants = Grant.Read & Grant.Write
  type Result = VaultScribe

  override def make(value: VaultRef, flags: List[TestFlag]): Unit =
    value.vault.made = true
    value.vault.committed = Nil

  def create[result]
    ( value: VaultRef, flags: List[TestFlag] )
    ( block: ((VaultScribe & Granting[Grant.Read & Grant.Write])^) ?=> result )
  :   result =

    val scribe = new VaultScribe(Nil) with Granting[Grant.Read & Grant.Write] {}
    val outcome = block(using scribe)
    value.vault.committed = scribe.lines.reverse
    outcome

given vaultCreatable: VaultCreatable = VaultCreatable()

// A sessional counterpart: a `Relay` lends a `Lease` handle, a capability closed when the
// scope ends, so that the escape routes out of a session can be checked. `Tick` stands for a
// capability an instance is built from (as tarantula's is built from `Online` and a monitor),
// so that an instance's own capture set is seen to flow through `session` too.
case class Relay(name: Text)

class Lease(val name: Text) extends caps.ExclusiveCapability:
  def alive: Boolean = true
  def read(): Text = t"from:$name"

class Tick extends caps.SharedCapability

class RelaySessional(using tick: Tick) extends Sessional:
  type Self = Relay
  type Result = Lease

  def session[result](target: Relay)(lambda: (session: Result^) ?=> result): result =
    val heartbeat = tick
    lambda(using Lease(target.name))

given relaySessional: (tick: Tick) => (RelaySessional^{tick}) = RelaySessional()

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

object Tests extends Suite("open", m"Aperture Tests"):
  def run(): Unit =
    suite(m"Session manager"):
      manager()

    test(m"An entity opens readably by default"):
      Ref(t"alpha").open[Doc]() { handle ?=> handle.title }
    . assert(_ == t"doc:alpha")

    test(m"An explicit form selects between instances"):
      Ref(t"alpha").open[Bin]() { handle ?=> handle.title }
    . assert(_ == t"doc:bin:alpha")

    test(m"The form is inferred when the target has a unique instance"):
      Sole(t"beta").open() { handle ?=> handle.title }
    . assert(_ == t"doc:beta")

    test(m"A mode of Read & Write permits both kinds of operation"):
      Ref(t"gamma").open[Doc](Read & Write): handle ?=>
        handle.append(t"more")
        handle.title
    . assert(_ == t"doc:gamma")

    test(m"Flags are passed through to the instance"):
      Ref(t"delta").open[Doc](TestFlag.Fast, TestFlag.Careful) { handle ?=> handle.flags }
    . assert(_ == List(TestFlag.Fast, TestFlag.Careful))

    test(m"Flags may follow an explicit mode"):
      Ref(t"epsilon").open[Doc](Read & Write, TestFlag.Fast) { handle ?=> handle.flags }
    . assert(_ == List(TestFlag.Fast))

    test(m"A write operation without the Write grant does not compile"):
      demilitarize:
        Ref(t"zeta").open[Doc]() { handle ?=> handle.append(t"nope") }
      . map(_.message)
    . assert(!_.nil)

    test(m"An ambiguous form does not compile"):
      demilitarize:
        Ref(t"eta").open() { handle ?=> handle.title }
      . map(_.message)
    . assert(!_.nil)

    test(m"A session-independent value leaves a session"):
      given Tick = Tick()
      Relay(t"alpha").session { lease ?=> lease.read() }
    . assert(_ == t"from:alpha")

    test(m"The lent handle cannot be a session's result"):
      demilitarize:
        given Tick = Tick()
        def attempt(): Lease^ = Relay(t"beta").session { lease ?=> lease }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"outlives its scope")))

    test(m"A closure over the handle cannot be a session's result"):
      demilitarize:
        given Tick = Tick()
        def attempt(): () => Boolean = Relay(t"gamma").session { lease ?=> () => lease.alive }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"outlives its scope")))

    test(m"A closure over the handle cannot leave as an inferred result"):
      demilitarize:
        given Tick = Tick()
        def attempt() = Relay(t"delta").session { lease ?=> () => lease.alive }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"outlives its scope")))

    test(m"A collection holding the handle cannot be a session's result"):
      demilitarize:
        given Tick = Tick()
        def attempt(): List[Lease^] = Relay(t"epsilon").session { lease ?=> List(lease) }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"Lease^{lease}")))

    test(m"The handle cannot be saved in a variable outside the session"):
      demilitarize:
        given Tick = Tick()
        var saved: Optional[Lease^] = Unset
        Relay(t"zeta").session { lease ?=> saved = lease }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"cannot flow into capture set")))

    test(m"Instantiation creates an empty artifact and returns the target"):
      val vault = Vault()
      val target = VaultRef(vault).create()
      (target.vault.made, vault.committed.lay(true)(_ == Nil))
    . assert(_ == (true, true))

    test(m"Scoped authoring commits at scope close"):
      val vault = Vault()

      VaultRef(vault).create(): scribe ?=>
        scribe.append(t"first")
        scribe.append(t"second")

      vault.committed
    . assert(_.lay(false)(_ == List(t"first", t"second")))

    test(m"An exception escaping the scope commits nothing"):
      val vault = Vault()

      try
        VaultRef(vault).create(): scribe ?=>
          scribe.append(t"doomed")
          throw new RuntimeException("boom")
      catch case _: RuntimeException => ()

      vault.committed
    . assert(_ == Unset)

    test(m"The scoped result is returned from the authoring block"):
      val vault = Vault()

      VaultRef(vault).create(): scribe ?=>
        scribe.append(t"only")
        t"result"
    . assert(_ == t"result")

    test(m"A composite mode's atoms are its constituent atomic modes"):
      (Read & Write & Exclusive).atoms
    . assert(_ == Set(Read, Write, Exclusive))

    test(m"An atomic mode's atoms are itself"):
      Write.atoms
    . assert(_ == Set[Mode](Write))

    test(m"A read operation with only the Write grant does not compile"):
      demilitarize:
        Ref(t"theta").open[Doc](Write) { handle ?=> handle.title }
      . map(_.message)
    . assert(!_.nil)

  def manager()(using Testable of "open"): Unit =
    import threads.virtualThreads
    import probates.awaitProbate
    import strategies.throwUnsafely
    import errorDiagnostics.emptyDiagnostics

    test(m"A request returns a value from its session"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.request(elsinore)(_.castle.name)
    . assert(_ == t"Elsinore")

    test(m"A session persists between requests"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.request(elsinore)(_.visit())
          manager.request(elsinore)(_.visit())
          manager.request(elsinore)(_.visit())
    . assert(_ == 3)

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
    . assert(_ == (List(t"open", t"close"), List(t"open"), 1))

    test(m"Tickets held in a collection address their own sessions"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val castles = List(t"Elsinore", t"Inverness", t"Glamis").map: name =>
            name -> manager.open(Castle(name))

          castles.map: (name, ticket) =>
            manager.request(ticket)(_.castle.name)
    . assert(_ == List(t"Elsinore", t"Inverness", t"Glamis"))

    test(m"Every open session is closed when the scope ends"):
      val elsinore = Castle(t"Elsinore")
      val inverness = Castle(t"Inverness")

      supervise:
        Manager[Castle].scope: manager ?=>
          manager.open(elsinore)
          manager.open(inverness)
          ()

      (elsinore.history, inverness.history)
    . assert(_ == (List(t"open", t"close"), List(t"open", t"close")))

    test(m"A closed session's ticket is refused"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.close(elsinore)
          capture[Manager.Error](manager.request(elsinore)(_.visit())).reason match
            case Manager.Error.Reason.Closed => t"closed"
            case _                           => t"open"
    . assert(_ == t"closed")

    test(m"Closing a session twice does nothing"):
      val elsinore = Castle(t"Elsinore")

      supervise:
        Manager[Castle].scope: manager ?=>
          val ticket = manager.open(elsinore)
          manager.close(ticket)
          manager.close(ticket)

      elsinore.history
    . assert(_ == List(t"open", t"close"))

    test(m"An error the block raises is raised where the request was made"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))

          capture[Famine]:
            manager.request(elsinore) { keep => abort(Famine(keep.castle.name)) }
          . castle
    . assert(_ == t"Elsinore")

    test(m"A session survives an error its block raised"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))
          manager.request(elsinore)(_.visit())
          safely(manager.request(elsinore) { keep => abort(Famine(keep.castle.name)) })
          manager.request(elsinore)(_.visit())
    . assert(_ == 2)

    test(m"A session which cannot be established fails where it was opened"):
      supervise:
        Manager[Castle].scope: manager ?=>
          capture[Manager.Error](manager.open(Castle(t"Dunsinane"))).reason match
            case Manager.Error.Reason.Failed(Siege(castle)) => castle
            case _                                          => t"no siege"
    . assert(_ == t"Dunsinane")

    test(m"An error the session raises fails the request"):
      supervise:
        Manager[Castle].scope: manager ?=>
          val elsinore = manager.open(Castle(t"Elsinore"))

          capture[Manager.Error](manager.request(elsinore)(_.sortie())).reason match
            case Manager.Error.Reason.Failed(Siege(castle)) => castle
            case _                                          => t"no siege"
    . assert(_ == t"Elsinore")

    test(m"The handle cannot be a request's result"):
      demilitarize:
        supervise:
          Manager[Castle].scope: manager ?=>
            val elsinore = manager.open(Castle(t"Elsinore"))
            val kept: Keep^ = manager.request(elsinore) { keep => keep }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"outlives its scope")))

    test(m"A closure over the handle cannot be a request's result"):
      demilitarize:
        supervise:
          Manager[Castle].scope: manager ?=>
            val elsinore = manager.open(Castle(t"Elsinore"))
            val kept: () => Int = manager.request(elsinore) { keep => () => keep.visit() }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"outlives its scope")))

    test(m"The manager cannot be its scope's result"):
      demilitarize:
        supervise:
          val kept = Manager[Castle].scope { manager ?=> manager }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"Capability `manager` outlives its scope")))

    test(m"A ticket cannot be its scope's result"):
      demilitarize:
        supervise:
          val kept = Manager[Castle].scope { manager ?=> manager.open(Castle(t"Elsinore")) }
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"Capability `manager` outlives its scope")))

    test(m"A request cannot make a request"):
      demilitarize:
        supervise:
          Manager[Castle].scope: manager ?=>
            val elsinore = manager.open(Castle(t"Elsinore"))
            val inverness = manager.open(Castle(t"Inverness"))

            manager.request(elsinore): keep =>
              manager.request(inverness)(_.visit())
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"Reference `manager` is not included in the allowed capture set")))

    test(m"A ticket of another manager is not accepted"):
      demilitarize:
        supervise:
          Manager[Castle].scope: north ?=>
            Manager[Castle].scope: south ?=>
              val elsinore = north.open(Castle(t"Elsinore"))
              south.request(elsinore)(_.visit())
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"Required: south.Ticket")))

    test(m"An instance retaining a capability which is not durable cannot be managed"):
      demilitarize:
        given Tick = Tick()
        supervise(Manager[Relay].scope { manager ?=> manager.open(Relay(t"alpha")) })
      . map(_.message.tt)
    . assert(_.exists(_.contains(t"Reference `given_Tick` is not included")))
