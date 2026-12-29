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
package vivisection

import java.lang as jl

import scala.caps

import ambience.{Environment, System, WorkingDirectory}
import anthology.*
import anticipation.*
import aperture.*
// `session` is hidden: `aperture` exports the same extension, and importing both is ambiguous.
import coaxial.{session as _, *}
import contingency.*
import denominative.*

// A stack trace's frame count is part of the protocol's response, so counting the trace is
// unavoidable; a stack is short and has just been built by traversing it.
import proscenium.dysasymptotics.linearSize
import distillate.*
import fulminate.*
import gigantism.*
import gossamer.*
import guillotine.*
// `harlequin` is imported selectively: only the completion pipeline is wanted, not its `Token`
// and `Span` vocabulary.
import harlequin.{Highlight, Scala}
import hellenism.*
import jacinta.*
import parasite.*
import proscenium.*
import rudiments.*
import spectacular.*
import symbolism.*
import turbulence.*
import urticose.*
import vacuous.*

private[vivisection] object DapSession:
  // A thread which a handler left suspended: what its halt was minted from. A halt is lent to
  // its handler alone, so each later request which reads the stopped thread has the session mint
  // one of its own from this, under that request's tactic.
  private case class Stop(thread: ThreadId, location: Jdwp.Location, cause: Halt.Cause)

  // What a `variablesReference` handle refers to: a frame's local scope, or a structured value
  // to expand one level.
  private enum Node:
    case Locals(thread: Int, frame: FrameId, location: Jdwp.Location)
    case Structure(thread: Int, snapshot: Variable.Snapshot)

// The stateful adapter between one DAP client and one debug session: it decodes each incoming
// request, drives the debug session, and writes every outgoing message — responses and events
// alike — through `emit`, whose serial use preserves the protocol's ordering guarantees (the
// `initialized` event follows the `initialize` response, a `stopped` event follows the response
// to the request that caused it). Until a session is open, requests are handled on the transport
// loop; once one is, they are handed to the session's own task, in the order they were read, and
// handled there, where the session is in scope. The backend serialises on the session anyway.
private[vivisection] class DapSession(emit: Json ->{caps.any.only[Durable]} Unit)
  ( using online:      Online,
          monitor:     Monitor,
          probate:     Probate,
          backend:     Socket.Backend,
          options:     Every[Socket.Option.Tcp],
          system:      System,
          asyncError:  Tactic[Async.Error],
          working:     WorkingDirectory,
          environment: Environment,
          loggable:    (Socket.Event is Loggable)^,
          exec:        (Exec.Event is Loggable)^,
          compile:     (Compiler.Event is Loggable)^,
          note:        Diagnostics ):

  import dynamicAccess.dynamicJson

  private val outgoing: Atomic[Int] = Atomic(0)
  private val counter: Atomic[Int] = Atomic(0)

  private val classpath0: Atomic.Ref[Optional[LocalClasspath]] = Atomic.Ref(Unset)
  private val namer0: Atomic.Ref[Optional[Namer]] = Atomic.Ref(Unset)

  // Whether the session opened, once that is known.
  private val ready: Promise[Boolean] = Promise()

  // The requests read while a session is open, for its task to handle, and whether one is.
  private val inbox: Relay[Json] = Relay()
  private val live: Atomic.Bool = Atomic(false)

  // DAP handles are `Int`s; JDWP identifiers are `Long`s. Threads are registered on first
  // sight; frame and variables-reference handles live only between a stop and the next resume.
  private val threadIds: Registry.Shared[Long, Int] = Registry.Shared()
  private val threads: Registry.Shared[Int, ThreadId] = Registry.Shared()
  private val stops: Registry.Shared[Int, DapSession.Stop] = Registry.Shared()
  // A frame's handle gives its thread, how many frames out it is from where the thread stopped,
  // and the VM's identifier for it as it was when the stack was read.
  private val frames: Registry.Shared[Int, (Int, Int, FrameId, Jdwp.Location)] =
    Registry.Shared()
  private val nodes: Registry.Shared[Int, DapSession.Node] = Registry.Shared()

  private def nextSeq(): Int = outgoing.since(_ + 1)

  // Ends any open session — called when the transport loop ends, so a client that drops the
  // connection without a `disconnect` request still releases the debuggee: the session's task
  // finds its requests at an end, and unwinds the debuggee on its own (exactly as a normal
  // session teardown does); the task is left for the enclosing supervision scope to await,
  // rather than cancelled mid-unwind. Idempotent: a prior `disconnect` has already ended them.
  def close(): Unit = inbox.stop()

  private def respond(request: Dap.Envelope, body: Optional[Json] = Unset): Unit =
    emit(Dap.response(nextSeq(), request, body))

  private def fail(request: Dap.Envelope, message: Text): Unit =
    emit(Dap.failure(nextSeq(), request, message))

  private def send(name: Text, body: Optional[Json] = Unset): Unit =
    emit(Dap.event(nextSeq(), name, body))

  private def threadHandle(thread: ThreadId): Int =
    threadIds(_.at(thread.long)).or:
      val id = counter.since(_ + 1)

      // The check and the write are one step, so two threads which first see the same thread
      // agree on its handle.
      val kept = threadIds(_.establish(thread.long)(id))
      if kept == id then threads(_(id) = thread)
      kept

  // Serves a freshly-opened session until its requests end, on the session's own task: the
  // session is in scope for exactly as long as the requests which use it are handled. A launch
  // session's console is relayed as `output` events, and its exit as `exited` and
  // `terminated` — the relays are laundered pure thunks, like the session task itself.
  private def serve(debug: Debug^): Unit =
    debug.console.let: console =>
      @scala.annotation.tailrec
      def relay(output: Chain[Data], category: Text): Unit = output match
        case data #:: rest =>
          send(t"output", Dap.OutputBody(data.utf8, category).in[Json])
          relay(rest, category)

        case _ =>
          ()

      val out: () -> Unit =
        // [closure-capture] stdout relay thunk over adapter and console
        caps.unsafe.unsafeAssumePure: () => relay(console.stdout, t"stdout")

      val err: () -> Unit =
        // [closure-capture] stderr relay thunk over adapter and console
        caps.unsafe.unsafeAssumePure: () => relay(console.stderr, t"stderr")

      val exit: () -> Unit =
        // [closure-capture] exit relay thunk over adapter and console
        caps.unsafe.unsafeAssumePure: () =>
          safely(console.exited.await()).let: status =>
            val code = status match
              case Exit.Fail(code) => code
              case _               => 0

            send(t"exited", Dap.ExitedBody(code).in[Json])
            send(t"terminated")

      val outTask: Task[Unit] = async(out())
      val errTask: Task[Unit] = async(err())
      val exitTask: Task[Unit] = async(exit())
      ()

    live() = true
    ready.offer(true)

    try Session(debug).run(inbox.chain) finally live() = false

  // The shared stop path: record the stop against its thread, hold the suspension, and report
  // the stop. Runs on the backend dispatcher.
  private def onStop(reason: Text, hits: List[Int], all: Boolean)(using halt: Halt^): Unit =
    val id = threadHandle(halt.thread)
    stops(_(id) = DapSession.Stop(halt.thread, halt.location, halt.cause))
    halt.remain()
    send(t"stopped", Dap.StoppedBody(reason, id, all, hits).in[Json])

  // Clears every per-stop registry; handles minted before a resume are invalid after it.
  private def clearStops(): Unit =
    stops(_.clear())
    frames(_.clear())
    nodes(_.clear())

  // The package of the source at `path`, read from the file, where there is one to read: a
  // client names a source by its path, and a class by its package and its file's name.
  private def enclosure(path: Text): Optional[Text] =
    import _root_.java.nio.file as jnf

    try Debug.enclosure(jnf.Files.readString(jnf.Path.of(path.s)).nn.tt)
    catch case _: Exception => Unset

  private def basename(path: Text): Text =
    val raw = path.s
    val slash = raw.lastIndexOf('/') max raw.lastIndexOf('\\')
    (if slash < 0 then raw else raw.substring(slash + 1).nn).tt

  def handle(json: Json): Unit =
    val request = Dap.envelope(json)

    if request.`type` == t"request" then
      if live() then inbox.put(json) else
        // Every error a request raises — a malformed argument, an unreachable endpoint, a
        // debugger fault — fails that request: the tactic minted here, per request, throws it,
        // and the catch below reports it.
        given (Tactic[Hazard]^) = Tactic.Throw()

        try dispatch(request, json)
        catch case error: Exception => fail(request, error.gist)

  // Answers the request which opened a session, once it is known whether one opened.
  private def opened(request: Dap.Envelope)(using Tactic[Hazard]): Unit =
    if ready.await() then respond(request)
    else fail(request, t"the debug session could not be opened")

  // The requests which need no session: every other is a session's to answer.
  private def dispatch(request: Dap.Envelope, json: Json)(using Tactic[Hazard]): Unit =
    request.command.or(t"") match
      case t"initialize" =>
        respond(request, Dap.Capabilities().in[Json])
        send(t"initialized")

      case t"launch" =>
        val arguments = json.arguments.as[Dap.LaunchArguments]
        val classpath = arguments.classpath.as[LocalClasspath]
        classpath0() = classpath
        namer0() = Namer(classpath)

        // The session task's body is laundered into a pure thunk: opening the session uses
        // this adapter's capabilities, which the task must not be seen to smuggle; the task
        // dies with the adapter.
        val body: () -> Unit =
          // [closure-capture] session task body thunk over adapter capabilities
          caps.unsafe.unsafeAssumePure: () =>
            val outcome: Optional[Unit] = safely[Debugger.Error]:
              val program: List[Text] =
                List(t"-classpath", arguments.classpath, arguments.mainClass)

              val words: List[Text] =
                List
                  ( List(t"java"),
                    arguments.jvmOptions.or(Nil),
                    program,
                    arguments.arguments.or(Nil) )

                . flatMap { part => part }

              // Port 0: the agent binds a free port of its own choosing and announces it.
              val debuggee: Debuggee = Debuggee(Command(words*), 0)

              given launchDirectory: WorkingDirectory =
                arguments.directory.lay(working): directory => () => directory

              given launchEnvironment: Environment =
                arguments.environment.lay(environment): added =>
                  new Environment:
                    def variable(name: Text): Optional[Text] =
                      added.at(name).or(environment.variable(name))

                    override def entries: Optional[Map[Text, Text]] =
                      environment.entries.let(_ + added)

              debuggee.session: debug ?=> serve(debug)

            outcome.let(identity)
            ready.offer(false)

        val task: Task[Unit] = async(body())
        opened(request)

      case t"attach" =>
        val arguments = json.arguments.as[Dap.AttachArguments]

        arguments.classpath.let: text =>
          val classpath = text.as[LocalClasspath]
          classpath0() = classpath
          namer0() = Namer(classpath)

        val endpoint: Endpoint[Tcp.Port] =
          Endpoint(arguments.hostName.or(t"localhost"), Port[Tcp](arguments.port))

        val body: () -> Unit =
          // [closure-capture] attach task body thunk over adapter capabilities
          caps.unsafe.unsafeAssumePure: () =>
            val outcome: Optional[Unit] = safely[Debugger.Error]:
              // Connected directly rather than through `Debugger.session`, for the same
              // reason `Debuggee` documents: rebuilding the `Connectable` from the captured
              // `Online` fails `.duplex`'s empty-capture-set requirement.
              val duplex =
                mitigate:
                  case error: Socket.Error =>
                    Debugger.Error(Debugger.Error.Reason.Disconnected, t"could not connect")
                      ( using error.diagnostics )

                . protect(summon[(Endpoint[Tcp.Port] is Connectable)^].connect(endpoint, Unset))

              val open: Jdwp.Connection => Unit =
                // [closure-capture] open callback over adapter self
                caps.unsafe.unsafeAssumePure: connection => serve(new Debug(connection))

              try Jdwp.Connection.exchange(duplex)(open) finally duplex.close()

            outcome.let(identity)
            ready.offer(false)

        val task: Task[Unit] = async(body())
        opened(request)

      case t"disconnect" =>
        respond(request)

      case _ =>
        fail(request, t"no debug session is open")

  private def variableInfo(thread: Int, variable: Variable): Dap.VariableInfo =
    val ref = variable.value match
      case snapshot @ (Variable.Snapshot.Obj(_, _) | Variable.Snapshot.Arr(_, _, _, _)) =>
        val id = counter.since(_ + 1)
        nodes(_(id) = DapSession.Node.Structure(thread, snapshot))
        id

      case _ =>
        0

    Dap.VariableInfo(variable.name, variable.value.inspect, ref,
        variable.static.or(variable.erased))

  private inline def withClasspath(request: Dap.Envelope)
    ( inline body: LocalClasspath ->{caps.any, this} Unit )
  :   Unit =

    classpath0() match
      case classpath: LocalClasspath => body(classpath)
      case _                         => fail(request, t"no classpath was given at launch or attach")

  // The adapter's side of one open session: the breakpoints and watches it has set are
  // capabilities of the session, so they are kept here, where it is in scope, and by one task.
  private final class Session(debug: Debug^) extends caps.ExclusiveCapability, caps.Stateful:
    // A breakpoint with the handle the client knows it by, and where it was asked for: the
    // source as the client named it, by its path where it gave one, so that the breakpoints
    // of two files of one name are kept apart.
    private class Placed
      ( val handle: SourceBreakpoint^{debug}, val id: Int, val source: Text, val line: Int )

    private var sourceBreakpoints: List[Placed^{debug}] = List()
    private var functionBreakpoints: List[Placed^{debug}] = List()
    private var exceptionRequests: List[Breakpoint^{debug}] = List()
    private var watchRequests: List[Breakpoint^{debug}] = List()

    @scala.annotation.tailrec
    update def run(requests: Chain[Json]): Unit = requests match
      case json #:: rest =>
        val request = Dap.envelope(json)

        // As for a request with no session: its errors fail it alone.
        given (Tactic[Hazard]^) = Tactic.Throw()

        try dispatch(request, json)
        catch case error: Exception => fail(request, error.gist)

        run(rest)

      case _ =>
        ()

    // Each handle of a list cleared, whatever becomes of the others. Written out, since `each`
    // asks for a typeclass of the list's type, and a list of capabilities has none.
    @scala.annotation.tailrec
    private update def unplace(placed: List[Placed^{debug}]): Unit = placed match
      case head :: tail =>
        safely(head.handle.clear())
        unplace(tail)

      case _ =>
        ()

    @scala.annotation.tailrec
    private update def revoke(handles: List[Breakpoint^{debug}]): Unit = handles match
      case head :: tail =>
        safely(head.clear())
        revoke(tail)

      case _ =>
        ()

    // A halt of this request's own over a thread which stands stopped.
    private update def halt(stop: DapSession.Stop)(using Tactic[Hazard]): Halt^ =
      debug.halt(stop.thread, stop.location, stop.cause)

    private update def dispatch(request: Dap.Envelope, json: Json)(using Tactic[Hazard]): Unit =
      request.command.or(t"") match
        case t"setBreakpoints" =>
          val arguments = json.arguments.as[Dap.SetBreakpointsArguments]
          val path = arguments.source.path.or(arguments.source.name.or(t""))
          val source = basename(path)
          val within: Optional[Text] = enclosure(path)

          val (replaced, kept) = sourceBreakpoints.partition(_.source == path)
          unplace(replaced)

          val created: List[Placed^{debug}] = arguments.breakpoints.map: spec =>
            val id = counter.since(_ + 1)

            val verified: Jdwp.Location => Unit = _ =>
              send(t"breakpoint", Dap.BreakpointEventBody(t"changed",
                  Dap.Breakpoint(true, id, spec.line)).in[Json])

            val handle = debug.breakpoint(source, Ordinal.uniary(spec.line), within, verified):
              stop ?=> onStop(t"breakpoint", List(id), true)(using stop)

            Placed(handle, id, path, spec.line)

          val breakpoints = created.map: placed =>
            Dap.Breakpoint(placed.handle.bound, placed.id, placed.line)

          sourceBreakpoints = List.concat(created, kept)
          respond(request, Dap.BreakpointsBody(breakpoints).in[Json])

        case t"setExceptionBreakpoints" =>
          val arguments = json.arguments.as[Dap.SetExceptionBreakpointsArguments]

          revoke(exceptionRequests)

          val uncaught = arguments.filters.has(t"uncaught")
          val caught = arguments.filters.has(t"caught")

          exceptionRequests =
            if !uncaught && !caught then List() else
              val handle = debug.exceptions(uncaught, caught):
                stop ?=> onStop(t"exception", List(), true)(using stop)

              List(handle)

          val breakpoints = arguments.filters.map: _ => Dap.Breakpoint(true)
          respond(request, Dap.BreakpointsBody(breakpoints).in[Json])

        case t"setFunctionBreakpoints" =>
          val arguments = json.arguments.as[Dap.SetFunctionBreakpointsArguments]

          unplace(functionBreakpoints)

          val created: List[Placed^{debug}] = arguments.breakpoints.map: spec =>
            val id = counter.since(_ + 1)
            val dot = spec.name.s.lastIndexOf('.')
            val cls = if dot < 0 then spec.name else spec.name.s.substring(0, dot).nn.tt
            val method = if dot < 0 then t"" else spec.name.s.substring(dot + 1).nn.tt

            val handle = debug.breakpoint(cls, method):
              stop ?=> onStop(t"function breakpoint", List(id), true)(using stop)

            Placed(handle, id, spec.name, 0)

          val breakpoints = created.map: placed =>
            Dap.Breakpoint(placed.handle.bound, placed.id)

          functionBreakpoints = created
          respond(request, Dap.BreakpointsBody(breakpoints).in[Json])

        case t"dataBreakpointInfo" =>
          val arguments = json.arguments.as[Dap.DataBreakpointInfoArguments]

          val target = arguments.variablesReference.let(reference => nodes(_.at(reference))) match
            case DapSession.Node.Locals(thread, frame, location) =>
              stops(_.at(thread)).let: stop =>
                halt(stop).variables(frame, location).seek(_.name == arguments.name)

            case _ =>
              Unset

          target match
            case variable: Variable => variable.provenance match
              case Variable.Provenance.Field(owner, _, _) =>
                respond(request, Dap.DataBreakpointInfoBody(t"$owner:${arguments.name}",
                    t"${arguments.name} on $owner", List(t"write")).in[Json])

              case _ =>
                respond(request, Dap.DataBreakpointInfoBody(Unset,
                    t"only a member field supports a data breakpoint").in[Json])

            case _ =>
              respond(request, Dap.DataBreakpointInfoBody(Unset, t"unknown variable").in[Json])

        case t"setDataBreakpoints" =>
          val arguments = json.arguments.as[Dap.SetDataBreakpointsArguments]

          revoke(watchRequests)

          // A spec whose `dataId` is not `class:field`, or whose watch the VM refuses, simply
          // contributes no slot.
          val created: List[Breakpoint^{debug}] = arguments.breakpoints.flatMap: spec =>
            val colon = spec.dataId.s.lastIndexOf(':')

            if colon < 0 then List() else
              val cls = spec.dataId.s.substring(0, colon).nn.tt
              val field = spec.dataId.s.substring(colon + 1).nn.tt

              val handle = debug.watch(cls, field):
                stop ?=> onStop(t"data breakpoint", List(), true)(using stop)

              handle match
                case watch: Breakpoint =>
                  List(watch)

                case _ =>
                  List()

          watchRequests = created

          val breakpoints = arguments.breakpoints.map: spec => Dap.Breakpoint(!created.nil)
          respond(request, Dap.BreakpointsBody(breakpoints).in[Json])

        case t"configurationDone" =>
          debug.resume()
          respond(request)

        case t"threads" =>
          val all = debug.threads().map: thread =>
            Dap.ThreadInfo(threadHandle(thread), safely(debug.name(thread)).or(t"?"))

          respond(request, Dap.ThreadsBody(all).in[Json])

        case t"stackTrace" =>
          val arguments = json.arguments.as[Dap.StackTraceArguments]

          withStop(request, arguments.threadId): halt =>
            // One DAP frame per *logical* position: a physical frame inside inlined code expands
            // into its inline origins (marked `subtle`) followed by the frame itself at its real
            // line. Every logical frame shares the physical frame's registry entry, so scopes,
            // variables, evaluation and restart against an inline frame resolve to the enclosing
            // physical frame.
            //
            // The session's namer, and each position's `Optional` fields, are bound to typed locals
            // before they are read: an `Optional` read directly inside a collection lambda trips
            // the compiler's `wildApprox` assertion.
            val namer: Optional[Namer] = namer0()

            val trace: List[Dap.StackFrame] = halt.frames().indexed.flatMap: (entry, depth) =>
              val (frame, location) = entry

              halt.positions(location).map: position =>
                val file: Optional[Text] = position.source
                val path: Optional[Text] = position.path
                val cls: Optional[Text] = position.cls
                val id = counter.since(_ + 1)
                frames(_(id) = (arguments.threadId, depth.n0, frame, location))
                val source = file.let(Dap.Source(_, path))
                val hint: Optional[Text] = if position.inlined then t"subtle" else Unset

                // An inline frame is named for the definition the programmer wrote, when the
                // launch classpath's TASTy can resolve it; the class-based name is the fallback.
                val name =
                  if !position.inlined then position.name else
                    val defined = namer.let: namer =>
                      cls.let: cls => path.let(namer.define(cls, _, position.line))

                    defined.or(position.name)

                Dap.StackFrame(id, name, position.line, 0, source, hint)

            respond(request, Dap.StackTraceBody(trace, trace.size).in[Json])

        case t"scopes" =>
          val arguments = json.arguments.as[Dap.FrameArguments]

          frames(_.at(arguments.frameId)).lay(fail(request, t"unknown frame")): entry =>
            val (thread, _, frame, location) = entry
            val ref = counter.since(_ + 1)
            nodes(_(ref) = DapSession.Node.Locals(thread, frame, location))
            respond(request, Dap.ScopesBody(List(Dap.Scope(t"Locals", ref))).in[Json])

        case t"variables" =>
          val arguments = json.arguments.as[Dap.VariablesArguments]

          nodes(_.at(arguments.variablesReference)) match
            case DapSession.Node.Locals(thread, frame, location) =>
              withStop(request, thread): halt =>
                val all = halt.variables(frame, location).map(variableInfo(thread, _))
                respond(request, Dap.VariablesBody(all).in[Json])

            case DapSession.Node.Structure(thread, snapshot) =>
              withStop(request, thread): halt =>
                val all = halt.children(snapshot).map(variableInfo(thread, _))
                respond(request, Dap.VariablesBody(all).in[Json])

            case _ =>
              fail(request, t"unknown variables reference")

        case t"continue" =>
          clearStops()
          debug.resume()
          respond(request, Dap.ContinueBody().in[Json])

        case t"next" =>
          stepWith(request, json, Jdwp.StepDepth.Over)

        case t"stepIn" =>
          stepWith(request, json, Jdwp.StepDepth.Into)

        case t"stepOut" =>
          stepWith(request, json, Jdwp.StepDepth.Out)

        case t"pause" =>
          val arguments = json.arguments.as[Dap.ThreadArguments]

          threads(_.at(arguments.threadId)).lay(fail(request, t"unknown thread")): thread =>
            val halt = debug.pause(thread)
            stops(_(arguments.threadId) = DapSession.Stop(thread, halt.location, halt.cause))
            respond(request)

            send(t"stopped",
                Dap.StoppedBody(t"pause", arguments.threadId, false).in[Json])

        case t"setVariable" =>
          val arguments = json.arguments.as[Dap.SetVariableArguments]

          nodes(_.at(arguments.variablesReference)) match
            case DapSession.Node.Locals(thread, frame, location) =>
              withStop(request, thread): halt =>
                halt.variables(frame, location).seek(_.name == arguments.name) match
                  case variable: Variable =>
                    parseValue(halt, variable.erased, arguments.value) match
                      case value: Jdwp.Value =>
                        halt.assign(frame, variable, value)
                        respond(request, Dap.SetVariableBody(arguments.value).in[Json])

                      case _ =>
                        fail(request, t"the value is not expressible in ${variable.erased}")

                  case _ =>
                    fail(request, t"unknown variable")

            case _ =>
              fail(request, t"only a local scope supports assignment")

        case t"evaluate" =>
          val arguments = json.arguments.as[Dap.EvaluateArguments]

          // A hover must never run debuggee code (it fires on mere cursor movement), so it serves
          // only side-effect-free answers: the value and static type of a visible local, and the
          // elaboration of a call named in the stopped method. Anything else returns no hover.
          // Every other context (`repl`, `watch`, absent) evaluates as before.
          if arguments.context == t"hover" then
            withFrame(request, arguments.frameId): (depth, halt) =>
              withClasspath(request): classpath =>
                // The evaluator block returns only pure data — the local's rendering and the raw
                // elaborations — so nothing capturing the session escapes it; the one-line
                // rendering happens outside.
                val (local, calls) =
                  halt.evaluator(classpath, depth): eval ?=>
                    val rendered: Optional[Text] =
                      eval.variables().seek(_.name == arguments.expression).let: variable =>
                        val value = variable.value.lay(t"")(_.inspect)
                        t"$value: ${variable.static.or(variable.erased)}"

                    val found = eval.elaborations().filter(_.method == arguments.expression)

                    (rendered, found)

                val callText: Optional[Text] = calls match
                  case Nil   => Unset
                  case found => found.map(renderElaboration).join(t"\n")

                val answer: Optional[Text] = (local, callText) match
                  case (l: Text, c: Text) => t"$l\n$c"
                  case (l: Text, _)       => l
                  case (_, c: Text)       => c
                  case _                  => Unset

                answer match
                  case text: Text => respond(request, Dap.EvaluateBody(text).in[Json])
                  case _          => fail(request, t"no hover information is available")
          else
            withFrame(request, arguments.frameId): (depth, halt) =>
              withClasspath(request): classpath =>
                val result = halt.evaluator(classpath, depth): eval ?=> eval(arguments.expression)

                val rendered = result match
                  case Variable.Snapshot.Str(_, text) => text
                  case other                          => other.inspect

                respond(request, Dap.EvaluateBody(rendered).in[Json])

        case t"completions" =>
          val arguments = json.arguments.as[Dap.CompletionsArguments]

          withFrame(request, arguments.frameId): (depth, halt) =>
            withClasspath(request): classpath =>
              val cursor = (arguments.column - 1).max(0).min(arguments.text.length)

              // Staging is pure: the evaluator only wraps the console fragment in the synthetic
              // class `evaluate` would compile, so the frame's locals are in scope at their
              // recovered static types; the typecheck happens in this JVM, not the debuggee.
              val staged: Optional[(Text, Int)] =
                halt.evaluator(classpath, depth): eval ?=> eval.completion(arguments.text)

              staged.let: (source, offset) =>
                val targets = complete(classpath, source, offset, cursor)
                respond(request, Dap.CompletionsBody(targets).in[Json])

              . or(fail(request, t"the frame does not support completion"))

        case t"setExpression" =>
          val arguments = json.arguments.as[Dap.SetExpressionArguments]

          withFrame(request, arguments.frameId): (depth, halt) =>
            withClasspath(request): classpath =>
              halt.evaluator(classpath, depth): eval ?=> eval.assign(arguments.expression, arguments.value)
              respond(request, Dap.SetVariableBody(arguments.value).in[Json])

        case t"exceptionInfo" =>
          val arguments = json.arguments.as[Dap.ThreadArguments]

          withStop(request, arguments.threadId): halt =>
            halt.exceptionInfo() match
              case info: Halt.ExceptionInfo =>
                val mode = if info.caught then t"always" else t"unhandled"
                respond(request, Dap.ExceptionInfoBody(info.className, mode, info.message).in[Json])

              case _ =>
                fail(request, t"the thread is not stopped at an exception")

        case t"restartFrame" =>
          val arguments = json.arguments.as[Dap.FrameArguments]

          frames(_.at(arguments.frameId)).lay(fail(request, t"unknown frame")): entry =>
            val (thread, _, frame, _) = entry

            withStop(request, thread): halt =>
              halt.pop(frame)
              frames(_.clear())
              nodes(_.clear())
              respond(request)
              send(t"stopped", Dap.StoppedBody(t"restart", thread).in[Json])

        case t"disconnect" =>
          clearStops()
          respond(request)
          inbox.stop()

        case _ =>
          fail(request, t"unrecognized command")

    private update def stepWith(request: Dap.Envelope, json: Json, depth: Jdwp.StepDepth)
      ( using Tactic[Hazard] )
    :   Unit =

      val arguments = json.arguments.as[Dap.ThreadArguments]

      threads(_.at(arguments.threadId)).lay(fail(request, t"unknown thread")): thread =>
        debug.step(thread, depth):
          stop ?=> onStop(t"step", List(), false)(using stop)

        clearStops()
        debug.resume()
        respond(request)

    private inline update def withStop(request: Dap.Envelope, thread: Int)
      ( inline body: Halt^ => Unit )
      ( using Tactic[Hazard] )
    :   Unit =

      stops(_.at(thread)).lay(fail(request, t"the thread is not stopped")): stop =>
        body(halt(stop))

    // The body is given how far out the frame is, with its thread's halt: an evaluation is
    // in the frame which was asked for, and not in the one the thread stopped in.
    private inline update def withFrame(request: Dap.Envelope, frameId: Optional[Int])
      ( inline body: (Int, Halt^) => Unit )
      ( using Tactic[Hazard] )
    :   Unit =

      frameId.let { frame => frames(_.at(frame)) } match
        case (thread: Int, depth: Int, _, _) =>
          withStop(request, thread): halt => body(depth, halt)

        case _ =>
          fail(request, t"unknown frame")

  // Typechecks the staged source with an interactive compiler session over the debuggee's
  // classpath and rebases the resulting replacement span from source coordinates back to the
  // console fragment's, 1-based per the request's `column`. A fresh session per request; reuse
  // across keystrokes is noted future work.
  private def complete(classpath: LocalClasspath, source: Text, offset: Int, cursor: Int)
  :   List[Dap.CompletionItem] =

    given LocalClasspath = classpath
    given Scalac[3.9, ?] = Scalac[3.9](List(Scalac.Option[3.9](t"-experimental")))
    given Highlight = harlequin.highlighting.typecheckedScala

    Scala.highlight(source, caret = (offset + cursor).z).completions.lay(List()): completions =>
      val start: Optional[Int] =
        completions.replace.offset.let(_.n0 - offset).let: start =>
          if start < 0 then Unset else start + 1

      val length: Optional[Int] = start.let: _ => completions.replace.length

      completions.items.map: item =>
        Dap.CompletionItem(item.name, kindName(item.kind), start, length)

  // A one-line rendering of an elaborated call: the callee, its inferred type arguments in
  // brackets, the written value arguments elided as `…`, and each synthesized `using` argument
  // named by the given it resolved to. Only the inferred pieces are real; the `(…)` is a
  // placeholder standing in for whatever the programmer wrote.
  private def renderElaboration(elaboration: prophesy.Elaboration): Text =
    val types = elaboration.typeArguments match
      case Nil  => t""
      case args => t"[${args.map(_.qualified).join(t", ")}]"

    val givens = elaboration.givenArguments match
      case Nil  => t""
      case args => t"(using ${args.map(_.name).join(t", ")})"

    t"${elaboration.method}$types(…)$givens"

  private def kindName(kind: prophesy.Completion.Kind): Text =
    import prophesy.Completion.Kind

    kind match
      case Kind.Method | Kind.Extension => t"method"
      case Kind.Type                    => t"class"
      case Kind.Module | Kind.Package   => t"module"
      case Kind.Keyword                 => t"keyword"
      case Kind.Term | Kind.Given       => t"variable"

  // Parses a plain DAP `setVariable` value at the variable's erased type: the primitives, plus
  // a fresh remote string. Anything richer belongs to `setExpression`.
  private def parseValue(halt: Halt^, erased: Text, value: Text): Optional[Jdwp.Value] =
    safely:
      erased.s match
        case "Int"              => Jdwp.Value.OfInt(jl.Integer.parseInt(value.s))
        case "Long"             => Jdwp.Value.OfLong(jl.Long.parseLong(value.s))
        case "Boolean"          => Jdwp.Value.OfBoolean(jl.Boolean.parseBoolean(value.s))
        case "Double"           => Jdwp.Value.OfDouble(jl.Double.parseDouble(value.s))
        case "Float"            => Jdwp.Value.OfFloat(jl.Float.parseFloat(value.s))
        case "Short"            => Jdwp.Value.OfShort(jl.Short.parseShort(value.s))
        case "Byte"             => Jdwp.Value.OfByte(jl.Byte.parseByte(value.s))

        case "java.lang.String" =>
          val string = halt.connection.createString(value)
          Jdwp.Value.Reference(Jdwp.Tag.StringTag, Jdwp.Ref(string.long))

        case _ =>
          Unset
