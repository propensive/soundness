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
package exegesis

import scala.caps

import anticipation.*
import contingency.*
import denominative.*
import fulminate.*
import gossamer.*
import jacinta.*
import obligatory.*
import parasite.*
import rudiments.*
import vacuous.*

import errorDiagnostics.stackTracesDiagnostics
import murmuration.to

// One live LSP session: the bridge between the macro-generated JSON-RPC dispatchers and the
// registered handlers. It owns the open-document store and the details the client reported at
// initialization, and mints the per-dispatch handles — document, workspace, error emitter — that
// handlers receive as context. One session is created per `Lsp.listen` invocation and lives only
// in its frame; it is an exclusive capability, so it cannot be stored in an application-lifetime
// object (the bug class of `rep/capability-escape`).
private[exegesis] object LspSession:
  private[exegesis] case class Initiation
    ( processId:    Optional[Int]            = Unset,
      clientInfo:   Optional[Lsp.ClientInfo] = Unset,
      locale:       Optional[Text]           = Unset,
      rootUri:      Optional[Text]           = Unset,
      capabilities: Json                     = Json.ast(Json.Ast(Unset)),
      folders:      List[Lsp.Folder]         = Nil )

  // Where a session is in its life: a server answers nothing but `initialize` until it has
  // been initialized, and nothing at all once it has been shut down.
  private[exegesis] enum Phase:
    case Fresh, Serving, Closing, Ended

  private[exegesis] class Cell:
    // [aliased-graph] fault var in pure-data Cell
    @scala.caps.unsafe.untrackedCaptures
    private[exegesis] var fault: Optional[Lsp.Error] = Unset

  // The parameters of a request, read only for the document it concerns, if it names one.
  // and for the tokens it would have its progress and its partial results reported on.
  private[exegesis] case class Concern
    ( textDocument:       Optional[Lsp.TextDocumentIdentifier] = Unset,
      workDoneToken:      Optional[Json]                       = Unset,
      partialResultToken: Optional[Json]                       = Unset )

  // The parameters of `$/cancelRequest`: the id of the request which is to be given up.
  private[exegesis] case class Cancellation(id: Json)

  // What is to be done when a request is cancelled. It is kept past the handler which gave it,
  // and is run on the thread which reads, so it holds no capability: it offers to a promise,
  // or sets a flag, which whatever the handler waits on is watching.
  private[exegesis] class Abandonment(action: () -> Unit):
    def apply(): Unit = action()

  // What one request is served with, on the task which serves it: a fault slot of its own, and
  // the document it names as it was when the request was read. The reader makes it, before it
  // reads on, so nothing which is read while the request is served changes what its handler
  // sees.
  private[exegesis] class Request
    ( val uri:                Optional[Text],
      val state:              Optional[Lsp.Document.State],
      val workDoneToken:      Optional[Json] = Unset,
      val partialResultToken: Optional[Json] = Unset ):

    val cell: Cell = Cell()

    // Whether the request has been answered: by its handler's result, or by its cancellation,
    // whichever came first. The other is then not sent.
    private val settled: java.util.concurrent.atomic.AtomicBoolean =
      java.util.concurrent.atomic.AtomicBoolean(false)

    // Whether it has been cancelled, with what is to be done if it has not been yet: `Unset`
    // once it has.
    private val abandonments: Atomic.Ref[Optional[List[Abandonment]]] = Atomic.Ref(List())

    def settle(): Boolean = settled.compareAndSet(false, true)
    def cancelled: Boolean = abandonments().absent

    // Runs the action when the request is cancelled: now, if it has been already.
    def abandon(action: () -> Unit): Unit =
      val abandonment: Abandonment = Abandonment(action)
      val kept: Boolean = abandonments.since(_.let(abandonment :: _)).present
      if !kept then action()

    // Marks the request cancelled and tells whoever asked to be told, once.
    def cancel(): Unit =
      abandonments.ere(_ => Unset).let: abandonments =>
        abandonments.reverse.each(_())

  // Building the session consumes the registry and freezes it: nothing can register once
  // serving begins.
  private[exegesis] def apply
    ( consume registry: Lsp.Registry^, name: Text, version: Optional[Text] )
    ( using Monitor )
  :   LspSession^ =

    new LspSession(caps.freeze(registry), name, version)

// The monitor is the one the session's requests of its client wait under.
private[exegesis] class LspSession private
  ( handlers: Lsp.Registry^{}, name: Text, version: Optional[Text] )
  ( using Monitor )
extends Lsp, caps.ExclusiveCapability:
  import Lsp.*

  // The store: pure, mutable data, written by the reader alone, as each notification arrives,
  // and read by it and by the tasks which serve requests. A document's state is an immutable
  // value, so a task which has read one keeps the text it read.
  private val states: proscenium.Registry.Shared[Text, Document.State] =
    proscenium.Registry.Shared()

  // The fault recorded by the current dispatch's emitter, if any; collected (and cleared) by the
  // serve loop after each dispatch, and turned into an error response or a log message. The slot
  // lives in its own pure-data cell rather than on the session, so the emitter lent to a handler
  // captures only the cell: were it to capture the session, it would overlap with the workspace
  // handle lent alongside it, which separation checking rejects.
  private val fault0: LspSession.Cell = LspSession.Cell()

  // The request this thread is serving, if it is a task which serves one. A request's handler
  // runs on a thread of its own, from the dispatcher's call to the handler's return, so what is
  // particular to the request is found by the thread: its fault slot, and its document. The
  // reader, which serves the notifications, has none, and uses the session's own.
  private val serving: ThreadLocal[LspSession.Request | Null] = ThreadLocal()

  private def cell: LspSession.Cell =
    val request = serving.get
    if request == null then fault0 else request.cell

  // The document a handler is lent: for a request, the one read with it, whatever has been
  // read since; for a notification, the one in the store.
  private def stateOf(uri: Text): Optional[Document.State] =
    val request = serving.get

    if request != null && request.uri.let(_ == uri).or(false) then request.state
    else states(_.at(uri))

  // Whether a message is a request to be served on a task of its own: one which has an id and
  // a method, but for `initialize` and `shutdown`, which change what may be read next and so
  // are served where they are read.
  private[exegesis] def concurrent(json: Json): Boolean =
    val envelope = Lsp.envelope(json)

    envelope.id.present && envelope.method.let: method =>
      method != t"initialize" && method != t"shutdown"

    . or(false)

  // Made on the reader, when a request is read: the document it names, if it names one, as
  // the store has it now.
  private[exegesis] def request(json: Json): LspSession.Request =
    val concern: LspSession.Concern =
      safely(Lsp.params(json).as[LspSession.Concern]).or(LspSession.Concern())

    val uri: Optional[Text] = concern.textDocument.let(_.uri)

    LspSession.Request
      ( uri,
        uri.let { uri => states(_.at(uri)) },
        concern.workDoneToken,
        concern.partialResultToken )

  // The request this thread is serving, for the workspace handle its handler is lent.
  private[exegesis] def current: Optional[LspSession.Request] = Optional(serving.get)

  // Gives a request up, when the client says it no longer wants the answer: the client is
  // answered `RequestCancelled` now, unless the handler has answered already, and whatever the
  // handler asked to be told is told. The handler's own result, when it comes, is not sent.
  private[exegesis] def cancel(request: LspSession.Request, id: Json): Unit =
    if request.settle() then
      val reason = Lsp.Error.Reason.RequestCancelled
      put(JsonRpc.failure(reason.code, reason.communicate.text, id))

    request.cancel()

  // The id a `$/cancelRequest` names, as the text requests are recorded by; `Unset` for any
  // other message.
  private[exegesis] def cancellation(json: Json): Optional[Json] =
    Lsp.envelope(json).method.let: method =>
      if method != t"$$/cancelRequest" then Unset
      else safely(Lsp.params(json).as[LspSession.Cancellation]).let(_.id)

  // Runs the block as the service of a request, on the thread which serves it.
  private[exegesis] def within[result](request: LspSession.Request)(block: => result): result =
    serving.set(request)
    try block finally serving.remove()

  // What the client reported at initialization, kept as one immutable value so that a handler
  // on another thread reads all of it or none of it.
  private[exegesis] val initiation: Atomic.Ref[LspSession.Initiation] =
    Atomic.Ref(LspSession.Initiation())

  private[exegesis] val trace0: Atomic.Ref[Optional[Text]] = Atomic.Ref(Unset)

  // The client proxy is minted once per session, inside it, and lent to handlers through the
  // workspace handle; it is never stored in an application-lifetime object.
  // The generated proxy captures the session, and never leaves the session's scope: it is lent
  // to handlers through the workspace handle.
  private[exegesis] val client0: Lsp.Client = this.client

  private val phase: Atomic.Ref[LspSession.Phase] = Atomic.Ref(LspSession.Phase.Fresh)

  // Whether `exit` has arrived, which ends the loop that serves this session.
  private[exegesis] def ended: Boolean = phase() match
    case LspSession.Phase.Ended => true
    case _                      => false

  // Whether a message is to be dispatched, by the session's phase. A request which is not is
  // answered here: `ServerNotInitialized` before `initialize`, and `InvalidRequest` after
  // `shutdown`, or for a second `initialize`. A notification which is not is dropped, as the
  // protocol has it, but for `exit`, which is taken in any phase. A response has no method and
  // is always let through.
  private[exegesis] def admit(json: Json): Boolean =
    val envelope = Lsp.envelope(json)

    def refuse(reason: Lsp.Error.Reason, details: Text): Boolean =
      envelope.id.let: id =>
        put(JsonRpc.failure(reason.code, details, id))

      false

    envelope.method.lay(true): method =>
      if method == t"exit" then true else phase() match
        case LspSession.Phase.Fresh =>
          method == t"initialize"
          || refuse(Lsp.Error.Reason.ServerNotInitialized, t"the server has not been initialized")

        case LspSession.Phase.Serving =>
          method != t"initialize"
          || refuse(Lsp.Error.Reason.InvalidRequest, t"the server has already been initialized")

        case _ =>
          refuse(Lsp.Error.Reason.InvalidRequest, t"the server has been shut down")

  private[exegesis] def fault(): Optional[Lsp.Error] =
    val slot = cell
    val result = slot.fault
    slot.fault = Unset
    result

  private[exegesis] def uris: List[Text] = states(_.keys).to[List]

  // The fault-aware conclusion of one dispatch: a fault recorded by the handler pre-empts its
  // result — for a request it becomes the error response, echoing the request's id; for a
  // notification, which may not be answered, it is reported through `window/logMessage`. A
  // notification which nothing was registered to hear is not a fault, and is not reported.
  private[exegesis] def conclude(json: Json, response: Optional[Json]): Optional[Json] =
    fault().lay(response): fault =>
      Lsp.requestId(json).lay:
        fault.reason match
          case Lsp.Error.Reason.MethodNotFound => ()
          case _                               => client0.logMessage(fault.response)

        Unset

      .apply: id => JsonRpc.failure(fault.reason.code, fault.response, id)

  private[exegesis] def snapshot(uri: Text): Optional[TextDocumentItem] =
    states(_.at(uri)).let: state =>
      TextDocumentItem(state.uri, state.language, state.version, state.text)

  private def space(): Workspace^{this, caps.any} = Workspace(this)

  private def emitter(): Emit[Lsp.Error]^{caps.any} =
    val slot = cell

    Emit[Lsp.Error]: fault => slot.fault = fault

  private def missing[result](uri: Text, default: result): result =
    cell.fault = Lsp.Error(Lsp.Error.Reason.InvalidParams, t"the document $uri is not open")
    default

  // Nothing was registered for the method: its capability was not advertised, so a client which
  // asks all the same is told so, and not given an empty answer it could mistake for a result.
  private def unhandled[result](default: result): result =
    cell.fault =
      Lsp.Error(Lsp.Error.Reason.MethodNotFound, t"the server does not handle this method")

    default

  // Invocation helpers: one per handler shape. Each looks up the handler (`null` means
  // unregistered, which is recorded as a `MethodNotFound` fault), mints the per-dispatch handles,
  // and applies the handler with its tagged payloads. A document-scoped request for a document
  // that is not open records an `InvalidParams` fault. The registry's slots are an erased rim,
  // so each helper restores the handler's type with a single, annotated cast; the annotation
  // also stops the context-function value being applied at the definition.

  private def focused0[result](uri: Text)(default: result)(handler: AnyRef | Null): result =
    if handler == null then unhandled(default) else
      val invoke: Focused[result] =
        Universal.cast[Lsp.Registry.Slot[Focused[result]]](handler).value

      stateOf(uri).lay(missing(uri, default)): state =>
        invoke(using Document(state), space(), emitter())

  private def focused1[payload, result](uri: Text)(default: result)(handler: AnyRef | Null)
    ( payload: payload )
  :   result =

    if handler == null then unhandled(default) else
      val invoke: Focused1[payload, result] =
        Universal.cast[Lsp.Registry.Slot[Focused1[payload, result]]](handler).value

      stateOf(uri).lay(missing(uri, default)): state =>
        invoke(using payload, Document(state), space(), emitter())

  private def focused2[payload1, payload2, result](uri: Text)(default: result)
    ( handler: AnyRef | Null )
    ( payload1: payload1, payload2: payload2 )
  :   result =

    if handler == null then unhandled(default) else
      val invoke: Focused2[payload1, payload2, result] =
        Universal.cast[Lsp.Registry.Slot[Focused2[payload1, payload2, result]]](handler).value

      stateOf(uri).lay(missing(uri, default)): state =>
        invoke(using payload1, payload2, Document(state), space(), emitter())

  private def focused3[payload1, payload2, payload3, result](uri: Text)(default: result)
    ( handler: AnyRef | Null )
    ( payload1: payload1, payload2: payload2, payload3: payload3 )
  :   result =

    if handler == null then unhandled(default) else
      val invoke: Focused3[payload1, payload2, payload3, result] =
        Universal.cast[Lsp.Registry.Slot[Focused3[payload1, payload2, payload3, result]]](handler)
        . value

      stateOf(uri).lay(missing(uri, default)): state =>
        invoke(using payload1, payload2, payload3, Document(state), space(), emitter())

  private def ambient0[result](default: result)(handler: AnyRef | Null): result =
    if handler == null then unhandled(default) else
      val invoke: Ambient[result] =
        Universal.cast[Lsp.Registry.Slot[Ambient[result]]](handler).value

      invoke(using space(), emitter())

  private def ambient1[payload, result](default: result)(handler: AnyRef | Null)
    ( payload: payload )
  :   result =

    if handler == null then unhandled(default) else
      val invoke: Ambient1[payload, result] =
        Universal.cast[Lsp.Registry.Slot[Ambient1[payload, result]]](handler).value

      invoke(using payload, space(), emitter())

  private def ambient2[payload1, payload2, result](default: result)(handler: AnyRef | Null)
    ( payload1: payload1, payload2: payload2 )
  :   result =

    if handler == null then unhandled(default) else
      val invoke: Ambient2[payload1, payload2, result] =
        Universal.cast[Lsp.Registry.Slot[Ambient2[payload1, payload2, result]]](handler).value

      invoke(using payload1, payload2, space(), emitter())

  // The JSON-RPC wire methods, dispatched by `Lsp.Dispatch`.

  def initialize
    ( processId:        Optional[Int],
      clientInfo:       Optional[ClientInfo],
      locale:           Optional[Text],
      rootUri:          Optional[Text],
      capabilities:     Json,
      workspaceFolders: Optional[List[Folder]] )
  :   InitializeResult =

    initiation() =
      LspSession.Initiation
        ( processId, clientInfo, locale, rootUri, capabilities, workspaceFolders.or(Nil) )

    phase() = LspSession.Phase.Serving

    // Decided now, when what the client can do is first known: the capabilities the
    // registrations imply, as `negotiate`'s adjuster would have them.
    val derived: ServerCapabilities = handlers.capabilities

    val advertised: ServerCapabilities =
      if handlers.negotiate0 == null then derived else
        Universal.cast[Lsp.Registry.Slot[Negotiator]](handlers.negotiate0).value
          ( ClientCapabilities(capabilities), derived )

    InitializeResult(advertised, ServerInfo(name, version))

  def initialized(): Unit = ambient0(())(handlers.ready0)

  // A server need not register anything to be told it is shutting down: the request is answered
  // whether or not it has.
  def shutdown(): Json =
    if handlers.terminating0 != null then ambient0(())(handlers.terminating0)
    phase() = LspSession.Phase.Closing
    ().in[Json]

  def exit(): Unit = phase() = LspSession.Phase.Ended

  def `textDocument/didOpen`(textDocument: TextDocumentItem): Unit =
    val state =
      Document.state
        ( textDocument.uri, textDocument.languageId, textDocument.version, textDocument.text )

    states(_(textDocument.uri) = state)

    focused0(textDocument.uri)(())(handlers.opened0)

  def `textDocument/didChange`
    ( textDocument:   VersionedTextDocumentIdentifier,
      contentChanges: List[TextDocumentContentChangeEvent] )
  :   Unit =

    val changes0: List[TextDocumentContentChangeEvent] aka "changes" = contentChanges.aka["changes"]

    // The edits are found while the changes are applied, which is the only time the text each
    // was made against exists.
    val edits: List[Document.Edit] =
      states(_.at(textDocument.uri)).lay(Nil): state =>
        val (edited, edits) = state.edit(textDocument.version, contentChanges)
        states(_(textDocument.uri) = edited)
        edits

    val edits0: List[Document.Edit] aka "edits" = edits.aka["edits"]

    focused2(textDocument.uri)(())(handlers.changed0)(changes0, edits0)

  def `textDocument/didSave`(textDocument: TextDocumentIdentifier, text: Optional[Text]): Unit =
    val savedText0: Optional[Text] aka "savedText" = text.aka["savedText"]

    focused1(textDocument.uri)(())(handlers.saved0)(savedText0)

  // The final state of the document is lent to the handler, then evicted.
  def `textDocument/didClose`(textDocument: TextDocumentIdentifier): Unit =
    focused0(textDocument.uri)(())(handlers.closed0)
    states(_.remove(textDocument.uri))

  def `textDocument/completion`
    ( textDocument: TextDocumentIdentifier,
      position:     Position,
      context:      Optional[CompletionContext] )
  :   CompletionList =

    val position0: Position aka "position" = position.aka["position"]
    val context0: Optional[CompletionContext] aka "context" = context.aka["context"]

    focused2(textDocument.uri)(CompletionList())(handlers.complete0)
      ( position0, context0 )

  def `textDocument/hover`(textDocument: TextDocumentIdentifier, position: Position)
  :   Optional[Hover] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Unset)(handlers.hover0)(position0)

  def `textDocument/definition`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[Target] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.definition0)(position0)

  def `textDocument/references`
    ( textDocument: TextDocumentIdentifier, position: Position, context: ReferenceContext )
  :   List[Location] =

    val position0: Position aka "position" = position.aka["position"]

    val includeDeclaration0: Boolean aka "includeDeclaration" =
      context.includeDeclaration.aka["includeDeclaration"]

    focused2(textDocument.uri)(Nil)(handlers.references0)
      ( position0, includeDeclaration0 )

  def `textDocument/documentSymbol`(textDocument: TextDocumentIdentifier): List[DocumentSymbol] =
    focused0(textDocument.uri)(Nil)(handlers.documentSymbols0)

  def `textDocument/formatting`(textDocument: TextDocumentIdentifier, options: FormattingOptions)
  :   List[TextEdit] =

    val options0: FormattingOptions aka "options" = options.aka["options"]

    focused1(textDocument.uri)(Nil)(handlers.format0)(options0)

  def `textDocument/rename`
    ( textDocument: TextDocumentIdentifier, position: Position, newName: Text )
  :   WorkspaceEdit =

    val position0: Position aka "position" = position.aka["position"]
    val newName0: Text aka "newName" = newName.aka["newName"]

    focused2(textDocument.uri)(WorkspaceEdit())(handlers.rename0)
      ( position0, newName0 )

  def `textDocument/codeAction`
    ( textDocument: TextDocumentIdentifier, range: Range, context: CodeActionContext )
  :   List[CodeAction] =

    val range0: Range aka "range" = range.aka["range"]
    val context0: CodeActionContext aka "context" = context.aka["context"]

    focused2(textDocument.uri)(Nil)(handlers.codeActions0)
      ( range0, context0 )

  def `textDocument/signatureHelp`(textDocument: TextDocumentIdentifier, position: Position)
  :   Optional[SignatureHelp] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Unset)(handlers.signatureHelp0)(position0)

  def `textDocument/declaration`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[Target] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.declaration0)(position0)

  def `textDocument/typeDefinition`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[Target] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.typeDefinition0)(position0)

  def `textDocument/implementation`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[Target] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.implementation0)(position0)

  def `textDocument/documentHighlight`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[DocumentHighlight] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.documentHighlights0)(position0)

  def `textDocument/foldingRange`(textDocument: TextDocumentIdentifier): List[FoldingRange] =
    focused0(textDocument.uri)(Nil)(handlers.foldingRanges0)

  def `textDocument/selectionRange`
    ( textDocument: TextDocumentIdentifier, positions: List[Position] )
  :   List[SelectionRange] =

    val positions0: List[Position] aka "positions" = positions.aka["positions"]

    focused1(textDocument.uri)(Nil)(handlers.selectionRanges0)(positions0)

  def `textDocument/documentLink`(textDocument: TextDocumentIdentifier): List[DocumentLink] =
    focused0(textDocument.uri)(Nil)(handlers.documentLinks0)

  def `textDocument/codeLens`(textDocument: TextDocumentIdentifier): List[CodeLens] =
    focused0(textDocument.uri)(Nil)(handlers.codeLenses0)

  def `textDocument/documentColor`(textDocument: TextDocumentIdentifier): List[ColorInformation] =
    focused0(textDocument.uri)(Nil)(handlers.documentColors0)

  def `textDocument/colorPresentation`
    ( textDocument: TextDocumentIdentifier, color: Color, range: Range )
  :   List[ColorPresentation] =

    val color0: Color aka "color" = color.aka["color"]
    val range0: Range aka "range" = range.aka["range"]

    focused2(textDocument.uri)(Nil)(handlers.colorPresentations0)
      ( color0, range0 )

  def `textDocument/rangeFormatting`
    ( textDocument: TextDocumentIdentifier, range: Range, options: FormattingOptions )
  :   List[TextEdit] =

    val range0: Range aka "range" = range.aka["range"]
    val options0: FormattingOptions aka "options" = options.aka["options"]

    focused2(textDocument.uri)(Nil)(handlers.formatRange0)
      ( range0, options0 )

  def `textDocument/onTypeFormatting`
    ( textDocument: TextDocumentIdentifier,
      position:     Position,
      ch:           Text,
      options:      FormattingOptions )
  :   List[TextEdit] =

    val position0: Position aka "position" = position.aka["position"]
    val character0: Text aka "character" = ch.aka["character"]
    val options0: FormattingOptions aka "options" = options.aka["options"]

    focused3(textDocument.uri)(Nil)(handlers.formatOnType0)
      ( position0, character0, options0 )

  def `textDocument/prepareRename`(textDocument: TextDocumentIdentifier, position: Position)
  :   Optional[Range] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Unset)(handlers.prepareRename0)(position0)

  def `textDocument/willSave`
    ( textDocument: TextDocumentIdentifier, reason: TextDocumentSaveReason )
  :   Unit =

    val reason0: TextDocumentSaveReason aka "reason" = reason.aka["reason"]

    focused1(textDocument.uri)(())(handlers.saving0)(reason0)

  def `textDocument/willSaveWaitUntil`
    ( textDocument: TextDocumentIdentifier, reason: TextDocumentSaveReason )
  :   List[TextEdit] =

    val reason0: TextDocumentSaveReason aka "reason" = reason.aka["reason"]

    focused1(textDocument.uri)(Nil)(handlers.savingEdits0)(reason0)

  def `textDocument/prepareCallHierarchy`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[CallHierarchyItem] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.prepareCallHierarchy0)(position0)

  def `callHierarchy/incomingCalls`(item: CallHierarchyItem): List[CallHierarchyIncomingCall] =
    val item0: CallHierarchyItem aka "item" = item.aka["item"]

    ambient1(Nil)(handlers.incomingCalls0)(item0)

  def `callHierarchy/outgoingCalls`(item: CallHierarchyItem): List[CallHierarchyOutgoingCall] =
    val item0: CallHierarchyItem aka "item" = item.aka["item"]

    ambient1(Nil)(handlers.outgoingCalls0)(item0)

  def `textDocument/prepareTypeHierarchy`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[TypeHierarchyItem] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.prepareTypeHierarchy0)(position0)

  def `typeHierarchy/supertypes`(item: TypeHierarchyItem): List[TypeHierarchyItem] =
    val item0: TypeHierarchyItem aka "item" = item.aka["item"]

    ambient1(Nil)(handlers.supertypes0)(item0)

  def `typeHierarchy/subtypes`(item: TypeHierarchyItem): List[TypeHierarchyItem] =
    val item0: TypeHierarchyItem aka "item" = item.aka["item"]

    ambient1(Nil)(handlers.subtypes0)(item0)

  def `textDocument/semanticTokens/full`(textDocument: TextDocumentIdentifier): SemanticTokens =
    focused0(textDocument.uri)(SemanticTokens())(handlers.semanticTokens0)

  def `textDocument/semanticTokens/full/delta`
    ( textDocument: TextDocumentIdentifier, previousResultId: Text )
  :   SemanticTokensDelta =

    val previousResultId0: Text aka "previousResultId" = previousResultId.aka["previousResultId"]

    focused1(textDocument.uri)(SemanticTokensDelta())(handlers.semanticTokensDelta0)
      ( previousResultId0 )

  def `textDocument/semanticTokens/range`(textDocument: TextDocumentIdentifier, range: Range)
  :   SemanticTokens =

    val range0: Range aka "range" = range.aka["range"]

    focused1(textDocument.uri)(SemanticTokens())(handlers.semanticTokensRange0)
      ( range0 )

  def `textDocument/inlayHint`(textDocument: TextDocumentIdentifier, range: Range)
  :   List[InlayHint] =

    val range0: Range aka "range" = range.aka["range"]

    focused1(textDocument.uri)(Nil)(handlers.inlayHints0)(range0)

  def `textDocument/inlineValue`
    ( textDocument: TextDocumentIdentifier, range: Range, context: InlineValueContext )
  :   List[InlineValue] =

    val range0: Range aka "range" = range.aka["range"]
    val context0: InlineValueContext aka "context" = context.aka["context"]

    focused2(textDocument.uri)(Nil)(handlers.inlineValues0)
      ( range0, context0 )

  def `textDocument/linkedEditingRange`(textDocument: TextDocumentIdentifier, position: Position)
  :   Optional[LinkedEditingRanges] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Unset)(handlers.linkedEditingRange0)(position0)

  def `textDocument/moniker`(textDocument: TextDocumentIdentifier, position: Position)
  :   List[Moniker] =

    val position0: Position aka "position" = position.aka["position"]

    focused1(textDocument.uri)(Nil)(handlers.monikers0)(position0)

  def `textDocument/diagnostic`
    ( textDocument:     TextDocumentIdentifier,
      identifier:       Optional[Text],
      previousResultId: Optional[Text] )
  :   DocumentDiagnosticReport =

    val identifier0: Optional[Text] aka "identifier" = identifier.aka["identifier"]

    val previousResultId0: Optional[Text] aka "previousResultId" =
      previousResultId.aka["previousResultId"]

    focused2(textDocument.uri)(DocumentDiagnosticReport())(handlers.diagnostics0)
      ( identifier0, previousResultId0 )

  def `workspace/diagnostic`
    ( identifier: Optional[Text], previousResultIds: List[PreviousResultId] )
  :   WorkspaceDiagnosticReport =

    val identifier0: Optional[Text] aka "identifier" = identifier.aka["identifier"]

    val previousResultIds0: List[PreviousResultId] aka "previousResultIds" =
      previousResultIds.aka["previousResultIds"]

    ambient2(WorkspaceDiagnosticReport())(handlers.workspaceDiagnostics0)
      ( identifier0, previousResultIds0 )

  def `workspace/symbol`(query: Text): List[WorkspaceSymbol] =
    val query0: Text aka "query" = query.aka["query"]

    ambient1(Nil)(handlers.workspaceSymbols0)(query0)

  private def seek(commands: List[(Text, AnyRef)], command: Text): AnyRef | Null =
    commands.seek(_._1 == command).let(_(1)).or(null)

  def `workspace/executeCommand`(command: Text, arguments: Optional[List[Json]]): Optional[Json] =
    val arguments0: Optional[List[Json]] aka "arguments" = arguments.aka["arguments"]

    val slot = seek(handlers.commands0, command)

    if slot != null then ambient1(Unset)(slot)(arguments0) else
      cell.fault =
        Lsp.Error(Lsp.Error.Reason.InvalidParams, t"the command $command is not registered")

      Unset

  def `workspace/didChangeConfiguration`(settings: Json): Unit =
    val settings0: Json aka "settings" = settings.aka["settings"]

    ambient1(())(handlers.configuration0)(settings0)

  def `workspace/didChangeWatchedFiles`(changes: List[FileEvent]): Unit =
    val changes0: List[FileEvent] aka "changes" = changes.aka["changes"]

    ambient1(())(handlers.watchedFiles0)(changes0)

  def `workspace/didChangeWorkspaceFolders`(event: WorkspaceFoldersChangeEvent): Unit =
    val event0: WorkspaceFoldersChangeEvent aka "event" = event.aka["event"]

    ambient1(())(handlers.foldersChanged0)(event0)

  def `workspace/willCreateFiles`(files: List[FileCreate]): Optional[WorkspaceEdit] =
    val files0: List[FileCreate] aka "files" = files.aka["files"]

    ambient1(Unset)(handlers.creatingFiles0)(files0)

  def `workspace/didCreateFiles`(files: List[FileCreate]): Unit =
    val files0: List[FileCreate] aka "files" = files.aka["files"]

    ambient1(())(handlers.createdFiles0)(files0)

  def `workspace/willRenameFiles`(files: List[FileRename]): Optional[WorkspaceEdit] =
    val files0: List[FileRename] aka "files" = files.aka["files"]

    ambient1(Unset)(handlers.renamingFiles0)(files0)

  def `workspace/didRenameFiles`(files: List[FileRename]): Unit =
    val files0: List[FileRename] aka "files" = files.aka["files"]

    ambient1(())(handlers.renamedFiles0)(files0)

  def `workspace/willDeleteFiles`(files: List[FileDelete]): Optional[WorkspaceEdit] =
    val files0: List[FileDelete] aka "files" = files.aka["files"]

    ambient1(Unset)(handlers.deletingFiles0)(files0)

  def `workspace/didDeleteFiles`(files: List[FileDelete]): Unit =
    val files0: List[FileDelete] aka "files" = files.aka["files"]

    ambient1(())(handlers.deletedFiles0)(files0)

  def `$/setTrace`(value: Text): Unit = trace0() = value

  def `completionItem/resolve`(item: CompletionItem): CompletionItem =
    val item0: CompletionItem aka "item" = item.aka["item"]

    ambient1(item)(handlers.resolveCompletion0)(item0)

  def `codeAction/resolve`(codeAction: CodeAction): CodeAction =
    val item0: CodeAction aka "item" = codeAction.aka["item"]

    ambient1(codeAction)(handlers.resolveCodeAction0)(item0)

  def `codeLens/resolve`(codeLens: CodeLens): CodeLens =
    val item0: CodeLens aka "item" = codeLens.aka["item"]

    ambient1(codeLens)(handlers.resolveCodeLens0)(item0)

  def `documentLink/resolve`(documentLink: DocumentLink): DocumentLink =
    val item0: DocumentLink aka "item" = documentLink.aka["item"]

    ambient1(documentLink)(handlers.resolveDocumentLink0)(item0)

  def `inlayHint/resolve`(inlayHint: InlayHint): InlayHint =
    val item0: InlayHint aka "item" = inlayHint.aka["item"]

    ambient1(inlayHint)(handlers.resolveInlayHint0)(item0)

  def `workspaceSymbol/resolve`(workspaceSymbol: WorkspaceSymbol): WorkspaceSymbol =
    val item0: WorkspaceSymbol aka "item" = workspaceSymbol.aka["item"]

    ambient1(workspaceSymbol)(handlers.resolveWorkspaceSymbol0)(item0)
