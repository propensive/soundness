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
import scala.collection.mutable as scm

import java.io as ji
import java.util.concurrent as juc

import soundness.*
import proscenium.dysasymptotics.linearSize // the suites read list sizes; the cost is irrelevant here

import codepages.utf8Codepage
import affirmations.trueFalseAffirmation
import errorDiagnostics.stackTracesDiagnostics
import logging.silentLogging
import probates.awaitProbate
import strategies.throwUnsafely
import threads.virtualThreads
import workingDirectories.javaBaseWorkingDirectory
import environments.javaBaseEnvironment

// Kept as a top-level object (its own class) rather than nested in `Tests` so the LSP codecs the
// dispatcher inlines do not add to the `Tests` class, which would otherwise exceed the JVM
// per-class size limit. The session and dispatcher are built once and sealed pure: a live
// capability may not inhabit an object field, but this fixture drives dispatch synchronously and
// retains nothing beyond the tests.
object TestServer uses soundness.threads initially:
  import Lsp.*

  // What the `changed` handler last saw: the version, how many changes, and their edits.
  private val unseen: (Int, Int, List[Lsp.Document.Edit]) = (0, 0, List())
  val seen: Atomic.Ref[(Int, Int, List[Lsp.Document.Edit])] = Atomic.Ref(unseen)

  // Built once and stored behind an erased rim: a live session may not inhabit an object field,
  // and these tests drive the dispatcher synchronously, confining nothing.
  // The session's monitor is this block's: these tests ask nothing of a client, which is all it
  // would be waited under.
  private val fixture: AnyRef = supervise:
    val registry: Lsp.Registry^ = Lsp.Registry()
    given registry0: (Lsp.Registry^{registry}) = registry

    opened:
      client.publishDiagnostics
        ( document.uri,
          List
            ( Diagnostic
                ( range    = Range(Position(0, 0), Position(0, 1)),
                  severity = DiagnosticSeverity.Error,
                  message  = t"oops" ) ) )

    hover(Hover(MarkupContent(value = document.text)))
    changed(seen() = (document.version, changes.size, edits))
    saved(client.progress(t"token".in[Json], t"begin".in[Json]))

    documentHighlights:
      List(DocumentHighlight(Range(position, position), DocumentHighlightKind.Write))

    foldingRanges(List(FoldingRange(startLine = 0, endLine = 4, kind = t"region")))
    prepareRename(Range(position, position))

    callHierarchy(Nil)
      ( List
          ( CallHierarchyIncomingCall
              (from = item, fromRanges = List(item[CallHierarchyItem].range)) ),
        Nil )

    inlayHints(List(InlayHint(range.start, label = t": Int", kind = InlayHintKind.Type)))
    command(t"do.thing")(t"do.thing".in[Json])

    command(t"test.fail"):
      raise(Lsp.Error(Lsp.Error.Reason.RequestFailed, t"deliberate"))
      Unset

    resolveCompletion(item[CompletionItem].copy(detail = t"resolved"))

    definition:
      List(LocationLink(document.uri, document.fullRange, Range(position, position)))

    workspaceDiagnostics:
      WorkspaceDiagnosticReport
        ( previousResultIds.map: previous =>
            WorkspaceDocumentDiagnosticReport(previous.uri, kind = t"unchanged", resultId = identifier) )

    Universal.cast[AnyRef](LspSession(registry, t"Test", t"1.0"))

  private val dispatch0: AnyRef = Universal.cast[AnyRef](Lsp.Dispatch(Universal.cast[Lsp](fixture)))

  def session: LspSession^ = Universal.cast[LspSession](fixture)

  def dispatch(json: Json): Optional[Json] =
    Universal.cast[Json => Optional[Json]](dispatch0)(json)

  // Dispatch plus the session's fault-aware conclusion, as `Lsp.listen` performs it.
  def roundtrip(json: Json): Optional[Json] = session.conclude(json, dispatch(json))

// A server whose capabilities need the forms which say more than a flag, and which decides some
// of them when `initialize` arrives. Top-level, as `TestServer` is.
object CapabilityFixture uses soundness.threads:
  import Lsp.*

  // What the server knows only at run time: read by the negotiator, set by a test.
  val running: Atomic.Ref[Boolean] = Atomic.Ref(true)

  val capabilities: Text =
    t"""{"general":{"positionEncodings":["utf-8","utf-16"]},"textDocument":{"definition":{"linkSupport":true},"references":{"dynamicRegistration":true},"hover":{"contentFormat":["markdown","plaintext"]},"documentSymbol":{"hierarchicalDocumentSymbolSupport":"yes"}},"workspace":{"workspaceEdit":{"documentChanges":true,"resourceOperations":["create"]}}}"""

  // The `capabilities` of the answer to `initialize`, as they are sent. The session is made
  // for each call, and lives no longer than it.
  def initialized(): Json = supervise:
    val registry: Lsp.Registry^ = Lsp.Registry()
    given registry0: (Lsp.Registry^{registry}) = registry

    rename(WorkspaceEdit())
    prepareRename(Range(position, position))
    codeActions(Nil)
    resolveCodeAction(item[CodeAction])
    inlayHints(Nil)
    resolveInlayHint(item[InlayHint])
    workspaceSymbols(Nil)
    resolveWorkspaceSymbol(item[WorkspaceSymbol])
    semanticTokens(SemanticTokensLegend(List(t"keyword"), Nil))(SemanticTokens())
    semanticTokensDelta(SemanticTokensDelta())
    saved(())
    saving(())
    createdFiles(())
    renamingFiles(Unset)
    foldersChanged(())
    hover(Hover(MarkupContent(value = document.text)))

    negotiate: (client, server) =>
      server.copy
        ( hoverProvider           = if running() then true else Unset,
          definitionProvider      = client.definitionLinks,
          documentSymbolProvider  = client.hierarchicalSymbols,
          referencesProvider      = client.dynamic(t"textDocument.references") )

    val session: LspSession^ = LspSession(registry, t"Capable", t"1.0")
    session.initialize(Unset, Unset, Unset, Unset, capabilities.as[Json], Unset).capabilities.in[Json]

  def read(): ServerCapabilities = initialized().as[ServerCapabilities]

  def client: ClientCapabilities = ClientCapabilities(capabilities.as[Json])

// The payloads whose fields were added after the first pass over the protocol, each sent through
// its codec and back. Top-level, as `TestServer` is, to keep the codecs out of `Tests`.
object PayloadFixture:
  import Lsp.*

  val range: Range = Range(Position(1, 2), Position(1, 7))
  val place: Location = Location(t"file:///lear", range)
  def wire[value: Encodable in Json](value: value): Text = value.in[Json].encode

  def diagnostic: Diagnostic =
    val sent =
      Diagnostic
        ( range              = range,
          message            = t"never used",
          relatedInformation = List(DiagnosticRelatedInformation(place, t"declared here")),
          tags               = List(DiagnosticTag.Unnecessary, DiagnosticTag.Deprecated),
          codeDescription    = CodeDescription(t"https://example.com/unused"),
          data               = 7.in[Json] )

    wire(sent).as[Json].as[Diagnostic]

  def diagnosticTags: Text =
    val tags: List[DiagnosticTag] = List(DiagnosticTag.Unnecessary, DiagnosticTag.Deprecated)
    wire(tags)

  def completion: CompletionItem =
    val sent =
      CompletionItem
        ( label               = t"cordelia",
          textEdit            = TextEdit(range, t"cordelia()"),
          additionalTextEdits = List(TextEdit(Range(Position(0, 0), Position(0, 0)), t"import lear.*")),
          sortText            = t"0001",
          filterText          = t"cord",
          insertTextFormat    = InsertTextFormat.Snippet,
          labelDetails        = CompletionItemLabelDetails(t"(): Daughter", t"lear"),
          tags                = List(CompletionItemTag.Deprecated) )

    wire(sent).as[Json].as[CompletionItem]

  def action: CodeAction =
    val sent =
      CodeAction
        ( title       = t"Banish",
          command     = Command(t"Banish", t"lear.banish"),
          diagnostics = List(Diagnostic(range = range, message = t"unkind")),
          isPreferred = true )

    wire(sent).as[Json].as[CodeAction]

  def context: CodeActionContext =
    t"""{"diagnostics":[],"only":["source.fixAll"],"triggerKind":2}""".as[Json].as[CodeActionContext]

  def changes: List[DocumentChange] =
    val sent =
      WorkspaceEdit
        ( documentChanges =
            List
              ( TextDocumentEdit
                  ( OptionalVersionedTextDocumentIdentifier(t"file:///lear", 4),
                    List(TextEdit(range, t"storm")) ),
                CreateFile(t"file:///fool", CreateFileOptions(overwrite = true)),
                RenameFile(t"file:///kent", t"file:///caius"),
                DeleteFile(t"file:///oswald", DeleteFileOptions(recursive = true)) ) )

    wire(sent).as[Json].as[WorkspaceEdit].documentChanges.or(Nil)

  def unversioned: Text = wire(OptionalVersionedTextDocumentIdentifier(t"file:///lear"))

  def unversionedRead: OptionalVersionedTextDocumentIdentifier =
    unversioned.as[Json].as[OptionalVersionedTextDocumentIdentifier]

  def hint: InlayHint =
    InlayHint
      ( position = Position(0, 3),
        label    = t": Daughter",
        parts    = List(InlayHintLabelPart(t": "), InlayHintLabelPart(t"Daughter", location = place)) )

  def hintParts: InlayHint = wire(hint).as[Json].as[InlayHint]
  def hintText: InlayHint = t"""{"position":{"line":0,"character":3},"label":": King"}""".as[Json].as[InlayHint]
  def hintLabel: Text = wire(hint.copy(parts = Unset))

  def parameter: Text = wire(ParameterInformation(t"heir", offsets = (4, 8)))

  def parameters: List[ParameterInformation] =
    t"""[{"label":[4,8],"documentation":{"kind":"markdown","value":"the heir"}},{"label":"realm"}]"""
    . as[Json]
    . as[List[ParameterInformation]]

  def help: SignatureHelp =
    wire(SignatureHelp(List(SignatureInformation(t"divide(heir, realm)")), 0, 1)).as[Json].as[SignatureHelp]

  def targets: List[Target] =
    val sent: List[Target] = List(place, LocationLink(t"file:///fool", range, range, range))
    wire(sent).as[Json].as[List[Target]]

  def report: DocumentDiagnosticReport =
    val related = DocumentDiagnosticReport(items = List(Diagnostic(range = range, message = t"unkind")))

    wire(DocumentDiagnosticReport(relatedDocuments = Map(t"file:///fool" -> related))).as[Json]
    . as[DocumentDiagnosticReport]

  def inlineValues: List[InlineValue] =
    val sent: List[InlineValue] =
      List
        ( InlineValueText(range, t"blow"),
          InlineValueVariableLookup(range, t"winds"),
          InlineValueEvaluatableExpression(range, t"crack(cheeks)") )

    wire(sent).as[Json].as[List[InlineValue]]

// Drives `Lsp.listen` end-to-end over an in-memory transport, capturing what an `Lsp.Observer`
// sees. Top-level for the same reason as `TestServer`: `listen` inlines the LSP codecs, which
// would otherwise count against the `Tests` class's size.
object TrafficFixture uses soundness.threads:
  import Lsp.*

  val request: Text =
    t"""{"jsonrpc":"2.0","id":0,"method":"initialize","params":{"capabilities":{}}}"""

  // Every message the observer saw, as (direction, body) pairs in the order they were observed.
  // The input ends with the request, so its response is still to be written when the reader
  // returns: `listen` writes what is queued before it does.
  lazy val observed: List[(Text, Text)] = exchange(List(request))(0)

  def body(id: Int, method: Text): Text =
    t"""{"jsonrpc":"2.0","id":$id,"method":"$method","params":{"capabilities":{}}}"""

  def notice(method: Text): Text = t"""{"jsonrpc":"2.0","method":"$method"}"""

  // A whole life: a request too early, the initialization, a request the server answers, its
  // shutdown, a request too late, and the exit; then a request which is never to be read.
  lazy val life: (List[(Text, Text)], Boolean) =
    exchange
      ( List
          ( body(1, t"workspace/symbol"),
            notice(t"initialized"),
            body(2, t"initialize"),
            body(3, t"initialize"),
            body(4, t"shutdown"),
            body(5, t"shutdown"),
            notice(t"exit"),
            body(6, t"shutdown") ) )

  // What the server sent, as the id and the error code (or zero) of each response.
  def answers(traffic: List[(Text, Text)]): List[(Int, Int)] =
    import dynamicAccess.dynamicJson

    traffic.filter(_(0) == t"send").map: (_, message) =>
      val json = message.as[Json]
      (json.id.as[Int], safely(json.error.code.as[Int]).or(0))

  // Serves the messages from an in-memory input, and gives what the observer saw with whether
  // the input was read to its end.
  def exchange(messages: List[Text]): (List[(Text, Text)], Boolean) =
    val log: scm.ArrayBuffer[(Text, Text)] = scm.ArrayBuffer()
    val mutex: Mutex = Mutex()
    val drained: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

    val observer = new Observer:
      def received(message: Text): Unit = mutex(log.append((t"recv", message)))
      def sent(message: Text): Unit = mutex(log.append((t"send", message)))

    val framed: Text =
      messages.map { message => t"Content-Length: ${message.in[Data].length}\r\n\r\n"+message }
      . join

    val in: ji.InputStream = new ji.ByteArrayInputStream(framed.s.getBytes("UTF-8").nn):
      override def read(array: scala.Array[Byte] | Null, offset: Int, length: Int): Int =
        val count = super.read(array, offset, length)
        if count == -1 then drained.set(true)
        count

    val out: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
    given Stdio = Stdio(ji.PrintStream(out, true), null, in, termcapDefinitions.basicTermcap)

    supervise:
      Lsp.listen(t"Test", t"1.0", observer):
        hover(Hover(MarkupContent(value = document.text)))

    (List.from(mutex(log.toList)), drained.get)

// A server whose first request waits, with two changes and a second request read behind it.
// Top-level, as `TestServer` is.
object ConcurrencyFixture uses soundness.threads, exegesis.TrafficFixture initially:
  import Lsp.*

  def change(version: Int, text: Text): Text =
    t"""{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///storm","version":$version},"contentChanges":[{"text":"$text"}]}}"""

  def ask(id: Int, method: Text): Text =
    t"""{"jsonrpc":"2.0","id":$id,"method":"$method","params":{"textDocument":{"uri":"file:///storm"},"position":{"line":0,"character":0}}}"""

  val messages: List[Text] =
    List
      ( TrafficFixture.body(0, t"initialize"),
        t"""{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///storm","languageId":"text","version":1,"text":"blow"}}}""",
        ask(1, t"textDocument/hover"),
        change(2, t"blow, winds"),
        change(3, t"blow, winds, and crack"),
        ask(2, t"textDocument/completion") )

  // The responses in the order they were sent: each its id, and what its handler saw of the
  // document.
  lazy val answers: List[(Int, Text)] =
    import dynamicAccess.dynamicJson

    val log: scm.ArrayBuffer[Text] = scm.ArrayBuffer()
    val mutex: Mutex = Mutex()

    // Released when the second request's answer has been written, which is what the first
    // request's handler waits for.
    val second: juc.CountDownLatch = juc.CountDownLatch(1)

    val observer = new Observer:
      def received(message: Text): Unit = ()

      def sent(message: Text): Unit =
        mutex(log.append(message))
        if safely(message.as[Json].id.as[Int]).or(0) == 2 then second.countDown()

    val framed: Text =
      messages.map { message => t"Content-Length: ${message.in[Data].length}\r\n\r\n"+message }
      . join

    val in: ji.InputStream = ji.ByteArrayInputStream(framed.s.getBytes("UTF-8").nn)
    val out: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
    given Stdio = Stdio(ji.PrintStream(out, true), null, in, termcapDefinitions.basicTermcap)

    supervise:
      Lsp.listen(t"Test", t"1.0", observer):
        hover:
          second.await(10, juc.TimeUnit.SECONDS)
          Hover(MarkupContent(value = t"${document.version}:${document.text}"))

        complete():
          CompletionList(items = List(CompletionItem(label = t"${document.version}:${document.text}")))

    List.from(mutex(log.toList)).map(_.as[Json]).map: json =>
      val id = json.id.as[Int]

      val seen: Text =
        if id == 1 then json.result.as[Hover].contents.value
        else if id == 2 then json.result.as[CompletionList].items.map(_.label).join
        else t""

      (id, seen)

// A server one of whose requests is cancelled while its handler waits, and another of whose
// handlers reports on the tokens it was sent. Top-level, as `TestServer` is.
object CancellationFixture uses soundness.threads, exegesis.ConcurrencyFixture initially,
    exegesis.TrafficFixture initially:
  import Lsp.*

  val messages: List[Text] =
    List
      ( TrafficFixture.body(0, t"initialize"),
        t"""{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///storm","languageId":"text","version":1,"text":"blow"}}}""",
        ConcurrencyFixture.ask(1, t"textDocument/hover"),
        t"""{"jsonrpc":"2.0","method":"$$/cancelRequest","params":{"id":1}}""",
        t"""{"jsonrpc":"2.0","id":2,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///storm"},"position":{"line":0,"character":0},"workDoneToken":"work","partialResultToken":"part"}}""",
        t"""{"jsonrpc":"2.0","method":"$$/cancelRequest","params":{"id":9}}""" )

  // Whether the handler was told of its cancellation, and whether it then found itself
  // cancelled.
  val told: Atomic.Ref[Boolean] = Atomic.Ref(false)
  val found: Atomic.Ref[Boolean] = Atomic.Ref(false)

  // Everything the server sent, in order.
  lazy val sent: List[Json] =
    val log: scm.ArrayBuffer[Text] = scm.ArrayBuffer()
    val mutex: Mutex = Mutex()
    val stop: juc.CountDownLatch = juc.CountDownLatch(1)

    val observer = new Observer:
      def received(message: Text): Unit = ()
      def sent(message: Text): Unit = mutex(log.append(message))

    val framed: Text =
      messages.map { message => t"Content-Length: ${message.in[Data].length}\r\n\r\n"+message }
      . join

    val in: ji.InputStream = ji.ByteArrayInputStream(framed.s.getBytes("UTF-8").nn)
    val out: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
    given Stdio = Stdio(ji.PrintStream(out, true), null, in, termcapDefinitions.basicTermcap)

    supervise:
      Lsp.listen(t"Test", t"1.0", observer):
        hover:
          workspace.onCancel: () =>
            told() = true
            stop.countDown()

          stop.await(10, juc.TimeUnit.SECONDS)
          found() = workspace.cancelled
          Hover(MarkupContent(value = document.text))

        complete():
          workspace.progress(WorkDoneProgressBegin(t"Searching", percentage = 0))
          workspace.partial(CompletionList(items = List(CompletionItem(label = t"winds"))))
          workspace.progress(WorkDoneProgressEnd(t"Found"))
          CompletionList()

    List.from(mutex(log.toList)).map(_.as[Json])

  // The answers to a request, each as its error's code, or zero.
  def answers(id: Int): List[Int] =
    import dynamicAccess.dynamicJson

    sent.filter { json => safely(json.id.as[Int]).or(-1) == id }.map: json =>
      safely(json.error.code.as[Int]).or(0)

  // What was reported on a token: each value's kind, or the labels of a partial result.
  def reported(token: Text): List[Text] =
    import dynamicAccess.dynamicJson

    sent.filter { json => safely(json.params.token.as[Text]).or(t"") == token }.map: json =>
      safely(json.params.value.as[WorkDoneProgress]).let:
        case WorkDoneProgressBegin(title, _, _, percentage, _) => t"begin:$title:${percentage.or(-1)}"
        case WorkDoneProgressReport(_, message, _, _)          => t"report:${message.or(t"")}"
        case WorkDoneProgressEnd(message, _)                   => t"end:${message.or(t"")}"

      . or(t"")

  def partial: List[Text] =
    import dynamicAccess.dynamicJson

    sent.filter { json => safely(json.params.token.as[Text]).or(t"") == t"part" }.flatMap: json =>
      json.params.value.as[CompletionList].items.map(_.label)

// Runs a real `Lsp.listen` server on its own task, joined to a client by a pair of pipes: an
// exchange that crosses the framing and the codecs in both directions, exactly as it would between
// an editor and a language server it launched. Top-level for the same reason as `TestServer`: both
// halves inline the LSP codecs, which would otherwise count against the `Tests` class's size.
object LoopbackFixture uses soundness.threads:
  import Lsp.*

  // A listener that records what the server said unbidden.
  class Record() extends Lsp.Listener:
    private val log: scm.ArrayBuffer[Text] = scm.ArrayBuffer()
    private val mutex: Mutex = Mutex()
    def notes: List[Text] = mutex(List.from(log.toList))

    override def diagnostics(uri: Text, version: Optional[Int], reports: List[Diagnostic]): Unit =
      val messages = reports.map(_.message).join(t",")
      mutex(log.append(t"diagnostics:$uri:$messages"))

    override def message(kind: MessageType, text: Text): Unit =
      mutex(log.append(t"message:$text"))

    override def createProgress(token: Json): Unit = mutex(log.append(t"token:${token.as[Text]}"))

    override def register(registrations: List[Registration]): Unit =
      mutex(log.append(t"register:${registrations.map(_.method).join(t",")}"))

    override def refresh(shown: Text): Unit = mutex(log.append(t"refresh:$shown"))

    override def configuration(items: List[ConfigurationItem]): List[Json] =
      items.map { item => t"${item.section.or(t"")}'s".in[Json] }

    override def progress(token: Json, value: Json): Unit =
      val kind: Text = safely(value.as[WorkDoneProgress]).let:
        case begin: WorkDoneProgressBegin => begin.title
        case _                            => t"other"

      . or(t"unread")

      mutex(log.append(t"progress:$kind"))

    // One request which is not modelled, answered raw.
    override def request(method: Text, params: Json): Optional[Json] =
      if method == t"workspace/applyEdit"
      then ApplyWorkspaceEditResult(true, t"answered raw").in[Json] else Unset

  def connect[result](using listener: Lsp.Listener^)(lambda: (session: Lsp.Connection^) ?=> result)
  :   result =

    val toServer: ji.PipedOutputStream = ji.PipedOutputStream()
    val serverIn: ji.PipedInputStream = ji.PipedInputStream(toServer, 65536)
    val toClient: ji.PipedOutputStream = ji.PipedOutputStream()
    val clientIn: ji.PipedInputStream = ji.PipedInputStream(toClient, 65536)

    given stdio: Stdio =
      Stdio(ji.PrintStream(toClient, true), null, serverIn, termcapDefinitions.basicTermcap)

    supervise:
      async:
        Lsp.listen(t"Loopback", t"1.0"):
          opened:
            client.publishDiagnostics
              ( document.uri,
                List
                  ( Diagnostic
                      ( range    = document.fullRange,
                        severity = DiagnosticSeverity.Warning,
                        message  = t"opened" ) ) )

          hover(Hover(MarkupContent(value = document.text)))

          complete():
            CompletionList(items = List(CompletionItem(label = t"loopback")))

          command(t"test.fail"):
            raise(Lsp.Error(Lsp.Error.Reason.RequestFailed, t"deliberate"))
            Unset

          // Asks the client for each thing a server may ask, and answers with what it was told.
          command(t"test.ask"):
            val token: Json = t"build".in[Json]
            client.createProgress(token)
            client.progress(token, WorkDoneProgressBegin(t"Building"))
            client.register(Registration(t"1", t"textDocument/rename"))
            client.refreshDiagnostics()
            val settings: List[Json] = client.configuration(ConfigurationItem(section = t"lear"))
            val applied = client.applyEdit(WorkspaceEdit())

            t"${settings.map(_.as[Text]).join(t",")}:${applied.failureReason.or(t"")}".in[Json]

      Lsp.Server.streams(clientIn, toServer).session: connection ?=>
        lambda

// Editor, proxy and server, all three in this process, joined by two pairs of pipes: the editor
// speaks to the proxy over the proxy's own standard input and output, and the proxy holds a session
// with the server it forwards to. Nothing here knows it is not talking to a real language server
// over a real subprocess pipe.
object ProxyFixture uses soundness.threads:
  import Lsp.*

  // The command a `workspace/executeCommand` request names, or nothing for any other message.
  // Decoded in a `try` rather than with `safely`, here and below: a decodable cannot thread the
  // boundary tactic under separation checking.
  def commandName(message: Json): Text =
    import dynamicAccess.dynamicJson
    try Lsp.params(message).command.as[Text] catch case _: Exception => t""

  def connect[result](using listener: Lsp.Listener^)
     ( lambda: (session: Lsp.Connection^) ?=> result )
  :   result =

    val toServer: ji.PipedOutputStream = ji.PipedOutputStream()
    val serverIn: ji.PipedInputStream = ji.PipedInputStream(toServer, 65536)
    val fromServer: ji.PipedOutputStream = ji.PipedOutputStream()
    val serverOut: ji.PipedInputStream = ji.PipedInputStream(fromServer, 65536)
    val toProxy: ji.PipedOutputStream = ji.PipedOutputStream()
    val proxyIn: ji.PipedInputStream = ji.PipedInputStream(toProxy, 65536)
    val fromProxy: ji.PipedOutputStream = ji.PipedOutputStream()
    val proxyOut: ji.PipedInputStream = ji.PipedInputStream(fromProxy, 65536)

    // What the proxy learned from the server before the editor asked it anything.
    val startup: Promise[Json] = Promise()

    supervise:
      async:
        given stdio: Stdio =
          Stdio(ji.PrintStream(fromServer, true), null, serverIn, termcapDefinitions.basicTermcap)

        Lsp.listen(t"Upstream", t"1.0"):
          opened:
            client.publishDiagnostics
              ( document.uri,
                List
                  ( Diagnostic
                      ( range    = document.fullRange,
                        severity = DiagnosticSeverity.Warning,
                        message  = t"upstream" ) ) )

          hover(Hover(MarkupContent(value = document.text)))

          complete():
            CompletionList(items = List(CompletionItem(label = t"upstream")))

          command(t"test.classpath")(t"a.jar".in[Json])

      async:
        given stdio: Stdio =
          Stdio(ji.PrintStream(fromProxy, true), null, proxyIn, termcapDefinitions.basicTermcap)

        Lsp.proxy(Lsp.Server.streams(serverOut, toServer)):
          rewrite.capabilities(_.copy(renameProvider = true))
          rewrite.hover: hover =>
            hover.copy(contents = MarkupContent(value = t"[${hover.contents.value}]"))

          rewrite.diagnostics(_.map(_.copy(message = t"proxied")))

          // Asked as soon as the server has been initialized, and kept for whoever wants it.
          // A hook is kept by the proxy and outlives this block, so it may not raise to this
          // task's tactic: each handles what the server might raise with one of its own.
          rewrite.connected:
            startup.offer(safely(upstream.execute(t"test.classpath")).or(t"none".in[Json]))

          // Two commands the server upstream knows nothing about, answered by the proxy out of
          // what it asked the server itself: one asked here and now, one asked at startup.
          rewrite.outbound: (method, message) =>
            val name: Text = ProxyFixture.commandName(message)

            if name == t"proxy.now" then
              Transit.Answer(safely(upstream.execute(t"test.classpath")).or(t"none".in[Json]))

            else if name == t"proxy.startup"
            then Transit.Answer(safely(startup.await()).or(t"none".in[Json]))
            else Transit.Forward

      Lsp.Server.streams(proxyOut, toProxy).session: connection ?=>
        lambda

object Tests extends Suite("lsp", m"Exegesis Tests") uses soundness.threads:
  import Lsp.*

  def run(): Unit =
    suite(m"Integer enum codecs"):
      test(m"DiagnosticSeverity encodes to its protocol number"):
        val number: Text = DiagnosticSeverity.Warning.in[Json].encode
        number
      . assert(_ == t"2")

      test(m"DiagnosticSeverity decodes from its protocol number"):
        2.in[Json].as[DiagnosticSeverity]
      . assert(_ == DiagnosticSeverity.Warning)

      test(m"TextDocumentSyncKind is numbered from zero"):
        val number: Text = TextDocumentSyncKind.Full.in[Json].encode
        number
      . assert(_ == t"1")

    suite(m"Content-Length framing"):
      test(m"a framed message is unframed to its body"):
        Iterator(t"Content-Length: 5\r\n\r\n12345".in[Data]).frames[ContentLength].map(_.utf8)
        . to[List]
      . assert(_ == List(t"12345"))

      test(m"a multi-byte UTF-8 body is framed by byte length, not character count"):
        val body = t"""{"k":"café"}"""
        val message = t"Content-Length: ${body.in[Data].length}\r\n\r\n"+body
        Iterator(message.in[Data]).frames[ContentLength].map(_.utf8).to[List]
      . assert(_ == List(t"""{"k":"café"}"""))

    suite(m"Dispatch"):
      test(m"initialize answers with the derived capabilities"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":0,"method":"initialize","params":{"capabilities":{}}}"""
          . as[Json]

        TestServer.dispatch(request).let: response =>
          val capabilities = response.as[JsonRpc.Response].result.as[InitializeResult].capabilities

          capabilities.hoverProvider == true
          && capabilities.textDocumentSync == TextDocumentSyncKind.Incremental
          && capabilities.completionProvider.absent
      . check(_ == true)

      test(m"opening a document publishes a diagnostic to the client"):
        val request: Json =
          t"""{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///x","languageId":"text","version":1,"text":"hello world"}}}"""
          . as[Json]

        TestServer.dispatch(request)
        TestServer.session.outgoing.head.let(_.as[JsonRpc.Request].method)
      . check(_ == t"textDocument/publishDiagnostics")

      test(m"a hover request is answered from the ambient document"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":1,"method":"textDocument/hover","params":{"textDocument":{"uri":"file:///x"},"position":{"line":0,"character":0}}}"""
          . as[Json]

        TestServer.dispatch(request).let(_.as[JsonRpc.Response].result.as[Hover].contents.value)
      . check(_ == t"hello world")

      test(m"an incremental change splices at UTF-16 offsets"):
        val change: Json =
          t"""{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///x","version":2},"contentChanges":[{"range":{"start":{"line":0,"character":6},"end":{"line":0,"character":11}},"text":"scala"}]}}"""
          . as[Json]

        val request: Json =
          t"""{"jsonrpc":"2.0","id":2,"method":"textDocument/hover","params":{"textDocument":{"uri":"file:///x"},"position":{"line":0,"character":0}}}"""
          . as[Json]

        TestServer.dispatch(change)
        TestServer.dispatch(request).let(_.as[JsonRpc.Response].result.as[Hover].contents.value)
      . check(_ == t"hello scala")

      test(m"a batch of changes applies in order"):
        val change: Json =
          t"""{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///x","version":3},"contentChanges":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":5}},"text":"café"},{"range":{"start":{"line":0,"character":5},"end":{"line":0,"character":10}},"text":"lsp"}]}}"""
          . as[Json]

        val request: Json =
          t"""{"jsonrpc":"2.0","id":3,"method":"textDocument/hover","params":{"textDocument":{"uri":"file:///x"},"position":{"line":0,"character":0}}}"""
          . as[Json]

        TestServer.dispatch(change)
        TestServer.dispatch(request).let(_.as[JsonRpc.Response].result.as[Hover].contents.value)
      . check(_ == t"café lsp")

      test(m"a document-highlight request encodes its kind as a protocol number"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":4,"method":"textDocument/documentHighlight","params":{"textDocument":{"uri":"file:///x"},"position":{"line":1,"character":2}}}"""
          . as[Json]

        TestServer.dispatch(request).let: response =>
          response.as[JsonRpc.Response].result.as[List[DocumentHighlight]].head.let(_.kind)
      . check(_ == DocumentHighlightKind.Write)

      test(m"a folding-range request is answered with the folding ranges"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":5,"method":"textDocument/foldingRange","params":{"textDocument":{"uri":"file:///x"}}}"""
          . as[Json]

        TestServer.dispatch(request).let: response =>
          response.as[JsonRpc.Response].result.as[List[FoldingRange]].head.let(_.endLine)
      . check(_ == 4)

      test(m"a prepareRename request decodes a position and returns a range"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":6,"method":"textDocument/prepareRename","params":{"textDocument":{"uri":"file:///x"},"position":{"line":3,"character":5}}}"""
          . as[Json]

        TestServer.dispatch(request).let(_.as[JsonRpc.Response].result.as[Range].start.line)
      . check(_ == 3)

      test(m"an incomingCalls request decodes a CallHierarchyItem param and echoes it"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":7,"method":"callHierarchy/incomingCalls","params":{"item":{"name":"hal","kind":12,"uri":"file:///x","range":{"start":{"line":0,"character":0},"end":{"line":0,"character":3}},"selectionRange":{"start":{"line":0,"character":0},"end":{"line":0,"character":3}}}}}"""
          . as[Json]

        TestServer.dispatch(request).let: response =>
          response.as[JsonRpc.Response].result.as[List[CallHierarchyIncomingCall]].head.let(_.from.name)
      . check(_ == t"hal")

      test(m"an inlayHint request encodes its kind as a protocol number"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":8,"method":"textDocument/inlayHint","params":{"textDocument":{"uri":"file:///x"},"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}}}}"""
          . as[Json]

        TestServer.dispatch(request).let(_.as[JsonRpc.Response].result.as[List[InlayHint]].head.let(_.kind))
      . check(_ == InlayHintKind.Type)

      test(m"a registered command is dispatched by name"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":9,"method":"workspace/executeCommand","params":{"command":"do.thing","arguments":[]}}"""
          . as[Json]

        TestServer.dispatch(request).let(_.as[JsonRpc.Response].result.as[Text])
      . check(_ == t"do.thing")

      test(m"a $$/setTrace notification is dispatched without a response"):
        val request: Json =
          t"""{"jsonrpc":"2.0","method":"$$/setTrace","params":{"value":"verbose"}}"""
          . as[Json]

        TestServer.dispatch(request)
      . check(_ == Unset)

      test(m"saving a document sends a progress notification to the client"):
        val request: Json =
          t"""{"jsonrpc":"2.0","method":"textDocument/didSave","params":{"textDocument":{"uri":"file:///x"}}}"""
          . as[Json]

        TestServer.dispatch(request)
        TestServer.session.outgoing.head.let(_.as[JsonRpc.Request].method)
      . check(_ == t"$$/progress")

      test(m"a completionItem/resolve request decodes a bare item and resolves it"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":10,"method":"completionItem/resolve","params":{"label":"hal"}}"""
          . as[Json]

        TestServer.dispatch(request).let(_.as[JsonRpc.Response].result.as[CompletionItem].detail)
      . check(_ == t"resolved")

    suite(m"Error responses"):
      import dynamicAccess.dynamicJson

      test(m"a handler fault becomes an error response with its wire code and the request id"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":11,"method":"workspace/executeCommand","params":{"command":"test.fail","arguments":[]}}"""
          . as[Json]

        TestServer.roundtrip(request).let: response =>
          (response.error.code.as[Int], response.id.as[Int])
      . check(_ == (-32803, 11))

      test(m"an unregistered command yields an InvalidParams error response"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":12,"method":"workspace/executeCommand","params":{"command":"no.such","arguments":[]}}"""
          . as[Json]

        TestServer.roundtrip(request).let(_.error.code.as[Int])
      . check(_ == -32602)

      test(m"a document-scoped request for an unopened document yields an error response"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":13,"method":"textDocument/hover","params":{"textDocument":{"uri":"file:///nope"},"position":{"line":0,"character":0}}}"""
          . as[Json]

        TestServer.roundtrip(request).let(_.error.code.as[Int])
      . check(_ == -32602)

      test(m"a notification fault is reported through window/logMessage"):
        val request: Json =
          t"""{"jsonrpc":"2.0","method":"textDocument/didSave","params":{"textDocument":{"uri":"file:///gone"}}}"""
          . as[Json]

        TestServer.roundtrip(request)
        TestServer.session.outgoing.head.let(_.as[JsonRpc.Request].method)
      . check(_ == t"window/logMessage")

      test(m"a request for a method which is not modelled is answered MethodNotFound"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":14,"method":"textDocument/prospero","params":{}}""".as[Json]

        TestServer.roundtrip(request).let: response =>
          (response.error.code.as[Int], response.id.as[Int])
      . check(_ == (-32601, 14))

      test(m"a notification of a method which is not modelled is dropped"):
        val request: Json =
          t"""{"jsonrpc":"2.0","method":"$$/prospero","params":{}}""".as[Json]

        TestServer.roundtrip(request)
      . check(_ == Unset)

      test(m"a request which has no handler is answered MethodNotFound"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":15,"method":"workspace/symbol","params":{"query":"lear"}}"""
          . as[Json]

        TestServer.roundtrip(request).let: response =>
          (response.error.code.as[Int], response.id.as[Int])
      . check(_ == (-32601, 15))

      test(m"a notification which has no handler is not answered"):
        val request: Json =
          t"""{"jsonrpc":"2.0","method":"workspace/didChangeConfiguration","params":{"settings":{}}}"""
          . as[Json]

        TestServer.roundtrip(request)
      . check(_ == Unset)

      test(m"a shutdown is answered though nothing was registered for it"):
        val request: Json = t"""{"jsonrpc":"2.0","id":16,"method":"shutdown"}""".as[Json]
        TestServer.roundtrip(request).let(_.id.as[Int])
      . check(_ == 16)

    suite(m"The lines of a text"):
      val text: Text = t"blow\r\nwinds\ncrack\ryour"
      val lines = Lsp.Lines(text)

      test(m"a character past the end of a line is its end, before a line feed"):
        lines.offset(Position(1, 40)).n0
      . assert(_ == 11)

      test(m"a character past the end of a line is its end, before a carriage return"):
        lines.offset(Position(2, 40)).n0
      . assert(_ == 17)

      test(m"a character past the end of a line is its end, before both"):
        lines.offset(Position(0, 5)).n0
      . assert(_ == 4)

      test(m"a character past the end of the last line is the end of the text"):
        lines.offset(Position(3, 40)).n0
      . assert(_ == 22)

      test(m"a character within a line is unchanged"):
        lines.offset(Position(1, 2)).n0
      . assert(_ == 8)

      test(m"a text has a line more than it has terminators"):
        lines.count
      . assert(_ == 4)

      test(m"a line is given without its terminator"):
        List(lines.line(0), lines.line(1), lines.line(2), lines.line(3), lines.line(4))
      . assert(_ == List(t"blow", t"winds", t"crack", t"your", Unset))

      test(m"an offset is the position it was found from"):
        lines.position(lines.offset(Position(2, 3)))
      . assert(_ == Position(2, 3))

      test(m"an offset past the end of the text is the position of its end"):
        lines.position(99.z)
      . assert(_ == Position(3, 4))

      test(m"a range of a text is read as a range of a document is"):
        lines(Range(Position(0, 2), Position(1, 3)))
      . assert(_ == t"ow\r\nwin")

      test(m"a text which is not a document is read by a document's rules"):
        val state = Document.state(t"file:///lear", t"text", 1, text)
        (state.lines.offset(Position(2, 40)), state.lines.count)
      . assert(_ == (lines.offset(Position(2, 40)), lines.count))

    suite(m"Changes as edits of offsets"):
      val state = Document.state(t"file:///lear", t"text", 1, t"blow\r\nwinds\ncrack\ryour")

      test(m"a range which ends past the end of a line keeps its line break"):
        val change = TextDocumentContentChangeEvent(Range(Position(1, 0), Position(1, 99)), t"rage")
        state.edit(2, List(change))(0).text
      . assert(_ == t"blow\r\nrage\ncrack\ryour")

      test(m"a change is the edit it was, in offsets of the text before it"):
        val change = TextDocumentContentChangeEvent(Range(Position(1, 0), Position(1, 99)), t"rage")
        state.edit(2, List(change))(1)
      . assert(_ == List(Document.Edit(6.z, 11.z, t"rage")))

      test(m"each of several changes is in offsets of the text the one before it made"):
        val first = TextDocumentContentChangeEvent(Range(Position(0, 0), Position(0, 4)), t"rage, blow")
        val second = TextDocumentContentChangeEvent(Range(Position(1, 0), Position(1, 5)), t"")
        state.edit(2, List(first, second))(1)
      . assert(_ == List(Document.Edit(0.z, 4.z, t"rage, blow"), Document.Edit(12.z, 17.z, t"")))

      test(m"a change of the whole text is an edit of all there was"):
        val change = TextDocumentContentChangeEvent(text = t"spout")
        state.edit(2, List(change))(1)
      . assert(_ == List(Document.Edit(0.z, 22.z, t"spout")))

      test(m"the edits make the version the notification names"):
        val change = TextDocumentContentChangeEvent(text = t"spout")
        state.edit(7, List(change))(0).version
      . assert(_ == 7)

      test(m"a handler reads the edits beside the changes"):
        val open: Json =
          t"""{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///storm","languageId":"text","version":1,"text":"blow\\nwinds"}}}"""
          . as[Json]

        val change: Json =
          t"""{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///storm","version":2},"contentChanges":[{"range":{"start":{"line":1,"character":0},"end":{"line":1,"character":5}},"text":"rage"}]}}"""
          . as[Json]

        TestServer.dispatch(open)
        TestServer.dispatch(change)
        TestServer.seen()
      . check(_ == (2, 1, List(Document.Edit(5.z, 10.z, t"rage"))))

    suite(m"Payloads"):
      import PayloadFixture.{range, place}

      test(m"a diagnostic keeps its related places"):
        PayloadFixture.diagnostic.relatedInformation.let(_.map { related => (related.location.uri, related.message) })
      . assert(_ == List((t"file:///lear", t"declared here")))

      test(m"a diagnostic keeps its tags, its code's description and its data"):
        val diagnostic = PayloadFixture.diagnostic
        (diagnostic.tags, diagnostic.codeDescription.let(_.href), diagnostic.data.let(_.as[Int]))
      . assert(_ == (List(DiagnosticTag.Unnecessary, DiagnosticTag.Deprecated), t"https://example.com/unused", 7))

      test(m"a diagnostic's tags are numbered from one"):
        PayloadFixture.diagnosticTags
      . assert(_ == t"[1,2]")

      test(m"a completion keeps its edits"):
        val item = PayloadFixture.completion
        (item.textEdit.let(_.newText), item.additionalTextEdits.let(_.map(_.newText)))
      . assert(_ == (t"cordelia()", List(t"import lear.*")))

      test(m"a completion keeps its ranking, its format, its details and its tags"):
        val item = PayloadFixture.completion

        ( item.sortText,
          item.filterText,
          item.insertTextFormat,
          item.labelDetails.let(_.detail),
          item.tags )
      . assert(_ == (t"0001", t"cord", InsertTextFormat.Snippet, t"(): Daughter", List(CompletionItemTag.Deprecated)))

      test(m"a code action keeps its command, its diagnostics and its preference"):
        val action = PayloadFixture.action
        (action.command.let(_.command), action.diagnostics.let(_.map(_.message)), action.isPreferred)
      . assert(_ == (t"lear.banish", List(t"unkind"), true))

      test(m"a code action's context says what was asked for, and by whom"):
        val context = PayloadFixture.context
        (context.only, context.triggerKind)
      . assert(_ == (List(t"source.fixAll"), CodeActionTriggerKind.Automatic))

      test(m"the changes of a workspace edit are each read as what they are"):
        PayloadFixture.changes.map:
          case TextDocumentEdit(document, edits) => t"edit:${document.uri}:${document.version.or(0)}"
          case CreateFile(uri, options, _)       => t"create:$uri:${options.let(_.overwrite).or(false)}"
          case RenameFile(from, to, _, _)        => t"rename:$from:$to"
          case DeleteFile(uri, options, _)       => t"delete:$uri:${options.let(_.recursive).or(false)}"
      . assert: changes =>
          changes == List
            ( t"edit:file:///lear:4",
              t"create:file:///fool:true",
              t"rename:file:///kent:file:///caius",
              t"delete:file:///oswald:true" )

      test(m"a document whose version is not known is written with a null version"):
        PayloadFixture.unversioned.s.contains("\"version\":null")
      . assert(_ == true)

      test(m"a null version is read as no version"):
        val identifier = PayloadFixture.unversionedRead
        (identifier.uri, identifier.version.absent)
      . assert(_ == (t"file:///lear", true))

      test(m"an inlay hint's parts are its label on the wire"):
        val hint = PayloadFixture.hintParts
        (hint.label, hint.parts.let(_.map(_.value)), hint.parts.let(_.last.let(_.location.let(_.uri))))
      . assert(_ == (t": Daughter", List(t": ", t"Daughter"), t"file:///lear"))

      test(m"an inlay hint whose label is text has no parts"):
        val hint = PayloadFixture.hintText
        (hint.label, hint.parts.absent)
      . assert(_ == (t": King", true))

      test(m"an inlay hint with no parts is written with its label as text"):
        PayloadFixture.hintLabel.s.contains("\"label\":\": Daughter\"")
      . assert(_ == true)

      test(m"a parameter's offsets are its label on the wire"):
        PayloadFixture.parameter
      . assert(_ == t"""{"label":[4,8]}""")

      test(m"a parameter is read with its offsets or its text, and its documentation"):
        PayloadFixture.parameters.map: parameter =>
          (parameter.label, parameter.offsets, parameter.documentation.let(_.value))
      . assert(_ == List((t"", (4, 8), t"the heir"), (t"realm", Unset, Unset)))

      test(m"signature help keeps its active parameter"):
        PayloadFixture.help.activeParameter
      . assert(_ == 1)

      test(m"a location and a link are each read as what they are"):
        PayloadFixture.targets.map:
          case Location(uri, _)                 => t"location:$uri"
          case LocationLink(uri, _, _, origin)  => t"link:$uri:${origin.present}"
      . assert(_ == List(t"location:file:///lear", t"link:file:///fool:true"))

      test(m"a link's location is its target's name"):
        LocationLink(t"file:///fool", Range(Position(0, 0), Position(9, 0)), range).location.range.start
      . assert(_ == Position(1, 2))

      test(m"a diagnostic report keeps the documents it relates"):
        PayloadFixture.report.relatedDocuments.let(_.at(t"file:///fool").let(_.items.map(_.message)))
      . assert(_ == List(t"unkind"))

      test(m"each kind of inline value is read as what it is"):
        PayloadFixture.inlineValues.map:
          case InlineValueText(_, text)                         => t"text:$text"
          case InlineValueVariableLookup(_, name, sensitive)    => t"lookup:${name.or(t"")}:$sensitive"
          case InlineValueEvaluatableExpression(_, expression) => t"expression:${expression.or(t"")}"
      . assert(_ == List(t"text:blow", t"lookup:winds:true", t"expression:crack(cheeks)"))

      test(m"a definition is answered with the link its handler gave"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":21,"method":"textDocument/definition","params":{"textDocument":{"uri":"file:///x"},"position":{"line":0,"character":2}}}"""
          . as[Json]

        TestServer.dispatch(request).let: response =>
          response.as[JsonRpc.Response].result.as[List[Target]].map:
            case link: LocationLink => (link.targetUri, link.targetSelectionRange.start.character)
            case location: Location => (location.uri, -1)
      . check(_ == List((t"file:///x", 2)))

      test(m"the workspace's diagnostics are pulled"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":22,"method":"workspace/diagnostic","params":{"identifier":"storm","previousResultIds":[{"uri":"file:///lear","value":"a"}]}}"""
          . as[Json]

        TestServer.dispatch(request).let: response =>
          response.as[JsonRpc.Response].result.as[WorkspaceDiagnosticReport].items.map: item =>
            (item.uri, item.kind, item.resultId)
      . check(_ == List((t"file:///lear", t"unchanged", t"storm")))

      test(m"registering the workspace's diagnostics advertises them"):
        val request: Json =
          t"""{"jsonrpc":"2.0","id":23,"method":"initialize","params":{"capabilities":{}}}"""
          . as[Json]

        TestServer.dispatch(request).let: response =>
          response.as[JsonRpc.Response].result.as[InitializeResult].capabilities.diagnosticProvider
          . let(_.workspaceDiagnostics)
      . check(_ == true)

    suite(m"Capabilities"):
      import dynamicAccess.dynamicJson

      test(m"synchronization is advertised as options which say that saves are wanted"):
        val sync = CapabilityFixture.initialized().textDocumentSync
        (sync.openClose.as[Boolean], sync.change.as[Int], sync.willSave.as[Boolean])
      . check(_ == (true, 2, true))

      test(m"a handler which prepares a rename is advertised"):
        CapabilityFixture.initialized().renameProvider.prepareProvider.as[Boolean]
      . check(_ == true)

      test(m"resolving a code action, an inlay hint and a workspace symbol is advertised"):
        val capabilities = CapabilityFixture.initialized()

        ( capabilities.codeActionProvider.resolveProvider.as[Boolean],
          capabilities.inlayHintProvider.resolveProvider.as[Boolean],
          capabilities.workspaceSymbolProvider.resolveProvider.as[Boolean] )
      . check(_ == (true, true, true))

      test(m"a delta of semantic tokens is advertised"):
        CapabilityFixture.initialized().semanticTokensProvider.full.delta.as[Boolean]
      . check(_ == true)

      test(m"the position encoding is said"):
        CapabilityFixture.initialized().positionEncoding.as[Text]
      . check(_ == t"utf-16")

      test(m"file operations and folders are advertised for the workspace"):
        val workspace = CapabilityFixture.read().workspace
        val operations = workspace.let(_.fileOperations)

        ( operations.let(_.didCreate).let(_.filters.map(_.pattern.glob)),
          operations.let(_.willRename).present,
          operations.let(_.didDelete).present,
          workspace.let(_.workspaceFolders).let(_.changeNotifications) )
      . check(_ == (List(t"**/*"), true, false, true))

      test(m"a capability sent as options is read as its options and its flag"):
        val capabilities = CapabilityFixture.read()

        ( capabilities.renameProvider,
          capabilities.renameOptions.let(_.prepareProvider),
          capabilities.textDocumentSync,
          capabilities.textDocumentSyncOptions.let(_.save).present,
          capabilities.semanticTokensProvider.let(_.full),
          capabilities.semanticTokensProvider.let(_.delta) )
      . check(_ == (true, true, TextDocumentSyncKind.Incremental, true, true, true))

      test(m"a capability sent as a flag is read as its flag alone"):
        val capabilities = t"""{"renameProvider":true,"textDocumentSync":1}""".as[Json].as[ServerCapabilities]
        (capabilities.renameProvider, capabilities.renameOptions.absent, capabilities.textDocumentSync)
      . assert(_ == (true, true, TextDocumentSyncKind.Full))

      test(m"a capability with no options is sent as its flag"):
        val sent: Text = ServerCapabilities(renameProvider = true, hoverProvider = true).in[Json].encode
        sent
      . assert(_ == t"""{"hoverProvider":true,"renameProvider":true}""")

      test(m"the capabilities are decided when the client's are known"):
        val capabilities = CapabilityFixture.read()

        ( capabilities.definitionProvider,
          capabilities.documentSymbolProvider,
          capabilities.referencesProvider )
      . check(_ == (true, false, true))

      test(m"the capabilities are decided by what the server knows then"):
        CapabilityFixture.running() = false
        val stopped = CapabilityFixture.read().hoverProvider.absent
        CapabilityFixture.running() = true
        (stopped, CapabilityFixture.read().hoverProvider)
      . check(_ == (true, true))

      test(m"the client's position encodings are read, and are UTF-16 if it names none"):
        (CapabilityFixture.client.positionEncodings, ClientCapabilities(t"{}".as[Json]).positionEncodings)
      . assert(_ == (List(t"utf-8", t"utf-16"), List(t"utf-16")))

      test(m"the client's markup formats are read in its order"):
        (CapabilityFixture.client.hoverFormats, CapabilityFixture.client.completionFormats.nil)
      . assert(_ == (List(t"markdown", t"plaintext"), true))

      test(m"what the client takes is read, and what it does not say is not taken"):
        val client = CapabilityFixture.client

        ( client.definitionLinks,
          client.declarationLinks,
          client.dynamic(t"textDocument.references"),
          client.dynamic(t"textDocument.rename"),
          client.hierarchicalSymbols,
          client.documentChanges,
          client.resourceOperations )
      . check(_ == (true, false, true, false, false, true, List(t"create")))

    suite(m"Requests on tasks of their own"):
      val answers: List[(Int, Text)] = ConcurrencyFixture.answers

      test(m"a request read behind one which waits is answered before it"):
        answers.map(_(0))
      . assert(_ == List(0, 2, 1))

      test(m"the changes read behind a request which waits are applied"):
        answers.seek(_(0) == 2).let(_(1))
      . assert(_ == t"3:blow, winds, and crack")

      test(m"a handler which waits still sees the document it was asked about"):
        answers.seek(_(0) == 1).let(_(1))
      . assert(_ == t"1:blow")

    suite(m"Cancellation and progress"):
      test(m"a cancelled request is answered RequestCancelled, and once"):
        CancellationFixture.answers(1)
      . check(_ == List(-32800))

      test(m"the handler of a cancelled request is told, and finds itself cancelled"):
        CancellationFixture.sent
        (CancellationFixture.told(), CancellationFixture.found())
      . check(_ == (true, true))

      test(m"cancelling a request which is not being served does nothing"):
        CancellationFixture.answers(9)
      . check(_ == Nil)

      test(m"a handler reports progress on the token it was given"):
        CancellationFixture.reported(t"work")
      . check(_ == List(t"begin:Searching:0", t"end:Found"))

      test(m"a handler sends a partial result on the token it was given"):
        CancellationFixture.partial
      . check(_ == List(t"winds"))

      test(m"a request which was not cancelled is answered with its result"):
        CancellationFixture.answers(2)
      . check(_ == List(0))

    suite(m"Traffic observation"):
      val traffic: List[(Text, Text)] = TrafficFixture.observed

      test(m"the observer sees one message in each direction"):
        traffic.map(_(0)).join(t",")
      . assert(_ == "recv,send")

      test(m"an inbound message is observed as its body, without the framing"):
        traffic.head.let(_._2)
      . assert(_ == TrafficFixture.request)

      test(m"an outbound message is observed as the response to the request"):
        traffic.last.let(_(1).as[Json].as[JsonRpc.Response].id.let(_.as[Int]))
      . assert(_ == 0)

    suite(m"The life of a server"):
      val (traffic, drained) = TrafficFixture.life
      val answers: List[(Int, Int)] = TrafficFixture.answers(traffic)

      test(m"a request before initialization is answered ServerNotInitialized"):
        answers.seek(_(0) == 1).let(_(1))
      . assert(_ == -32002)

      test(m"initialization is answered"):
        answers.seek(_(0) == 2).let(_(1))
      . assert(_ == 0)

      test(m"a second initialization is answered InvalidRequest"):
        answers.seek(_(0) == 3).let(_(1))
      . assert(_ == -32600)

      test(m"a shutdown is answered"):
        answers.seek(_(0) == 4).let(_(1))
      . assert(_ == 0)

      test(m"a request after shutdown is answered InvalidRequest"):
        answers.seek(_(0) == 5).let(_(1))
      . assert(_ == -32600)

      test(m"nothing is read after the exit"):
        (traffic.filter(_(0) == t"recv").size, answers.seek(_(0) == 6), drained)
      . assert(_ == (7, Unset, false))

    suite(m"Client sessions"):
      test(m"initialize reports the capabilities the server derived"):
        val record = LoopbackFixture.Record()
        given listener: (LoopbackFixture.Record^) = record

        LoopbackFixture.connect: server ?=>
          val result = server.initialize(root = t"file:///project")
          server.initialized()
          (result.serverInfo.let(_.name), result.capabilities.hoverProvider)

      . check(_ == (t"Loopback", true))

      test(m"a request round-trips through the framing and the codecs"):
        val record = LoopbackFixture.Record()
        given listener: (LoopbackFixture.Record^) = record

        LoopbackFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.open(t"file:///a.scala", t"scala", t"hello")
          server.hover(t"file:///a.scala", Position(0, 0)).let(_.contents.value)

      . check(_ == t"hello")

      test(m"a completion request decodes the server's list"):
        val record = LoopbackFixture.Record()
        given listener: (LoopbackFixture.Record^) = record

        LoopbackFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.open(t"file:///a.scala", t"scala", t"hello")
          server.complete(t"file:///a.scala", Position(0, 0)).items.map(_.label.s)

      . check(_ == List("loopback"))

      test(m"a server notification reaches the listener"):
        val record = LoopbackFixture.Record()
        given listener: (LoopbackFixture.Record^) = record

        LoopbackFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.open(t"file:///a.scala", t"scala", t"hello")
          // The notification is unsolicited, so a request is used to establish that it has been
          // read: the server publishes before it answers.
          server.hover(t"file:///a.scala", Position(0, 0))

        record.notes.map(_.s)

      . check(_ == List("diagnostics:file:///a.scala:opened"))

      test(m"an error response is raised as an Lsp.Error, not awaited forever"):
        val record = LoopbackFixture.Record()
        given listener: (LoopbackFixture.Record^) = record

        LoopbackFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          capture[Lsp.Error](server.execute(t"test.fail")).reason

      . check(_ == Lsp.Error.Reason.RequestFailed)

    suite(m"Requests of the client"):
      test(m"a handler has the client's answer to each request it makes"):
        val record = LoopbackFixture.Record()
        given Lsp.Listener = record

        LoopbackFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.execute(t"test.ask").let(_.as[Text])

      . check(_ == t"lear's:answered raw")

      test(m"the client is asked for a token, told of progress on it, and asked to register"):
        val record = LoopbackFixture.Record()
        given Lsp.Listener = record

        LoopbackFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.execute(t"test.ask")

        record.notes

      . check(_ == List(t"token:build", t"progress:Building", t"register:textDocument/rename", t"refresh:diagnostic"))

    suite(m"Proxying"):
      test(m"the proxy amends the capabilities the upstream server advertised"):
        ProxyFixture.connect: server ?=>
          val result = server.initialize()
          (result.serverInfo.let(_.name), result.capabilities.renameProvider)

      . check(_ == (t"Upstream", true))

      test(m"a registered rewriter amends the upstream response"):
        ProxyFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.open(t"file:///a.scala", t"scala", t"hello")
          server.hover(t"file:///a.scala", Position(0, 0)).let(_.contents.value)

      . check(_ == t"[hello]")

      test(m"a rewriter amends a notification the server sent unbidden"):
        val record = LoopbackFixture.Record()
        given listener: (LoopbackFixture.Record^) = record

        ProxyFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.open(t"file:///a.scala", t"scala", t"hello")
          // A request establishes that the notification preceding it has been read.
          server.hover(t"file:///a.scala", Position(0, 0))

        record.notes.map(_.s)

      . check(_ == List("diagnostics:file:///a.scala:proxied"))

      test(m"a hook asks the server upstream a question of its own"):
        ProxyFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.execute(t"proxy.now").let(_.as[Text])

      . check(_ == t"a.jar")

      test(m"a proxy asks the server a question once it is initialized"):
        ProxyFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.execute(t"proxy.startup").let(_.as[Text])

      . check(_ == t"a.jar")

      test(m"an unregistered method passes through untouched"):
        ProxyFixture.connect: server ?=>
          server.initialize()
          server.initialized()
          server.open(t"file:///a.scala", t"scala", t"hello")
          server.complete(t"file:///a.scala", Position(0, 0)).items.map(_.label.s)

      . check(_ == List("upstream"))

